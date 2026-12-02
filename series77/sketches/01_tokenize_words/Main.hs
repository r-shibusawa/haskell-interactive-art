-- ============================================
-- 77-01 言葉をトークンに ─ 自作の小さな語彙（32 語）で、文を単語に分けて番号にする（いちばん長く一致する語から取る「最長一致」）。
-- 番号ごとに 2 次元のベクトル（埋め込み）を持たせ、「近くに出てくる語どうしの内積を大きく、でたらめな組は小さく」学習する
-- （スキップグラムと負例サンプリングのおもちゃ版）。同じ場所で使われる語（色どうし・動きどうし）が近くに集まってくる
-- 画面では日本語の単語をローマ字で書く（次に = tsugini、に = ni）
-- 操作：↑↓ 文を選ぶ / N 新しい文を作る / U 知らない語の入った文 / スペース 学習の一時停止 / T 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

edim, window, nneg, pairsPerFrame :: Int
edim = 2                                      -- ★ 埋め込みの次元（2 なら画面にそのまま描ける）
window = 2                                    -- ★ 前後何語までを「近く」とみなすか
nneg = 3                                      -- ★ 1 つの正しい組に対する、でたらめな組（負例）の数
pairsPerFrame = 300                           -- ★ 1 コマに学習する組の数

lr1 :: Double
lr1 = 0.05                                    -- ★ 学習率（ふつうの勾配降下）

-- 語の種類（番号の範囲）
cats :: [(Int, Int, String)]
cats = [(3, 7, "color"), (8, 12, "thing"), (13, 15, "place"), (16, 22, "particle"), (23, 28, "verb"), (29, 31, "order")]

unkSentence :: String
unkSentence = "赤いボールを左の棚に置いて"

-- 学習の状態：埋め込み、文脈のベクトル、組の何番目、何周目
data Emb = Emb { eE, eC :: !Vec, ePos, eEpoch :: !Int }

data World = World
  { wPairs :: !(U.Vector (Int, Int))
  , wEmb   :: !Emb
  , wLoss  :: !(Seq.Seq Double)
  , wRun   :: !Bool
  , wSel   :: !Int
  , wShown :: [String]
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-01 Words to tokens" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world1
      w `seq` pure w { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 =
  let corpus = withSeed 7 (makeCorpus 300)
  in World (makePairs corpus) (initEmb 1) Seq.empty True 0 (take 6 corpus ++ [unkSentence]) []

pick :: [a] -> R a
pick xs = do { i <- rndInt (length xs); pure (at' xs i (headOr undefined' xs)) }
  where undefined' = error "pick: empty"

-- 指示の文をランダムに作る（この教材で作った型）。p5.js 版と同じく、候補を全部作ってから 1 つ選ぶ
makeSentence :: R String
makeSentence = do
  let blk = fmap (++ "ブロック") (pick ["赤い", "緑の", "黄色い"])
      bx = fmap (++ "箱") (pick ["青い", "紫の"])
      pl = pick ["左", "右", "まん中"]
      one = do
        a1 <- blk; a2 <- bx
        b1 <- blk; b2 <- pl
        c1 <- blk
        d1 <- blk; d2 <- pl
        e1 <- blk; e2 <- bx
        f1 <- pl; f2' <- blk; f3 <- bx
        pick [ a1 ++ "を" ++ a2 ++ "に入れて", b1 ++ "を" ++ b2 ++ "に置いて", c1 ++ "をつかんで", d1 ++ "を" ++ d2 ++ "へ押して"
             , e1 ++ "を" ++ e2 ++ "へ運んで", f1 ++ "の" ++ f2' ++ "を" ++ f3 ++ "に入れて" ]
  s1 <- one
  s2 <- one
  s3 <- one; s4 <- one
  s5 <- one; s6 <- one
  b <- bx
  c <- pick ["赤い", "緑の", "黄色い", "青い", "紫の"]
  p <- pl
  pick [ s1 ++ "。", s2 ++ "。", "まず" ++ s3 ++ "、次に" ++ s4 ++ "。", s5 ++ "、それから" ++ s6 ++ "。", "机を片づけて。", "全部を" ++ b ++ "に入れて。", c ++ "ものを" ++ p ++ "に置いて。" ]

makeCorpus :: Int -> R [String]
makeCorpus n = replicateR n makeSentence

-- （中心の語, 近くの語）の組を全部
makePairs :: [String] -> U.Vector (Int, Int)
makePairs cs = U.fromList
  [ (at' ids i 0, at' ids j 0)
  | s <- cs, let ids = toIds s, let n = length ids
  , i <- [0 .. n - 1], j <- [max 0 (i - window) .. min (n - 1) (i + window)], j /= i ]

initEmb :: Int -> Emb
initEmb sd = withSeed sd $ do
  e <- randArr (vocabN * edim) 0.5
  c <- randArr (vocabN * edim) 0.5
  pure (Emb e c 0 0)

sigm :: Double -> Double
sigm z = 1 / (1 + exp (negate (clampv z (-30) 30)))

dotEC :: Vec -> Vec -> Int -> Int -> Double
dotEC e c i j = foldl' (\z t -> z + vecAt e (i * edim + t) * vecAt c (j * edim + t)) 0 [0 .. edim - 1]

-- 損失 = −log σ(u_a·v_b) − Σ log σ(−u_a·v_n)
pairLoss :: Vec -> Vec -> Int -> Int -> [Int] -> Double
pairLoss e c a b negs = foldl' (\l n -> l - log (sigm (negate (dotEC e c a n)) + 1e-12)) (negate (log (sigm (dotEC e c a b) + 1e-12))) negs

-- 上の損失の勾配（手で微分）：(∂E, ∂C)
pairGrad :: Vec -> Vec -> Int -> Int -> [Int] -> (Vec, Vec)
pairGrad e c a b negs =
  let ua = [ vecAt e (a * edim + t) | t <- [0 .. edim - 1] ]
      one (j, lab) = let z = foldl' (\zz (t, u) -> zz + u * vecAt c (j * edim + t)) 0 (zip [0 ..] ua)
                         g = sigm z - lab                    -- d/dz [−log σ(±z)]
                     in [ ((a * edim + t, g * vecAt c (j * edim + t)), (j * edim + t, g * u)) | (t, u) <- zip [0 ..] ua ]
      cs = concatMap one ((b, 1) : [ (n, 0) | n <- negs ])
  in (U.accum (+) (U.replicate (U.length e) 0) (map fst cs), U.accum (+) (U.replicate (U.length c) 0) (map snd cs))

-- 組を k 個、順番に（負例は 3〜31 番の語からランダム）。戻り値 (平均の損失, 新しい状態)
trainSome :: U.Vector (Int, Int) -> Int -> Emb -> R (Double, Emb)
trainSome pairs k em0 = do
  (tot, em) <- foldlR one (0, em0) [1 .. k]
  pure (tot / i2d k, em)
  where
    np = U.length pairs
    one (!tot, Emb e c pos ep) _ = do
      let (pos1, ep1) = if pos >= np then (0, ep + 1) else (pos, ep)
          (a, b) = if np == 0 then (3, 3) else pairs U.! pos1
      negs <- replicateR nneg (fmap (3 +) (rndInt (vocabN - 3)))
      let l = pairLoss e c a b negs
          (gE, gC) = pairGrad e c a b negs
          e' = U.zipWith (\x g -> x - lr1 * g) e gE
          c' = U.zipWith (\x g -> x - lr1 * g) c gC
      pure (tot + l, Emb e' c' (pos1 + 1) ep1)

step :: World -> World
step w
  | not (wRun w) = w
  | otherwise =
      let (l, em) = withSeed (1000 + Seq.length (wLoss w)) (trainSome (wPairs w) pairsPerFrame (wEmb w))
          h = wLoss w Seq.|> l
      in w { wEmb = em, wLoss = if Seq.length h > 3000 then Seq.drop 1 h else h }

-- 文をローマ字で（単語の切れ目は見せない。知らない語は unkRoma）
segs :: String -> [Either String Int]
segs [] = []
segs s@(c : rest)
  | c == ' ' = segs rest
  | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
      [] -> let (u, r) = spanU s in Left u : segs r
      ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in Right k : segs (drop n s)
  where
    spanU str = case str of
      [] -> ([], [])
      (ch : r) | ch == ' ' || any (`isPrefixOf` str) (drop 3 vocab) -> ([], str)
               | otherwise -> let (a, b) = spanU r in (ch : a, b)

romaSent :: String -> String
romaSent = concatMap (either unkRoma romaTok) . segs
  where unkRoma u = case [ r | (j, r) <- [("ボール", "booru"), ("棚", "tana")], j == u ] of
          (r : _) -> r
          [] -> if all (\ch -> ch >= ' ' && ch <= '~') u then u else "?"

cut :: Int -> String -> String                -- 長すぎる文は … で切る
cut n s = if length s > n then take (n - 3) s ++ "..." else s

catCol :: Int -> RGB
catCol i = headOr (if i == unkId then mred else dimc) [ c | ((a, b, _), c) <- zip cats [mred, mblue, mgreen, dimc, morng, mpurp], i >= a, i <= b ]

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Words to tokens: split into words -> ids -> 2D vectors"
      "Up/Down choose sentence   N new sentence   U sentence with unknown words   Space pause learning   T restart learning   (toy skip-gram with negative sampling; words shown in romaji)"
  , panelBox 24 96 600 384
  , note "Sentences (Up/Down)" 40 122 ink 15 ]
  ++ [ note ((if i == wSel w then "> " else "  ") ++ cut 52 (romaSent s)) 40 (150 + i2f i * 24) (if i == wSel w then mblue else dimc) 14 | (i, s) <- zip [0 ..] (wShown w) ]
  ++ [ note ("Longest-match split (" ++ show (length ids) ++ " tokens)") 40 326 ink 14 ]
  ++ tokenBoxes
  ++ [ note ((if same then "[same as original] back: " else "[<?> does not come back] back: ") ++ cut 30 (romaSent back)) 40 502 (if same then mgreen else mred) 14
     , note ("Vocabulary (" ++ show vocabN ++ " words)") 40 530 ink 15 ]
  ++ [ note (show i ++ " " ++ romaTok i) (40 + i2f (i `mod` 4) * 148) (550 + i2f (i `div` 4) * 18) (catCol i) 14 | i <- [0 .. vocabN - 1] ]
  ++ [ lossPlot (G 70 706 520 54 0 1 0 1) (foldr (:) [] (wLoss w)) mblue "loss per pair (log)"
     -- ---- 右：埋め込みの地図
     , Color (col whiteC) (rectTL gx0 gy0 gs gs), Color (col linec) (frameTL 1 gx0 gy0 gs gs) ]
  ++ concat [ let px = sx (vecAt e (i * edim)); py = sy (vecAt e (i * edim + 1)); hl = i `elem` ids
              in [ Color (col (catCol i)) (circleAt px py (if hl then 11 else 6))
                 , sayLM (romaTok i) (px + 7) py 14 (colA (if hl then 255 else 170) (catCol i)) ]
            | i <- [3 .. vocabN - 1] ]
  ++ legendRow
  ++ [ note ("Embedding map (2D)   epoch " ++ show (eEpoch em) ++ ", " ++ show (U.length (wPairs w)) ++ " pairs" ++ (if wRun w then "" else "  (paused)")) gx0 (gy0 - 10) ink 14
     , drawSelfTest env (wTest w) ])
  where
    cur = at' (wShown w) (wSel w) ""
    ids = toIds cur
    back = fromIds ids
    same = back == cur
    em = wEmb w
    e = eE em
    tokenBoxes = goT 40 340 ids
    goT _ _ [] = []
    goT x y (i : rest) =
      let s = romaTok i
          tw = max (textW s 15 + 16) 34
          (x1, y1) = if x + tw > 610 then (40, y + 56) else (x, y)
      in [ Color (col whiteC) (rectTL x1 y1 tw 28), Color (col (catCol i)) (frameTL 2 x1 y1 tw 28)
         , sayM s (x1 + tw / 2) (y1 + 14) 15 (col (if i == unkId then mred else ink))
         , sayM ("#" ++ show i) (x1 + tw / 2) (y1 + 40) 14 (col dimc) ]
         ++ goT (x1 + tw + 6) y1 rest
    gx0 = 680
    gy0 = 110
    gs = min (envW env - gx0 - 40) (envH env - gy0 - 60)
    vals t = [ vecAt e (i * edim + t) | i <- [3 .. vocabN - 1] ]
    lo t = minL (vals t)
    hi t = maxL (vals t)
    spanv = maxL [hi 0 - lo 0, hi 1 - lo 1, 1e-6]
    sx v = gx0 + 30 + f2 ((v - lo 0) / spanv) * (gs - 90)
    sy v = gy0 + gs - 30 - f2 ((v - lo 1) / spanv) * (gs - 60)
    legendRow = goL (gx0 + 14) cats
    goL _ [] = []
    goL lx ((a, _, nm) : rest) = [ Color (col (catCol a)) (circleAt (lx + 5) (gy0 + 18) 9), sayLM nm (lx + 13) (gy0 + 18) 14 (col ink) ] ++ goL (lx + 30 + textW nm 14) rest

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wSel = (wSel w + n - 1) `mod` max 1 n }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wSel = (wSel w + 1) `mod` max 1 n }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (pushShown (withSeed (500 + n) makeSentence))
    | c == 'u' || c == 'U' -> pure (pushShown unkSentence)
    | c == 't' || c == 'T' -> pure w { wEmb = initEmb (1 + Seq.length (wLoss w)), wLoss = Seq.empty }
  _ -> pure w
  where
    n = length (wShown w)
    pushShown s = let sh = wShown w ++ [s]
                      sh' = if length sh > 7 then drop 1 sh else sh
                  in w { wShown = sh', wSel = length sh' - 1 }

-- ---------- やってみよう ----------
-- 1. U の文で、「ボール」「棚」はどうなる？ 本物の言語モデルは、知らない語をもっと細かい部品（文字の組）に分けて逃げる
-- 2. 学習が進むと、色の語（akai・midori-no…）はどこに集まる？ 動きの語（irete・oite…）は？
-- 3. window を 1 や 4 にすると、地図の集まり方はどう変わる？
-- 4. edim を 3 以上にすると損失は下がる？（画面には最初の 2 つだけ描かれる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let cs = withSeed 3 (makeCorpus 200)
      (e, c) = withSeed 4 (do { a <- randArr (vocabN * edim) 0.5; b <- randArr (vocabN * edim) 0.5; pure (a, b) })
      negs = [12, 20, 25]
      (gE, gC) = pairGrad e c 3 8 negs
      h = 1e-6
      worst = foldl' maxN 0
        [ abs (fd - vecAt g i) / maxN 1e-8 (abs fd + abs (vecAt g i))
        | (isC, g) <- [(False, gE), (True, gC)], i <- [6, 7, 16, 17, 24, 25, 40, 50]
        , let p = if isC then c else e
        , let k = vecAt p i
        , let lossW v = if isC then pairLoss e (p U.// [(i, v)]) 3 8 negs else pairLoss (p U.// [(i, v)]) c 3 8 negs
        , let fd = (lossW (k + h) - lossW (k - h)) / (2 * h) ]
      pairs = makePairs cs
      ((first, lastL), _) = runWith (rngOf 9) $ do
        (f, em1) <- trainSome pairs 2000 (initEmb 1)
        (l, _) <- foldlR (\(_, em) _ -> trainSome pairs 2000 em) (0, em1) [1 .. 4 :: Int]
        pure (f, l)
  in [ ("作った 200 文は、どれも番号にして戻すと元の文と同じ（<?> なし）", all (\s -> fromIds (toIds s) == s && notElem unkId (toIds s)) cs)
     , ("語彙の語は、1 語だけの文でも 1 トークンになる", and [ toIds wd == [i] | (i, wd) <- drop 3 (zip [0 ..] vocab) ])
     , ("最長一致：「次に」は 1 トークン（「に」と分けない）", toIds "次に" == [wordId "次に"] && toIds "まん中に" == [wordId "まん中", wordId "に"])
     , ("知らない語はまとめて <?> 1 つ：「赤いボールを」→ 赤い / <?> / を", toIds "赤いボールを" == [wordId "赤い", unkId, wordId "を"])
     , ("手で書いた勾配 = 中心差分（相対誤差 < 1e-4）", worst < 1e-4)
     , ("学習すると損失が下がる（最初の 2000 組 → 5 回目の 2000 組）", lastL < first) ]

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

-- ---- 小さな語彙（この教材のために作った 32 語）。番号 = 並びの位置
vocab :: [String]
vocab = [ "<始>", "<?>", "<終>"
        , "赤い", "緑の", "黄色い", "青い", "紫の"                 -- 色（ブロックは赤・緑・黄、箱は青・紫）
        , "ブロック", "箱", "もの", "机", "全部"                    -- もの
        , "左", "右", "まん中"                                       -- 場所
        , "を", "に", "へ", "の", "と", "、", "。"                  -- つなぎ
        , "つかんで", "入れて", "置いて", "押して", "運んで", "片づけて"   -- 動き
        , "まず", "次に", "それから" ]                               -- 順番

-- 画面に出すときの書き方（gloss は日本語を出せないので、英語・つなぎの語はローマ字）
vocabEn :: [String]
vocabEn = [ "<BOS>", "<?>", "<EOS>"
          , "red", "green", "yellow", "blue", "purple"
          , "block", "box", "thing", "table", "all"
          , "left", "right", "middle"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "grab", "put-in", "place", "push", "carry", "clear-up"
          , "first", "next", "then" ]

-- ローマ字（日本語の単語そのものを見せたいとき：01 の単語分けなど）
vocabRo :: [String]
vocabRo = [ "<BOS>", "<?>", "<EOS>"
          , "akai", "midori-no", "kiiroi", "aoi", "murasaki-no"
          , "burokku", "hako", "mono", "tsukue", "zenbu"
          , "hidari", "migi", "mannaka"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "tsukande", "irete", "oite", "oshite", "hakonde", "katazukete"
          , "mazu", "tsugini", "sorekara" ]

romaTok :: Int -> String
romaTok k = at' vocabRo k "<?>"

vocabN, unkId :: Int
vocabN = 32
unkId = 1

vocabAt :: Int -> String                      -- 番号の語（なければ "<?>"）
vocabAt k = at' vocab k "<?>"

glossTok :: Int -> String                     -- 番号の語を画面用に
glossTok k = at' vocabEn k "<?>"

wordId :: String -> Int                       -- 語の番号（なければ <?> = 1）
wordId w = headOr unkId [ i | (i, v) <- zip [0 ..] vocab, v == w ]

-- 文 → 番号の列（いちばん長く一致する語から取る「最長一致」）。知らない文字は <?> 1 つにまとめる
toIds :: String -> [Int]
toIds = go False
  where
    go _ [] = []
    go unk s@(c : rest)
      | c == ' ' = go unk rest
      | otherwise = case longest s of
          Nothing -> if unk then go True rest else unkId : go True rest
          Just (k, n) -> k : go False (drop n s)
    longest s = foldl' (\b (k, w) -> let n = length w in if n > maybe 0 snd b && w `isPrefixOf` s then Just (k, n) else b) Nothing (drop 3 (zip [0 ..] vocab))

fromIds :: [Int] -> String                    -- 番号の列 → 文
fromIds = concatMap vocabAt

-- 文を画面用に：語は glossTok、知らない語は unkWords の書き方（なければ <?>）、語のあいだは空白
glossIds :: [Int] -> String
glossIds = unwords . map glossTok

glossText :: String -> String
glossText = unwords . go
  where
    go [] = []
    go s@(c : rest)
      | c == ' ' = go rest
      | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
          [] -> let (u, r) = spanUnk s in (headOr "<?>" [ e | (j, e) <- unkWords, j == u ]) : go r
          ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in glossTok k : go (drop n s)
    spanUnk s = case s of
      [] -> ([], [])
      (c : r) | c == ' ' || any (`isPrefixOf` s) (drop 3 vocab) -> ([], s)
              | otherwise -> let (a, b) = spanUnk r in (c : a, b)

unkWords :: [(String, String)]                -- 語彙にない語の画面での書き方
unkWords = [("ボール", "booru(ball)"), ("棚", "tana(shelf)")]

colName, colEn :: [String]
colName = ["赤い", "緑の", "黄色い", "青い", "紫の"]   -- 色の番号 0〜4（0〜2 = ブロック、3・4 = 箱）
colEn = ["red", "green", "yellow", "blue", "purple"]

colRgb :: Int -> RGB
colRgb k = at' [(214, 52, 44), (52, 164, 80), (236, 196, 36), (40, 92, 214), (140, 70, 184)] k ink

tableRgb :: RGB                               -- 机の色
tableRgb = (226, 210, 180)

-- 画像に描く物：Item { 種類 0 ブロック / 1 箱 / 2 手先, 色, x, y }
data Item = Item { itKind, itCol :: !Int, itX, itY :: !Double }

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 白い枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col whiteC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveXs g arr (col c) sw i2d

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（色 c、太さ sw、矢じりの大きさ hs）
arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine c sw (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color (col c) (Pictures
       [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- Math.log10（10 のべきはぴったり）
log10J :: Double -> Double
log10J v = let r = log v / log 10
               k = i2d (jsRound r)
           in if isFin r && 10 ** k == v then k else r

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lbl =
  let pos = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null pos then (0.01, 1) else (minimum pos, maximum pos)
      l0 = i2d (floorI (log10J lo))
      l1 = max (l0 + 1) (i2d (ceiling' (log10J hi)))
      ceiling' v = negate (floorI (negate v))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = l0, gy1 = l1 }
  in Pictures
       [ plotAxes gg "training steps" lbl [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show (e :: Int)) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [round l0 .. round l1] ]
       , drawCurve gg (map (\v -> log10J (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
