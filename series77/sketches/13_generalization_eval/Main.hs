-- ============================================
-- 77-13 知らない組み合わせ・知らない言葉 ─ 言葉で指示する方策（05 と同じ形）を、決まった組み合わせのお手本だけで学習し、5 種類のテストで成功率を測る。
-- ① 学習で見た指示 ② 見ていない組み合わせ（黄 → 右） ③ 語順の入れかえ ④ 知らない単語（キューブ → <?>） ⑤ ブロックが見たことのない場所。
-- 成功率には「95% 信頼区間」（ウィルソンの式）をつける：ためした回数が少ないと幅が広く、「ちがう」とは言い切れない（おもちゃ版）
-- 操作：1〜5 下の机で見るテスト / ↑↓ ためす回数 / E 測り直す / スペース 別の場面 / T 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}                         -- 学習が重いので最適化を強く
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
import GHC.Clock (getMonotonicTime)
hold :: (Int, Int)
hold = (2, 1)                                 -- ★ 学習に入れない組み合わせ (色, 左右)（黄 → 右）

nDemo13, hid13, steps13, trainTo :: Int
nDemo13 = 200                                 -- ★ お手本の数
hid13 = 32                                    -- ★ 幅
steps13 = 6                                   -- ★ 1 コマの学習の回数
trainTo = 3000                                -- ★ 学習の回数

lr13, z95, evalMs :: Double
lr13 = 0.006                                  -- ★ 学習率
z95 = 1.96
evalMs = 6                                    -- 1 コマに測定に使う時間（ミリ秒）

nList :: [Int]
nList = [10, 20, 40, 80]                      -- ★ 1 種類あたりにためす回数

-- テストの種類：(画面の名前, 指示の文を作る関数, ブロックを奥に置くか)
cases :: [(String, Int -> Int -> String, Bool)]
cases =
  [ ("1 instruction seen in training", \c s -> instrText c s, False)
  , ("2 unseen combination", \_ _ -> instrText (fst hold) (snd hold), False)
  , ("3 word order swapped", \c s -> (if s == 0 then "左" else "右") ++ "の箱へ" ++ at' colName c "" ++ "ブロックを", False)
  , ("4 unknown word", \c s -> at' colName c "" ++ "キューブを" ++ (if s == 0 then "左" else "右") ++ "の箱へ", False)
  , ("5 never-seen place", \c s -> instrText c s, True) ]

caseName :: Int -> String
caseName i = let (n, _, _) = at' cases i ("", \_ _ -> "", False) in n

-- 1 つの試し：場面、ブロックの色、左右、指示の文、単語の袋、歩数
data Ep = Ep { epW :: SimW, epC, epS :: !Int, epTxt :: String, epL :: Vec, epT :: !Int }

data EvalQ = EvalQ { eqCi, eqN :: !Int, eqK :: [Int], eqNN :: !Int }

data World = World
  { wDemos  :: Seq.Seq Sample
  , wPol    :: !Film
  , wIt     :: !Int
  , wNIdx   :: !Int
  , wRes    :: Maybe ([Int], Int)             -- (成功の数, ためした回数)
  , wEval   :: Maybe EvalQ
  , wCase   :: !Int
  , wDemo   :: Ep
  , wDSeed  :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-13 Generalization eval" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world1
      Seq.length (wDemos w) `seq` pure w { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = newDemo13 (initPol13 9 (World (withSeed 5 buildData13) (Film vocabN hid13 (optNew [])) 0 1 Nothing Nothing 0 (makeEp 0 1) 1 []))

isHeld :: Int -> Int -> Bool
isHeld c s = (c, s) == hold

seenCombo :: R (Int, Int)
seenCombo = do
  c <- rndInt 3
  s <- rndInt 2
  if isHeld c s then seenCombo else pure (c, s)

buildData13 :: R (Seq.Seq Sample)
buildData13 = foldlR (\acc _ -> do
                        w <- worldRand 3 2
                        (c, s) <- seenCombo
                        let (_, seg, _) = collectDemo w (blockOf w c) (sideBox w s) (bagOfWords (toIds (instrText c s))) 120
                        pure (acc Seq.>< Seq.fromList seg)) Seq.empty [1 .. nDemo13]

initPol13 :: Int -> World -> World
initPol13 sd w = w { wPol = withSeed sd (filmNew vocabN hid13), wIt = 0, wRes = Nothing, wEval = Nothing }

-- テスト ci の場面と指示を 1 つ作る（乱数は場面ごとに決まる）
makeEp :: Int -> Int -> Ep
makeEp ci sd =
  let (_, mk, far) = at' cases ci ("", \_ _ -> "", False)
      (w, (c, s)) = withSeed sd $ do
        w0 <- worldRand 3 2
        cs <- seenCombo
        bl <- if far then mapM (\b -> do { u <- rnd; pure b { bY = 0.02 + u * 0.06 } }) (swBlocks w0) else pure (swBlocks w0)   -- 学習では y = 0.12〜0.52 だけ
        pure (w0 { swBlocks = bl }, if ci == 1 then hold else cs)
      txt = mk c s
  in Ep w c s txt (bagOfWords (toIds txt)) 0

epDone :: Ep -> Bool
epDone ep = bIn (blockAt (epW ep) (blockOf (epW ep) (epC ep))) == sideBox (epW ep) (epS ep)

runEp13 :: Film -> Int -> Int -> Int
runEp13 pol ci sd = go (makeEp ci sd) 0
  where
    go ep t | t >= 150 = if epDone ep then 1 else 0
            | epDone ep = 1
            | otherwise = go ep { epW = worldStep (epW ep) (polAct pol (epW ep) (epL ep)) } (t + 1)

-- 95% 信頼区間（ウィルソン）
wilson :: Int -> Int -> (Double, Double)
wilson k n
  | n == 0 = (0, 1)
  | otherwise =
      let nn = i2d n
          p = i2d k / nn
          z2 = z95 * z95
          den = 1 + z2 / nn
          mid = (p + z2 / (2 * nn)) / den
          half = z95 * sqrt (p * (1 - p) / nn + z2 / (4 * nn * nn)) / den
      in (max 0 (mid - half), min 1 (mid + half))

startEval :: World -> World
startEval w = w { wEval = Just (EvalQ 0 0 (map (const 0) cases) (at' nList (wNIdx w) 20)) }

newDemo13 :: World -> World
newDemo13 w = w { wDemo = makeEp (wCase w) (500 + wDSeed w) }

step :: World -> IO World
step w0 = do
  -- ---- 学習（1 コマに steps13 回）
  let w1 = if wIt w0 < trainTo
             then let w' = foldl' (\x _ -> let idx = withSeed (10000 + wIt x) (replicateR 32 (rndInt (Seq.length (wDemos x))))
                                           in x { wPol = forceFilm (filmTrain (wPol x) (wDemos x) idx lr13), wIt = wIt x + 1 }) w0 [1 .. steps13]
                  in if wIt w' >= trainTo then startEval w' else w'
             else w0
  -- ---- 測定（evalMs ミリ秒まで）
  t0 <- getMonotonicTime
  let loop w = case wEval w of
        Nothing -> pure w
        Just q -> do
          t <- getMonotonicTime
          if (t - t0) * 1000 >= evalMs then pure w else do
            let r = runEp13 (wPol w) (eqCi q) (9000 + eqN q)   -- どのテストも同じ場面の列（① と ③ は入力まで同じ）
                q1 = q { eqK = modifyAt (eqCi q) (+ r) (eqK q), eqN = eqN q + 1 }
                q2 = if eqN q1 >= eqNN q1 then q1 { eqN = 0, eqCi = eqCi q1 + 1 } else q1
                w' = if eqCi q2 >= length cases then w { wRes = Just (eqK q2, eqNN q2), wEval = Nothing } else w { wEval = Just q2 }
            r `seq` sum (eqK q2) `seq` loop w'
  w2 <- loop w1
  -- ---- 下の机
  let ep = wDemo w2
  pure (if not (epDone ep) && epT ep < 150 then w2 { wDemo = ep { epW = worldStep (epW ep) (polAct (wPol w2) (epW ep) (epL ep)), epT = epT ep + 1 } }
        else if epT ep > 240 then newDemo13 w2 { wDSeed = wDSeed w2 + 1 }
        else w2 { wDemo = ep { epT = epT ep + 1 } })

-- 文を画面用に（語彙にない「キューブ」も書けるように、道具の glossText に足す）
glossText13 :: String -> String
glossText13 s = case breakOn "キューブ" s of
  Just (a, b) -> unwords (filter (not . null) [glossText a, "kyuubu(cube)", glossText13 b])
  Nothing -> glossText s
  where
    breakOn pat str = go "" str
      where go acc r | pat `isPrefixOf` r = Just (reverse acc, drop (length pat) r)
                     | otherwise = case r of { [] -> Nothing; (c : rest) -> go (c : acc) rest }

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Unseen combinations and unknown words: 5 tests with success rates and confidence intervals"
      ("1-5 test shown on the table below   Up/Down trials (" ++ intercalate' ", " (map show nList) ++ ")   E measure again   Space another scene   T retrain   (a toy)")
  -- ---- 表
  , note ("Training " ++ show (min (wIt w) trainTo) ++ " / " ++ show trainTo ++ "  (demos use only 5 combinations; " ++ at' colEn (fst hold) "" ++ " block -> " ++ (if snd hold == 1 then "right" else "left") ++ " box never seen)") tx ty ink 14
  , case wEval w of
      Just q -> note ("measuring... " ++ caseName (eqCi q) ++ "  " ++ show (eqN q) ++ " / " ++ show (eqNN q)) tx (ty + 24) dimc 14
      Nothing -> case wRes w of
        Just (_, n) -> note ("Each test " ++ show n ++ " trials (a new scene every time)") tx (ty + 24) dimc 14
        Nothing -> Blank ]
  ++ concat [ [ Color (col gridc) (Line [(x, y0 - 6), (x, y0 + rowH * i2f (length cases))]), sayC (jsNum (v * 100) ++ "%") x (y0 - 8) 14 (col dimc) ]
            | i <- [0 .. 4 :: Int], let v = i2d i / 4, let x = bx + f2 v * bw ]
  ++ concat [ [ if i == wCase w then Color (colA 25 mblue) (rectTL (tx - 8) (y - 4) (bx + bw + 120 - tx) (rowH - 6)) else Blank
              , note nm tx (y + 16) (if i == wCase w then mblue else ink) 14
              , note ("e.g. \"" ++ glossText13 (epTxt ex) ++ "\"" ++ (if far then "  (blocks far back)" else "")) (tx + 12) (y + 36) dimc 14 ]
              ++ (case wRes w of
                    Just (ks, n) ->
                      let k = at' ks i 0
                          p = i2d k / i2d n
                          (lo, hi) = wilson k n
                          xl = bx + f2 lo * bw
                          xh = bx + f2 hi * bw
                      in [ Color (col mblue) (Pictures [lineW 2 (xl, y + 18) (xh, y + 18), lineW 2 (xl, y + 11) (xl, y + 25), lineW 2 (xh, y + 11) (xh, y + 25)])
                         , Color (col (if p >= 0.5 then mgreen else mred)) (circleAt (bx + f2 p * bw) (y + 18) 12)
                         , note (show k ++ " / " ++ show n ++ "  " ++ fmtN (p * 100) 0 ++ "%") (bx + bw + 14) (y + 16) ink 14
                         , note ("[" ++ fmtN (lo * 100) 0 ++ "%, " ++ fmtN (hi * 100) 0 ++ "%]") (bx + bw + 14) (y + 34) dimc 14 ]
                    Nothing -> [])
            | (i, (nm, _, far)) <- zip [0 ..] cases, let y = y0 + i2f i * rowH, let ex = at' examples i (makeEp i 1) ]
  ++ [ noteWrap "dot = success rate, bar = 95% confidence interval. If two intervals overlap a lot, you cannot yet say they differ. Up = more trials = narrower intervals." tx (y0 + rowH * i2f (length cases) + 14) (envW env - 60) dimc 14
  -- ---- 下：選んだテストを動かして見る
     , drawTable vw (epW ep) False
     , note (caseName (wCase w) ++ ": \"" ++ glossText13 (epTxt ep) ++ "\"") tx2 (vy + 20) mblue 14
     , note ("Words the policy gets: " ++ unwords (map glossTok (toIds (epTxt ep)))) tx2 (vy + 46) dimc 14
     , note (if done then "Success!" else if epT ep >= 150 then "Time up" else "step " ++ show (epT ep)) tx2 (vy + 72) (if done then mgreen else dimc) 14 ]
  ++ [ note t tx2 (vy + 104 + i2f i * 20) dimc 14 | (i, t) <- zip [0 :: Int ..] (concatMap (wrapText (envW env - tx2 - 30) 14) tips) ]
  ++ [ drawSelfTest env (wTest w) ])
  where
    tx = 30; ty = 120
    bx = 560; bw = 440; rowH = 52
    y0 = ty + 60
    ep = wDemo w
    done = epDone ep
    vy = y0 + rowH * i2f (length cases) + 46
    vs = max 120 (min 260 (envH env - vy - 30))
    vw = VW 30 vy vs
    tx2 = 30 + vs + 24
    tips = [ "3: the bag of words is the same as 1, so the word order changes nothing (not using order is also a weakness)."
           , "4: \"kyuubu\" (cube) is not in the vocabulary, so it becomes <?>. How robust it is depends on how wide the training words were."
           , "5: outside the training scenes. Use the confidence intervals to judge whether it really dropped." ]

examples :: [Ep]                              -- 表に出す例（場面の種 1）
examples = [ makeEp i 1 | i <- [0 .. length cases - 1] ]

intercalate' :: String -> [String] -> String
intercalate' sp xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sp ++) rest

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '5' -> pure (newDemo13 w { wCase = fromEnum c - fromEnum '1' })
    | c == 'e' || c == 'E' -> pure (if wIt w >= trainTo then startEval w else w)
    | c == 't' || c == 'T' -> pure (newDemo13 (initPol13 (9 + envFrame env) w))
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (reN (min (length nList - 1) (wNIdx w + 1)))
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (reN (max 0 (wNIdx w - 1)))
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (newDemo13 w { wDSeed = wDSeed w + 1 })
  _ -> pure w
  where reN k = let x = w { wNIdx = k } in if wIt x >= trainTo then startEval x else x

-- 方策の数を全部計算しておく（学習の計算の予約がたまらないように）
forceFilm :: Film -> Film
forceFilm m = let o = fmOpt m in foldl' (\u v -> v `seq` u) () (oP o ++ oM o ++ oV o) `seq` m

-- ---------- やってみよう ----------
-- 1. ↑ で回数を 80 にすると、① と ⑤ の区間は重なる？ 10 回のときは？
-- 2. hold を (0, 0)（赤 → 左）に変えると、② の成功率はどうなる？
-- 3. ④ の「キューブ」を別の知らない言葉に変えても、結果は同じになるのはなぜ？
-- 4. 学習のお手本に、奥のブロックの場面も少し入れたら ⑤ はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let okIn = all (\(k, n) -> let (lo, hi) = wilson k n; p = i2d k / i2d n in lo <= p && p <= hi && lo >= 0 && hi <= 1) [(0, 10), (3, 10), (10, 10), (17, 40), (40, 80)]
      (a1, b1) = wilson 5 10
      (a2, b2) = wilson 40 80
      mk i = let (_, f, _) = at' cases i ("", \_ _ -> "", False) in f
      demos = withSeed 5 buildData13
      heldL = bagOfWords (toIds (instrText (fst hold) (snd hold)))
      pol0 = withSeed 9 (filmNew vocabN hid13)
      idx = [ (i * 37) `mod` Seq.length demos | i <- [0 .. 299] ]
      l0 = filmLoss pol0 demos idx
      pol1 = foldl' (\p k -> filmTrain p demos (withSeed (10000 + k) (replicateR 32 (rndInt (Seq.length demos)))) lr13) pol0 [0 .. 59]
  in [ ("ウィルソンの区間は、測った成功率をふくみ、0〜1 の中にある", okIn)
     , ("同じ成功率 50% でも、10 回より 80 回のほうが区間がせまい（√8 倍近く）", (b1 - a1) / (b2 - a2) > 2.4)
     , ("語順の入れかえは、単語の袋が同じ入力になる", bagOfWords (toIds (mk 2 0 1)) == bagOfWords (toIds (instrText 0 1)))
     , ("知らない単語「キューブ」は 1 つの <?> になり、ほかの単語はそのまま", length (filter (== unkId) (toIds (mk 3 1 0))) == 1 && length (toIds (mk 3 1 0)) == length (toIds (instrText 1 0)))
     , ("学習のお手本には、取っておいた組み合わせ（黄 → 右）の指示が 1 つもない", Seq.length demos > 1000 && all (\d -> smL d /= heldL) (foldr (:) [] demos))
     , ("60 回の学習で損失が下がる", filmLoss pol1 demos idx < l0) ]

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

-- ---- 2D の「つかんで運ぶ」シミュレータ。机は 0〜1 の正方形（y は奥が 1）。ロボットの手先（ex, ey）が動き、ブロックをつかんで箱へ
-- ブロック Block { 色（0 赤・1 緑・2 黄）, x, y, 入った箱の番号（なければ −1）}、箱 BoxT { 色（3 青・4 紫）, x, y }
data Block = Block { bCol :: !Int, bX, bY :: !Double, bIn :: !Int }

data BoxT = BoxT { xCol :: !Int, xX, xY :: !Double }

data SimW = SimW { swBlocks :: [Block], swBoxes :: [BoxT], swEx, swEy :: !Double, swHeld :: !Int, swT :: !Int }

type Act = (Double, Double, Double)           -- 行動 [vx, vy, g]

vmax, grabR, boxR :: Double
vmax = 0.035                                  -- ★ 1 歩で動ける距離
grabR = 0.07                                  -- ★ つかめる距離
boxR = 0.1                                    -- ★ 箱に入ったとみなす距離

worldNew :: [(Int, Double, Double)] -> [(Int, Double, Double)] -> SimW
worldNew bls bxs = SimW [ Block c x y (-1) | (c, x, y) <- bls ] [ BoxT c x y | (c, x, y) <- bxs ] 0.5 0.08 (-1) 0

-- ランダムな場面（ブロック nb 個、箱 nx 個。箱は左右に 1 つずつ、重ならないように置く）
worldRand :: Int -> Int -> R SimW
worldRand nb nx = do
  u <- rnd
  let side = if u < 0.5 then 0 else 1 :: Int
      free pts x y r = all (\(px, py, pr) -> hypot (px - x) (py - y) > r + pr) pts
      place pts tries mk r lim = do
        (x, y) <- mk
        let t' = tries + 1
        if not (free pts x y r) && t' < lim then place pts t' mk r lim else pure (x, y, t')
      boxLoop (pts, bxs, tries) i = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure ((if i `mod` 2 == side then 0.1 else 0.62) + a * 0.28, 0.55 + b * 0.35) }) 0.1 500
        pure (pts ++ [(x, y, 0.1)], bxs ++ [(3 + i `mod` 2, x, y)], t')
  (pts1, bxs, tries1) <- foldlR boxLoop ([], [], 0 :: Int) [0 .. nx - 1]
  cols <- fmap (take nb) (shuffleArr [0, 1, 2])
  let blockLoop (pts, bls, tries) c = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure (0.08 + a * 0.84, 0.12 + b * 0.4) }) 0.06 900
        pure (pts ++ [(x, y, 0.06)], bls ++ [(c, x, y)], t')
  (_, bls, _) <- foldlR blockLoop (pts1, [], tries1) cols
  pure (worldNew (sortBy (\(a, _, _) (b, _, _) -> compare a b) bls) bxs)

blockOf :: SimW -> Int -> Int                 -- 色 c のブロックの番号（なければ −1）
blockOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBlocks w), bCol b == c ]

boxOf :: SimW -> Int -> Int
boxOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBoxes w), xCol b == c ]

blockAt :: SimW -> Int -> Block
blockAt w i = at' (swBlocks w) i (Block 0 0 0 (-1))

boxAt :: SimW -> Int -> BoxT
boxAt w i = at' (swBoxes w) i (BoxT 3 0 0)

-- 行動 a = [vx, vy, g]：手先を動かす（速さに上限）、g > 0.5 なら閉じる（つかむ）、≤ 0.5 なら開く（はなす）
worldStep :: SimW -> Act -> SimW
worldStep w (a0, a1, a2) =
  let vx0 = clampv a0 (-1) 1 * vmax
      vy0 = clampv a1 (-1) 1 * vmax
      l = hypot vx0 vy0
      (vx, vy) = if l > vmax then (vx0 * (vmax / l), vy0 * (vmax / l)) else (vx0, vy0)
      ex = clampv (swEx w + vx) 0 1
      ey = clampv (swEy w + vy) 0 1
      bl0 = if swHeld w >= 0 then modifyAt (swHeld w) (\b -> b { bX = ex, bY = ey }) (swBlocks w) else swBlocks w
      w1 = w { swEx = ex, swEy = ey, swT = swT w + 1, swBlocks = bl0 }
  in if a2 > 0.5 && swHeld w1 < 0
       then let (best, _) = foldl' (\(bi, bd) (i, b) -> let d = hypot (bX b - ex) (bY b - ey) in if bIn b < 0 && d < bd then (i, d) else (bi, bd)) (-1, grabR) (zip [0 ..] bl0)
            in if best >= 0 then w1 { swHeld = best, swBlocks = modifyAt best (\b -> b { bX = ex, bY = ey }) bl0 } else w1
     else if a2 <= 0.5 && swHeld w1 >= 0
       then let b = blockAt w1 (swHeld w1)
                k = foldl' (\kk (i, x) -> if hypot (xX x - bX b) (xY x - bY b) < boxR then i else kk) (bIn b) (zip [0 ..] (swBoxes w1))
            in w1 { swHeld = -1, swBlocks = modifyAt (swHeld w1) (\bb -> bb { bIn = k }) bl0 }
     else w1

-- 目標の点へ向かう速度（−1〜1 に正規化）
moveToward :: SimW -> Double -> Double -> (Double, Double)
moveToward w tx ty =
  let dx = tx - swEx w
      dy = ty - swEy w
      l = hypot dx dy / vmax
  in if l > 1 then (dx / vmax / l, dy / vmax / l) else (dx / vmax, dy / vmax)

-- お手本（スクリプトの専門家）：ブロック bi を箱 xi へ。戻り値 [vx, vy, g]
expertAct :: SimW -> Int -> Int -> Act
expertAct w bi xi
  | bIn b == xi = (0, 0, 0)
  | swHeld w >= 0 && swHeld w /= bi = (0, 0, 0)            -- ちがう物を持っていたら、はなす
  | swHeld w /= bi = let (v0, v1) = moveToward w (bX b) (bY b) in (v0, v1, if hypot (bX b - swEx w) (bY b - swEy w) < 0.05 then 1 else 0)
  | otherwise = let (v0, v1) = moveToward w (xX x) (xY x) in (v0, v1, if hypot (xX x - swEx w) (xY x - swEy w) < 0.05 then 0 else 1)
  where
    b = blockAt w bi
    x = boxAt w xi

-- 画像を作るための物の一覧（image の Item）
sceneItems :: SimW -> [Item]
sceneItems w = [ Item 1 (xCol b) (xX b) (xY b) | b <- swBoxes w ] ++ [ Item 0 (bCol b) (bX b) (bY b) | b <- swBlocks w ] ++ [Item 2 0 (swEx w) (swEy w)]

-- ---- 机と腕を描く。VW { 机の左上 x y, 1 辺の画素数 s }
data VW = VW { vwX, vwY, vwS :: !Float }

tX, tY :: VW -> Double -> Float
tX vw x = vwX vw + f2 x * vwS vw
tY vw y = vwY vw + (1 - f2 y) * vwS vw

-- 机・箱・腕・ブロック・手先のつめ（noArm = True なら腕とつめを描かない）
drawTable :: VW -> SimW -> Bool -> Picture
drawTable vw w noArm = Pictures (
  [ Color (col tableRgb) (rectTL (vwX vw) (vwY vw) s s) ]
  ++ [ Color (col (colRgb (xCol x))) (frameTL (s * 0.018) (tX vw (xX x) - s * 0.07) (tY vw (xY x) - s * 0.07) (s * 0.14) (s * 0.14)) | x <- swBoxes w ]
  ++ [ drawArm vw (swEx w) (swEy w) | not noArm ]
  ++ [ Color (col (colRgb (bCol b))) (rectTL (tX vw (bX b) - r) (tY vw (bY b) - r) (2 * r) (2 * r)) | b <- swBlocks w ]
  ++ (if noArm then [] else
      let g = s * (if swHeld w >= 0 then 0.045 else 0.06)
          ex = tX vw (swEx w)
          ey = tY vw (swEy w)
      in [ Color (col ink) (Pictures [lineW 2 (ex - g, ey - 6) (ex - g, ey + 6), lineW 2 (ex + g, ey - 6) (ex + g, ey + 6)]) ]))
  where
    s = vwS vw
    r = s * 0.035

-- 机の手前のまん中に根元がある 2 関節の腕（絵のための逆運動学。肘は外側に曲げる）
drawArm :: VW -> Double -> Double -> Picture
drawArm vw ex ey =
  let bx = 0.5; by = -0.12; l1 = 0.68; l2 = 0.62
      dx = ex - bx
      dy = ey - by
      d = clampv (hypot dx dy) 0.08 (l1 + l2 - 1e-6)
      c = clampv ((d * d - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if ex < bx then 1 else -1) * acos c
      q1 = atan2 dy dx - atan2 (l2 * sin q2) (l1 + l2 * cos q2)
      mx = bx + l1 * cos q1
      my = by + l1 * sin q1
      s = vwS vw
  in Pictures
       [ Color (colA 200 (120, 126, 138)) (Pictures [ lineW (s * 0.04) (tX vw bx, tY vw by) (tX vw mx, tY vw my), lineW (s * 0.03) (tX vw mx, tY vw my) (tX vw ex, tY vw ey) ])
       , Color (col ink) (Pictures [ circleAt (tX vw bx) (tY vw by) (s * 0.07), circleAt (tX vw mx) (tY vw my) (s * 0.035) ]) ]

-- ---- いろいろな形のパラメータ（Double の並び）をまとめて Adam で動かす道具
-- Opt { oP = パラメータの並びのリスト, oM・oV = Adam の m・v, oT = 回数 }
data Opt = Opt { oP, oM, oV :: [Vec], oT :: !Int }

optNew :: [Vec] -> Opt
optNew ps = Opt ps (map zeroLike ps) (map zeroLike ps) 0
  where zeroLike p = U.replicate (U.length p) 0

-- 勾配 gs（nb 個の和）で 1 回動かす
optStep :: Opt -> [Vec] -> Double -> Double -> Opt
optStep o gs lr nb =
  let t = oT o + 1
      c1 = 1 - 0.9 ** i2d t
      c2 = 1 - 0.999 ** i2d t
      r = zipWith4' (adamVec c1 c2 lr nb) (oP o) gs (oM o) (oV o)
  in Opt [ p | (p, _, _) <- r ] [ m | (_, m, _) <- r ] [ v | (_, _, v) <- r ] t

-- 勾配 gs と、lossFn（パラメータ → 損失）の中心差分をくらべ、相対誤差の最大を返す（各並びの 6 か所くらい）
optGradCheck :: [Vec] -> ([Vec] -> Double) -> [Vec] -> Double
optGradCheck ps lossFn gs =
  let h = 1e-5
      one worst (k, p) =
        let g = at' gs k U.empty
            st = max 1 (U.length p `div` 6)
        in foldl' (\wst i -> let kp = U.unsafeIndex p i
                                 lp = lossFn (setAt k (p U.// [(i, kp + h)]) ps)
                                 lm = lossFn (setAt k (p U.// [(i, kp - h)]) ps)
                                 fd = (lp - lm) / (2 * h)
                                 gi = vecAt g i
                             in maxN wst (abs (fd - gi) / maxN 1e-7 (abs fd + abs gi))) worst [0, st .. U.length p - 1]
  in foldl' one 0 (zip [0 ..] ps)

-- ---- 言葉で条件づけた方策（FiLM：言葉のベクトルで、1 層目の特徴に掛け算 γ と足し算 β をする）。勾配は手で書いた逆伝播
-- 入力 x = 腕とまわりの物の状態（polFeat）、l = 指示の単語の袋（bagOfWords）。出力 = [行き先の x, y（手先からの差 × 3）, つかむ(+1)/はなす(−1)]
polNx :: Int
polNx = 16

sideBox :: SimW -> Int -> Int                 -- side 0 = 左の箱、1 = 右の箱
sideBox w side = let l = if xX (boxAt w 0) < xX (boxAt w 1) then 0 else 1 in if side == 0 then l else 1 - l

-- 手先の位置・持っているか・3 つのブロック（赤・緑・黄の順）と 2 つの箱（左・右の順）への差・箱に入ったか
polFeat :: SimW -> Vec
polFeat w = U.fromList (
  [swEx w - 0.5, swEy w - 0.5, if swHeld w >= 0 then 1 else 0]
  ++ concat [ let b = blockAt w (blockOf w c) in [(bX b - swEx w) * 3, (bY b - swEy w) * 3] | c <- [0 .. 2] ]
  ++ concat [ let x = boxAt w (sideBox w s) in [(xX x - swEx w) * 3, (xY x - swEy w) * 3] | s <- [0, 1] ]
  ++ [ if bIn (blockAt w (blockOf w c)) >= 0 then 1 else 0 | c <- [0 .. 2] ])

bagOfWords :: [Int] -> Vec                    -- 単語の袋（順番は捨てる）
bagOfWords ids = U.accum (\_ v -> v) (U.replicate vocabN 0) [ (i, 1) | i <- ids, i >= 0, i < vocabN ]

-- お手本の「答え」：行き先（ブロック or 箱）までの差 × 3 と、つかむ/はなす
demoLabel :: SimW -> Int -> Int -> Vec
demoLabel w bi xi =
  let (tx, ty) = if swHeld w == bi then (xX (boxAt w xi), xY (boxAt w xi)) else (bX (blockAt w bi), bY (blockAt w bi))
      dd = hypot (tx - swEx w) (ty - swEy w)
  in U.fromList [(tx - swEx w) * 3, (ty - swEy w) * 3, if swHeld w == bi then (if dd < 0.05 then -1 else 1) else (if dd < 0.05 then 1 else -1)]

-- (状態, 言葉, 答え) の組
data Sample = Sample { smX, smL, smY :: !Vec }

-- お手本を最後まで動かして、(状態, 言葉, 答え) を集める。戻り値 (成功したか, 集めた組（順に）, 最後の場面)
collectDemo :: SimW -> Int -> Int -> Vec -> Int -> (Bool, [Sample], SimW)
collectDemo w0 bi xi l maxT = go w0 0 []
  where
    go w t acc
      | t >= maxT = (bIn (blockAt w bi) == xi, reverse acc, w)
      | bIn (blockAt w bi) == xi = (True, reverse acc, w)
      | otherwise = go (worldStep w (expertAct w bi xi)) (t + 1) (Sample (polFeat w) l (demoLabel w bi xi) : acc)

-- モデル：パラメータは fmOpt の oP = [W1, b1, Gm, Bt, W2, b2, W3, b3]
data Film = Film { fmNl, fmH :: !Int, fmOpt :: !Opt }

filmNew :: Int -> Int -> R Film
filmNew nl h = do
  w1 <- randArr (h * polNx) (1 / sqrt (i2d polNx))
  gm <- randArr (h * nl) 0.5
  bt <- randArr (h * nl) 0.1
  w2 <- randArr (h * h) (1 / sqrt (i2d h))
  w3 <- randArr (3 * h) (1 / sqrt (i2d h))
  let z n = U.replicate n 0
  pure (Film nl h (optNew [w1, z h, gm, bt, w2, z h, w3, z 3]))

filmP :: Film -> Int -> Vec
filmP m k = at' (oP (fmOpt m)) k U.empty

-- 途中の値：z = W1 x + b1、γ = Gm l、h1 = tanh(γ ⊙ z + β)、h2 = tanh(W2 h1 + b2)、出力 o = W3 h2 + b3
data FF = FF { ffZ, ffG, ffA1, ffA2, ffO :: !Vec }

filmFwd :: Film -> Vec -> Vec -> FF
filmFwd m x l =
  let hh = fmH m; nl = fmNl m
      w1 = filmP m 0; b1 = filmP m 1; gm = filmP m 2; bt = filmP m 3; w2 = filmP m 4; b2 = filmP m 5; w3 = filmP m 6; b3 = filmP m 7
      ks = [ k | k <- [0 .. nl - 1], let v = vecAt l k, v /= 0, not (isNaN v) ]
      zs = U.generate hh (\i -> foldl' (\s j -> s + U.unsafeIndex w1 (i * polNx + j) * vecAt x j) (U.unsafeIndex b1 i) [0 .. polNx - 1])
      gs = U.generate hh (\i -> foldl' (\s k -> s + U.unsafeIndex gm (i * nl + k) * vecAt l k) 0 ks)
      bs = U.generate hh (\i -> foldl' (\s k -> s + U.unsafeIndex bt (i * nl + k) * vecAt l k) 0 ks)
      a1 = U.generate hh (\i -> tanh (U.unsafeIndex gs i * U.unsafeIndex zs i + U.unsafeIndex bs i))
      a2 = U.generate hh (\i -> tanh (foldl' (\s j -> s + U.unsafeIndex w2 (i * hh + j) * U.unsafeIndex a1 j) (U.unsafeIndex b2 i) [0 .. hh - 1]))
      o = U.generate 3 (\i -> foldl' (\s j -> s + U.unsafeIndex w3 (i * hh + j) * U.unsafeIndex a2 j) (U.unsafeIndex b3 i) [0 .. hh - 1])
  in FF zs gs a1 a2 o

-- 逆伝播：サンプルを順に、dyOf 出力 答え = ∂損失/∂出力。8 つの並びの勾配の和
filmGrads :: Film -> [Sample] -> (Vec -> Vec -> Vec) -> [Vec]
filmGrads m samples dyOf = runST $ do
  let hh = fmH m; nl = fmNl m; nx = polNx
      w2 = filmP m 4; w3 = filmP m 6
  gs <- mapM (\p -> UM.replicate (U.length p) 0) (oP (fmOpt m))
  let g k = at' gs k (headOr (error "film") gs)
      gW1 = g 0; gb1 = g 1; gGm = g 2; gBt = g 3; gW2 = g 4; gb2 = g 5; gW3 = g 6; gb3 = g 7
  forM_ samples $ \smp -> do
    let x = smX smp; l = smL smp
        f = filmFwd m x l
        dy = dyOf (ffO f) (smY smp)
        a1 = ffA1 f; a2 = ffA2 f
    d2 <- UM.replicate hh 0
    d1 <- UM.replicate hh 0
    forM_ [0 .. 2] $ \i -> do
      let di = vecAt dy i
      UM.unsafeModify gb3 (+ di) i
      forM_ [0 .. hh - 1] $ \j -> do
        UM.unsafeModify gW3 (+ di * U.unsafeIndex a2 j) (i * hh + j)
        UM.unsafeModify d2 (+ U.unsafeIndex w3 (i * hh + j) * di) j
    forM_ [0 .. hh - 1] $ \i -> do
      d2i <- UM.unsafeRead d2 i
      let ai = U.unsafeIndex a2 i
          u = d2i * (1 - ai * ai)
      UM.unsafeModify gb2 (+ u) i
      forM_ [0 .. hh - 1] $ \j -> do
        UM.unsafeModify gW2 (+ u * U.unsafeIndex a1 j) (i * hh + j)
        UM.unsafeModify d1 (+ U.unsafeIndex w2 (i * hh + j) * u) j
    forM_ [0 .. hh - 1] $ \i -> do
      d1i <- UM.unsafeRead d1 i
      let ai = U.unsafeIndex a1 i
          u = d1i * (1 - ai * ai)
          dz = u * U.unsafeIndex (ffG f) i
      forM_ [0 .. nl - 1] $ \k -> do
        let lk = vecAt l k
        when (lk /= 0 && not (isNaN lk)) $ do
          UM.unsafeModify gGm (+ u * U.unsafeIndex (ffZ f) i * lk) (i * nl + k)
          UM.unsafeModify gBt (+ u * lk) (i * nl + k)
      UM.unsafeModify gb1 (+ dz) i
      forM_ [0 .. nx - 1] $ \j -> UM.unsafeModify gW1 (+ dz * vecAt x j) (i * nx + j)
  mapM U.freeze gs

pickS :: Seq.Seq Sample -> [Int] -> [Sample]
pickS dat idx = [ Seq.index dat k | k <- idx, k >= 0, k < Seq.length dat ]

filmLoss :: Film -> Seq.Seq Sample -> [Int] -> Double
filmLoss m dat idx =
  let s = foldl' (\acc smp -> let o = ffO (filmFwd m (smX smp) (smL smp)) in foldl' (\a i -> let e = vecAt o i - vecAt (smY smp) i in a + 0.5 * (e * e)) acc [0 .. 2]) 0 (pickS dat idx)
  in if null idx then 0 else s / i2d (length idx)

-- ミニバッチ idx で 1 回（二乗誤差 → Adam）
filmTrain :: Film -> Seq.Seq Sample -> [Int] -> Double -> Film
filmTrain m dat idx lr =
  let gs = filmGrads m (pickS dat idx) (\o y -> U.imap (\i v -> v - vecAt y i) o)
  in m { fmOpt = optStep (fmOpt m) gs lr (i2d (max 1 (length idx))) }

filmGradCheck :: Film -> Seq.Seq Sample -> [Int] -> Double
filmGradCheck m dat idx =
  let n = i2d (length idx)
      gs = filmGrads m (pickS dat idx) (\o y -> U.imap (\i v -> (v - vecAt y i) / n) o)
  in optGradCheck (oP (fmOpt m)) (\ps -> filmLoss m { fmOpt = (fmOpt m) { oP = ps } } dat idx) gs

arrive :: Double
arrive = 0.03                                 -- ★ 行き先がこれより近ければ「着いた」→ 持っていなければつかむ、持っていればはなす

-- 方策の出力 o（行き先 × 3、つかむ）→ シミュレータの行動（行き先へ向かう速度、つかむ/はなす）
outToAct :: SimW -> Vec -> Act
outToAct w o =
  let (v0, v1) = moveToward w (swEx w + vecAt o 0 / 3) (swEy w + vecAt o 1 / 3)
      at = hypot (vecAt o 0) (vecAt o 1) / 3 < arrive
      g = if swHeld w >= 0 then (if at || vecAt o 2 < 0 then 0 else 1) else (if at || vecAt o 2 > 0 then 1 else 0)
  in (v0, v1, g)

polAct :: Film -> SimW -> Vec -> Act
polAct m w l = outToAct w (ffO (filmFwd m (polFeat w) l))

instrText :: Int -> Int -> String             -- 「赤いブロックを左の箱へ」
instrText ci side = at' colName ci "" ++ "ブロックを" ++ (if side == 0 then "左" else "右") ++ "の箱へ"

instrEn :: Int -> Int -> String               -- 画面用：red block -> left box
instrEn ci side = at' colEn ci "?" ++ " block -> " ++ (if side == 0 then "left" else "right") ++ " box"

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
