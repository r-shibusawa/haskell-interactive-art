-- ============================================
-- 00 ことばから形へ（感性工学の一周）─ 「落ちついた」ランプがほしい。そのことばを、形・色・大きさの数にして、つくるほうへ使う。
--   ① ことばをえらぶ → ② 試作を見て評価してもらう → ③ 部品ごとの点数を計算する → ④ 648 通りから点数の高い候補をさがす → ⑤ 候補を評価してもらう → ③ にもどって直す
-- 広島大学の長町三生らが 1970 年代はじめに始めた研究（はじめは「情緒工学」と呼ばれた）が、感性工学の出発点。ここでは、その考え方を小さなおもちゃで一周する。
-- 1〜4 ことば　スペース 次の段階へ　← → 評価する人の数　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

noise0 :: Double                              -- ★ 1 人の評価の誤差
noise0 = 1.0

firstN, pickN :: Int                          -- ★ 最初に見せる数、1 周ごとに足す候補の数
firstN = 24
pickN = 6

extra0 :: Double                              -- ★ 植えた「相性」：まるい × 木の三脚 は、足し算より少しよい（つつ形 × 木の三脚 は少し悪い）
extra0 = 0.55

crowds :: [Int]
crowds = [3, 10, 40]

stageNames :: [String]
stageNames = ["word", "rate", "score", "search", "check"]

-- 一周の状態：ことば、種、何周めか、段階、最初の試作、評価の記録、部品の点数、候補、これまでの一番、乱数の位置
data Loop = Loop { qW, qSeed, qLap, qStage :: !Int, qSeen :: [Int], qRate :: [(Int, Double)], qPw :: Maybe [[Double]], qCand, qHist :: [Int], qRs :: !Word32 }

plantOf :: Int -> [[Double]]
plantOf w = at' plant4 w []

truth0 :: Int -> Int -> Double                -- 植えた印象の点数
truth0 w i = sumParts (plantOf w) d + (if at' d 5 9 /= 0 then 0 else case at' d 0 9 of { 0 -> extra0; 2 -> negate extra0; _ -> 0 })
  where d = desOf i

begin0 :: Int -> Int -> Loop
begin0 w seed = let (o, rs) = runR (shuffled nDes) (seedOf (seed * 101 + w)) in Loop w seed 0 0 (take firstN o) [] Nothing [] [] rs

askRate :: [Int] -> Int -> Loop -> Loop       -- n 人の平均の評価をもらう
askRate ids n q = q { qRate = qRate q ++ new, qRs = rs }
  where (new, rs) = runR (mapR (\i -> fmap (\z -> let !v = truth0 (qW q) i + (noise0 / sqrt (i2d n)) * z in (i, v)) randn) ids) (qRs q)

-- 部品の点数（数が少ないうちは、0 のほうへ少し縮める）
scoreParts :: Double -> [(Int, Double)] -> Maybe [[Double]]
scoreParts ridge rs = fmap (partsOf sizes . fB) (lsFit ridge (V.fromList [ dummyRow sizes (desOf i) | (i, _) <- rs ]) (U.fromList (map snd rs)))

findCand :: Loop -> [Int]                     -- まだ見ていないもののうち、点数の合計が高い 6 個
findCand q = map fst (take pickN (sortBy (\a b -> compare (snd b) (snd a) <> compare (fst a) (fst b)) [ (i, sumParts pw (desOf i)) | i <- [0 .. nDes - 1], not (Set.member i known) ]))
  where known = Set.fromList (map fst (qRate q))
        pw = fromMaybe [] (qPw q)

bestOf :: Loop -> (Int, Double)               -- いちばん高い評価
bestOf q = case qRate q of
  (r : rs) -> foldl' (\b c -> if snd c > snd b then c else b) r rs
  [] -> (0, 0)

advance0 :: Int -> Loop -> Loop               -- 1 段階だけ進める
advance0 n q0 = case qStage q of
  1 -> note1 (askRate (qSeen q) n q)
  2 -> q { qPw = scoreParts 0.3 (qRate q) }
  3 -> q { qCand = findCand q }
  4 -> note1 ((askRate (qCand q) n q) { qLap = qLap q + 1 })
  _ -> q
  where q = q0 { qStage = if qStage q0 == 4 then 2 else qStage q0 + 1 }
        note1 r = r { qHist = qHist r ++ [fst (bestOf r)] }

rankOf :: Int -> Int -> Int                   -- 648 個の中で何番目か（植えた答えで）
rankOf w i = 1 + length [ () | k <- [0 .. nDes - 1], truth0 w k > truth0 w i + 1e-12 ]

data World = World { wWord, wCrowd, wSeed :: !Int, wLoop :: !Loop, wRank :: !Int, wClock :: !Double, wAuto :: !Bool }

start0 :: World
start0 = World 0 1 5 (begin0 0 5) 1 0 True

setLoop :: Loop -> World -> World
setLoop q w = w { wLoop = q, wRank = if null (qRate q) then 1 else rankOf (qW q) (fst (bestOf q)) }

main :: IO ()
main = runSketch (sketch "110-00 From a word to a form" start0)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start0
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

people :: World -> Int
people w = at' crowds (wCrowd w) 10

step :: Double -> World -> World
step dt w0
  | wAuto w && wClock w > (if qStage q == 1 then 2.6 else 1.5) =
      if qLap q >= 4 && qStage q == 4 then let k = (wWord w + 1) `mod` 4 in setLoop (begin0 k (wSeed w)) w { wWord = k, wClock = 0 }
      else setLoop (advance0 (people w) q) w { wClock = 0 }
  | otherwise = w
  where w = w0 { wClock = wClock w0 + dt }
        q = wLoop w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env ("From a word to a form: a lamp that looks \"" ++ fst wd ++ "\" (" ++ snd wd ++ ")")
      ("1-4: word   space: next stage   left/right: people who rate (" ++ show (people w) ++ ")   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawRing q 32 100 (envW env - 64)
  , drawBest w 32 y w1 h
  , drawShown w (64 + w1) y (envW env - w1 - w3 - 128) h
  , drawScore q (envW env - 32 - w3) y w3 h
  , footNote env "Synthetic ratings. The part scores are our own model (they vary with person, culture and scene)"
  , drawSelfTest env selfTest ]
  where
    q = wLoop w
    wd = at' word4 (qW q) ("", "")
    (y, h) = (206, envH env - 256)
    w1 = min 300 (envW env * 0.24)
    w3 = min 330 (envW env * 0.27)

drawRing :: Loop -> Float -> Float -> Float -> Picture
drawRing q x y w = Pictures
  [ Pictures [ Pictures [ if on then Pictures [ Color (colA 12 glowC) (rrect (bx - g) (y - g) (bw + 2 * g) (40 + 2 * g) (20 + g)) | g <- [3, 6 .. 18] ] else Blank
                        , Color (col (if on then glowC else boardC)) (rrect bx y bw 40 20)
                        , txtC 16 (if on then walnutC else dimC) (bx + bw / 2) (y + 26) (show (i + 1) ++ " " ++ s)
                        , if i < 4 then Color (col (if on then inkC else dimC)) (arrowTo 2 9 (bx + bw + 8, y + 20) (bx + bw + 27, y + 20)) else Blank ]
             | (i, s) <- zip [0 :: Int ..] stageNames, let { bx = x + i2f i * (bw + 34); on = qStage q == i } ]
  , Color (col (if qStage q == 4 then glowC else rimC)) (Pictures [polyline 2 [(x5, y + 42), (x5, y + 52), (x3, y + 52)], arrowTo 2 8 (x3, y + 53) (x3, y + 42)])
  , txtC 14 dimC ((x3 + x5) / 2) (y + 70) ("rounds done: " ++ show (qLap q)) ]
  where
    bw = (w - 4 * 34) / 5
    x3 = x + 2 * (bw + 34) + bw / 2
    x5 = x + 4 * (bw + 34) + bw / 2

drawBest :: World -> Float -> Float -> Float -> Float -> Picture
drawBest w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) (if has then "highest rating so far" else "nobody knows the best yet")
  , wallBox (x, y, wd, hh) (Just (y + hh - 60)) [ put (lampOfD (desOf i)) (x + wd / 2) (y + hh - 38) (min wd (hh * 0.72)) | has ]
  , if not has then Blank else Pictures
      [ txt 16 glowC x (y + hh + 24) ("rating " ++ fmtN v 2), txtR 14 clayC (x + wd) (y + hh + 24) ("truly #" ++ show (wRank w) ++ " / " ++ show nDes)
      , para x (y + hh + 46) wd dimC (desName (desOf i)) ]
  , Pictures [ lampFade walnutC (if k == length (qHist q) - 1 then 1 else 0.6) (lampOfD (desOf e)) (x + 24 + i2f k * 50) (y + h + 8) 38 | (k, e) <- zip [0 ..] (qHist q) ] ]
  where
    q = wLoop w
    has = not (null (qRate q))
    (i, v) = bestOf q
    hh = h - 122

drawShown :: World -> Float -> Float -> Float -> Float -> Picture
drawShown w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) ttl
  , Pictures [ wallBox (x, y + i2f r * ch, wd, ch - 8) (Just (y + i2f (r + 1) * ch - (if nr > 2 then 42 else 46)))
                 [ put (lampOfD (desOf i)) (x + (i2f j + 0.5) * cw) (y + i2f (r + 1) * ch - (if nr > 2 then 34 else 38)) (min (cw * 1.1) (ch * 0.66)) | (j, i) <- zip [0 :: Int ..] (take nc (drop (r * nc) ids)) ] | r <- [0 .. nr - 1] ]
  , Pictures [ txtC (if nr > 2 then 14 else 16) (if v > 0.5 then glowC else inkC) (x + (i2f (k `mod` nc) + 0.5) * cw) (y + i2f (k `div` nc + 1) * ch - 13) ((if st == 3 then "pred. " else "") ++ fmtN v 2)
             | (k, i) <- zip [0 ..] ids, k <= upTo, Just v <- [if st == 3 then fmap (`sumParts` desOf i) (qPw q) else Map.lookup i rate] ] ]
  where
    q = wLoop w
    st = qStage q
    ids | st == 3 || st == 4 = qCand q
        | not (null (qRate q)) = map fst (take 24 (sortBy (\a b -> compare (snd b) (snd a)) (qRate q)))
        | otherwise = qSeen q
    nc = if length ids > 6 then 6 else 3
    nr = (length ids + nc - 1) `div` nc
    cw = wd / i2f nc
    ch = h / i2f (max 1 nr)
    rate = Map.fromList (qRate q)
    upTo = floorI (clampv (wClock w / 1.6) 0 1 * i2d (length ids) + (if st == 1 then 0 else 99))
    ttl = case st of
      3 -> "the 6 unseen designs with the highest totals"
      4 -> "the 6 candidates, rated again"
      0 -> "24 prototypes picked at random"
      _ -> "mean of " ++ show (people w) ++ " ratings" ++ (if qLap q > 0 then ", best first" else "")

drawScore :: Loop -> Float -> Float -> Float -> Float -> Picture
drawScore q x y w h = Pictures
  [ txt 14 inkC x (y - 10) "scores of the parts", bars
  , legSq glowC x (yy + 12) "computed", Color (col clayC) (rectTL (x + 130) (yy + 1) 3 12), txt 14 clayC (x + 140) (yy + 12) "planted"
  , para x (yy + 34) w dimC "The planted truth also has a pairing (round x tripod), so sums alone cannot fit it exactly" ]
  where (bars, yy) = partBars x y w (min 22 ((h - 84) / 21)) 7 5 84 1 attrs (qPw q) (plantOf (qW q))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c >= '1' && c <= '4' -> let k = fromEnum c - 49 in pure (setLoop (begin0 k (wSeed w)) w { wWord = k, wClock = 0, wAuto = False })
  Just (KC ' ') | qLap q >= 6 && qStage q == 4 -> let s = wSeed w + 1 in pure (setLoop (begin0 (wWord w) s) w { wSeed = s, wAuto = False })
                | otherwise -> pure (setLoop (advance0 (people w) q) w { wAuto = False })
  Just KR -> crowd 1
  Just KL -> crowd (-1)
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start0
  Just (KC 's') -> saveSvg "kansei_engineering" env (draw env w) >> pure w
  _ -> pure w
  where q = wLoop w
        crowd d = pure (setLoop (begin0 (wWord w) (wSeed w)) w { wCrowd = max 0 (min 2 (wCrowd w + d)), wAuto = False })

-- ---------- やってみよう ----------
-- 1. 1〜4 でことばを変えると、部品の点数と、できあがるランプはどう変わる？
-- 2. 「落ちついた」と「新しい」で、反対向きの点数になる部品はどれ？
-- 3. ← で評価する人を 3 人にすると、いちばんよいランプに何周でたどり着く？
-- 4. ★ plant4（下の道具の中）を書きかえて、あなたのことばを 1 つ作ろう。それは「あなたの模型」です

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("4 周まわすと、いちばんよいランプの本当の点数が上がる（平均 " ++ fmtN (meanOf firsts) 2 ++ " → " ++ fmtN (meanOf lasts) 2 ++ "）", all ((== 5) . length . snd) runs && meanOf lasts > meanOf firsts + 0.4)
  , ("「いままででいちばん高い評価」は下がらない", and [ and (zipWith (<=) vs (drop 1 vs)) | (_, r) <- runs, let vs = map fst r ])
  , ("20 回中 " ++ show good ++ " 回は、いちばんよい点数の 85 % をこえる（648 個のうち見たのは 48 個）", good >= 16)
  , ("相性も誤差もなければ、全部見れば植えた部品の点数がそのまま戻る", maybe False (\pw -> map length pw == sizes && and (zipWith (\r t -> and (zipWith (\v u -> near v u 1e-9) r t)) pw (plantOf 0))) (scoreParts 0 [ (i, sumParts (plantOf 0) (desOf i)) | i <- [0 .. nDes - 1] ]))
  , ("植えた点数は、どのことば・どの項目でも合計 0", all (\p -> map length p == sizes && all (\r -> near (sum' r) 0 1e-9) p) plant4)
  , ("同じ種なら同じ結果、ちがう種ならちがう試作", qHist a == qHist b && qSeen a /= qSeen c && Set.size (Set.fromList (map fst (qRate a))) == 48) ]
  where
    run w seed = go (13 :: Int) (begin0 w seed) []       -- 13 段階 = 4 周。評価するたびに（いちばん高い評価, その本当の点数）を記録
      where go 0 q acc = (q, reverse acc)
            go k q0 acc = let q = advance0 10 q0 in go (k - 1) q (if qStage q == 1 || qStage q == 4 then (snd (bestOf q), truth0 w (lastOr 0 (qHist q))) : acc else acc)
    runs = [ run w (30 + s) | w <- [0 .. 3], s <- [0 .. 4] ]
    firsts = [ snd (headOr (0, 0) r) | (_, r) <- runs ]
    lasts = [ snd (lastOr (0, 0) r) | (_, r) <- runs ]
    tops = [ maxOf [ truth0 w i | i <- [0 .. nDes - 1] ] | w <- [0 .. 3] ]
    good = length [ () | (v, i) <- zip lasts [0 ..], v > 0.85 * at' tops (i `div` 5) 9 ]
    a = fst (run 1 33)
    b = fst (run 1 33)
    c = fst (run 1 34)

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred :: !Vec, fSse :: !Double }   -- 係数、予測、残差の 2 乗和

-- 最小二乗法：(XᵀX + ridge·I) b = Xᵀy
lsFit :: Double -> Mat -> Vec -> Maybe Fit
lsFit ridge x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> U.foldl' (+) (if i == j then ridge else 0) (U.zipWith (*) (cs V.! i) (cs V.! j)))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
             in Fit b pr (U.sum (U.map (\v -> v * v) (U.zipWith (-) y pr)))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

-- 矢印（太さ sw、先の大きさ hs）
arrowTo :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowTo sw hs0 (x1, y1) (x2, y2)
  | not (l > 1) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    hs = min hs0 l
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 角の丸い長方形
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

shadeCols :: [RGB]                            -- かさの色：生成り・青磁・れんが・墨
shadeCols = [(240, 226, 196), (146, 180, 168), (196, 92, 58), (78, 70, 82)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

-- ---- デザインの部品表：6 つの項目 × 2〜4 種類 = 648 通り。デザイン d = [形, 高さ, 色, 光, 明るさ, 台] の番号の列
attrs :: [(String, [String])]
attrs = [ ("shade", ["round", "flared", "drum"]), ("height", ["low", "middle", "tall"]), ("colour", ["cream", "celadon", "brick", "ink"])
        , ("light", ["warm", "between", "white"]), ("level", ["dim", "bright"]), ("stand", ["tripod", "brass", "stone"]) ]

sizes :: [Int]                                -- 項目ごとの種類の数
sizes = map (length . snd) attrs

nDes :: Int
nDes = product sizes

desOf :: Int -> [Int]                         -- 番号 0〜647 → 部品（けたごとに何進法かがちがう数）
desOf i0 = go i0 (reverse sizes) []
  where go i ns acc = case ns of
          (n : rest) -> go (i `div` n) rest (i `mod` n : acc)
          [] -> acc

lampOfD :: [Int] -> Lamp
lampOfD d = Lamp wt wb bu 0.35 (pick 1 [0.62, 0.8, 1]) (at' shadeCols (at' d 2 0) walnutC) (pick 3 [1, 0.5, 0]) (pick 4 [0.42, 0.95]) (at' d 5 0)
  where
    (wt, wb, bu) = at' [(0.15, 0.31, 0.12), (0.11, 0.4, 0), (0.26, 0.26, 0)] (at' d 0 0) (0.2, 0.2, 0)
    pick k xs = at' xs (at' d k 0) 0.5

desName :: [Int] -> String
desName d = intercalate ", " [ at' (snd a) v "" | (a, v) <- zip attrs d ]

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
word4 :: [(String, String)]                   -- 印象のことば（ローマ字と、英語の意味）
word4 = [("ochitsuita", "calm"), ("koukyuu-na", "luxurious"), ("shitashimiyasui", "friendly"), ("atarashii", "novel")]

plant4 :: [[[Double]]]                        -- ★ 並びは word4 と同じ
plant4 =
  [ [[0.45, -0.1, -0.35], [0.4, 0, -0.4], [0.35, 0.15, -0.6, 0.1], [0.6, 0, -0.6], [0.5, -0.5], [0.3, -0.3, 0]]
  , [[-0.35, 0.05, 0.3], [-0.5, 0.05, 0.45], [-0.25, 0, -0.2, 0.45], [0.25, 0.05, -0.3], [0.3, -0.3], [-0.55, 0.35, 0.2]]
  , [[0.5, 0, -0.5], [0.35, 0.1, -0.45], [0.3, -0.05, 0.25, -0.5], [0.45, 0.05, -0.5], [-0.2, 0.2], [0.45, -0.2, -0.25]]
  , [[-0.3, -0.25, 0.55], [-0.2, 0, 0.2], [-0.35, 0.4, -0.25, 0.2], [-0.5, 0.05, 0.45], [-0.25, 0.25], [-0.35, 0.1, 0.25]] ]

sumParts :: [[Double]] -> [Int] -> Double     -- 部品の点数の合計
sumParts pw d = foldl' (+) 0 (zipWith (\r v -> at' r v 0) pw d)

dummyRow :: [Int] -> [Int] -> Vec             -- 種類 → 0/1 の列（先頭は定数の 1、0 番の種類が基準）
dummyRow ns d = U.fromList (1 : concat [ [ if v == j then 1 else 0 | j <- [1 .. n - 1] ] | (n, v) <- zip ns d ])

partsOf :: [Int] -> Vec -> [[Double]]         -- 最小二乗法の係数 → 項目ごとの点数（項目の中の平均を 0 にそろえる）
partsOf ns b = go 1 ns
  where go p ms = case ms of
          (n : rest) -> centre0 (0 : [ ix b (p + j) | j <- [0 .. n - 2] ]) : go (p + n - 1) rest
          [] -> []

centre0 :: [Double] -> [Double]               -- 平均を 0 にそろえる
centre0 r = map (subtract (meanOf r)) r

-- 部品ごとの横の棒グラフ（項目ごとに 1 枚の板）。show1 = 計算した点数、true1 = 植えた点数の印。下の端も返す
partBars :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Double -> [(String, [String])] -> Maybe [[Double]] -> [[Double]] -> (Picture, Float)
partBars x y w st gap pad lead lim tab vals truth = (Pictures (concat pics), yEnd)
  where
    zx = x + lead + (w - lead) / 2
    unitW = (w - lead - 12) / 2 / d2f lim
    (yEnd, pics) = foldl' one (y, []) (zip3 [0 :: Int ..] tab truth)
    one (yy, acc) (k, (n, lv), tr) = (yy + hh + gap, acc ++ [[boardBox x yy w hh, Color (col rimC) (Line [(zx, yy + 2), (zx, yy + hh - 2)]), txtR 14 dimC (x + w - 6) (yy + hh - 7) n] ++ concat (zipWith3 (row yy) [0 :: Int ..] lv tr)])
      where
        hh = i2f (length lv) * st + pad
        row y0 j t q = [ txtR 14 inkC (x + lead - 6) (cy + 5) t, maybe Blank bar vals, Color (col clayC) (rectTL (px q - 1.5) (cy - st * 0.4) 3 (st * 0.8)) ]
          where cy = y0 + pad / 2 + (i2f j + 0.5) * st
                bar vs = let v = at' (at' vs k []) j 0 in barH zx (cy - st * 0.28) (px v - zx) (st * 0.56) (if v > 0 then glowC else mistC)
        px v = zx + d2f (clampv v (negate lim) lim) * unitW

barH :: Float -> Float -> Float -> Float -> RGB -> Picture   -- 横の棒（マイナスなら左へのびる）
barH x y w h c = Color (col c) (rectTL (if w < 0 then x + w else x) y (abs w) h)
