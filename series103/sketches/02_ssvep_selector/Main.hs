-- ============================================
-- 02 点滅で選ぶ ─ 上下左右の 4 つのまとが、それぞれ別の速さで点滅する。見つめているまとの周波数が、後頭部の脳波に出る（SSVEP の模型）。
-- 脳波に sin・cos（f と 2f）を当てはめて「どれを見ているか」を当て、当てた向きに台車を 1 マス動かす。星に着いたら次の星へ。
-- 観測の時間を伸ばすと当たりやすいが、1 手に時間がかかる。まちがえても、見て直せばよい（輪が閉じている）。信号そのものの話は series99 の 07 へ
-- 配慮：画面のまとは本当の速さでは点滅させない（0.4 Hz でゆっくり・うすく明るさが変わるだけ）
-- ↑ ↓ ← → 見つめるまと　Z X 観測の時間　A 自動（台車から見た星の向きを見つめる）　C 信号の強さ　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

freqs :: [Double]                             -- ★ 上・右・下・左のまとの周波数 [Hz]
freqs = [13, 15, 17, 19]

type Cell2 = (Int, Int)                       -- マス目の位置（横, たて）

dirs :: [Cell2]                               -- 上・右・下・左
dirs = [(0, -1), (1, 0), (0, 1), (-1, 0)]

names :: [String]
names = ["up", "right", "down", "left"]

amps, wins :: [Double]
amps = [3, 1.5, 5]                            -- ★ 引きこまれた成分の振幅 [µV]（C で切りかえ）
wins = [0.5, 1, 1.5, 2, 3, 4]                 -- 観測の時間の候補 [秒]

bgA, bgP, shiftSec :: Double
bgA = 6                                       -- 背景の脳波：α の量 [µV]
bgP = 8                                       -- 背景の脳波：1/f ノイズの量 [µV]
shiftSec = 0.5                                -- 視線を移す時間 [秒]

nCol, nRow :: Int
nCol = 7
nRow = 5

-- 台車から星への向き（横のほうが遠ければ横へ）
wayTo :: Cell2 -> Cell2 -> Int
wayTo (ax, ay) (bx, by)
  | abs dx >= abs dy = if dx > 0 then 1 else 3
  | otherwise = if dy > 0 then 2 else 0
  where dx = bx - ax
        dy = by - ay

-- ---- 模型：背景（α + 1/f ノイズ）+ 見つめているまとの周波数の正弦波 + その 2 倍（0.4 倍の大きさ）
data Gen = Gen { gAl :: !Rhythm, gPk :: !Pink, gN :: !Int, gPh, gPh2 :: !Double }   -- 背景の状態、点の番号、2 つの位相

genNew :: R Gen
genNew = do
  white <- noises 2 500
  let (_, !al) = rhythmRun (rhythmNew 10 6) (white 0)
      (_, !pk) = pinkRun pinkNew (white 1)
  pure (Gen al pk 0 0 0)

newPhase :: Gen -> R Gen                      -- 1 手ごとに位相を引き直す
newPhase s = do
  p1 <- rndRange 0 (2 * pi)
  p2 <- rndRange 0 (2 * pi)
  pure s { gPh = p1, gPh2 = p2 }

genRun :: Double -> Double -> Int -> Gen -> R (Vec, Gen)   -- n 点進める
genRun f amp n s = do
  white <- noises 2 n
  let (a, !al) = rhythmRun (gAl s) (white 0)
      (p, !pk) = pinkRun (gPk s) (white 1)
      flick i = let t = i2d (gN s + i) / fsHz in amp * sin (2 * pi * f * t + gPh s) + 0.4 * amp * sin (4 * pi * f * t + gPh2 s)
  pure (U.izipWith (\i u v -> bgA * u + bgP * v + flick i) a p, s { gAl = al, gPk = pk, gN = gN s + n })

points :: Vec -> Vec                          -- 候補ごとに「当てはめで説明できたパワー」
points y = U.fromList [ sinePower y [f, 2 * f] | f <- freqs ]

freqOf :: Int -> Double
freqOf k = at' freqs k 10

accuracy :: Int -> Double -> Double -> Int -> Double   -- 種つきの m 回で当たった割合
accuracy seed amp sec m = withSeed seed (genNew >>= go 0 0)
  where
    n = jsRound (sec * fsHz)
    go k ok s
      | k >= m = pure (i2d ok / i2d m)
      | otherwise = do
          (y, s') <- newPhase s >>= genRun (freqOf (k `mod` 4)) amp n
          let !ok' = if argMaxV (points y) == k `mod` 4 then ok + 1 else ok :: Int
          go (k + 1) ok' s'

curves :: [Vec]                               -- 信号の強さごとの、観測の時間と正答率（種つきの 80 回）
curves = forceList [ U.fromList [ accuracy 77 a w 80 | w <- wins ] | a <- amps ]

data World = World
  { wGen :: !Gen, wRng :: !Word32, wAmpI, wLook, wGot, wWait :: !Int, wWin, wAcc :: !Double, wAuto :: !Bool, wBuf, wPts :: !Vec
  , wCart, wStar :: !Cell2, wPath :: ![Cell2], wOk, wAll, wStars :: !Int }   -- 台車、星、通った道（新しい順）、成績

draws :: World -> R a -> (a -> World -> World) -> World    -- 乱数を引いて World を直す
draws w m f = let (a, rng) = runSeed (wRng w) m in f a w { wRng = rng }

begin :: World -> World                       -- 次の 1 手を始める
begin w = draws w (newPhase (wGen w)) (\g v -> v { wGen = g, wBuf = U.empty, wWait = jsRound (shiftSec * fsHz), wLook = if wAuto v then wayTo (wCart v) (wStar v) else wLook v })

restart :: World -> World
restart w = begin (draws w { wRng = seedOf 1032 } genNew (\g v -> v { wGen = g, wCart = (1, 2), wStar = (5, 1), wPath = [(1, 2)], wLook = 1, wOk = 0, wAll = 0, wStars = 0, wGot = -1, wPts = U.replicate 4 0 }))

world0 :: World
world0 = restart World { wGen = withSeed 1 genNew, wRng = 1, wAmpI = 0, wLook = 1, wGot = -1, wWait = 0, wWin = 2, wAcc = 0, wAuto = True, wBuf = U.empty, wPts = U.empty
                       , wCart = (1, 2), wStar = (5, 1), wPath = [], wOk = 0, wAll = 0, wStars = 0 }

main :: IO ()
main = runSketch (sketch "103-02 SSVEP selector" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (sum' (map U.sum curves) `seq` pure world0)
  , skStep  = \_ dt w -> let (n, acc) = ticksOf fsHz (wAcc w) dt in pure (advance n w { wAcc = acc })
  , skDraw  = draw
  , skEvent = event }

ampOf :: World -> Double
ampOf w = at' amps (wAmpI w) 3

winPoints :: World -> Int
winPoints w = jsRound (wWin w * fsHz)

advance :: Int -> World -> World              -- n 点進める。視線を移すあいだの点は使わない。1 回ぶんたまったら判定して台車を動かす
advance n w
  | n <= 0 = w
  | wWait w > 0 = let m = min n (wWait w) in advance (n - m) (gen m (\_ v -> v { wWait = wWait v - m }))
  | otherwise =
      let m = min n (max 1 (winPoints w - U.length (wBuf w)))
          w1 = gen m (\y v -> v { wBuf = wBuf v U.++ y })
      in if U.length (wBuf w1) < winPoints w then w1 else advance (n - m) (judge w1)
  where gen m f = draws w (genRun (freqOf (wLook w)) (ampOf w) m (wGen w)) (\(y, g) v -> f y v { wGen = g })

judge :: World -> World
judge w = begin (moveCart got w { wPts = pts, wGot = got, wAll = wAll w + 1, wOk = wOk w + fromEnum (got == wLook w) })
  where pts = points (wBuf w)
        got = argMaxV pts

-- 当てた向きに 1 マス（壁なら動かない）。星に着いたら次の星をくじ引き
moveCart :: Int -> World -> World
moveCart k w
  | c /= wStar w = w1
  | otherwise = draws w1 { wStars = wStars w + 1 } nextStar (\s v -> v { wStar = s })
  where
    (dx, dy) = at' dirs k (0, 0)
    c = (max 0 (min (nCol - 1) (fst (wCart w) + dx)), max 0 (min (nRow - 1) (snd (wCart w) + dy)))
    w1 = w { wCart = c, wPath = forceList (take 14 (c : wPath w)) }
    nextStar = do { sx <- rndInt nCol; sy <- rndInt nRow; if (sx, sy) == c then nextStar else pure (sx, sy) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Choose by flicker (SSVEP model): find the watched target in the EEG, move the cart"
      ("arrows: target to watch   Z X: observation time (" ++ showNum win ++ " s)   A: by itself (" ++ (if wAuto w then "on" else "off") ++ ")   C: signal (" ++ showNum amp ++ " uV)   R: reset   S: save")
  -- 左：マス目と台車、まわりに 4 つのまと
  , Pictures (map spot [0 .. 3])
  , Color (col panelC) (rectTL gx0' gy0' gw' gh'), Color (col lineC) (frameTL 1 gx0' gy0' gw' gh')
  , Color (col lineC) (Pictures ([ lineW 1 (gx0' + i2f i * cz, gy0') (gx0' + i2f i * cz, gy0' + gh') | i <- [1 .. nCol - 1] ] ++ [ lineW 1 (gx0', gy0' + i2f i * cz) (gx0' + gw', gy0' + i2f i * cz) | i <- [1 .. nRow - 1] ]))
  , Color (colA 120 skyC) (polyline 3 (map ctr (wPath w)))
  , Color (col ambrC) (starAt (ctr (wStar w)) 17)
  , let (px, py) = ctr (wCart w) in Pictures [Color (col mintC) (rectTL (px - 17) (py - 13) 34 22), Color (col bgC) (circleAt (px - 9) (py + 11) 9), Color (col bgC) (circleAt (px + 9) (py + 11) 9)]
  , notes 36 584 20 dimC [ "The targets do NOT flicker at the real speed", "(only a slow, faint change of brightness)" ]
  , noteS 15 ("stars " ++ show (wStars w) ++ "    judged " ++ show (wOk w) ++ " / " ++ show (wAll w) ++ " correct" ++ (if wAll w > 0 then " (" ++ fmtN (100 * i2d (wOk w) / i2d (wAll w)) 0 ++ " %)" else "") ++ "   chance 25 %") 36 634 inkC
  , notes 36 660 20 dimC [ "one move = " ++ showNum win ++ " s of observation + " ++ showNum shiftSec ++ " s to move the eyes", "After a wrong move, look again from the new place and choose", "(by itself: always watches the direction of the star)" ]
  -- 右上：いま集めている脳波
  , note ("EEG at the back (model)  " ++ fmtN (i2d (U.length (wBuf w)) / fsHz) 1 ++ " / " ++ showNum win ++ " s" ++ (if wWait w > 0 then "  eyes moving" else "")) tx 116 inkC
  , baseLine tx 172 tw
  , traceRow (wBuf w U.++ U.replicate (nW - U.length (wBuf w)) (0 / 0)) tx 172 tw 0.9 inkC 1.3 0 nW
  , scaleBar (tx + 4) 236 20 0.9 0.5 (tw / d2f win)
  -- 右中：候補の点数
  , note "scores of the last move: power explained by the fit" tx 288 inkC
  , Pictures [ Pictures [ note (nm ++ " " ++ showNum f ++ " Hz") tx (y + 14) dimC, barH (if k == wGot w then mintC else skyC) (tx + 110) (y + 2) (tw - 230) 15 (p / mxp), note (fmtN p 2 ++ " uV^2") (tx + tw - 108) (y + 14) inkC ]
             | (k, (nm, f)) <- zip [0 ..] (zip names freqs), let y = 306 + i2f k * 28, let p = ix (wPts w) k ]
  -- 右下：観測の時間と、正答率・ビット/分
  , plotAxes g "observation time [s]" "accuracy (blue), transfer rate (green)" [0, 1, 2, 3, 4] [0, 0.25, 0.5, 0.75, 1]
  , hLine g (col lineC) 2 0.25
  , curveXY g skyC 2.5 (zip wins (U.toList acc)), curveXY g mintC 2.5 (zip wins (map (/ top) rpm))
  , Pictures [ Pictures [dotAt g skyC 7 s a, dotAt g mintC 7 s (r / top)] | (s, a, r) <- zip3 wins (U.toList acc) rpm ]
  , vLine g (col ambrC) 1 win
  , note ("green top = " ++ fmtN top 0 ++ " bit/min; 80 seeded tries") tx 716 dimC
  , note ("now: accuracy " ++ fmtN (100 * ix acc iw) 0 ++ " % -> " ++ fmtN (at' rpm iw 0) 1 ++ " bit/min") tx 740 mintC
  , drawSelfTest env selfTest ]
  where
    amp = ampOf w
    win = wWin w
    cz = 56
    gx0' = 150
    gy0' = 190
    gw' = i2f nCol * cz
    gh' = i2f nRow * cz
    ctr (cx, cy) = (gx0' + (i2f cx + 0.5) * cz, gy0' + (i2f cy + 0.5) * cz)
    spot k =
      let (bx, by) = at' [(gx0' + gw' / 2 - 60, gy0' - 82), (gx0' + gw' + 14, gy0' + gh' / 2 - 35), (gx0' + gw' / 2 - 60, gy0' + gh' + 12), (gx0' - 116, gy0' + gh' / 2 - 35)] k (0, 0)
          sw = if odd k then 102 else 120
          slow = 0.5 + 0.5 * sin (2 * pi * 0.4 * envTime env + i2f k * 1.6)
          on = k == wLook w
      in Pictures [ Color (col (26 + 10 * slow, 38 + 12 * slow, 58 + 14 * slow)) (rectTL bx by sw 70), Color (col (if on then mageC else lineC)) (frameTL (if on then 3 else 1) bx by sw 70)
                  , sayC (at' names k "") (bx + sw / 2) (by + 22) 15 (col inkC), sayC (showNum (freqOf k) ++ " Hz") (bx + sw / 2) (by + 42) 15 (col inkC)
                  , if k == wGot w then sayC "judged" (bx + sw / 2) (by + 62) 14 (col okC) else if on then sayC "watching" (bx + sw / 2) (by + 62) 14 (col dimC) else Blank ]
    tx = 720
    tw = envW env - tx - 50
    nW = winPoints w
    mxp = max 1e-9 (maxV (wPts w))
    g = graph (tx + 20) 470 (tw - 60) 190 0 4 0 1
    acc = at' curves (wAmpI w) U.empty
    rpm = [ itrPerMin 4 a (s + shiftSec) | (s, a) <- zip wins (U.toList acc) ]
    top = max 10 (foldl' max 0 rpm) * 1.15
    iw = headOr 0 [ i | (i, s) <- zip [0 ..] wins, s == win ]

starAt :: (Float, Float) -> Float -> Picture  -- 五角の星（三角形の集まり）
starAt (x, y) r = Pictures [ Polygon [(x, y), p (2 * k), p (2 * k + 1)] | k <- [0 .. 4] ] <> Pictures [ Polygon [(x, y), p (2 * k + 1), p (2 * k + 2)] | k <- [0 .. 4] ]
  where p k = let a = -pi / 2 + i2f k * pi / 5
                  q = if even k then r else r * 0.42
              in (x + q * cos a, y + q * sin a)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (look 0)
  Just KR -> pure (look 1)
  Just KD -> pure (look 2)
  Just KL -> pure (look 3)
  Just (KC 'x') -> pure (restart w { wWin = headOr 4 [ s | s <- wins, s > wWin w ] })
  Just (KC 'z') -> pure (restart w { wWin = lastOr 0.5 [ s | s <- wins, s < wWin w ] })
  Just (KC 'a') -> pure (begin w { wAuto = not (wAuto w) })
  Just (KC 'c') -> pure (restart w { wAmpI = (wAmpI w + 1) `mod` length amps })
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "ssvep_selector" env (draw env w) >> pure w
  _ -> pure w
  where look k = let w1 = w { wAuto = False } in if k == wLook w then w1 else (begin w1) { wLook = k }

-- ---------- やってみよう ----------
-- 1. 矢印キーで台車を星まで運ぼう。Z で観測を 0.5 秒にすると、台車はどう動く？
-- 2. 情報転送率がいちばん高い観測の時間は？ 星がいちばん早くとれる時間と同じだろうか？
-- 3. C で信号を 1.5 µV に弱めると、いちばんよい時間は長くなる？ 短くなる？
-- 4. ★ freqs の 1 つを 10 にすると、α 波（約 10 Hz）のせいで何が起きる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("観測を 0.5 秒 → 3 秒に伸ばすと、正答率が 15 % 以上上がる（" ++ fmtN (100 * a) 0 ++ " % → " ++ fmtN (100 * b) 0 ++ " %）", b >= a + 0.15 && b >= 0.85)
  , ("信号がない（0 µV）なら、でたらめと同じくらい（" ++ fmtN (100 * z) 0 ++ " % < 50 %）", z < 0.5)
  , ("きれいな 17 Hz の波（振幅 2）の点数は 2² ÷ 2 = 2、ほかの候補はほぼ 0（2 秒ではちょうど直交する）", near (ix p 2) 2 1e-9 && all (\k -> ix p k < 1e-9) [0, 1, 3])
  , ("候補の周波数はたがいに 1 Hz 以上ちがい、別の候補の 2 倍でもない", length freqs == 4 && and [ abs (f - h) >= 1 && abs (2 * f - h) > 0.5 | (i, f) <- zip [0 :: Int ..] freqs, (j, h) <- zip [0 ..] freqs, i /= j ])
  , ("いつも正しく当たれば、台車は最短の手数（横 6 + たて 4 = 10 手）で星に着く", walk (0, 4) 0 == 10)
  , ("情報転送率：4 択・正答率 100 %・1 手 2 秒なら 60 ビット/分、25 % なら 0", near (itrPerMin 4 1 2) 60 1e-9 && itrPerMin 4 0.25 2 == 0)
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    a = accuracy 31 3 0.5 80
    b = accuracy 31 3 3 80
    z = accuracy 32 0 2 80
    p = points (U.generate 500 (\i -> 2 * sin ((2 * pi * 17 * i2d i) / fsHz + 0.4)))
    walk c n | c == (6, 0) || n >= 99 = n :: Int
             | otherwise = let (dx, dy) = at' dirs (wayTo c (6, 0)) (0, 0) in walk (fst c + dx, snd c + dy) (n + 1)
    mk s = intHash [withSeed s (fmap fst (genNew >>= genRun 15 3 200))]

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

-- 時間 dt [秒] ぶんで進める点の数と、余り（1 秒に rate 点）
ticksOf :: Double -> Double -> Float -> (Int, Double)
ticksOf rate acc dt = let a = acc + rate * min 0.1 (realToFrac dt); n = max 0 (floorI a) in (n, a - i2d n)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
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

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP | LP                      -- 帯域通過（f0 で利得 1）、高域通過、低域通過

bqMake :: Kind -> Double -> Double -> Bq      -- 脳波用（250 Hz）
bqMake = bqMakeAt fsHz

bqMakeAt :: Double -> Kind -> Double -> Double -> Bq   -- 標本化周波数 fs [Hz] を決めて作る
bqMakeAt fs kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fs
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)
      LP -> ((1 - c) / 2, 1 - c, (1 - c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

-- 1/f に近いノイズ（1 次の低域通過 3 つの和）+ 0.5 Hz の高域通過（アンプの時定数のかわり）
data Pink = Pink { ps0, ps1, ps2 :: !Double, pHp :: !Bq }

pinkNew :: Pink
pinkNew = Pink 0 0 0 (bqMake HP 0.5 0.707)

pinkRaw :: Pink -> Vec -> (Vec, Pink)
pinkRaw (Pink s0 s1 s2 hp) w = (y, Pink (lastV s0 a) (lastV s1 b) (lastV s2 c) hp')
  where
    pole k m = U.postscanl' (\s v -> k * s + v * m)
    a = pole 0.99765 0.099046 s0 w
    b = pole 0.963 0.2965164 s1 w
    c = pole 0.57 1.0526913 s2 w
    (y, !hp') = bqRun hp (U.zipWith4 (\p q r v -> p + q + r + v * 0.1848) a b c w)
    lastV d v = if U.null v then d else U.last v

pinkGain :: Double                            -- 出力の RMS がほぼ 1 になる倍率
pinkGain = 1 / vecNorm (fst (pinkRaw pinkNew (impulse 20000)))

pinkRun :: Pink -> Vec -> (Vec, Pink)
pinkRun p w = let (y, !p') = pinkRaw p w in (U.map (* pinkGain) y, p')

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

-- ---- 正弦波の当てはめ：y ≈ Σ (a_k·sin 2πf_k t + b_k·cos 2πf_k t) を最小 2 乗で解き、説明できたパワー [µV²] を返す
sinePower :: Vec -> [Double] -> Double
sinePower y freqs = maybe 0 (\c -> vecDot c b / i2d (max 1 n)) (solveLin [ U.fromList (map (vecDot c) cols) | c <- cols ] b)
  where
    n = U.length y
    mu = meanV y
    dev = U.map (subtract mu) y
    wave h f = U.generate n (\i -> h ((2 * pi * f * i2d i) / fsHz))
    cols = concat [ [wave sin f, wave cos f] | f <- freqs ]
    b = U.fromList (map (`vecDot` dev) cols)

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

itrPerMin :: Int -> Double -> Double -> Double   -- 1 回に sec 秒かかるときの [ビット/分]
itrPerMin n p sec = if sec > 0 then itrBits n p * 60 / sec else 0

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
