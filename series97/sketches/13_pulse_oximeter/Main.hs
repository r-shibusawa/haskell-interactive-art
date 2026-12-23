-- ============================================
-- 13 パルスオキシメータ ─ 指に赤色光（660 nm）と赤外光（940 nm）を通し、血液の酸素飽和度を光だけで求める。
-- ランベルト–ベールの法則：通りぬける光 I = I0·exp(−ε·c·d)。ε = 吸光係数、c = 濃度、d = 光が通る長さ。
-- 動脈は拍ごとにふくらむので d が少し変わり、光は「脈で変わる成分（AC）」と「変わらない成分（DC）」に分かれる。
-- 比の比 R =（赤の AC/DC）÷（赤外の AC/DC）は、皮ふや骨の厚さによらず、酸素のついたヘモグロビンの割合 S だけで決まる。
--   R = (εO赤·S + εH赤·(1 − S)) / (εO外·S + εH外·(1 − S))　→　S について解ける
-- 吸光係数は学習用の表（教科書に載る値に近い、おおよその値）。本物の機器は光の散乱があるので、実験で決めた換算の曲線を使う。信号はここで合成した模型
-- 操作：← → 酸素飽和度の設定　↑↓ 雑音　M 体の動きを入れる（模型）　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 1 色の光：酸素のついた／ついていないヘモグロビンの吸光係数 [L/(mmol·cm)]、皮ふ・骨・静脈など変わらない部分の吸収（−ln の値）
data Band = Band { bHbO, bHb, bTissue :: !Double }

redL, irL :: Band                               -- ★ 学習用の表
redL = Band { bHbO = 0.08, bHb = 0.81, bTissue = 2.2 }
irL = Band { bHbO = 0.29, bHb = 0.18, bTissue = 1.6 }

hbConc, dPulse, fsP, hrP :: Double
hbConc = 2.3                                  -- 血液のヘモグロビン濃度 [mmol/L]（約 15 g/dL）
dPulse = 0.02                                 -- ★ 拍でふえる動脈の厚み [cm]
fsP = 100                                     -- 標本化周波数 [Hz]
hrP = 66                                      -- 心拍数 [/分]

nRec :: Int
nRec = 1200                                   -- 12 秒ぶんの記録（くり返し使う）

data World = World
  { wSat, wNoise :: !Double                   -- 設定した酸素飽和度、雑音の大きさ
  , wMotion :: !Bool
  , wNow    :: !Double
  , wPaused :: !Bool
  , wRedN, wIrN :: !Sig                       -- 届いた光 ÷ 平均（画面用）
  , wDcR, wDcI  :: !Double
  , wEst    :: !Est
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = rebuild (World 0.97 0.0003 False 0 False U.empty U.empty 1 1 (Est 0 0 0 0 0 0) selfTest)

rebuild :: World -> World
rebuild w = w { wRedN = U.map (/ mR) r, wIrN = U.map (/ mI) i, wDcR = mR, wDcI = mI, wEst = estimate r i }
  where
    r = makeLight redL (wSat w) nRec (wNoise w) (wMotion w) 131
    i = makeLight irL (wSat w) nRec (wNoise w) (wMotion w) 132
    (mR, mI) = (meanV r, meanV i)

main :: IO ()
main = runSketch (sketch "97-13 Pulse oximeter" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wNow = wNow w + msOf dt / 1000 })
  , skDraw  = draw
  , skEvent = event }

-- ---- 模型
absorb :: Band -> Double -> Double            -- 動脈血 1 cm あたりの吸収 [1/cm]
absorb b s = (bHbO b * s + bHb b * (1 - s)) * hbConc

ratioOf :: Double -> Double                   -- 飽和度 → 比の比 R
ratioOf s = absorb redL s / absorb irL s

satFromRatio :: Double -> Double              -- 比の比 R → 飽和度（上の式を S について解いたもの）
satFromRatio r = (bHb redL - r * bHb irL) / ((bHb redL - bHbO redL) + r * (bHbO irL - bHb irL))

pulseVol :: Double -> Double                  -- 1 拍の中での動脈のふくらみ（0〜1）。ph = 拍の中の位置 0〜1
pulseVol ph
  | ph < 0.18 = let s = sin (pi * ph / 0.36) in s * s
  | otherwise = let q = (ph - 0.45) / 0.06 in exp (-(ph - 0.18) / 0.3) * (1 + 0.15 * exp (-(q * q)))

-- 受光素子に届く光（I0 = 1）を n 個。雑音と体の動きは種つき
makeLight :: Band -> Double -> Int -> Double -> Bool -> Int -> Sig
makeLight b s n noiseSd moving seed = U.imap light (withSeed seed (U.replicateM n randn))
  where
    per = 60 / hrP
    light i z =
      let t = i2d i / fsP
          d = dPulse * pulseVol (jsMod t per / per)
          mv = if moving then 0.03 * sin (2 * pi * 0.9 * t) + 0.02 * sin (2 * pi * 2.3 * t + 1) else 0     -- 動き：2 つの光を同じ割合でゆらす
      in exp (negate (bTissue b) - absorb b s * d) * (1 + mv) * (1 + noiseSd * z)

data Est = Est { eR, eSat, eRa, eSatA, eAcR, eAcI :: !Double }     -- R と飽和度、近似の R と飽和度、赤・赤外の AC/DC

estimate :: Sig -> Sig -> Est                 -- 赤と赤外の記録から R を求める → 飽和度
estimate r i = Est r1 (satFromRatio r1) r2 (satFromRatio r2) a1 a2
  where
    -- (1) 法則どおり：ln(光) は「−吸収 × 動脈の厚み」なので、ln(赤) と ln(赤外) の変わる成分は比例する。その傾きが R（最小 2 乗法）
    n = U.length r
    centred v = let { l = U.map log v; m = meanV l } in U.map (subtract m) l
    (lr, li) = (centred r, centred i)
    r1 = U.sum (U.zipWith (*) li lr) / U.sum (U.map (\v -> v * v) li)
    -- (2) よく使う近似：5 点の移動平均でならしてから、拍ごとの（最大 − 最小）÷ 平均 = AC/DC を求め、その比をとる
    per = jsRound (60 / hrP * fsP)
    acdc x = meanOf [ (U.maximum p - U.minimum p) / meanV p | b <- [0 .. n `div` per - 1], let { from = max 5 (b * per); p = U.slice from ((b + 1) * per - from) (movAvg x 5) } ]
    (a1, a2) = (acdc r, acdc i)
    r2 = a1 / a2

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Pulse oximeter: oxygen saturation from the pulse in red and infrared light"
  "<- -> oxygen saturation (setting)   up/down noise   M body motion on/off (model)   space pause/run   S save (SVG)"
  [ -- 左上：2 つの光の記録（平均を 1 として、変わる成分を見る）
    plotAxes ga "" "red light 660 nm: light received / mean" [] [1 - spanY, 1]
  , drawStrip ga (wRedN w) fsP (wNow w) redc 2
  , plotAxes gb "time (5 s shown)" "infrared 940 nm: light received / mean" [] [1 - spanY, 1]
  , drawStrip gb (wIrN w) fsP (wNow w) vioc 2
  , noteR ("AC/DC = " ++ fmtN (eAcR e * 100) 2 ++ " %") (gx ga + gw ga - 8) (gy ga + gh ga - 12) redc 14
  , noteR ("AC/DC = " ++ fmtN (eAcI e * 100) 2 ++ " %") (gx gb + gw gb - 8) (gy gb + gh gb - 12) vioc 14
  , note "beat: artery swells -> more blood in the path -> less light" 70 560 ink 14
  , note ("DC (mean): red " ++ fmtN (wDcR w) 3 ++ ", infrared " ++ fmtN (wDcI w) 3 ++ " (sent = 1)") 70 580 dimc 14
  -- 左下：吸光係数の表
  , panelBox 70 602 560 138
  , note "absorption table [L/(mmol cm)] (for learning)" 84 624 dimc 14
  , row 648 "" ("red 660 nm", redc) ("IR 940 nm", vioc)
  , row 672 "with oxygen (HbO2)" (fmtN (bHbO redL) 2, ink) (fmtN (bHbO irL) 2, ink)
  , row 696 "without oxygen (Hb)" (fmtN (bHb redL) 2, ink) (fmtN (bHb irL) 2, ink)
  , note "less oxygen: more red light absorbed (darker blood)" 84 724 ambc 14
  -- 右上：R と飽和度の関係
  , plotAxes gc "ratio of ratios R = (red AC/DC) / (infrared AC/DC)" "oxygen saturation [%]" [0.5, 1 .. 3.5] [0, 25 .. 100]
  , drawFn gc (\r -> 100 * satFromRatio r) cyanc 2.5 200
  , seg dimc 1 (xr, gy gc + gh gc) (xr, ys)
  , seg dimc 1 (gx gc, ys) (xr, ys)
  , discAt ink xr ys 11
  , let ya = gY gc (100 * wSat w) in Pictures [seg ambc 1 (gx gc, ya) (gx gc + 14, ya), note "set" (gx gc + 44) (ya + 16) ambc 14]
  , note ("R = 1 means " ++ fmtN (100 * satFromRatio 1) 0 ++ " % (with this table)") (gx gc + 140) (gy gc + 30) dimc 14
  -- 右下：数値
  , panelBox 720 506 510 214
  , note "saturation (set)" 736 532 dimc 14
  , note (fmtN (wSat w * 100) 0 ++ " %") 736 566 ambc 28
  , note "from the light (model)" 910 532 dimc 14
  , note (fmtN (eSat e * 100) 1 ++ " %") 910 566 cyanc 28
  , note ("R = " ++ fmtN (eR e) 3) 1080 564 ink 18
  , note ("with AC/DC (approx.): R = " ++ fmtN (eRa e) 3 ++ " -> " ++ fmtN (eSatA e * 100) 1 ++ " %") 736 606 dimc 14
  , note ("noise " ++ fmtN (wNoise w * 100) 2 ++ " % of the light   motion: " ++ (if wMotion w then "on (model)" else "off")) 736 632 (if wMotion w then redc else dimc) 14
  , note "model for learning, not medical" 736 706 dimc 14
  , notes 736 658 20 (if wMotion w then redc else dimc)
      (if wMotion w then ["Motion shakes both colours by the same share:", "R moves towards 1 and the value is wrong"] else ["R = slope of ln(red) against ln(infrared) over", "the 12 s record"]) ]
  where
    e = wEst w
    spanY = if wMotion w then 0.08 else 0.03
    ga = G 70 150 560 150 0 5 (1 - spanY) (1 + spanY * 0.4)
    gb = G 70 350 560 150 0 5 (1 - spanY) (1 + spanY * 0.4)
    gc = G 720 150 500 300 0.3 3.5 0 100
    xr = gX gc (eR e)
    ys = gY gc (100 * eSat e)
    row y s (a, ca) (b, cb) = Pictures [note s 84 y ink 14, noteR a 450 y ca 14, noteR b 600 y cb 14]

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KL -> pure $! rebuild w { wSat = clampv (toFixedD (wSat w - 0.01) 2) 0.6 1 }
  Just KR -> pure $! rebuild w { wSat = clampv (toFixedD (wSat w + 0.01) 2) 0.6 1 }
  Just KU -> pure $! rebuild w { wNoise = clampv (toFixedD (wNoise w + 0.0003) 4) 0 0.006 }
  Just KD -> pure $! rebuild w { wNoise = clampv (toFixedD (wNoise w - 0.0003) 4) 0 0.006 }
  Just (KC 'm') -> pure $! rebuild w { wMotion = not (wMotion w) }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "pulse_oximeter" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ← で設定を 97 % から 80 % に下げよう。赤と赤外の AC/DC は、どちらがどう変わる？ R は？
-- 2. ↑ で雑音をふやすと、求めた値はどれくらいずれる？ 脈の成分（AC/DC）が 1 % ほどしかないことと関係づけよう
-- 3. M で体の動きを入れよう。求めた値はどちらへずれる？ R = 1 のときの値とくらべよう
-- 4. ★ redL の bTissue を 2.2 から 3.5（厚い指）にすると、DC と求めた値はどうなる？ なぜ「比の比」を使うのだろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("飽和度 → R → 飽和度 でもとに戻る（50〜100 %、ずれ < 1e-12）", and [ near (satFromRatio (ratioOf s)) s 1e-12 | k <- [0 .. 10], let s = 0.5 + 0.05 * i2d k ])
  , ("R = 1 のときの飽和度 = (0.81 − 0.18)/((0.81 − 0.08) + (0.29 − 0.18)) = 0.75（手計算）", near (satFromRatio 1) 0.75 1e-12)
  , ("酸素がふえるほど R は小さくなる（50〜100 % で単調）", and [ ratioOf (s + 0.02) < ratioOf s | k <- [0 .. 24], let s = 0.5 + 0.02 * i2d k ] && ratioOf 1 < 0.3 && ratioOf 0.5 > 1.5)
  , ("合成した赤・赤外の光から求めた飽和度 = 設定（70・85・95・100 %、雑音なしでずれ < 1e-6）", and [ near (eSat q) s 1e-6 | (s, q) <- clean ])
  , ("近似の式（AC/DC の比）でも 1 % 以内（最大のずれ " ++ fmtN (worst * 100) 2 ++ " %）", all (\(s, q) -> near (eSatA q) s 0.01) clean && worst > 0)
  , ("指を厚くすると届く光（DC）はへるが、求めた飽和度は変わらない（比の比の利点）", dc thick < 0.5 * dc redL && near (eSat (both thick 0.9 0 False (1, 2))) 0.9 1e-6)
  , ("はじめの雑音（0.03 %）では 1.5 % 以内。体の動き（模型）を入れると R は 1 に近づく", near (eSat noisy) 0.97 0.015 && abs (eR moved - 1) < abs (ratioOf 0.97 - 1) && eSat moved < 0.95)
  , ("同じ種なら同じ記録、ちがう種ならちがう記録", hashOf 5 == hashOf 5 && hashOf 5 /= hashOf 6) ]
  where
    both b s nz mv (sa, sb) = estimate (makeLight b s 1200 nz mv sa) (makeLight irL s 1200 nz mv sb)
    clean = [ (s, both redL s 0 False (1, 2)) | s <- [0.7, 0.85, 0.95, 1.0] ]
    worst = maxL [ abs (eSatA q - s) | (s, q) <- clean ]
    thick = redL { bTissue = 3.5 }
    dc b = meanV (makeLight b 0.9 600 0 False 1)
    noisy = both redL 0.97 0.0003 False (131, 132)
    moved = both redL 0.97 0 True (131, 132)
    hashOf sd = valHash (U.toList (makeLight redL 0.97 300 0.001 False sd))

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

meanV :: Sig -> Double                        -- 信号の平均（空なら 0）
meanV v = if U.null v then 0 else U.foldl' (+) 0 v / i2d (U.length v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

-- a を b で割った余り（小数でもちょうど。符号は a と同じ。JavaScript の a % b）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || not (isFin b) || b == 0 = 0
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                in fromRational (ra - rb * fromIntegral (truncate (ra / rb) :: Integer))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号をくり返せる）
newtype Rng = Rng Word32 deriving (Eq, Show)

rngOf :: Int -> Rng                           -- 種から始める（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 乱数を順に引く計算。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }
instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて、結果だけをとる
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

randn :: R Double                             -- 標準正規分布（ボックス–ミュラー法）
randn = do
  u0 <- rnd
  v <- rnd
  pure $! sqrt (-2 * log (1 - u0)) * cos (2 * pi * v)

-- ---- 信号処理の道具：2 次の IIR フィルタ（RBJ の式）、移動平均、FFT（基数 2）
movAvg :: Sig -> Int -> Sig                   -- 後ろ m 点の平均（最初は 0 が入っているとして）
movAvg x m = U.map (/ i2d m) (U.postscanl' step 0 (U.indexed x))
  where step s (i, v) = let !s1 = s + v in if i >= m then s1 - outAt x (i - m) else s1

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- 流れる波形：記録 arr（fs Hz、くり返し）の、時刻 tNow までの (gx1 − gx0) 秒を描く
drawStrip :: G -> Sig -> Double -> Double -> RGB -> Float -> Picture
drawStrip g arr fs tNow c sw
  | n == 0 = Blank
  | otherwise = Color (col c) (polyline sw [ (gx g + f2 (i2d (i - i0) / (spanS * fs)) * gw g, gY g (U.unsafeIndex arr (i `mod` n))) | i <- [i0, i0 + stepN .. i1] ])
  where
    n = U.length arr
    spanS = gx1 g - gx0 g
    stepN = max 1 (floorI (spanS * fs / realToFrac (gw g * 1.5)))
    i1 = floorI (tNow * fs)
    i0 = i1 - floorI (spanS * fs)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

-- 数の列を 1e-6 に丸めて作る整数のハッシュ（同じ種 → 同じ値、を確かめる）
valHash :: [Double] -> Word32
valHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\a k -> (a `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
