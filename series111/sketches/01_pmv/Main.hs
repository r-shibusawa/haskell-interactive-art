-- ============================================
-- 01 暑い・寒いを式で ─ ファンガーの PMV（予想平均温冷感申告）と PPD（予想不満足者率）。
-- 体が作る熱と、逃げる熱のつり合いから、おおぜいの平均の答え（−3 寒い 〜 0 どちらでもない 〜 +3 暑い）を予想する。
-- PPD は PMV = 0 でも 5 %：全員が満足する温度はない、という形の式。空調された室内で、長くじっとしている人たちの実験がもと。
-- 1〜6 えらぶ　← → 値を変える　地図をクリック 気温と服　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ★ 名前, 単位, 小さい端, 大きい端, はじめの値, 目もり, 小数
data Var = Var { vName, vUnit :: String, vLo, vHi, vIni, vStep :: Double, vDig :: Int }

vars :: [Var]
vars =
  [ Var "air temp." "C" 10 36 22 0.5 1, Var "walls (radiant)" "C" 10 40 22 0.5 1, Var "air speed" "m/s" 0.05 1 0.1 0.05 2
  , Var "humidity" "%" 20 80 60 5 0, Var "activity" "met" 0.8 3 1.2 0.1 1, Var "clothes" "clo" 0 2 0.5 0.1 1 ]

feelWords :: [String]
feelWords = ["cold", "cool", "slightly cool", "neutral", "slightly warm", "warm", "hot"]

mapW, mapH :: Int                             -- 地図のマスの数
mapW = 27
mapH = 16

-- pmv, ppd、くり返しの残り res、逃げる熱の内わけ parts [W/m²]、作る熱 heat [W/m²]
data Fanger = Fanger { pmv, ppd, res :: !Double, parts :: ![Double], heat :: !Double }

fanger :: Double -> Double -> Double -> Double -> Double -> Double -> Fanger   -- 気温、面の温度、風、湿度、動き、服
fanger ta tr va rh met clo = Fanger p (ppdOf p) rs qs m
  where
    pa = 10 * rh * exp (16.6536 - 4030.183 / (ta + 235))
    icl = 0.155 * clo
    m = 58.15 * met
    fcl = if icl <= 0.078 then 1 + 1.29 * icl else 1.05 + 0.645 * icl
    skin = 35.7 - 0.028 * m
    r4 = p4 (tr + 273)
    p4 v = v * v * v * v
    flows t = (3.96e-8 * fcl * (p4 (t + 273) - r4), fcl * max (12.1 * sqrt va) (2.38 * sqrt (sqrt (abs (t - ta)))) * (t - ta))   -- 放射と対流
    -- 服の表面の温度をくり返しで求める（前の値 0.9 + 新しい値 0.1）
    solve :: Int -> Double -> Double -> (Double, Double)
    solve !k !t !r | k >= 200 || r <= 1e-7 = (t, r)
                   | otherwise = let { (a, b) = flows t; nx = skin - icl * (a + b) } in solve (k + 1) (0.9 * t + 0.1 * nx) (abs (nx - t))
    (tcl, rs) = solve 0 skin 1
    (rad, conv) = flows tcl
    qs = [rad, conv, 3.05e-3 * (5733 - 6.99 * m - pa), 0.42 * (m - 58.15), 1.7e-5 * m * (5867 - pa) + 0.0014 * m * (34 - ta)]
    p = (0.303 * exp (-0.036 * m) + 0.028) * (m - sumOf qs)

ppdOf :: Double -> Double
ppdOf p = 100 - 95 * exp (-0.03353 * p * p * p * p - 0.2179 * p * p)

heatCol :: Double -> RGB                      -- PMV の色（青 〜 赤）
heatCol p = if p < 0 then mixCol (246, 240, 220) (70, 112, 176) (-p / 3) else mixCol (246, 240, 220) (214, 84, 40) (p / 3)

neutralT :: Double -> Double -> Double -> Double -> Double     -- PMV = 0 になる気温（まわりの面も同じ温度）
neutralT va rh met clo = let (a, b) = foldl' half (0, 45) [1 .. 24 :: Int] in (a + b) / 2
  where half (a, b) _ = let m = (a + b) / 2 in if pmv (fanger m m va rh met clo) < 0 then (m, b) else (a, m)

data World = World { vals :: ![Double], sel :: !Int, clock, tm :: !Double, auto :: !Bool, now :: !Fanger, grid :: !(U.Vector Double) }

start01 :: World
start01 = let v = map vIni vars in World v 0 0 0 True (at6 v) (gridOf v)

at6 :: [Double] -> Fanger
at6 v = let q i = at' v i 0 in fanger (q 0) (q 1) (q 2) (q 3) (q 4) (q 5)

gridOf :: [Double] -> U.Vector Double         -- 気温 × 服 の地図（風・湿度・動きが変わったときだけ計算しなおす）
gridOf v = U.generate (mapW * mapH) (\k -> let { (j, i) = k `divMod` mapW; ta = 10 + 26 * (i2d i + 0.5) / i2d mapW } in pmv (fanger ta ta (q 2) (q 3) (q 4) (2 * (i2d j + 0.5) / i2d mapH)))
  where q i = at' v i 0

setVals :: [Double] -> World -> World
setVals v w = w { vals = v, now = at6 v, grid = if mid v == mid (vals w) then grid w else gridOf v }
  where mid = take 3 . drop 2

main :: IO ()
main = runSketch (sketch "111-01 PMV: hot and cold by formula" start01)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> evaluate start01
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "pmv" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w) = w
  | u < 1 = go 0 0.5 (22 + 8 * sin (2 * pi * u))
  | otherwise = go 5 (0.5 + 1.1 * sin (pi * (u - 1))) 22
  where
    w = w0 { tm = tm w0 + dt }
    c = clock w + dt
    u = fmod (c / 14) 2
    go k clo ta = setVals [ if i == 5 then clo else if i < (2 :: Int) then ta else v | (i, v) <- ixs (vals w) ] w { clock = c, sel = k }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { g = mapG env; u = f2d ((mx - gx g) / gw g); v = 1 - f2d ((my - gy g) / gh g) }
      in if u >= 0 && u <= 1 && v >= 0 && v <= 1 then setVals [ if i < (2 :: Int) then 10 + 26 * u else if i == 5 then 2 * v else q | (i, q) <- ixs (vals w) ] m else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start01
      ArrL -> move (-1)
      ArrR -> move 1
      _ | d >= 1 && d <= 6 -> m { sel = d - 1 }
      _ -> w
  where
    m = w { auto = False }
    d = digitOf k
    move s = setVals [ if i == sel w then clampv (i2d (jsRound ((v + s * vStep q) * 1000)) / 1000) (vLo q) (vHi q) else v | (i, (q, v)) <- ixs (zip vars (vals w)) ] m

curveG, mapG :: Env -> G                      -- 右上の曲線と、右下の地図の場所
curveG env = let rx = 40 + envW env * 0.36 + 74 in G rx 160 (envW env - rx - 40) (envH env * 0.24) (-3) 3 0 100
mapG env = let { c = curveG env; y = gy c + gh c + 64 } in G (gx c) y (gw c) (envH env - 90 - y) 10 36 0 2

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env
  , hudTitle env "Hot or cold, by formula (Fanger's PMV)" "1-6 choose   LEFT RIGHT change   click the map: air temperature and clothes   A auto   R restart   S save"
  , person w x y wd h, frameP x y wd h, budget (now w) (x + wd * 0.6) (wd * 0.36) y h ]
  ++ [ Pictures [ if on then roundA 36 kaki 8 x (q - rh / 2 + 2) wd (rh - 4) else Blank
                , say (show (i + 1) ++ " " ++ vName s) (x + 12) (q + 5) (if on then kaki else ink) 14 L
                , hbar (x + 165) (q - 4) (wd - 290) 9 ((v - vLo s) / (vHi s - vLo s)) (if on then kaki else aiiro)
                , say (fmtN v (vDig s) ++ " " ++ vUnit s) (x + wd - 12) (q + 5) ink 15 R ]
     | (i, (s, v)) <- ixs (zip vars (vals w)), let { q = yy + (i2f i + 0.5) * rh; on = i == sel w } ]
  -- ---- 右上：PMV–PPD の曲線
  ++ [ say ("PMV " ++ (if p > 0 then "+" else "") ++ fmtN p 2) rx 122 (heatCol (if p > 0 then 3 else -3)) 28 L
     , say ("about \"" ++ at' feelWords (jsRound (clampv p (-3) 3) + 3) "" ++ "\"") (rx + 205) 120 ink 16 L
     , say ("PPD " ++ fmtN (ppd (now w)) 0 ++ " %") (rx + rw) 122 ink 22 R
     , plotAxes g "PMV" "share of dissatisfied people, PPD [%]" [-3 .. 3] [0, 50, 100] ]
  ++ [ boxA 210 (heatCol a) (gX g a) t (rw / 60 + 0.7) (gy g + gh g - t) | i <- [0 .. 59 :: Int], let { a = -3 + i2d i / 10; t = gY g (ppdOf (a + 0.05)) } ]
  ++ [ seg 255 1.5 kaki rx (gY g 5) (rx + rw) (gY g 5), say "never below 5 %" (rx + rw / 2) (gY g 5 - 8) (mixCol kaki ink 0.2) 14 C, spot (gX g p) (gY g (ppd (now w)))
  -- ---- 右下：気温 × 服 の地図
     , plotAxes m "air temperature (walls the same) [C]" "clothes [clo]:  white = PMV from -0.5 to 0.5" [10, 15 .. 35] [0, 0.5 .. 2] ]
  ++ [ boxA 255 (if abs v < 0.5 then (255, 254, 246) else heatCol (clampv v (-3) 3)) (gx m + i2f i * cw) (gy m + gh m - i2f (j + 1) * ch) (cw + 0.6) (ch + 0.6)
     | (k, v) <- zip [0 ..] (U.toList (grid w)), let (j, i) = k `divMod` mapW ]
  ++ [ spot (gX m (at' (vals w) 0 0)) (gY m (at' (vals w) 5 0)), autoBadge env (auto w), drawSelfTest env ])
  where
    p = pmv (now w)
    (x, y, wd, h) = (40, 90, envW env * 0.36, envH env * 0.47)
    yy = y + h + 12
    rh = (envH env - 40 - yy) / 6
    g = curveG env
    m = mapG env
    (rx, rw) = (gx g, gw g)
    (cw, ch) = (gw m / i2f mapW, gh m / i2f mapH)
    spot a b = Pictures [dotA 255 (255, 255, 255) a b 20, dotA 255 ink a b 14]

person :: World -> Float -> Float -> Float -> Float -> Picture    -- 部屋の人
person w x y wd h = clipBox x y wd h 16 (
  [ gradBox x y wd (h * 0.8) (mixCol (248, 238, 216) (heatCol p) 0.55) (mixCol (226, 208, 170) (heatCol p) 0.35), gradBox x (y + h * 0.78) wd (h * 0.22) (mixCol tatami (240, 236, 190) 0.4) tatami ]
  ++ [ seg (130 * d2f (sin (pi * u))) 2 aiiro sx sy (sx + 30 + 40 * d2f va) sy | i <- [0 .. floorI (9 * va)], let { u = fmod (t * (0.1 + 0.6 * va) + i2d i * 0.31) 1; sx = x + wd * 0.5 * d2f u; sy = y + h * (0.12 + 0.07 * i2f i) } ]
  ++ [ softDot cx (by - s * 0.5) s (heatCol (clampv p (-3) 3)) 0.5
     , critter (cx + sh) by s (mixCol (226, 190, 146) (heatCol (clampv p (-3) 3)) 0.35) calm { blink = blinkAt t 3.7, arm = if at' (vals w) 4 0 > 1.6 then (sin (t * 6), negate (sin (t * 6))) else (0, 0) } ]
  ++ (if clo > 0.15 then roundA 235 aiiro 12 (cx + sh - s * 0.45) (by - s * 0.5) (s * 0.9) ch : [ roundA 255 (mixCol aiiro (255, 255, 255) 0.35) 2 (cx + sh - s * 0.4 + i * s * 0.18) (by - s * 0.5 + 5) 5 (ch - 10) | i <- [0 .. 4] ] else [])
  ++ [ ell (220 * d2f (1 - u)) (96, 150, 196) (cx + (i - 1) * s * 0.34) (by - s * (0.86 - 0.4 * d2f u)) 8 12 | p > 1.2, i <- [0, 1, 2], let u = fmod (t * 0.6 + f2d i / 3) 1 ])
  where
    p = pmv (now w)
    va = at' (vals w) 2 0
    clo = at' (vals w) 5 0
    t = tm w
    cx = x + wd * 0.3
    by = y + h * 0.9
    s = h * 0.56
    sh = if p < -1 then d2f (sin (t * 34) * min 3 (-p)) else 0
    ch = s * (0.1 + 0.18 * d2f clo)

budget :: Fanger -> Float -> Float -> Float -> Float -> Picture   -- 体から逃げる熱の内わけ
budget f bx bw y h = Pictures (
  [ sayFit ("heat made " ++ fmtN (heat f) 0 ++ " W/m2") bx (y + 30) ink 14 L (bw + 8), say "heat lost by" bx (y + 52) ink 14 L ]
  ++ [ Pictures [ say nm bx (q + 4) ink 14 L, roundA 255 (if v >= 0 then aiiro else kaki) 4 (bx + 72 + min 0 l) (q - 6) (max 1 (abs l)) 12, say (fmtN v 0) (bx + 72) (q + 21) dimc 14 L ]
     | (i, (nm, v)) <- ixs (zip ["radiation", "air", "skin", "sweat", "breath"] (parts f)), let { q = y + 76 + i2f i * (h - 130) / 5; l = d2f (clampv (v / 90) (-0.4) 1) * (bw - 72) } ]
  ++ [ roundA 225 panelc 8 (bx - 10) (y + h - 42) 158 32, say (if d > 0 then "surplus " ++ fmtN d 0 else "shortage " ++ fmtN (-d) 0) bx (y + h - 20) (if d > 0 then kaki else aiiro) 15 L ])
  where d = heat f - sumOf (parts f)

-- ---------- やってみよう ----------
-- 1. 気温 28 °C で PMV を 0 に近づけよう。エアコンのほかに、何を変えられる？（風・服・動き）
-- 2. 気温は同じ 22 °C のまま、まわりの面（窓や壁）を 12 °C にすると？ 冬の窓ぎわを思い出そう
-- 3. PPD が 5 % より下がらないのは、なぜだろう。「全員にちょうどよい」はあるだろうか → 02
-- 4. PMV は平均の予想。ひとりひとりの感じ方も、暑さになれた人の感じ方も、この式の外にある

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("確かめの値 1：22 °C・60 %・1.2 met・0.5 clo → PMV −0.75、PPD 17 %", near (pmv a) (-0.75) 0.02 && near (ppd a) 17 0.5)
  , ("確かめの値 2：25 °C・50 %・1.4 met・0.5 clo → PMV 0.41、PPD 8.5 %", near (pmv b) 0.41 0.02 && near (ppd b) 8.5 0.5)
  , ("PPD はいつも 5 % 以上。最小は PMV = 0 のときの 5 %", near (minOf curve) 5 1e-9 && argMin curve == 300 && ppdOf 2 > 70)
  , ("気温が上がると、PMV はいつも上がる（27 通りの条件）", all (\(p, q) -> pmv q > pmv p) pairs && length pairs == 27 * 13)
  , ("服の表面の温度のくり返し計算は、どの条件でも落ち着く", all ((<= 1e-6) . res . fst) pairs)
  , ("20 °C で服を足すと PMV は上がり、24 °C で風を強くすると下がる", pmv (fanger 20 20 0.1 50 1.2 1) > pmv (fanger 20 20 0.1 50 1.2 0.5) + 0.3 && pmv (fanger 24 24 0.6 50 1.2 0.5) < pmv (fanger 24 24 0.1 50 1.2 0.5) - 0.3)
  , ("PMV = 0 の気温：服が多いほど低い（" ++ fmtN n1 1 ++ " → " ++ fmtN n2 1 ++ " °C）", abs (pmv (fanger n1 n1 0.1 50 1.2 0.5)) < 1e-3 && n2 < n1 - 1) ]
  where
    a = fanger 22 22 0.1 60 1.2 0.5
    b = fanger 25 25 0.1 50 1.4 0.5
    curve = [ ppdOf (i2d i / 100) | i <- [-300 .. 300 :: Int] ]
    pairs = [ (fanger ta 22 va 50 met clo, fanger (ta + 2) 22 va 50 met clo) | met <- [0.8, 1.2, 3], clo <- [0, 0.5, 2], va <- [0.05, 0.1, 1], ta <- map i2d [10, 12 .. 34] ]
    n1 = neutralT 0.1 50 1.2 0.5
    n2 = neutralT 0.1 50 1.2 1

-- ==================================================
-- ここから下は「心地よさの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（縁側の午後：日に焼けた木、畳のみどり、藍の日かげ、柿の実）
type RGB = (Float, Float, Float)

yuka, ink, tatami, kigi, aiiro, kaki, kuwa, okc, badc, dimc, panelc, linec :: RGB
yuka = (241, 231, 211)                        -- 背景（日に焼けた木）
ink = (40, 46, 70)                            -- 文字（濃い藍）
tatami = (116, 142, 78)
kigi = (188, 146, 96)
aiiro = (62, 86, 138)
kaki = (214, 102, 46)
kuwa = (146, 98, 120)
okc = (52, 116, 74)
badc = (190, 38, 38)
dimc = (110, 100, 92)
panelc = (252, 247, 236)
linec = (214, 199, 170)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 縁側の床板と、斜めに入る日ざし（ふつうの大きさのときは 1 回だけ作って使いまわす）
yukaBg :: Env -> Picture
yukaBg env = if envW env == 1280 && envH env == 800 then bg1280 else floorBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = floorBg 1280 800

floorBg :: Float -> Float -> Picture
floorBg w h = Pictures (gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ Color (colA 33 (170, 134, 88)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 62) 46) ])
  where over t c = mixCol yuka c t
        c0 = over 0.95 (255, 248, 226)
        c1 = over 0.3 (244, 230, 200)
        c2 = over 0.55 (206, 182, 142)
        tone t = if t < 0.55 then mixCol c0 c1 (t / 0.55) else mixCol c1 c2 ((t - 0.55) / 0.45)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kaki 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then kaki else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1 linec 16

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：生きもの・庭
-- まるい生きもの。(x, y) = 足もと、s = 体の高さ。look 目の向き、blink まばたき 0〜1、sq つぶれ、open 口、arm 左右の手の上がり
data Pose = Pose { look :: (Double, Double), blink, sq, open :: Double, arm :: (Double, Double) }

calm :: Pose
calm = Pose (0, 0) 0 0 0 (0, 0)

critter :: Float -> Float -> Float -> RGB -> Pose -> Picture
critter x y s c o = Pictures (
  [ ell 36 (60, 50, 60) x (y + s * 0.02) (w * 1.15) (s * 0.13)
  , ell 255 dk (x - w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1), ell 255 dk (x + w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1) ]
  ++ [ capSeg 255 (s * 0.1) (mixCol c ink 0.18) (x + d * w * 0.42) (y - h * 0.42) (x + d * w * (0.6 - 0.05 * u)) (y - h * (0.3 + 0.42 * u)) | (d, a) <- [(-1, fst (arm o)), (1, snd (arm o))], let u = d2f (clampv a (-1) 1.2) ]
  ++ [ Color (col (mixCol lt c t)) (Polygon [ (x + px * w, y + py * h) | (px, py) <- ps ]) | (t, ps) <- bodyBands ]
  ++ [ ell 120 (255, 250, 238) x (y - h * 0.24) (w * 0.56) (h * 0.36), eye (-0.16), eye 0.16 ]
  ++ (if b > 0.5 then [ ell 255 (255, 255, 255) (ex + q * w) (ey - s * 0.02) (s * 0.024) (s * 0.024) | q <- [-0.15, 0.17] ] else [])
  ++ [ if m > 0.05 then ell 255 (mixCol kaki ink 0.35) ex (ey + s * 0.13) (s * (0.06 + 0.04 * m)) (s * 0.09 * m)
       else seg 255 (max 1.3 (s * 0.014)) ink (ex - s * 0.022) (ey + s * 0.125) (ex + s * 0.022) (ey + s * 0.125) ])
  where
    q0 = d2f (sq o)
    w = s * 0.86 * (1 + q0 * 0.5)
    h = s * (1 - q0)
    dk = mixCol c ink 0.45
    lt = mixCol c (255, 250, 236) 0.45
    lx = d2f (clampv (fst (look o)) (-1) 1)
    ly = d2f (clampv (snd (look o)) (-1) 1)
    ex = x + lx * w * 0.09
    ey = y - h * (0.66 - ly * 0.05)
    b = 1 - d2f (clampv (blink o) 0 0.92)
    m = d2f (clampv (open o) 0 1)
    eye q = ell 255 ink (ex + q * w) ey (s * 0.075) (s * 0.095 * b)

bodyBands :: [(Double, [(Float, Float)])]     -- 体の形（幅 1、高さ 1）を、ななめの色の帯に切ったもの（1 回だけ作る）
bodyBands = [ (clampv (f2d (t + 0.5 / n)) 0 1, q) | k <- [-2 .. 14 :: Int], let { t = i2f k / n; q = cutBy (\p -> t + 1.1 / n - tOf p) (cutBy (\p -> tOf p - t) body) }, length q > 2 ]
  where
    n = 12 :: Float
    tOf (x, y) = ((0.86 * x + 0.258) * 0.516 + y + 1) / 1.266
    body = init (bez 10 (-0.5, -0.28) (-0.52, -0.82) (-0.3, -1) (0, -1)) ++ init (bez 10 (0, -1) (0.3, -1) (0.52, -0.82) (0.5, -0.28)) ++ init (bez 10 (0.5, -0.28) (0.46, 0.03) (-0.46, 0.03) (-0.5, -0.28))

blinkAt :: Double -> Double -> Double         -- 周期 p 秒で、一瞬だけまばたき
blinkAt t p = if fmod t p < 0.12 then 1 else 0

hills :: Float -> Float -> Float -> Float -> Double -> Picture     -- 庭のむこうの山と木（lit = 明るさ 0〜1）
hills x y w h lit = Pictures (gradBox x y w h (k (188, 214, 220)) (k (246, 232, 200)) :
  [ under (k c) (y + h) [ (x + w * u, y + h * d2f (0.52 + q * 0.15 - 0.1 * sin (v * (5 + 3 * q) + q * 2.1) - 0.04 * sin (v * 17 + q))) | i <- [0 .. 40 :: Int], let { u = i2f i / 40; v = f2d u } ]
  | (q, c) <- [(0, (150, 178, 168)), (1, (126, 156, 112)), (2, (98, 128, 74))] ])
  where k c = mixCol (44, 52, 86) c lit
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
