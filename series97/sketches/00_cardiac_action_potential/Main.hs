-- ============================================
-- 00 心筋の活動電位 ─ 神経の活動電位は約 1 ms で終わるが、心室の筋肉の細胞は 200〜300 ms も興奮したままになる（プラトー）。
-- 2 変数の興奮モデル（ミッチェル–シェーファー型）：v = 膜電位（0 = 静止、1 = 興奮）、h = 内向き電流の「門」が開ける度合い
--   dv/dt = h·v²·(1 − v)/τin − v/τout + 刺激　　dh/dt = (1 − h)/τopen（v < vgate）、−h/τclose（v ≥ vgate）
-- 興奮のあいだ h はゆっくり閉じ、興奮が終わってもすぐには戻らない。h が戻るまでは次の刺激に応えない（不応期）。
-- 数値計算：古典的な 4 次のルンゲ–クッタ法、きざみ dt = 0.05 ms（固定）。mV の目盛りは v を −85〜+30 mV にあてはめた目安
-- 操作：← → 2 発目の刺激の時刻（10 ms ずつ）　クリック 2 発目をその時刻に　↑↓ 刺激の強さ　スペース 2 発目を出す／出さない　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Char (toLower)
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

tauIn, tauOut, tauOpen, tauClose :: Double    -- ★ 4 つの時定数 [ms]。tauClose を変えると興奮の長さが変わる
tauIn = 0.3
tauOut = 6
tauOpen = 120
tauClose = 150

vGate, dt0, stimDur, tS1, tEnd0 :: Double
vGate = 0.13                                  -- 門が「閉じる向き」に切りかわる膜電位
dt0 = 0.05                                    -- きざみ [ms]（固定）
stimDur = 1                                   -- 刺激の長さ [ms]
tS1 = 50                                      -- 1 発目の時刻 [ms]
tEnd0 = 1200                                  -- 計算する長さ [ms]

data World = World
  { wGap   :: !Double                         -- 1 発目から 2 発目までの間隔 [ms]
  , wOn2   :: !Bool                           -- 2 発目を出すか
  , wAmp   :: !Double                         -- 刺激の強さ [1/ms]
  , wCell  :: !Cell                           -- 計算した記録
  , wErp   :: !Double                         -- この強さでの不応期 [ms]
  , wSweep :: !Double
  , wTest  :: [(String, Bool)] }

world0 :: World
world0 = let a = 0.3 in retrace (World 220 True a (Cell U.empty U.empty [] 0) (findRefractory a) 0 selfTest)   -- ★ はじめの間隔と強さ

main :: IO ()
main = runSketch (sketch "97-00 Cardiac action potential" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (let s = wSweep w + msOf dt * 0.24 in w { wSweep = if s >= tEnd0 + 300 then s - (tEnd0 + 300) else s })
  , skDraw  = draw
  , skEvent = event }

-- ---- モデル
cellRhs :: Double -> Double -> Double -> (Double, Double)
cellRhs v h stim = (h * v * v * (1 - v) / tauIn - v / tauOut + stim, if v < vGate then (1 - h) / tauOpen else negate h / tauClose)
{-# INLINE cellRhs #-}

cellStep :: Double -> Double -> Double -> Double -> (Double, Double)   -- RK4 で 1 きざみ進める（刺激は 1 きざみのあいだ一定）
cellStep dt stim v h =
  let (!a1, !b1) = cellRhs v h stim
      (!a2, !b2) = cellRhs (v + 0.5 * dt * a1) (h + 0.5 * dt * b1) stim
      (!a3, !b3) = cellRhs (v + 0.5 * dt * a2) (h + 0.5 * dt * b2) stim
      (!a4, !b4) = cellRhs (v + dt * a3) (h + dt * b3) stim
  in (v + dt * (a1 + 2 * a2 + 2 * a3 + a4) / 6, h + dt * (b1 + 2 * b2 + 2 * b3 + b4) / 6)
{-# INLINE cellStep #-}

toMilliVolt :: Double -> Double
toMilliVolt v = -85 + 115 * v

-- 1 ms ごとの v と h、活動電位のリスト（立ち上がりの時刻、長さ）、v の最大
data Cell = Cell { cVs, cHs :: !Sig, cAps :: ![(Double, Double)], cMax :: !Double }

-- 刺激の時刻の列、強さ、長さ [ms]、きざみ [ms] → 記録
runCell :: [Double] -> Double -> Double -> Double -> Cell
runCell stims amp tEnd dt = go 0 0 1 (-1) 0 [] [] []
  where
    n = jsRound (tEnd / dt)
    per = jsRound (1 / dt)
    go :: Int -> Double -> Double -> Double -> Double -> [(Double, Double)] -> [Double] -> [Double] -> Cell
    go !i !v !h !up !vm aps vs hs
      | i >= n = Cell (U.fromList (reverse vs)) (U.fromList (reverse hs)) (reverse aps) vm
      | otherwise =
          let t = i2d i * dt
              stim = if any (\s -> t >= s && t < s + stimDur) stims then amp else 0
              (v1, h1) = cellStep dt stim v h
              (!v2, !h2) = if isNaN v1 then (0, 1) else (v1, h1)
              up1 = if up < 0 && v2 > 0.5 then t + dt else up
              ended = up1 >= 0 && v2 < vGate
              keep = i `rem` per == 0
          in go (i + 1) v2 h2 (if ended then -1 else up1) (max vm v2) (if ended then (up1, t + dt - up1) : aps else aps)
                (if keep then v : vs else vs) (if keep then h : hs else hs)

-- 不応期：1 発目のあと、何 ms たてば 2 発目で新しい活動電位が出るか（5 ms きざみでさがす）
findRefractory :: Double -> Double
findRefractory amp = headOr 700 [ g | g <- [100, 105 .. 700], length (cAps (runCell [tS1, tS1 + g] amp (tS1 + g + 200) dt0)) >= 2 ]

retrace :: World -> World
retrace w = w { wCell = runCell (if wOn2 w then [tS1, tS1 + wGap w] else [tS1]) (wAmp w) tEnd0 dt0 }

gA, gB :: G
gA = G 70 140 790 300 0 tEnd0 (-100) 45
gB = G 70 545 790 160 0 tEnd0 0 1.05

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Cardiac action potential: a long plateau, and a refractory period"
  "<- -> time of stimulus 2   click: stimulus 2 at that time   up/down stimulus strength   space stimulus 2 on/off   S save (SVG)"
  [ plotAxes gA "time [ms]" "membrane potential [mV] (approximate scale)" ticks [-85, -50, 0, 30]
  -- 不応期の帯（1 発目の立ち上がりから）
  , if null aps then Blank else Pictures
      [ Color (colA 26 redc) (rectTL xs1 (gy gA + 1) (gX gA (tS1 + wErp w) - xs1) (gh gA - 2))
      , note "refractory" (xs1 + 8) (gy gA + gh gA - 28) redc 14
      , note "(no response)" (xs1 + 8) (gy gA + gh gA - 10) redc 14 ]
  , drawCurve gA mv linec 2 i2d
  , drawCurve gA (U.take (floorI tc + 1) mv) grnc 2.5 i2d
  , stimMark tS1 "stim 1" ambc
  , if wOn2 w then stimMark (tS1 + wGap w) "stim 2" cyanc else Blank
  -- 神経の活動電位（約 1 ms）を、同じ時間の目盛りでくらべる（形だけの模式図）
  , seg vioc 1.2 (xs1 - 14, gY gA (-70)) (xs1 - 14, gY gA 30)
  , note "nerve action potential (about 1 ms)" (xs1 - 8) (gy gA + 18) vioc 14
  , Pictures [ apMark a | a <- aps ]
  -- 下：門 h
  , plotAxes gB "time [ms]" "gate h (1 = fully recovered)" ticks [0, 0.5, 1]
  , drawCurve gB (cHs cell) linec 2 i2d
  , drawCurve gB (U.take (floorI tc + 1) (cHs cell)) cyanc 2.5 i2d
  , Pictures [ seg dimc 1 (gX g tc, gy g) (gX g tc, gy g + gh g) | g <- [gA, gB] ]
  -- 右：数値
  , panelBox x0 (y0 - 24) 350 318
  , item 0 "length of action potential 1" (case aps of { ((_, l) : _) -> fmtN l 0 ++ " ms"; _ -> "(not excited)" }) grnc 24
  , item 64 "interval stimulus 1 to 2" (if wOn2 w then fmtN (wGap w) 0 ++ " ms" else "(no stimulus 2)") cyanc 24
  , item 128 "result of stimulus 2" result (if length aps >= 2 then grnc else redc) 18
  , item 192 "refractory period (this strength)" ("about " ++ fmtN (wErp w) 0 ++ " ms") redc 24
  , note ("stimulus " ++ fmtN (wAmp w) 2 ++ " /ms for " ++ fmtN stimDur 0 ++ " ms") (x0 + 16) (y0 + 262) dimc 14
  , note ("RK4, dt = " ++ jsNum dt0 ++ " ms") (x0 + 16) (y0 + 282) dimc 14
  , notes x0 500 24 ink ["During the plateau the heart muscle", "keeps contracting. Because it is", "refractory for so long, it cannot", "stay contracted like skeletal muscle."]
  , notes x0 606 20 dimc ["An early second action potential is", "shorter: gate h is not yet fully", "open again.", "Nerve action potentials: series 98."] ]
  where
    cell = wCell w
    aps = cAps cell
    mv = U.map toMilliVolt (cVs cell)
    tc = min (wSweep w) tEnd0
    ticks = [0, 200 .. 1200]
    xs1 = gX gA tS1
    x0 = 900
    y0 = 150
    item dy s v c sz = Pictures [note s (x0 + 16) (y0 + 4 + dy) dimc 14, note v (x0 + 16) (y0 + 32 + dy) c sz]
    result | not (wOn2 w) = "-"
           | ((_, l) : _) <- drop 1 aps = "responded (length " ++ fmtN l 0 ++ " ms)"
           | otherwise = "no response (refractory)"
    apMark (t, l) =                           -- 活動電位の長さ
      let ya = gY gA (toMilliVolt vGate) + 16
          (xa, xb) = (gX gA t, gX gA (t + l))
      in Pictures [Color (col ink) (Pictures [Line [(xa, ya), (xb, ya)], Line [(xa, ya - 4), (xa, ya + 4)], Line [(xb, ya - 4), (xb, ya + 4)]]), noteC (fmtN l 0 ++ " ms") ((xa + xb) / 2) (ya - 6) ink 14]

stimMark :: Double -> String -> RGB -> Picture          -- 刺激の時刻に下から矢印
stimMark t name c =
  let x = gX gA t
      yb = gy gA + gh gA
  in Pictures [arrowLine c 2 (x, yb + 46) (x, yb + 24) 8, noteC name x (yb + 62) c 14]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (x, y) <- clickAt env ev, x > gx gA, x < gx gA + gw gA, y > gy gA, y < gy gB + gh gB =
      let t = realToFrac ((x - gx gA) / gw gA) * tEnd0
      in done w { wGap = clampv (i2d (jsRound ((t - tS1) / 10)) * 10) 20 1000, wOn2 = True }
  | otherwise = case keyDown ev of
      Just KL -> done w { wGap = clampv (wGap w - 10) 20 1000 }
      Just KR -> done w { wGap = clampv (wGap w + 10) 20 1000 }
      Just KU -> strength 0.05
      Just KD -> strength (-0.05)
      Just (KC ' ') -> done w { wOn2 = not (wOn2 w) }
      Just (KC 's') -> saveSvg "cardiac_action_potential" env (draw env w) >> pure w
      _ -> pure w
  where
    done v = pure $! retrace v
    strength d = let a = clampv (toFixedD (wAmp w + d) 2) 0.05 1 in done w { wAmp = a, wErp = findRefractory a }

-- ---------- やってみよう ----------
-- 1. ← → で 2 発目を動かそう。何 ms から responded に変わる？ そのとき門 h はいくつくらい？
-- 2. 不応期のすぐあとの 2 発目で出た活動電位は、1 発目より短い。下の h のグラフで理由を説明しよう
-- 3. ↓ で刺激を弱くしていくと、ある強さで急に興奮しなくなる（全か無か）。その境目は？
-- 4. ★ tauClose を 150 から 80 にすると、活動電位の長さと不応期はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("刺激がなければ静止のまま（v の最大 = 0）", cMax r0 == 0 && null (cAps r0))
  , ("刺激 1 発で活動電位が 1 つ：長さ " ++ fmtN a 0 ++ " ms（200〜320 ms）、v > 0.5 の時間 " ++ show plateau ++ " ms（150 ms 以上 = プラトー）"
    , length (cAps r1) == 1 && a > 200 && a < 320 && plateau > 150 && cMax r1 > 0.8)
  , ("弱い刺激（0.05）では興奮しない（全か無か）", null (cAps weak) && cMax weak < vGate)
  , ("不応期の中（150 ms 後）の 2 発目では活動電位は 1 つのまま、外（450 ms 後）なら 2 つ", nAp [tS1, tS1 + 150] 900 == 1 && nAp [tS1, tS1 + 450] 900 == 2)
  , ("不応期（約 " ++ fmtN erp 0 ++ " ms）は活動電位の長さ（" ++ fmtN a 0 ++ " ms）と同じくらい（差 60 ms 以内）で、神経の約 1 ms よりずっと長い", erp > 200 && erp < 400 && abs (erp - a) < 60)
  , ("早い 2 発目の活動電位は、十分に待った 2 発目より短い", case (cAps early, cAps late) of { ([_, (_, l1)], [_, (_, l2)]) -> l1 < l2 - 30; _ -> False })
  , ("きざみを半分にしても、活動電位の長さは 0.5 ms も変わらない（RK4、dt = 0.05 ms で十分）", case cAps (runCell [tS1] 0.3 700 (dt0 / 2)) of { ((_, l) : _) -> abs (l - a) < 0.5; _ -> False }) ]
  where
    r0 = runCell [] 0.3 400 dt0
    r1 = runCell [tS1] 0.3 700 dt0
    a = snd (headOr (0, 0) (cAps r1))
    plateau = U.length (U.filter (> 0.5) (cVs r1))
    weak = runCell [tS1] 0.05 400 dt0
    nAp ss tEnd = length (cAps (runCell ss 0.3 tEnd dt0))
    erp = findRefractory 0.3
    early = runCell [tS1, tS1 + erp + 20] 0.3 1000 dt0
    late = runCell [tS1, tS1 + 700] 0.3 1300 dt0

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

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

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

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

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

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

toP5 :: Env -> (Float, Float) -> (Float, Float)           -- gloss の座標 → p5.js の mouseX, mouseY
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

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

clickAt :: Env -> Event -> Maybe (Float, Float)           -- 左クリックされたイベントなら、その場所
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (toP5 env p)
  _ -> Nothing

arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture   -- 矢印（太さ wt、先の大きさ hs）
arrowLine c wt (x1, y1) (x2, y2) hs =
  let l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else Pictures
       [ seg c wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Color (col c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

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
