-- ============================================
-- 02 すきとおる感じ ─ 光が中に入って、にじんで出てくると、影がやわらぐ。ろうそく・ゼリー・石を、同じ浮き彫りでくらべる。
--   出てくる光 = (1 − すきとおり) × あたった光 + すきとおり × ぼかした光
-- ぼかしの広さ σ（光が横へ進む長さ）は、赤・緑・青でちがう。だから、影のふちに色がつく。
-- ほんとうの光は中で何度もはね返る。ここでは「ぼかし」1 回で置きかえた模型（数字はこの教材で決めた）。
-- 1〜3 えらぶ　← → にじむ長さ　↑↓ すきとおり　マウスを押す：あかりの向き　A 自動　R はじめから　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nS :: Int                                     -- 1 辺の画素の数
nS = 160

mmS :: Double                                 -- 本物の長さ [mm]
mmS = 40

data Stuff = Stuff { sName :: String, sCol, sSig :: !L3, sTra, sGloss :: !Double }

stuffs :: [Stuff]                             -- ★ 名前、地の色、σ [mm]（赤・緑・青）、すきとおり、つや
stuffs = [ Stuff "candle" (0.98, 0.8, 0.52) (2.8, 1.7, 0.8) 0.88 0.12, Stuff "jelly" (0.42, 0.78, 0.84) (1.2, 2.6, 3.4) 0.95 0.75, Stuff "stone" (0.7, 0.68, 0.64) (0.25, 0.25, 0.25) 0.25 0.05 ]

type Glow = (Vec, Vec, Vec)                   -- 出てきた光（赤・緑・青）

data World = World
  { wCom :: !Com, wSel :: !Int, wMul :: !Double, wTra :: [Double], wAz, wClock :: !Double
  , wTurn :: !Int, wNew :: [(Picture, Glow)], wLitN :: !Vec      -- 作っている途中の絵（1 フレームに 1 つ）と、その光
  , wLit :: !Vec, wPics :: [(Picture, Glow)] }                    -- 画面に出している光と絵

start02 :: World
start02 = World com0 0 1 (map sTra stuffs) 2.6 0 0 [] U.empty lit [ paintOne 0 1 (map sTra stuffs) 2.6 lit k | k <- [0, 1, 2] ]
  where lit = lightUp heights slopes (lightAt 2.6 0.42)

easeT :: Double -> Double
easeT = easeIO

heights :: Vec                                -- 浮き彫りの高さ [画素]：花の形。はしは平ら（上下左右がつながる）
heights = U.generate (nS * nS) one
  where
    s e x = easeT ((x + e) / (2 * e))
    one o = max petals (max (14 * s 0.02 (0.07 - r)) (6 * s 0.012 (0.016 - abs (r - 0.42))))
      where
        (j, i) = o `quotRem` nS
        x = (i2d i + 0.5) / i2d nS - 0.5
        y = (i2d j + 0.5) / i2d nS - 0.5
        r = hypot x y
        a = atan2 y x
        petals = maxOf (0 : [ petal (4 * a) 0.37 7, petal (4 * a + pi / 2) 0.23 11 ])   -- 外の 8 枚と、内の 8 枚
        petal q rad hi = let { rr = rad * (0.52 + 0.48 * abs (cos q) ** 0.7); vein = r * sin (q - pi * i2d (floorI (q / pi))) / 4 }
                         in hi * s 0.018 (rr - r) - 1.5 * s 0.01 (0.012 - abs vein) * s 0.02 (rr * 0.8 - r)

slopes :: Norms
slopes = U.generate (nS * nS) one
  where
    h j i = U.unsafeIndex heights ((j `mod` nS) * nS + i `mod` nS)
    one o = let { (j, i) = o `quotRem` nS; a = (h j (i + 1) - h j (i - 1)) / 2; b = (h (j + 1) i - h (j - 1) i) / 2; q = 1 / sqrt (a * a + b * b + 1) } in (negate a * q, negate b * q, q)

-- あたった光：かたむき（ランバート）× 影（光の向きへたどって、じゃまがあるか）
lightUp :: Vec -> Norms -> L3 -> Vec
lightUp hs gs l@(lx, ly, lz) = U.generate (nS * nS) one
  where
    hl = let v = hypot lx ly in if v == 0 then 1e-6 else v
    dx = lx / hl * 1.5
    dy = ly / hl * 1.5
    rise = lz / hl * 1.5
    wrapN v = let q = v `rem` nS in if q < 0 then q + nS else q
    one o
      | d <= 0 = 0
      | otherwise = d * clampv (march 1 (i2d i + 0.5) (i2d j + 0.5) (U.unsafeIndex hs o + 0.3) 1) 0 1
      where
        (j, i) = o `quotRem` nS
        d = let (a, b, c) = U.unsafeIndex gs o in a * lx + b * ly + c * lz
    march :: Int -> Double -> Double -> Double -> Double -> Double
    march !k !x0 !y0 !z0 !f
      | k > 20 || z > 14 = f
      | q > 0 = 0
      | otherwise = march (k + 1) x y z (min f (0.35 - q / (0.12 * i2d k + 0.6)))
      where { x = x0 + dx; y = y0 + dy; z = z0 + rise; q = U.unsafeIndex hs (wrapN (truncate y) * nS + wrapN (truncate x)) - z }

-- ぼかし 1 回分：はしの重みが a の「平らな窓」。分散がちょうど σ²/3 になる r と a
boxOf :: Double -> (Int, Double, Double)
boxOf s = (r, a, 2 * q + 1 + 2 * a)
  where { v = s * s / 3; r = floorI ((sqrt (12 * v + 1) - 1) / 2); q = i2d r; a = (2 * q + 1) * (v - q * (q + 1) / 3) / (2 * ((q + 1) * (q + 1) - v)) }

-- はしがつながった板を、幅 σ [画素] でぼかす（平らな窓を、横に 3 回・たてに 3 回）
blurOf :: Double -> Vec -> Vec
blurOf s src = runST $ do
  p0 <- U.thaw src
  q0 <- M.new (nS * nS)
  e <- M.new (nS + 2 * rr + 1)
  let pass k p q
        | k >= (6 :: Int) = pure p
        | otherwise = do
            let (st, ro) = if k < 3 then (1, nS) else (nS, 1)
            forM_ [0 .. nS - 1] $ \l -> line st (l * ro) p q
            pass (k + 1) q p
      line !st !b p q = do                    -- 1 列を取り出し、両はしにつながりの分を足して、足し算の窓をすべらせる
        let fill i = when (i < nS + 2 * rr) (M.unsafeRead p (b + ((i - rr + 4 * nS) `rem` nS) * st) >>= M.unsafeWrite e i >> fill (i + 1))
            first i !c | i > 2 * r + 1 = pure c
                       | otherwise = M.unsafeRead e i >>= \v -> first (i + 1) (c + v)
            slide i !c = when (i < nS) $ do
              x <- M.unsafeRead e i
              y <- M.unsafeRead e (i + 2 * rr)
              n <- M.unsafeRead e (i + 1)
              M.unsafeWrite q (b + i * st) ((c + a * (x + y)) / z)
              slide (i + 1) (c + y - n)
        fill 0
        first 1 0 >>= slide 0
  pass 0 p0 q0 >>= U.unsafeFreeze
  where
    (r, a, z) = boxOf s
    rr = r + 1

glowOf :: Vec -> Double -> Double -> Vec
glowOf e s t = U.zipWith (\v b -> (1 - t) * v + t * b) e (blurOf (max 0.05 s) e)

contrastOf :: Vec -> Double                   -- 明暗の差：ばらつき ÷ 平均
contrastOf a = sqrt (varV a) / meanV a

paintOne :: Int -> Double -> [Double] -> Double -> Vec -> Int -> (Picture, Glow)   -- k 番目の材料
paintOne sel mul tra az lit k = (pic, (g1, g2, g3))
  where
    m = at' stuffs k (Stuff "" (0, 0, 0) (0, 0, 0) 0 0)
    (s1, s2, s3) = sSig m
    (c1, c2, c3) = sCol m
    px = i2d nS / mmS * (if k == sel then mul else 1)
    one s = glowOf lit (s * px) (at' tra k 0)
    !g1 = one s1
    !g2 = if s2 == s1 then g1 else one s2
    !g3 = if s3 == s1 then g1 else one s3
    hv = halfVec (lightAt az 0.42)
    cut = specCut 60
    !pic = unitImg nS nS (\i j -> let { o = j * nS + i; s = if U.unsafeIndex lit o > 0 then sGloss m * specFast cut (U.unsafeIndex slopes o) hv 60 else 0; f c g = c * (0.05 + 1.75 * U.unsafeIndex g o) + s }
                                  in lightPix (f c1 g1) (f c2 g2) (f c3 g3))

main :: IO ()
main = runSketch (sketch "108-02 Translucency" start02)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep  = \env dt w -> pure (step env (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

-- 光をあててから 3 つの材料をぼかす計算は、3 フレームに分ける（そろったら、まとめて画面に出す）
step :: Env -> Double -> World -> World
step env dt w0 = fst one `seq` (if wTurn w2 == 2 then w2 { wTurn = 0, wNew = [], wLit = lit, wPics = done } else w2 { wTurn = wTurn w2 + 1, wNew = done, wLitN = lit })
  where
    c = wClock w0 + dt
    w1 = if cAuto (wCom w0) then w0 { wClock = c, wAz = wAz w0 + dt * 0.4, wSel = floorI (c / 6) `mod` 3, wMul = 1 } else w0
    w2 | envDown env = let (mx, my) = mousePos env in w1 { wAz = atan2 (my - f2d (envH env) * 0.4) (mx - f2d (envW env) / 2) }
       | otherwise = w1
    lit = if wTurn w2 == 0 then lightUp heights slopes (lightAt (wAz w2) 0.42) else wLitN w2
    !one = paintOne (wSel w2) (wMul w2) (wTra w2) (wAz w2) lit (wTurn w2)
    done = wNew w2 ++ [one]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Translucency: soft shadows look as if light goes inside"
      ("1-3: choose (" ++ name sel ++ ")   left/right: spread x" ++ fmtN (wMul w) 2 ++ "   up/down: translucency " ++ fmtN (at' (wTra w) sel 0) 2 ++ "   press the mouse: light   A: auto   R: restart   S: save")
  , Pictures (zipWith tile [0 ..] (wPics w))
  , plotAxes g "brightness: gray = light in, lines = light out (R, G, B)" "place on the dashed line [mm]" [0, 10, 20, 30, 40] [0, 0.5, 1]
  , fillArea (colA 70 slateC) [ (gX g x, gY g v, gy g + gh g) | (x, v) <- zip xs (cut (wLit w)) ]
  , Pictures [ drawCurve g c 2.5 (zip xs (cut v)) | (c, v) <- [((196, 70, 50), g1), ((70, 140, 84), g2), ((52, 104, 178), g3)] ]
  , txt 14 inkC tx (gyy + 8) ("contrast " ++ fmtN (contrastOf (wLit w)) 2 ++ " -> " ++ fmtN (contrastOf g2) 2)
  , txt 14 inkC tx (gyy + 34) ("mean " ++ fmtN (meanV (wLit w)) 3 ++ " -> " ++ fmtN (meanV g2) 3 ++ " (the same)")
  , para tx (gyy + 66) tw dimC "Light is not lost, it only spreads sideways. The mean stays, the contrast falls. If the spread differs by colour, the shadow edges get a tint (red goes far in a candle)."
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    sel = wSel w
    name k = maybe "" sName (V.fromList stuffs V.!? k)
    (g1, g2, g3) = at' (map snd (wPics w)) sel (U.empty, U.empty, U.empty)
    sz = min ((envW env - 116) / 3) (envH env - 410)
    gap = (envW env - 60 - 3 * sz) / 2
    y0 = 100
    ly = y0 + sz * 0.36
    tile :: Int -> (Picture, Glow) -> Picture
    tile k (p, (_, q2, _)) = Pictures
      [ placeImg x y0 sz sz p
      , if k == sel then Pictures [Color (col deepC) (frameTL 4 (x - 2) (y0 - 2) (sz + 4) (sz + 4)), Color (colA 170 deepC) (dashLine 1.5 (x, ly) (x + sz, ly))] else Blank
      , txt 16 (if k == sel then inkC else dimC) x (y0 + sz + 24) (show (k + 1) ++ " " ++ name k)
      , txtR 14 terraC (x + sz) (y0 + sz + 24) ("contrast " ++ fmtN (contrastOf q2) 2)
      , txt 14 dimC x (y0 + sz + 45) (let (a, b, c) = maybe (0, 0, 0) sSig (V.fromList stuffs V.!? k) in if a == c then "spread: all colours " ++ plainN a ++ " mm" else "spread R " ++ plainN a ++ "  G " ++ plainN b ++ "  B " ++ plainN c ++ " mm") ]
      where x = 30 + i2f k * (sz + gap)
    gyy = y0 + sz + 84
    g = G 60 gyy (envW env * 0.56) (envH env - gyy - 70) 0 mmS 0 1.05
    row = jsRound (i2d nS * 0.36) * nS
    cut v = U.toList (U.take nS (U.drop row v))
    xs = [ (i2d i + 0.5) * mmS / i2d nS | i <- [0 .. nS - 1] ]
    tx = gx g + gw g + 40
    tw = envW env - tx - 30

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w)
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "translucency" env k wCom (\c q -> q { wCom = c }) (const start02) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    tr f = hand w { wTra = forceList [ if i == wSel w then f v else v | (i, v) <- zip [0 ..] (wTra w) ] }
    key k = case k of
      KC c | c >= '1' && c <= '3' -> hand w { wSel = fromEnum c - fromEnum '1' }
      KL -> hand w { wMul = max 0.1 (wMul w - 0.1) }
      KR -> hand w { wMul = min 2.5 (wMul w + 0.1) }
      KU -> tr (\v -> min 1 (v + 0.05))
      KD -> tr (\v -> max 0 (v - 0.05))
      _ -> w

-- ---------- やってみよう ----------
-- 1. 3 の石をえらんで、↑ と → を押していこう。石はいつ、石でなくなる？
-- 2. ろうそくのにじむ長さを 0.1 倍にすると、同じ色なのに、何に見える？　プラスチック？　紙？
-- 3. 影のふちの色を見よう。赤・緑・青の 3 本の線は、どこでいちばんはなれる？
-- 4. ★ stuffs の数字を変えて、牛乳・大理石・ほお を作ってみよう（色も変える）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("あたった光は 0 以上で、影の画素も明るい画素もある", U.all (>= 0) e && U.length (U.filter (== 0) e) > 200 && U.length (U.filter (> 0.3) e) > 5000)
  , ("ぼかしても、明るさの平均は変わらない（はしがつながった板）", near (meanV a) (meanV e) 1e-9 && near (meanV b) (meanV e) 1e-9 && meanV e > 0.1)
  , ("広くぼかすほど、明暗の差がへる", contrastOf e > contrastOf a * 1.05 && contrastOf a > contrastOf b * 1.05)
  , ("1 点の光は、分散 σ² に広がる（3 つの σ）", and [ near (U.sum (U.imap (\o v -> v * sq (i2d (o `rem` nS - 80))) (blurOf s one)) / (s * s)) 1 1e-6 | s <- [1.3, 4, 9.5] ])
  , ("くっきりした影のふちは、10 % → 90 % が約 2.6σ の坂になる", near ((cross 0.9 - cross 0.1) / 6) 2.63 0.06)
  , ("すきとおり 0 なら、あたった光のまま", U.and (U.zipWith (\u v -> near u v 1e-9) (glowOf e 5 0) e))
  , ("すきとおりを上げるほど、明暗の差がへる", let ks = [ contrastOf (glowOf e 8 t) | t <- [0.2, 0.5, 0.9] ] in and (zipWith (>) ks (drop 1 ks))) ]
  where
    e = lightUp heights slopes (lightAt 2.6 0.42)
    a = blurOf 4 e
    b = blurOf 10 e
    one = U.replicate (nS * nS) 0 U.// [(80 * nS + 80, 1)]
    edge = blurOf 6 (U.generate (nS * nS) (\o -> let i = o `rem` nS in if i >= 40 && i < 120 then 1 else 0))
    cross q = headOr (0 / 0) [ i2d i - (ix edge i - q) / (ix edge i - ix edge (i - 1)) | i <- [10 .. 79], ix edge i >= q ]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

plainN :: Double -> String                    -- 0.5 や 2 のような短い数（うしろの 0 は書かない）
plainN = tickN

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

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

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

-- (横の値, たての値) の列を折れ線に（長いときは間引いて 700 点まで）
drawCurve :: G -> RGB -> Float -> [P2] -> Picture
drawCurve g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (k, (x, y)) <- zip [0 :: Int ..] ps, k `mod` stride == 0, isFin y ])
  where stride = max 1 (ceilI (i2d (length ps) / 700))

-- (x, 上の y, 下の y) の列の間をぬる（へこんだ形でも正しく出るように、たての帯に分ける）
fillArea :: Color -> [(Float, Float, Float)] -> Picture
fillArea c ps = Color c (Pictures [ Polygon [(x0, a0), (x1, a1), (x1, b1), (x0, b0)] | ((x0, a0, b0), (x1, a1, b1)) <- zip ps (drop 1 ps) ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

mousePos :: Env -> (Double, Double)           -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (f2d (mx + envW env / 2), f2d (envH env / 2 - my))

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
