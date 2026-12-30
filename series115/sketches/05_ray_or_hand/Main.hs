-- ============================================
-- 05 光線でさすか、手でつかむか ─ 遠くの花を選ぶ 2 つの方法。
-- 光線：手首の角度の小さなふるえが、距離に比例して大きなずれになる（ずれ = 距離 × tan(角度)）。近くなら正確、遠いと小さなものに当てにくい。
-- のびる手：手を少しのばすまでは本物と同じ、その先は 2 乗でのびる（ゴーゴー型の写し方）。遠くに届くが、のびた分だけ、手のふるえも大きくなる。
-- 届く距離 = r（r ≦ D）、r + k·(r − D)²（r ＞ D）。つなぎ目で、値も傾きもつながっている。
-- 1 光線　2 のびる手　← → 的の距離　↑↓ ふるえ　N 別の試行　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

armL, bendD, bendK, halfW, degS, mmS :: Double
armL = 0.7                                    -- ★ うでの長さ [m]（この教材で決めた数）
bendD = 0.45                                  -- ★ のび始める距離 [m]
bendK = 90                                    -- ★ のび方 [1/m]
halfW = 0.12                                  -- ★ 的（花）の半分の幅 [m]
degS = 0.8                                    -- ★ 手首のふるえ [度]：標準偏差（この教材で決めた数）
mmS = 2                                       -- ★ 手の前後のふるえ [mm]：標準偏差（この教材で決めた数）

fars :: [Double]
fars = [0.4, 1, 2, 3, 4, 5, 6]

data Way = Ray | Reach deriving (Eq, Show)

reachOf, slopeOf, backOf :: Double -> Double
reachOf r = if r <= bendD then r else r + bendK * (r - bendD) * (r - bendD)     -- 本物の手の距離 → のびた手の距離
slopeOf r = if r <= bendD then 1 else 1 + 2 * bendK * (r - bendD)               -- 手を 1 mm 動かすと、のびた手は何 mm 動くか
backOf v = if v <= bendD then v else bendD + (sqrt (1 + 4 * bendK * (v - bendD)) - 1) / (2 * bendK)   -- その逆：届かせたい距離 → 手の距離

spread :: Way -> Double -> Double -> Double   -- 的の所でのずれの標準偏差 [m]（d = 距離、q = ふるえの倍率）
spread Ray d q = d * tan (degS * q * pi / 180)
spread Reach d q = slopeOf (backOf d) * mmS * q / 1000

erf :: Double -> Double                       -- 誤差関数（近似。誤差 2e−7 以下）
erf x = if x >= 0 then y else -y
  where t = 1 / (1 + 0.3275911 * abs x)
        y = 1 - ((((1.061405429 * t - 1.453152027) * t + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * exp (-x * x)

hitRate :: Way -> Double -> Double -> Double  -- 当たる割合：ずれが、花の半分の幅より小さい
hitRate way d q = let s = spread way d q in if s <= 0 then 1 else erf (halfW / (sqrt 2 * s))

trialsOf :: Int -> Double -> Int -> [[Double]] -- 合成の試行：ふるえを 1 回ずつ引いて、当たったかを数える
trialsOf sd q n = withSeed (5000 + sd) (mapM (\way -> mapM (one way) fars) [Ray, Reach])
  where
    one way d = do
      zs <- randnVec n
      let miss z = case way of
            Ray -> d * tan (degS * q * z * pi / 180)
            Reach -> reachOf (backOf d + mmS * q * z / 1000) - d
      pure $! i2d (U.length (U.filter (\z -> abs (miss z) <= halfW) zs)) / i2d n

data World = World { way :: !Way, dist, shake, tm, clock :: !Double, seed :: !Int, jit :: !(U.Vector Double), res :: ![[Double]], auto :: !Bool }   -- jit：ふるえの列、res：合成の試行の結果

start05 :: World
start05 = begin05 (World Ray 3 1 0 0 1 U.empty [] True)

begin05 :: World -> World
begin05 w = w { res = trialsOf (seed w) (shake w) 200, jit = withSeed (50 + seed w) (randnVec 240) }

main :: IO ()
main = runSketch (sketch "115-05 Point with a ray, or grab by hand" start05)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | auto w = w { clock = c0, way = if (c `div` 5) `mod` 2 == 0 then Ray else Reach, dist = at' [0.4, 1, 2, 4, 6] (c `mod` 5) 1 }
  | otherwise = w
  where w = w0 { tm = tm w0 + dt }
        c0 = clock w0 + dt
        c = floorI (c0 / 3.5)

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case keyOf ev of
  Ch 's' -> saveSvg "ray_or_hand" env (scene env w) >> pure w
  Ch 'a' -> pure w { auto = not (auto w) }
  Ch 'r' -> pure start05
  Ch '1' -> pure m { way = Ray }
  Ch '2' -> pure m { way = Reach }
  ArrL -> pure m { dist = at' fars (max 0 (i - 1)) 1 }
  ArrR -> pure m { dist = at' fars (min (length fars - 1) (i + 1)) 1 }
  ArrU -> pure (begin05 m { shake = min 3 (i2d (jsRound (shake w * 10 + 2)) / 10) })
  ArrD -> pure (begin05 m { shake = max 0.2 (i2d (jsRound (shake w * 10 - 2)) / 10) })
  Ch 'n' -> pure (begin05 m { seed = seed w + 1 })
  _ -> pure w
  where m = w { auto = False }
        i = argMin [ abs (d - dist w) | d <- fars ]

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "Point with a ray, or grab by hand" ("1 ray   2 long arm   LEFT RIGHT distance   UP DOWN tremor x " ++ fmtN (shake wd) 1 ++ "   N other trials   A auto   R restart   S save")
  , clipBox x y w h 16 ([glassHouse x y w h 0.72] ++ concatMap stand fars ++ [stander (ox - 40) fy (h * 0.72) terra (St 1 True False (Just (hx - 48, hy + 4)))] ++ pointer)
  , frameP x y w h
  , tag (x + 14) (y + 12) 520 ink ((if way wd == Ray then "Ray" else "Long arm") ++ "   " ++ fmtN (dist wd) 1 ++ " m away   spread (SD) " ++ fmtN (sp * 100) 1 ++ " cm   hit rate " ++ fmtN (hitRate (way wd) (dist wd) (shake wd) * 100) 0 ++ " %") ]
  -- ---- 下の 3 つの図
  ++ [ plotAxes g1 "distance to the target [m]" "spread at the target [cm]" [0, 2, 4, 6] [0, 10, 20] ]
  ++ [ drawCurve g1 (cl k) (wt k) [ (d, spread k d (shake wd) * 100) | d <- ds ] | k <- [Ray, Reach] ]
  ++ [ dotA 255 ink (gX g1 (dist wd)) (gY g1 (sp * 100)) 11, say "ray" (gx g1 + gw g1 - 10) (gy g1 + 19) badc 14 R, say "long arm" (gx g1 + gw g1 - 10) (gy g1 + 38) dusk 14 R
     , plotAxes g2 "distance to the target [m]" "hit rate (line: formula, dots: 200 trials)" [0, 2, 4, 6] [0, 0.5, 1] ]
  ++ [ Pictures (drawCurve g2 (cl k) (wt k) [ (d, hitRate k d (shake wd)) | d <- ds ] : [ dotA 255 (cl k) (gX g2 d) (gY g2 v) 8 | (d, v) <- zip fars rs ]) | (k, rs) <- zip [Ray, Reach] (res wd) ]
  ++ [ plotAxes g3 "real hand, distance [m]" "long hand, distance [m]" [0, 0.45, 0.7] [0, 2, 4, 6], drawCurve g3 dusk 4 [ (r, reachOf r) | r <- hs ], drawCurve g3 dimc 1.5 [ (r, r) | r <- hs ]
     , dashSeg 255 1.5 glass (gX g3 bendD) (gy g3) (gX g3 bendD) (gy g3 + gh g3), dotA 255 ink (gX g3 (backOf (dist wd))) (gY g3 (dist wd)) 11, say "stretches from here" (gX g3 bendD - 6) (gy g3 + 19) glass 14 R
     , autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h) = (40, 88, envW env - 80, (envH env - 130) * 0.5)
    m = (w - 170) / 6.4                       -- 1 m が何ピクセルか
    ox = x + 90
    fy = y + h * 0.9
    hy = fy - h * 0.46
    px d = ox + 26 + d2f d * m
    u = tm wd * 9
    fr = u - i2d (floorI u)
    jitAt i = fromMaybe 0 (jit wd U.!? (i `mod` 240))
    z = jitAt (floorI u) * (1 - fr) + jitAt (floorI u + 1) * fr      -- いまのふるえ（標準偏差の何倍か）
    hr = if way wd == Ray then 0.35 else backOf (dist wd)
    hx = px 0 + 40 + d2f hr * 40
    sp = spread (way wd) (dist wd) (shake wd)
    stand d =
      let on = abs (d - dist wd) < 0.01
          sx = px d
      in [ boxA 255 (82, 58, 66) (sx - 4) (hy + 30) 8 (fy - hy - 30), roundA 255 (if on then glass else (120, 86, 80)) 3 (sx - 24) (hy + 26) 48 7 ]
         ++ [ softDot sx hy 62 glass 0.75 | on ] ++ [ potPlant sx (hy + 27) 62 2 0, say (fmtN d 1 ++ " m") sx (fy + 16) ink 14 C ]
    pointer
      | way wd == Ray =
          let a = degS * shake wd * pi / 180 * z
              len = px 6.5 - p0
              q = d2f (tan (degS * shake wd * pi / 90)) * m * 6.5
              ty = hy + d2f (dist wd * tan a) * m
          in [ polyA 60 badc [(p0, hy), (p0 + len, hy - q), (p0 + len, hy + q)], seg 255 2.5 badc p0 hy (px (dist wd)) ty, dotA 255 ink (px (dist wd)) ty 9, say "spread (+-2 SD)" (px 5.02) (hy - 60 - q * 0.4) badc 14 L ]
      | otherwise =
          let gx' = px (reachOf (backOf (dist wd) + mmS * shake wd * z / 1000))
              s2 = d2f (2 * spread Reach (dist wd) (shake wd)) * m
          in [ dashSeg 200 3 dusk p0 hy (gx' - 16) hy, roundA 70 dusk 10 (px (dist wd) - s2) (hy - 42) (2 * s2) 84, handIcon gx' hy 44 (pi / 2) dusk 0.3 ]
      where p0 = hx - 40
    gy0 = y + h + 52
    ghh = envH env - gy0 - 78
    gww = (w - 200) / 3
    g1 = G (x + 44) gy0 gww ghh 0 6.5 0 20
    g2 = G (gx g1 + gww + 70) gy0 gww ghh 0 6.5 0 1
    g3 = G (gx g2 + gww + 70) gy0 gww ghh 0 armL 0 6.5
    ds = takeWhile (<= 6.41) (iterate (+ 0.1) 0.2)
    hs = [ i2d i / 100 | i <- [0 .. 70 :: Int] ]
    cl k = if k == Ray then badc else dusk
    wt k = if k == way wd then 4 else 2

-- ---------- やってみよう ----------
-- 1. 1（光線）で距離を 2 倍にすると、ずれは何倍になる？ 2（のびる手）ではどう？
-- 2. ↑ でふるえを大きくしよう。どちらの方法が先に当たらなくなる？ 距離によって答えは変わる？
-- 3. 右の図の「stretches from here」の手前では、手の動きはそのまま。なぜ、近くはのばさないほうがよい？
-- 4. ★ bendK を小さくすると、ずれは減る。そのかわり、いちばん遠くはどこまで届く？
-- 5. 光線のふるえをならすには？（ならすと、少し遅れる → 入力のしくみの回）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("光線のずれは、距離に比例する（2 倍の距離で 2 倍）", and [ near (spread Ray (2 * d) 1 / spread Ray d 1) 2 1e-9 | d <- [0.5, 1, 3] ])
  , ("のびる手：つなぎ目で、値も傾きもつながる", near (reachOf (bendD + 1e-7)) (reachOf bendD) 1e-6 && near (slopeOf (bendD + 1e-7)) (slopeOf bendD) 1e-4 && near ((reachOf (bendD + 1e-5) - reachOf (bendD - 1e-5)) / 2e-5) 1 1e-2)
  , ("のび始めるまでは、本物の手と同じ", and [ reachOf r == r && slopeOf r == 1 | r <- [0, 0.1, 0.3, 0.45] ])
  , ("手をのばすほど、のびた手も必ず遠くへ。逆の写し方でもとにもどる", and (zipWith (\a b -> reachOf b > reachOf a) rs (drop 1 rs)) && and [ near (backOf (reachOf r)) r 1e-9 | r <- rs ] && reachOf armL > 6)
  , ("傾きの式は、少し動かしてはかった傾きと合う", and [ near ((reachOf (r + 1e-5) - reachOf (r - 1e-5)) / 2e-5) (slopeOf r) 1e-5 | r <- [0.2, 0.5, 0.65] ])
  , ("合成の 4000 回の当たる割合は、式と 4 % 以内で合う", and [ near v (hitRate k d 1) 0.04 | (k, row) <- zip [Ray, Reach] (trialsOf 9 1 4000), (d, v) <- zip fars row ] && hitRate Ray 6 3 < 0.7)
  , ("ふるえが 0 に近ければ必ず当たり、ふるえが大きいほど当たりにくい", and [ near (hitRate k 4 1e-6) 1 1e-6 && hitRate k 5 1 > hitRate k 5 2 | k <- [Ray, Reach] ]) ]
  where rs = whileLt 0.01 0.7 0.01

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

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

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
-- ---- 絵の道具：温室・鉢植え・人・手
glassHouse :: Float -> Float -> Float -> Float -> Float -> Picture       -- 夕空、遠くの木、温室の骨組み、床（fl = 床の高さ 0〜1）
glassHouse x y w h fl = Pictures (
  [ gradBox x y w (gy - y) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.72) (y + h * fl * 0.72) (h * 0.5) (255, 220, 150) 0.75 ]
  ++ [ under c gy [ (x + w * u, gy - h * d2f (0.2 - 0.055 * q + 0.05 * sin (v * (6 + 5 * q) + q * 2) + 0.02 * sin (v * 41 + q))) | i <- [0 .. 50 :: Int], let { u = i2f i / 50; v = f2d u } ]
     | (q, c) <- [(0, (150, 112, 134)), (1, (104, 92, 104)), (2, (70, 82, 74))] ]
  ++ [ houseBars x y w h fl ]
  ++ [ seg 60 1 (255, 236, 190) (bar i + 3) y (bar i + 3) gy | i <- [0 .. 6] ]
  ++ [ gradBox x gy w (y + h - gy) (142, 92, 78) (82, 58, 72) ]
  ++ [ seg 90 1.5 (60, 44, 60) x yy (x + w) yy | i <- [1 .. 5], let yy = gy + (y + h - gy) * i * i / 36 ]
  ++ [ seg 90 1.5 (60, 44, 60) (x + w / 2 + i * w * 0.07) gy (x + w / 2 + i * w * 0.2) (y + h) | i <- [-8 .. 8] ])
  where gy = y + h * fl
        bar i = x + w * i / 6

houseBars :: Float -> Float -> Float -> Float -> Float -> Picture        -- 温室の骨組みだけ
houseBars x y w h fl = Pictures (seg 255 3 c x (y + h * fl * 0.42) (x + w) (y + h * fl * 0.42) : [ seg 255 4 c (x + w * i / 6) y (x + w * i / 6) (y + h * fl) | i <- [0 .. 6] ])
  where c = (66, 54, 74)

potPlant :: Float -> Float -> Float -> Int -> Double -> Picture          -- 鉢植え。(x, y) = 鉢の底のまん中、s = 高さ。kind 0 = 広い葉、1 = 細い葉、2 = 花
potPlant x y s kind sway = Pictures (ell 70 (20, 14, 30) x y (pw * 1.3) (s * 0.07) : concatMap leaf [0 .. 6]
  ++ [ polyA 255 terra [(x - pw / 2, ty), (x + pw / 2, ty), (x + pw * 0.36, y), (x - pw * 0.36, y)]
     , roundA 255 (mixCol terra (255, 220, 180) 0.25) (s * 0.015) (x - pw * 0.56) (ty - s * 0.03) (pw * 1.12) (s * 0.075)
     , polyA 60 (90, 40, 40) [(x + pw * 0.1, ty + s * 0.045), (x + pw / 2, ty + s * 0.045), (x + pw * 0.36, y), (x + pw * 0.12, y)] ])
  where
    pw = s * 0.36
    ty = y - s * 0.3
    leaf i =
      let u = (i2d i - 3) / 3
          a = u * 0.95 + sway * (1 - 0.4 * abs u)
          len = s * d2f (0.68 - 0.16 * abs u + 0.05 * sin (i2d i * 2.7))
          (tx, tt) = (x + d2f (sin a) * len, ty - d2f (cos a) * len)
          c = mixCol moss (if odd (i :: Int) then (92, 140, 96) else (196, 206, 116)) 0.4
      in [ lineP (max 1.5 (s * 0.014)) (mixCol moss (40, 60, 50) 0.4) (bez (if s < 100 then 5 else 9) (x, ty) (x, ty - len * 0.3) (x + d2f (sin (a * 0.4)) * len * 0.55, ty - len * 0.55) (tx, tt))
         , turnAt tx tt a [ if kind == 1 then ell 255 c 0 (s * 0.1) (s * 0.055) (s * 0.36) else ell 255 c 0 (s * 0.05) (s * 0.15) (s * 0.25) ] ]
         ++ (if kind == 2 then flower tx tt s (if odd i then glass else terra) else [])

flower :: Float -> Float -> Float -> RGB -> [Picture]                    -- 5 枚の花びら
flower x y s c = [ dotA 255 c (x + d2f (cos (k * 1.257)) * s * 0.04) (y + d2f (sin (k * 1.257)) * s * 0.04) (s * 0.055) | k <- [0 .. 4] ] ++ [ dotA 255 (255, 246, 214) x y (s * 0.04) ]
data St = St { sDir :: !Float, sGear, sSeat :: !Bool, sHand :: !(Maybe (Float, Float)) }     -- 向き（1 右、−1 左）、頭の表示、車いす、手の位置

stander :: Float -> Float -> Float -> RGB -> St -> Picture               -- 横から見た人（顔は描かない）。(x, y) = 足もと、s = 身長
stander x y s c o = Pictures (ell 80 (10, 8, 20) x y (s * 0.34) (s * 0.05)
  : (if sSeat o then [ ringAt 255 (s * 0.022) dimc x (y - s * 0.2) (s * 0.4), seg 255 (s * 0.022) dimc (x - s * 0.14) (y - s * 0.42) (x + s * 0.14) (y - s * 0.42), capSeg 255 (s * 0.09) dk (x - s * 0.05) (y - s * 0.42) (x + s * 0.1) (y - s * 0.38) ]
     else [ capSeg 255 (s * 0.075) dk (x + q * s * 0.04) (y - s * 0.46) (x + q * s * 0.05) (y - s * 0.04) | q <- [-1, 1] ])
  ++ [ roundA 255 c (s * 0.08) (x - s * 0.1) (top + s * 0.17) (s * 0.2) (s * 0.37) ]
  ++ maybe [] (\(hx, hy) -> [ capSeg 255 (s * 0.055) (mixCol c ink 0.18) (x + d * s * 0.05) (top + s * 0.23) hx hy, dotA 255 (mixCol c ink 0.5) hx hy (s * 0.07) ]) (sHand o)
  ++ dotA 255 (mixCol c ink 0.45) x (top + hr) (hr * 2) : [ roundA 255 ink (hr * 0.3) (x + (if d > 0 then hr * 0.2 else -hr * 1.3)) (top + hr * 0.55) (hr * 1.1) (hr * 0.85) | sGear o ])
  where
    d = sDir o
    dk = mixCol c night 0.35
    top = y - s
    hr = s * 0.075
handIcon :: Float -> Float -> Float -> Double -> RGB -> Float -> Picture -- 手（指は上向き、a だけ回す）。grab = にぎり具合 0〜1
handIcon x y s a c grab = turnAt x y a (map (part (s * 0.19) (mixCol c night 0.35)) lns ++ map (part (s * 0.15) c) lns ++ [ roundA 255 c (s * 0.2) (-s * 0.35) (-s * 0.2) (s * 0.7) (s * 0.56) ])
  where
    len = 1 - 0.6 * grab
    lns = ((-s * 0.26, s * 0.1), (-s * (0.32 + 0.2 * len), -s * 0.12)) : [ ((q * s * 0.17, -s * 0.12), (q * s * (0.17 + 0.05 * len), -s * (0.2 + len * (0.42 - 0.05 * abs (q + 0.2))))) | i <- [0 .. 3], let q = i - 1.5 ]
    part wt k ((x1, y1), (x2, y2)) = capSeg 255 wt k x1 y1 x2 y2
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
