-- ============================================
-- 01 どこを見ている？ ─ 上から見た机。ロボットは、相手の首の向きと黒目の向きをはかり（どちらも少しずれる）、見ている物を当てる。
-- この教材で決めた模型：遠くへ目を向けるとき、向きの 60 % を首が、40 % を目が受けもつ。はかった首 = 0.6θ + ずれ、目 = 0.4θ + ずれ（ずれは正規分布）。
-- 2 つを、たしかさに合わせてまぜると、足すだけより、かならず同じかよくなる。首しか見えないときは、もっと広がる。同じ向きに重なった物は、角度だけでは分けられない。
-- ← → ずれの大きさ　↑↓ 物の数　E 目が見えない・見える　N 並べ直す　物をクリック：見る物　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

headPart, spanDeg, rad :: Double
headPart = 0.6                                -- ★ 首が受けもつ割合（残りは目）
spanDeg = 60                                  -- 物を置く向きの範囲（度。正面から左右に）
rad = pi / 180

data Item = Item { deg, far :: !Double, kind, tint :: !Int }    -- 向き（度）、遠さ、形、色

-- ---- 物を置く：近すぎる 2 つは、置き直す
place :: Int -> Int -> [Item]
place s n = withSeed (s * 131 + n) (go (0 :: Int) [])
  where
    go k out
      | k >= 400 || length out >= n = pure out
      | otherwise = do
          q <- Item <$> rndRange (-spanDeg) spanDeg <*> rndRange 0.42 1 <*> rndInt 4 <*> rndInt 4
          go (k + 1) (if all (\o -> apart o q > 0.15) out then out ++ [q] else out)
    apart o q = sqrt ((px o - px q) ^ (2 :: Int) + (py o - py q) ^ (2 :: Int))
    px o = far o * sin (deg o * rad)
    py o = far o * cos (deg o * rad)

data Seen = Seen { hd, ey :: !Double }        -- はかった首と目
data Guess = Guess { gd, sd :: !Double }      -- 向きの見当（まん中と広がり）

look1 :: Double -> Double -> Rand Seen        -- 首と目を 1 回はかる（目のずれは首の 0.7 倍）
look1 d err = do { a <- randn; b <- randn; pure (Seen (headPart * d + err * a) ((1 - headPart) * d + err * 0.7 * b)) }

mixture :: Seen -> Double -> Bool -> Guess    -- はかった 2 つから、向きの見当を作る
mixture m err eyes = Guess ((a * (hd m / err) + b * (ey m / (0.7 * err))) / w) (1 / sqrt w)
  where { a = headPart / err; b = if eyes then (1 - headPart) / (0.7 * err) else 0; w = a * a + b * b }

posterior :: [Double] -> Guess -> [Double]    -- 物（向きの列）ごとの確率
posterior ds g = map (/ t) p
  where { e = [ negate ((d - gd g) ^ (2 :: Int)) / (2 * sd g * sd g) | d <- ds ]; top = maxOf e; p = map (\v -> exp (v - top)) e; t = sumOf p }

accuracy :: Int -> Int -> Double -> Bool -> Int -> Double       -- くじで、いちばんありそうな物が当たる割合
accuracy s n err eyes tries = i2d (withSeed 991 (go 0 0)) / i2d tries
  where
    ds = map deg (place s n)
    m = max 1 (length ds)
    dv = V.fromList ds
    go i !ok | i >= tries = pure (ok :: Int)
             | otherwise = do { let { k = i `mod` m }; q <- look1 (fromMaybe 0 (dv V.!? k)) err; go (i + 1) (if argMax (posterior ds (mixture q err eyes)) == k then ok + 1 else ok) }

data World = World { err0 :: !Double, count, seed, aim :: !Int, eyes0 :: !Bool, items :: ![Item], seen :: !Seen, post, logs :: ![Double]
                   , clock, gaze :: !Double, tabE :: ![(Double, Double, Double)], tabN :: ![(Double, Double)], rng :: !Rng, auto :: !Bool }

start01 :: World
start01 = fresh (World 6 7 3 2 True [] (Seen 0 0) [] [] 0 0 [] [] (rngOf 121) True)

fresh, glance, redo :: World -> World
fresh w = glance (clearT w { items = place (seed w) (count w), aim = aim w `mod` count w })
redo = glance . clearT
glance w = w { clock = 0, seen = m, post = p, logs = take 200 ((if argMax p == aim w then 1 else 0) : logs w), rng = g }
  where { (m, g) = runRand (look1 (aimDeg w) (err0 w)) (rng w); p = posterior (map deg (items w)) (mixture m (err0 w) (eyes0 w)) }

clearT :: World -> World
clearT w = w { logs = [], tabE = [], tabN = [] }

aimItem :: World -> Item
aimItem w = at' (items w) (aim w) (Item 0 0.5 0 0)

aimDeg :: World -> Double
aimDeg = deg . aimItem

main :: IO ()
main = runSketch (sketch "120-01 Where are you looking?" start01)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start01
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "gaze-cone" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\(mx, my) -> maybe w (\i -> glance w { aim = i, auto = False }) (listToMaybe [ i | (i, (x, y)) <- ixs (spots (deskAt env) w), sqrt ((mx - x) ^ (2 :: Int) + (my - y) ^ (2 :: Int)) < 30 ])) (clickOf env ev)) }

step :: Double -> World -> World
step dt w0 = table (if clock w1 > 2 then glance (if auto w1 then w1 { aim = (aim w1 + 1 + k) `mod` count w1, rng = g } else w1) else w1)
  where
    w1 = w0 { clock = clock w0 + dt, gaze = gaze w0 + (aimDeg w0 - gaze w0) * (1 - exp (-dt * 7)) }
    (k, g) = runRand (rndInt (count w1 - 1)) (rng w1)
    -- 右の 2 つのグラフは、1 コマに 1 点ずつ計算する
    table w | length (tabE w) < 9 = let { e = 2 + 2 * i2d (length (tabE w)); !a = accuracy (seed w) (count w) e True 700; !b = accuracy (seed w) (count w) e False 700 } in w { tabE = tabE w ++ [(e, a, b)] }
            | length (tabN w) < 6 = let { n = 2 + 2 * length (tabN w); !a = meanOf [ accuracy q n (err0 w) (eyes0 w) 240 | q <- [1 .. 6] ] } in w { tabN = tabN w ++ [(i2d n, a)] }
            | otherwise = w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start01
  ArrR -> redo m { err0 = clampv (err0 w + 1) 1 18 }
  ArrL -> redo m { err0 = clampv (err0 w - 1) 1 18 }
  ArrU -> fresh m { count = clampI (count w + 1) 2 12 }
  ArrD -> fresh m { count = clampI (count w - 1) 2 12 }
  Ch 'e' -> redo m { eyes0 = not (eyes0 w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  _ -> w
  where m = w { auto = False }

-- ---- 画面
deskAt :: Env -> Box
deskAt env = (30, 84, max 440 (envW env * 0.56), envH env - 124)

polar :: Box -> Double -> Float -> (Float, Float)               -- 向き（度）と遠さ（0〜1）→ 画面の場所
polar (x, y, w, h) d r = (x + w / 2 + r * big * d2f (sin (d * rad)), y + h - 84 - r * big * d2f (cos (d * rad)))
  where big = min (h - 170) (w * 0.5)

spots :: Box -> World -> [(Float, Float)]
spots b w = [ polar b (deg o) (d2f (far o)) | o <- items w ]

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Where are you looking?" "LEFT RIGHT error size   UP DOWN number of things   E hide / show the eyes   N rearrange   click a thing: look at it   A auto   R restart   S save"
  , desk (deskAt env) w, let wd = max 440 (envW env * 0.56) in board (wd + 46, 84, envW env - wd - 76, envH env - 124) w, autoBadge env (auto w), drawSelfTest env ]

desk :: Box -> World -> Picture
desk b@(x, y, w, h) st = Pictures (
  [ theaterF x y w h 0.02, fan (46 * on) (2 * sd g), fan (76 * on) (sd g), seg (255 * on) 3 mint ox oy (fst tip) (snd tip), dashSeg 190 2 spot ox oy lx ly ]
  ++ concat [ [ if v > 0.02 then softDot px py (26 + 34 * d2f v) mint (0.85 * v) else Blank, if i == aim st then ringAt 255 3 spot px py 50 else Blank, toy (kind o) px py 15 (at' [spot, rose, sora, (236, 226, 206)] (tint o) spot) ]
              ++ (if v > 0.04 then [ roundA 255 kami 10 (px - 23) (py + 26) 46 20, say (pc v) px (py + 41) ink 14 C ] else [])
            | (i, (o, ((px, py), p))) <- ixs (zip (items st) (zip (spots b st) (post st))), let v = p * f2d on ]
  ++ [ headTop ox oy 30 ((headPart * gaze st - 90) * rad) ((gaze st - 90) * rad) spot, if eyes0 st then Blank else turnAt ox oy ((headPart * gaze st - 90) * rad) [roundA 255 ink 9 8 (-27) 20 54]
     , sayFit "yellow: the thing really looked at   mint: robot's guess (dark part = 68 %)" (x + w / 2) (y + h - 16) kami 14 C (w - 110)
     , roundA (255 * on) (if ok then (206, 238, 224) else (250, 214, 206)) 16 (x + w - 190) (y + 46) 132 32, if on > 0.5 then say (if ok then "right" else "wrong") (x + w - 124) (y + 68) ink 16 C else Blank ])
  where
    (ox, oy) = polar b 0 0
    g = mixture (seen st) (err0 st) (eyes0 st)
    on = d2f (smooth01 ((clock st - 0.5) / 0.4))
    tip = polar b (gd g) 1.1
    (lx, ly) = polar b (gaze st) (d2f (far (aimItem st)))
    fan a s = fanA a mint (ox, oy) [ polar b (gd g + s * i2d i / 10) 1.1 | i <- [-10 .. 10 :: Int] ]
    ok = argMax (post st) == aim st

board :: Box -> World -> Picture
board (x, y, w, h) st = Pictures (
  [ sheet x y w h "Measured directions and the guess"
  , row "head direction (takes 60 %)" (fmtN (hd (seen st)) 1 ++ " deg") 0, row "eye direction (takes 40 %)" (if eyes0 st then fmtN (ey (seen st)) 1 ++ " deg" else "hidden") 1
  , row "mixed guess" (fmtN (gd g) 1 ++ " +- " ++ fmtN (sd g) 1 ++ " deg") 2, row "true direction" (fmtN (aimDeg st) 1 ++ " deg") 3
  , plotAxes a "error size (deg)" "share correct (this layout)" [2, 6, 10, 14, 18] [0, 0.5, 1]
  , drawCurve a mintd 3 [ (e, p) | (e, p, _) <- tabE st ], drawCurve a rose 3 [ (e, q) | (e, _, q) <- tabE st ], seg 255 1.5 spotd (gX a (err0 st)) (gy a) (gX a (err0 st)) (gy a + gh a)
  , say "head and eyes" (gx a + 12) (gy a + gh a - 30) mintd 14 L, say "head only" (gx a + 12) (gy a + gh a - 12) rosed 14 L
  , plotAxes b "number of things" "share correct (mean of 6 layouts)" [2, 4, 6, 8, 10, 12] [0, 0.5, 1], drawCurve b mintd 3 (tabN st) ]
  ++ [ dotA 255 mintd (gX b n) (gY b v) 8 | (n, v) <- tabN st ]
  ++ [ say ("last " ++ show (length (logs st)) ++ " looks: " ++ pc (meanOf (logs st)) ++ " right   error " ++ fmtN (err0 st) 0 ++ " deg") (x + 16) (y + h - 14) ink 14 L ])
  where
    g = mixture (seen st) (err0 st) (eyes0 st)
    row nm v k = rowKV (x + 16) (x + w - 16) (y + 52 + k * 24) nm v ink
    ph = (h - 330) / 2
    a = G (x + 50) (y + 172) (w - 70) ph 2 18 0 1
    b = G (x + 50) (y + 172 + ph + 72) (w - 70) ph 2 12 0 1

-- ---------- やってみよう ----------
-- 1. E で目をかくすと、見当の扇はどれだけ広がる？　どの物どうしがまざる？
-- 2. 同じ向きに、手前と奥で重なった物を見つけよう。ずれを 1 度にしても、まだ迷う組は？
-- 3. ↑ で物をふやしたとき、当たる割合を 80 % にたもつには、ずれを何度まで小さくする？
-- 4. ★ headPart を 0.9 にすると（ほとんど首で見る）、目がかくれても困らなくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("物ごとの確率の合計は 1", and [ a | (a, _, _) <- rs ])
  , ("まぜた見当からの確率 = 首と目の確率を、物ごとに直接かけた答え", and [ b | (_, b, _) <- rs ])
  , ("まぜた見当の広がりは、足すだけ・首だけより大きくならない", and [ c | (_, _, c) <- rs ])
  , ("ずれが大きいほど、当たる割合は下がる", let acc = [ meanOf [ accuracy s 7 e True 500 | s <- [1 .. 4] ] | e <- [2, 5, 9, 14] ] in and (zipWith (\p q -> q < p - 0.03) acc (drop 1 acc)))
  , ("物がこみ合うほど、当たりにくい", meanOf [ accuracy s 11 6 True 300 | s <- [1 .. 6] ] < meanOf [ accuracy s 3 6 True 300 | s <- [1 .. 6] ] - 0.1)
  , ("見当のずれのばらつきは、計算した広がりと合う（平均は 0）", near (sqrt (meanOf (map (^ (2 :: Int)) errs))) sd5 (0.05 * sd5) && abs (meanOf errs) < 0.1 * sd5)
  , ("同じ向きの 2 つは、どんなに正確でも半々", near (at' (posterior [10, 10] (Guess 12 0.5)) 0 0) 0.5 1e-12)
  , ("並びを左右さかさまにすると、確率もさかさまになるだけ", and (zipWith (\p q -> near p q 1e-12) (posterior ds (Guess 9 6)) (posterior (map negate ds) (Guess (-9) 6)))) ]
  where
    ds = map deg (place 3 8)
    sd5 = sd (mixture (Seen 0 0) 5 True)
    (rs, errs) = withSeed 41 (do { a <- mapM one [0 .. 299 :: Int]; b <- replicateR 4000 (fmap (\m -> gd (mixture m 5 True) - 20) (look1 20 5)); pure (a, b) })
    one i = do
      err <- rndRange 1 15
      d0 <- rndRange (-60) 60
      m <- look1 d0 err
      let eyes = even i
          p = posterior ds (mixture m err eyes)
          q = [ exp (negate ((hd m - headPart * d) ^ (2 :: Int)) / (2 * err * err)) * (if eyes then exp (negate ((ey m - (1 - headPart) * d) ^ (2 :: Int)) / (2 * (0.7 * err) ^ (2 :: Int))) else 1) | d <- ds ]
          t = sumOf q
          both = sd (mixture m err True)
      pure (near (sumOf p) 1 1e-9, not (t > 1e-200) || and (zipWith (\u v -> near u (v / t) 1e-7) p q), both <= sqrt (err * err + 0.49 * err * err) + 1e-12 && both <= sd (mixture m err False))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
headTop :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture   -- 上から見た頭：鼻の向き = 首、黒目の向き = 目（角度は画面の向き）
headTop x y r headA eyeA c = Translate x y (Pictures (
  [ ell 60 (30, 10, 30) 2 4 (r * 3.1) (r * 2.2)
  , turnAt 0 0 headA [ roundA 255 (mixCol c ink 0.35) (r * 0.6) (-r * 0.75) (-r * 1.5) (r * 1.2) (r * 3), ell 255 c 0 0 (r * 2) (r * 2), triA 255 c (r * 0.88) (-r * 0.28) (r * 0.88) (r * 0.28) (r * 1.32) 0 ] ]
  ++ concat [ [ell 255 (255, 255, 255) ex ey (r * 0.62) (r * 0.62), ell 255 ink (ex + r * 0.15 * d2f (cos eyeA)) (ey + r * 0.15 * d2f (sin eyeA)) (r * 0.32) (r * 0.32)]
            | k <- [-1, 1], let { ca = d2f (cos headA); sa = d2f (sin headA); ex = r * 0.62 * ca - k * r * 0.45 * sa; ey = r * 0.62 * sa + k * r * 0.45 * ca } ]))
toy :: Int -> Float -> Float -> Float -> RGB -> Picture                    -- 小さな物：0 丸　1 四角　2 三角　3 星
toy kind x y r c = Pictures (case kind of
  0 -> [ ell 255 dk x y (r * 2 + sw) (r * 2 + sw), ell 255 c x y (r * 2 - sw) (r * 2 - sw) ]
  1 -> [ roundA 255 dk (r * 0.16) (x - r * 0.88 - sw / 2) (y - r * 0.88 - sw / 2) (r * 1.76 + sw) (r * 1.76 + sw), roundA 255 c (r * 0.1) (x - r * 0.88 + sw / 2) (y - r * 0.88 + sw / 2) (r * 1.76 - sw) (r * 1.76 - sw) ]
  2 -> let ps = [(x, y - r), (x + r, y + r * 0.8), (x - r, y + r * 0.8)] in [ polyA 255 c ps, edge ps ]
  _ -> let ps = [ (x + q * sin a, y - q * cos a) | i <- [0 .. 9 :: Int], let { q = if odd i then r * 0.48 else r * 1.08; a = i2f i * pi / 5 } ] in [ fanA 255 c (x, y) (ps ++ take 1 ps), edge ps ])
  where { dk = mixCol c ink 0.5; sw = max 1 (r * 0.1); edge ps = Color (col dk) (thickPath sw (ps ++ take 1 ps)) }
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
