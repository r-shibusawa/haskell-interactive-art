-- ============================================
-- 15 まわりの色の印象（📷 おまけ） ─ 景色の色を 5 色にまとめ、面積で重みづけて、3 つの式（活動・重さ・あたたかさ）の値を出す。
-- 色をまとめるのは k 平均法（CIELAB の中で、近い色どうしを集める）。色空間とパレットは series84。
-- はじめは合成の景色。C を押すとカメラの色を使う（許可が必要。使えないときは合成の景色のまま）。
-- カメラでは色だけを 40 × 30 マスにあらくして使う。顔は調べない。映像は保存も送信もしない。
-- N 次の景色　C カメラ　F 止める　K 色の数　A 自動　R 最初から　S 画面を保存（SVG）
-- （ことばの場所は、この教材で決めた模型。その場所や、そこにいる人の気持ちを言い当てるものではない）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy, sortOn)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.ByteString as B
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gridW, gridH, camPxW, camPxH :: Int           -- 色のマスの数と、カメラの画像の大きさ（ピクセル）
gridW = 40
gridH = 30
camPxW = 160
camPxH = 120

sceneNames :: [String]
sceneNames = ["seaside", "forest", "sunset", "snowy town"]

-- ★ ことばの場所：(ことば, 意味, [活動, 重さ, あたたかさ])（この教材で決めた模型）
words15 :: [(String, String, [Double])]
words15 =
  [ ("shittori", "moist, calm", [-0.9, 1.0, -0.2]), ("sugasugashii", "refreshing", [0.5, -0.5, -0.9]), ("nigiyaka", "lively", [1.4, 0.2, 0.7])
  , ("honobono", "heart-warming", [-0.2, -0.5, 0.5]), ("hissori", "quiet", [-1.1, 0.0, -0.4]), ("dosshiri", "heavy", [0.4, 1.6, 0.0])
  , ("akaaka", "glowing red", [0.9, 0.6, 1.0]), ("sappari", "clean, light", [0.4, -1.1, -0.5]), ("kiriri", "crisp", [0.4, 0.8, -0.9]) ]

type Grid = V.Vector Lab

data Sw = Sw { swLab :: !Lab, swArea :: !Double } deriving Eq    -- まとめた色と、その面積の割合

data World = World
  { wScene, wK :: !Int, wFrozen, wAuto :: !Bool, wT :: !Double
  , wCam :: Maybe Camera, wUse, wLive :: !Bool                   -- カメラ（はじめて C を押したときに開く）、使うか、映像が来ているか
  , wGrid :: !Grid, wPic :: Picture, wPal :: ![Sw], wShow :: ![Double] }

start15 :: World
start15 = w { wShow = mixOf (wPal w) }
  where w = setScene (World 0 5 False True 0 Nothing False False V.empty Blank [] [0, 0, 0])

setScene :: World -> World                    -- いまの番号の景色を、はじめから
setScene w = setGrid (makeScene (wScene w) 0) Nothing w

setGrid :: Grid -> Maybe [Sw] -> World -> World
setGrid g old w = w { wGrid = g, wPic = pixelImage gridW gridH 1 (\x y -> px8 (labCol (cell g (y * gridW + x)))), wPal = palette g (wK w) old }

cell :: Grid -> Int -> Lab
cell g i = fromMaybe (Lab 0 0 0) (g V.!? i)

makeScene :: Int -> Double -> Grid            -- 合成の景色：マスごとの Lab。t でゆっくり動く
makeScene k t = V.generate (gridW * gridH) (\i -> let { (y, x) = i `divMod` gridW; (l, c, h) = one x y (2.2 * ix ns i) } in safeLch (clampv l 6 97) (max 0 c) h)
  where
    (hs, ns) = withSeed (1500 + k) ((,) <$> mapR (const rnd) [1 .. gridW] <*> randnV (gridW * gridH))
    hv = U.fromList hs
    one x y n = case k of
      0 | v < 0.45 -> (86 - 14 * v + n, 26 - 20 * v, 235)
        | v < 0.72 -> (48 + 26 * (v - 0.45) + 7 * sin (38 * v + 7 * u + 2 * t) + n, 30, 232 - 40 * (v - 0.45))
        | otherwise -> (82 + n, 20, 82)
      1 | v > 0.82 -> (32 + n, 22, 70)
        | abs (u * 7 - i2d (floorI (u * 7)) - 0.5) < 0.09 && v > 0.3 -> (28 + n, 14, 55)
        | otherwise -> let g = sin (9 * u + 5 * v + 0.6 * t) + sin (17 * u - 11 * v) in (42 + 11 * g + n, 32 + 5 * g, 128 - 10 * g)
      2 | hypot ((u - 0.5) * 1.33) (v - 0.56) < 0.12 -> (90, 44, 88)
        | v > 0.68 -> (24 + 10 * max 0 (sin (40 * v + 3 * t)) * (if abs (u - 0.5) < 0.16 then 3 else 0.5) + n, 28, 30)
        | otherwise -> (76 - 60 * abs (v - 0.6) + n, 58 - 20 * abs (v - 0.5), 62 - 60 * (0.6 - v))
      _ | v <= top && sin (i2d x * 12.9 + i2d (floorI (i2d y - 3 * t)) * 78.2) > 0.965 -> (96, 1, 250)
        | v > 0.86 -> (94 + 0.4 * n, 3, 250)
        | v > top - 0.07 && v <= top -> (95, 2, 250)
        | v > top -> if (x `mod` 5 == 1 || x `mod` 5 == 3) && y `mod` 4 == 1 then (84, 42, 82) else (50 + 14 * ix hv (x `div` 5 + 9) + 0.5 * n, 10, 40 + 240 * ix hv (x `div` 5 + 18))
        | otherwise -> (74 + 10 * v + 0.6 * n, 9, 262)
      where
        u = i2d x / i2d gridW
        v = i2d y / i2d gridH
        top = 0.42 + 0.3 * ix hv (x `div` 5)

camGrid :: B.ByteString -> Maybe Grid         -- カメラの色を 40 × 30 マスに（1 マスを 4 点の平均で）
camGrid f
  | B.length f < 3 * camPxW * camPxH = Nothing
  | otherwise = Just (V.generate (gridW * gridH) one)
  where
    one i = rgbToLab (ch 0, ch 1, ch 2)
      where
        (y, x) = i `divMod` gridW
        ch j = sum' [ fromIntegral (B.index f (3 * (py * camPxW + px) + j)) / 1020 | q <- [0 .. 3 :: Int], let { px = spot x (q `mod` 2) camPxW gridW; py = spot y (q `div` 2) camPxH gridH } ]
    spot a h n m = min (n - 1) (floorI ((i2d a + 0.25 + 0.5 * i2d h) * i2d n / i2d m))

palette :: Grid -> Int -> Maybe [Sw] -> [Sw]  -- k 平均法。はじめの中心は、いちばん明るい色から順に「いちばん遠い色」。前の答えがあればそこから
palette px k old = go (if isJust old then 3 else 12 :: Int) first []
  where
    ls = V.toList px
    pick f = cell px (argMax (map f ls))
    first = case old of
      Just o | length o == k -> map swLab o
      _ -> grow [pick lL]
    grow cs | length cs >= k = cs
            | otherwise = grow (cs ++ [pick (\q -> minOf [ deltaE q c | c <- cs ])])
    go 0 cs ns = forceList [ Sw c (n / i2d (V.length px)) | (c, n) <- zip cs ns ]
    go it cs _ = go (it - 1) (forceList (zipWith3 mean [0 ..] cs ns)) ns
      where
        near1 q = argMin [ sq (lL q - lL c) + sq (lA q - lA c) + sq (lB q - lB c) | c <- cs ]
        who = V.convert (V.map near1 px) :: U.Vector Int
        add f = U.toList (U.accumulate (+) (U.replicate k 0) (U.zip who (V.convert (V.map f px))))
        ns = add (const 1)
        (sl, sa, sb) = (add lL, add lA, add lB)
        mean i c n = if n > 0 then Lab (at' sl i 0 / n) (at' sa i 0 / n) (at' sb i 0 / n) else c

argMin :: [Double] -> Int                     -- いちばん小さい数の番号（同じなら前）
argMin = argMax . map negate

mixOf :: [Sw] -> [Double]                     -- 面積で重みづけた平均
mixOf p = [ sum' [ swArea q * at' (ouAll (swLab q)) i 0 | q <- p ] | i <- [0, 1, 2] ]

nearWords :: [Double] -> [(Int, Double)]      -- 近い順に、ことばの番号と距離
nearWords v = sortOn snd [ (i, sqrt (sum' (zipWith (\a b -> sq (a - b)) v p))) | (i, (_, _, p)) <- zip [0 ..] words15 ]

main :: IO ()
main = runSketch (sketch "106-15 The impression of colours around you" start15)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> IO World
step env dt w0 = do
  let w1 = timePasses w0
      due = not (wFrozen w1) && envFrame env `mod` 6 == 0
  live <- case wCam w1 of
    Just cam | due && wUse w1 -> camLive cam >>= \ok -> if ok then camGrid <$> cameraFrame cam else pure Nothing
    _ -> pure Nothing
  let w2 | due = let again = isJust live /= wLive w1 || any ((< 0.01) . swArea) (wPal w1)
                 in (setGrid (fromMaybe (makeScene (wScene w1) (wT w1)) live) (if again then Nothing else Just (wPal w1)) w1) { wLive = isJust live }
         | otherwise = w1
  pure w2 { wShow = forceList (zipWith (\s v -> s + (v - s) * min 1 (secs dt * 5)) (wShow w2) (mixOf (wPal w2))) }
  where
    timePasses w
      | wFrozen w = w
      | wAuto w && not (wUse w) && t > 6 = setScene w { wT = 0, wScene = (wScene w + 1) `mod` 4 }
      | otherwise = w { wT = t }
      where t = wT w + secs dt

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "The impression of the colours around you: area x three formulas"
      ("N: next scene (" ++ scn ++ ")   C: camera " ++ onOff (wUse w) ++ "   F: " ++ (if wFrozen w then "go on" else "freeze") ++ "   K: colours " ++ show (wK w) ++ "   A: auto " ++ onOff (wAuto w && not (wUse w)) ++ "   R: restart   S: save")
  , imageAt gridW gridH x0 y0 wd hd (wPic w)
  , txt 14 inkC x0 (y1 - 8) "up to 5 colours (width = area)"
  , Pictures [ Pictures [Color (col (labCol (swLab p))) (rectTL x (y1 + 2) q 62), if q > 40 then txtC 14 dimC (x + q / 2) (y1 + 83) (fmtN (swArea p * 100) 0 ++ " %") else Blank] | (p, q, x) <- zip3 ps widths (scanl (+) x0 widths) ]
  , txt 14 ironC x0 (y1 + 112) message
  -- 右：3 つの式の値
  , txt 15 inkC x2 116 "3 formulas (value x area, summed)"
  , Pictures [ Pictures [ meterBar x2 y (w2 - 60) ws v 2.5 c
                        , Pictures [ Pictures [Color (col dimC) (circleAt ox (y + 16) (d + 2)), Color (col (labCol (swLab p))) (circleAt ox (y + 16) d)] | p <- ps, let { o = at' (ouAll (swLab p)) k 0; ox = x2 + (w2 - 60) * d2f (clampv (0.5 + o / 5) 0 1); d = 5 + 16 * sqrt (d2f (swArea p)) } ]
                        , txtR 16 inkC (x2 + w2) (y + 5) (fmtN v 2) ]
             | (k, (ws, v, c)) <- zip [0 ..] (zip3 ouWords (wShow w) [ironC, inkC, cobaltC]), let y = 160 + 60 * i2f k ]
  -- 右下：ことばの地図（横 = あたたかさ、たて = 重さ、大きさ = 活動）
  , panelBox (gx g) (gy g) (gw g) (gh g), txt 14 dimC (gx g + 8) (gy g + 18) "light (up)", txt 14 dimC (gx g + 8) (gy g + gh g - 8) "heavy (down)", txtR 14 dimC (gx g + gw g - 8) (gy g + gh g - 8) "warm (right)"
  , Pictures [ Pictures [dotAt g (col (if on then ironC else (170, 160, 146))) (8 + 4 * (d2f a + 1.2)) h wt, txtC (if on then 17 else 14) (if on then inkC else dimC) (gX g h) (gY g wt - 13) nm] | (i, (nm, _, [a, wt, h])) <- zip [0 ..] words15, let on = i == best ]
  , Color (col cobaltC) (ringAt (gX g (at' (wShow w) 2 0)) (gY g (at' (wShow w) 1 0)) 22 3)
  , txt 16 inkC x2 (envH env - 84) ("nearest: " ++ wordOf best)
  , txt 14 inkC x2 (envH env - 64) ("next: " ++ wordOf (at' nw 1 0))
  , txt 14 dimC x2 (envH env - 44) "ring: now   dot: word (size = activity). Our model"
  , drawSelfTest env { envH = envH env + 6 } selfTest ]
  where
    scn = at' sceneNames (wScene w) ""
    s = min ((envH env - 300) / i2f gridH) (envW env * 0.5 / i2f gridW)
    (x0, y0, wd, hd) = (44, 100, s * i2f gridW, s * i2f gridH)
    y1 = y0 + hd + 34
    ps = sortBy (\a b -> compare (swArea b) (swArea a)) (wPal w)
    widths = map ((* wd) . d2f . swArea) ps
    message | wUse w && not (wLive w) = "waiting for the camera (needs ffmpeg). Synthetic scene for now"
            | wUse w = "camera colours, 40 x 30 cells. No faces; nothing is saved or sent"
            | otherwise = "synthetic scene '" ++ scn ++ "'. C: use the camera (colours only, no faces)"
    x2 = x0 + wd + 60
    w2 = envW env - x2 - 50
    nw = map fst (nearWords (wShow w))
    best = headOr 0 nw
    wordOf i = let (a, b, _) = at' words15 i ("", "", []) in a ++ " (" ++ b ++ ")"
    g = G x2 366 w2 (envH env - 366 - 110) (-1.4) 1.4 2 (-1.6)

nextScene :: World -> World
nextScene w = setScene w { wScene = (wScene w + 1) `mod` 4, wT = 0, wFrozen = False, wUse = False, wLive = False }

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure (if wUse w then w { wAuto = False } else nextScene w { wAuto = False })
  | otherwise = case keyOf ev of
      Just (KC 'n') -> pure (nextScene w { wAuto = False })
      Just (KC 'c') | wUse w -> pure w { wUse = False, wFrozen = False }
                    | otherwise -> do
                        cam <- maybe (startCamera camPxW camPxH) pure (wCam w)
                        pure w { wCam = Just cam, wUse = True, wFrozen = False }
      Just (KC 'f') -> pure w { wFrozen = not (wFrozen w) }
      Just (KC 'k') -> let k = if wK w >= 5 then 2 else wK w + 1 in pure w { wK = k, wPal = palette (wGrid w) k Nothing }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wT = 0 }
      Just (KC 'r') -> pure start15 { wCam = wCam w }
      Just (KC 's') -> saveSvg "webcam_impression" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. N で 4 つの景色をくらべよう。「近いことば」は、あなたの回答と合う？
-- 2. C でカメラを使い、部屋・窓の外・好きな色の紙を映してみよう。面積の大きい色と小さい色、どちらが効く？
-- 3. K で色の数を 2 にすると、式の値はどれくらい変わる？
-- 4. ★ words15 に自分のことばを足そう。同じ景色に、となりの人はどんなことばを置く？

-- ---- 自己テスト（合成の景色だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの景色でも、5 色の面積の合計は 1", length pl == 4 && and [ near (sum' (map swArea p)) 1 1e-12 && length p == 5 && all ((> 0) . swArea) p | p <- pl ])
  , ("合成の景色の色は、すべて画面で出せる色", and [ V.length g == 1200 && V.all inGamut g | g <- sc ])
  , ("2 色だけの絵（1 : 3）：色と面積をぴったり取り出し、値は 1 : 3 の重みの平均", any (\q -> near (swArea q) 0.25 1e-12 && deltaE (swLab q) ca < 1e-9) p2 && and [ near t (0.25 * a + 0.75 * b) 1e-9 | (t, a, b) <- zip3 (mixOf p2) (ouAll ca) (ouAll cb) ])
  , ("夕やけは海辺よりあたたかく、雪の町は森より軽い", v 2 2 > v 0 2 + 0.4 && v 3 1 < v 1 1 - 0.4)
  , ("色の数を 2 → 5 に増やすと、まとめたときのずれが減る", err 5 < 0.8 * err 2)
  , ("ことばの場所そのものを入れると、そのことばがいちばん近い", and [ case nearWords p of { ((j, d) : (_, d2) : _) -> i == j && d == 0 && d2 > 0.2; _ -> False } | (i, (_, _, p)) <- zip [0 ..] words15 ])
  , ("同じ景色なら、いつも同じ 5 色", palette (makeScene 1 0) 5 Nothing == at' pl 1 []) ]
  where
    sc = [ makeScene k 0 | k <- [0 .. 3] ]
    pl = [ palette g 5 Nothing | g <- sc ]
    v i j = at' (map mixOf pl) i [] `at0` j
    at0 xs j = at' xs j 0
    (ca, cb) = (Lab 80 0 40, Lab 30 0 (-30))
    p2 = palette (V.generate 1200 (\i -> if i < 300 then ca else cb)) 2 Nothing
    forest = at' sc 1 V.empty
    err k = let p = palette forest k Nothing in meanOf [ minOf [ deltaE q (swLab c) | c <- p ] | q <- V.toList forest ]

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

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

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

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

-- ---- 色の計算：sRGB（0〜1）↔ XYZ（D65）↔ CIELAB。画面で出せない色は切りつめず、そのまま返す（inGamut で調べる）
data Lab = Lab { lL, lA, lB :: !Double } deriving Eq   -- 明るさ L*、赤み a*、黄み b*

type D3 = (Double, Double, Double)

data M3 = M3 !D3 !D3 !D3                      -- 3 × 3 の行列（行が 3 つ）

mul3 :: M3 -> D3 -> D3
mul3 (M3 r s t) v = (d3 r v, d3 s v, d3 t v)
  where d3 (a, b, c) (x, y, z) = a * x + b * y + c * z

rgb2xyz, xyz2rgb :: M3
rgb2xyz = M3 (0.4124564, 0.3575761, 0.1804375) (0.2126729, 0.7151522, 0.072175) (0.0193339, 0.119192, 0.9503041)
xyz2rgb = M3 (q (e * i - f * h), q (c * h - b * i), q (b * f - c * e)) (q (f * g - d * i), q (a * i - c * g), q (c * d - a * f)) (q (d * h - e * g), q (b * g - a * h), q (a * e - b * d))
  where                                       -- 逆行列（余因子 ÷ 行列式）
    M3 (a, b, c) (d, e, f) (g, h, i) = rgb2xyz
    q v = v / (a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g))

xyzW :: D3                                    -- 白 (1, 1, 1) の XYZ
xyzW = mul3 rgb2xyz (1, 1, 1)

toLin, fromLin :: Double -> Double
toLin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
fromLin v = if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055

rgbToLab :: D3 -> Lab                         -- (r, g, b)（0〜1）→ Lab
rgbToLab (r, g, b) = Lab (116 * fy - 16) (500 * (fx - fy)) (200 * (fy - fz))
  where
    (x, y, z) = mul3 rgb2xyz (toLin r, toLin g, toLin b)
    (xw, yw, zw) = xyzW
    f t = if t > 216 / 24389 then t ** (1 / 3) else ((24389 / 27) * t + 16) / 116
    (fx, fy, fz) = (f (x / xw), f (y / yw), f (z / zw))

labToRgb :: Lab -> D3                         -- Lab → (r, g, b)。0〜1 の外なら、画面で出せない色
labToRgb (Lab l a b) = (fromLin r, fromLin g, fromLin e)
  where
    fy = (l + 16) / 116
    (xw, yw, zw) = xyzW
    k f = if f > 6 / 29 then f * f * f else (116 * f - 16) / (24389 / 27)
    (r, g, e) = mul3 xyz2rgb (k (fy + a / 500) * xw, k fy * yw, k (fy - b / 200) * zw)

inGamut :: Lab -> Bool                        -- 画面で出せる色か
inGamut q = ok r && ok g && ok b
  where { (r, g, b) = labToRgb q; ok v = v >= -1e-6 && v <= 1 + 1e-6 }

chromaOf, hueDeg :: Lab -> Double             -- あざやかさ C* と、色あい h [度]
chromaOf q = hypot (lA q) (lB q)
hueDeg q = let h = atan2 (lB q) (lA q) * 180 / pi in if h < 0 then h + 360 else h

lchLab :: Double -> Double -> Double -> Lab   -- 明るさ・あざやかさ・色あい → Lab
lchLab l c h = Lab l (c * cos (h * pi / 180)) (c * sin (h * pi / 180))

-- 出せない色なら、明るさと色あいはそのままで、あざやかさだけを下げる（二分法）
safeLch :: Double -> Double -> Double -> Lab
safeLch l c h
  | inGamut (lchLab l c h) = lchLab l c h
  | otherwise = go (24 :: Int) 0 c
  where go k lo hi | k == 0 = lchLab l lo h
                   | inGamut (lchLab l m h) = go (k - 1) m hi
                   | otherwise = go (k - 1) lo m
          where m = (lo + hi) / 2

labCol :: Lab -> RGB                          -- 塗る色（0〜255）
labCol q = let (r, g, b) = labToRgb q in (f r, f g, f b)
  where f v = d2f (255 * clampv v 0 1)

deltaE :: Lab -> Lab -> Double                -- 色の差（CIE 1976）
deltaE (Lab a b c) (Lab x y z) = sqrt (sq (a - x) + sq (b - y) + sq (c - z))

-- ---- 1 色の印象の 3 つの式（オウ、ルオら 2004。実験室で色の紙を見た英国と中国の参加者の評価から作られた式）
ouActivity :: Lab -> Double                   -- ＋ 活動的　− おとなしい
ouActivity (Lab l a b) = -2.1 + 0.06 * sqrt (sq (l - 50) + sq (a - 3) + sq ((b - 17) / 1.4))

-- ＋ 重い　− 軽い。無彩色（C* ≒ 0）は色あい h が決まらないので、cos の項を 0 とした（この教材の決めごと）
ouWeight :: Lab -> Double
ouWeight q = -1.8 + 0.04 * (100 - lL q) + (if chromaOf q < 1e-3 then 0 else 0.45 * cos ((hueDeg q - 100) * pi / 180))

ouHeat :: Lab -> Double                       -- ＋ あたたかい　− つめたい
ouHeat q = -0.5 + 0.02 * chromaOf q ** 1.07 * cos ((hueDeg q - 50) * pi / 180)

ouAll :: Lab -> [Double]
ouAll q = [ouActivity q, ouWeight q, ouHeat q]

ouWords :: [(String, String)]                 -- − 側と ＋ 側のことば
ouWords = [("calm", "active"), ("light", "heavy"), ("cool", "warm")]

-- ---- 印象のものさし（左のことば ─ 右のことば）
meterBar :: Float -> Float -> Float -> (String, String) -> Double -> Double -> RGB -> Picture   -- v は −lim〜lim
meterBar x y w (lw, rw) v lim c = Pictures
  [ Color (col ruleC) (rrect x (y - 3) w 6 3), Color (col dimC) (rectTL (x + w / 2 - 1) (y - 9) 2 18)
  , Color (col c) (Pictures [rectTL (min px (x + w / 2)) (y - 3) (abs (px - x - w / 2)) 6, circleAt px y 16])
  , txt 14 dimC x (y - 14) lw, txtR 14 dimC (x + w) (y - 14) rw ]
  where px = x + w * d2f (clampv (0.5 + v / (2 * lim)) 0 1)

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

rrLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 角の丸い枠（太さ wt）
rrLine wt x y w h r = let ps = rrPts x y w h r in polyline wt (ps ++ take 1 ps)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col sheetC) (rrect x y w h 8), Color (col ruleC) (rrLine 1 x y w h 8)]

-- 画像 pic（pixelImage で作った gw × gh 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)
