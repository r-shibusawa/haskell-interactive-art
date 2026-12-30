-- ============================================
-- 04 同じ人か、別の人か ─ 2 つの画面案をくらべるとき、同じ人に両方ためしてもらうか、別の人に 1 つずつためしてもらうか。
-- 人による差が大きいときは、同じ人でくらべると、人の差が引き算で消える。差のばらつきは 2σ²(1 − ρ)（ρ = 同じ人の 2 回の相関）。
-- 代償は「慣れ」：2 回目は、案がよくなくても速くなる。全員が A を先にすると、慣れが B の手がらに見える。先にする案を半分ずつにすると、打ち消せる。
-- ← → 相関 ρ　↑↓ 人数　C 慣れの大きさ　Z 全員 A が先 ／ 半分ずつ　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (try)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

mu, sig, gain :: Double                       -- 平均の秒数、1 回の記録のばらつき
mu = 60
sig = 10
gain = -5                                     -- ★ 本当の差（B は A より 5 秒速い）

-- ---- 合成の記録。人の差（ばらつき σ√ρ）+ 1 回ごとのゆれ（σ√(1 − ρ)）。慣れ c = 2 回目は c 秒速い
same :: Int -> Int -> Double -> Double -> Bool -> [(Double, Double)]   -- 同じ n 人が両方（A の秒, B の秒）。half なら、奇数番の人は B が先
same s n rho c half = [ (b + e * z 1 - (if bf then c else 0), b + gain + e * z 2 - (if bf then 0 else c))
                      | i <- [0 .. n - 1], let { z k = v U.! (3 * i + k); b = mu + sig * sqrt rho * z 0; bf = half && odd i } ]
  where { v = withSeed s (randnVec (3 * n)); e = sig * sqrt (1 - rho) }

other :: Int -> Int -> [(Int, Double)]        -- 別の人：半分が A だけ、半分が B だけ（1 回だけなので、慣れはない）
other s n = [ (i `mod` 2, mu + (if odd i then gain else 0) + sig * z) | (i, z) <- ixs (U.toList (withSeed s (randnVec n))) ]

power :: Bool -> Int -> Double -> Double -> Double   -- 検出力（人数をそろえてくらべる）。半分ずつの順番なら、差のばらつきに c² が足される（近似）
power both n rho c
  | both = powerT (abs gain * sqrt (i2d n) / sqrt (2 * sig * sig * (1 - rho) + c * c)) (n - 1)
  | otherwise = powerT (abs gain / (sig * sqrt (4 / i2d n))) (n - 2)

need :: Bool -> Double -> Double -> Int       -- 80 % で見つけるのに要る人数
need both rho c = fromMaybe 401 (find (\n -> power both n rho c >= 0.8) [4, 6 .. 400])

data World = World { rho, carry, clock, appear :: !Double, many, seed :: !Int, half :: !Bool, pairs :: ![(Double, Double)], singles :: ![(Int, Double)], curves :: ![[Double]], needs :: ![Int], auto :: !Bool }

start04 :: World
start04 = fresh (World 0.7 4 0 0 24 1 False [] [] [] [] True)

fresh :: World -> World
fresh w = w { pairs = same (seed w) (many w) (rho w) (carry w) (half w), singles = other (50 + seed w) (many w), appear = 0
            , curves = [ [ power b (4 * i) (rho w) c | i <- [1 .. 20] ] | b <- [False, True] ], needs = [need False 0 0, need True (rho w) c] }
  where c = if half w then carry w else 0

main :: IO ()
main = runSketch (sketch "116-04 Same people or different people?" start04)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "within-between" env (scene env w) >> pure w
      k -> pure (onEvent k w) }

step :: Double -> World -> World
step dt w0 = w1 { appear = min 1 (appear w1 + dt / 1.2) }
  where
    w1 | auto w0 = maybe id change (turnOf 4 (clock w0) dt) w0 { clock = clock w0 + dt }
       | otherwise = w0
    change r w = let (a, b) = at' [(0.7, False), (0.7, True), (0.9, True), (0.2, True)] (r `mod` 4) (0.7, False) in fresh w { rho = a, half = b, carry = 4, seed = if r `mod` 4 == 0 then seed w + 1 else seed w }

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  Ch 'c' -> fresh m { carry = if carry w >= 8 then 0 else carry w + 4 }
  Ch 'z' -> fresh m { half = not (half w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  ArrR -> fresh m { rho = clampv (r1 (rho w + 0.1)) 0 0.9 }
  ArrL -> fresh m { rho = clampv (r1 (rho w - 0.1)) 0 0.9 }
  ArrU -> fresh m { many = clampI (many w + 4) 4 60 }
  ArrD -> fresh m { many = clampI (many w - 4) 4 60 }
  _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Same people or different people?" "LEFT RIGHT correlation rho   UP DOWN people   C size of practice   Z all A first / half and half   N other people   A auto   R restart   S save" ]
  ++ [ room k | k <- [0, 1 :: Int] ]
  -- ---- 下左：検出力の曲線
  ++ [ sheet 32 yy wd hh "Chance of detecting the true difference (5 s)", plotAxes g "total number of participants" "power" [0, 20 .. 80] [0, 0.5, 0.8, 1]
  , seg 255 1.5 linec (gx g) (gY g 0.8) (gx g + gw g) (gY g 0.8), drawCurve g sumi 3 (zip xs (at' (curves w) 0 [])), drawCurve g aka 3.5 (zip xs (at' (curves w) 1 []))
  , let a = gX g (i2d (many w)) in seg 255 2 kara a (gy g) a (gy g + gh g)
  , legend (gx g + gw g * 0.5) (gy g + gh g - 40) [(aka, "same people, both"), (sumi, "different people")]
  -- ---- 下右：ばらつきと、慣れ
  , sheet sx yy wd hh "Variation, and the price: practice"
  , sayFit ("rho = " ++ fmtN (rho w) 1 ++ "    variance of the difference = 200 (1 - rho) = " ++ fmtN (200 * (1 - rho w)) 0) (sx + 16) (yy + 52) ink 14 L (wd - 30)
  , say "people needed to detect it 80 % of the time" (sx + 16) (yy + 80) dimc 14 L ]
  ++ [ Pictures [say s (sx + 16) b ink 14 L, hbar (sx + 158) (b - 11) (wd - 246) 12 (i2d v / 140) c, say (if v > 400 then "over 400" else show v) (sx + wd - 14) b ink 14 R] | (q, (s, v, c)) <- ixs (zip3 ["different people", "same people"] (needs w) [sumi, aka]), let b = yy + 104 + i2f q * 24 ]
  ++ [ sayFit ("practice: second time " ++ fmtN (carry w) 0 ++ " s faster    which first (Z): " ++ (if half w then "half and half" else "all start with A")) (sx + 16) (yy + 160) yuka 14 L (wd - 30)
  , sayBox (if bias < 0 then "On average the true difference of -5 s looks like " ++ fmtN (gain + bias) 0 ++ " s. We cannot tell whether B is fast or people got used to it."
            else if carry w > 0 then "Half and half: practice cancels out on average. But not completely if A and B teach different amounts." else "Without practice, the order does not matter.") (sx + 16) (yy + 188) (wd - 30) (if bias < 0 then aka else ink)
  , note env "Synthetic participants. Green line = B was faster, red line = A was faster, thick bar = mean (higher = faster)"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    y = 86
    h = (envH env - y - 52) * 0.56
    wd = (envW env - 80) / 2
    yv v = y + 58 + d2f ((clampv v 28 92 - 28) / 64) * (h - 108)
    yy = y + h + 18
    hh = envH env - yy - 34
    g = G 86 (yy + 54) (wd - 74) (hh - 98) 0 80 0 1
    xs = [ 4 * i | i <- [1 .. 20] ]
    sx = 50 + wd
    bias = if half w then 0 else negate (carry w)
    jit i s = (d2f (fmod (i2d i * 0.381) 1) - 0.5) * s
    tone i = mixCol sumi kara (fmod (i2d i * 0.618) 1)
    room k = Pictures (
      [ sheetW x y wd h (if k == 1 then "The same " ++ show (many w) ++ " people try both" else "Different people, one each (" ++ show (many w) ++ ")") (wd * 0.42) ]
      ++ [ Pictures [seg 255 1 linec (x + 62) (yv v) (x + wd - 20) (yv v), say (fmtN v 0 ++ " s") (x + 56) (yv v + 4) dimc 14 R] | v <- [30, 50, 70, 90] ]
      ++ [ roundA 255 paleb 8 (xa - 40) (y + 42) 80 (h - 78), roundA 255 paleg 8 (xb - 40) (y + 42) 80 (h - 78), say "design A" xa (y + h - 14) aoi 15 C, say "design B" xb (y + h - 14) yuka 15 C ]
      ++ (if k == 1
            then concat [ [ seg 150 2 (if b < a then yuka else aka) (xa + j) ya (xa + j + (xb - xa) * f) (ya + (yb - ya) * f), personPic (xa + j) (ya + 9) 19 (tone i) ] ++ [ personPic (xb + j) (yb + 9) 19 (tone i) | f >= 1 ]
                        | (i, (a, b)) <- ixs (pairs w), let { f = d2f (clampv (appear w * 2 - i2d i / i2d (many w)) 0 1); ya = yv a; yb = yv b; j = jit i 34 } ]
            else [ personPic ((if q == 1 then xb else xa) + jit i 50) (yv v + 9) 19 (tone i) | (i, (q, v)) <- ixs (singles w), i2d i / i2d (many w) <= appear w ])
      ++ [ seg 255 4 ink (c - 40) (yv (meanOf l)) (c + 40) (yv (meanOf l)) | (c, l) <- [(xa, as), (xb, bs)] ]
      ++ [ sayFit ("B - A: " ++ fmtN (tD r) 1 ++ " s (95 %: " ++ fmtN (tLo r) 1 ++ " to " ++ fmtN (tHi r) 1 ++ ")") (x + wd - 16) (y + 26) (if tLo r > 0 || tHi r < 0 then aka else dimc) 14 R (wd * 0.52) ])
      where
        x = 32 + i2f k * (wd + 18)
        xa = x + wd * 0.3
        xb = x + wd * 0.72
        as = if k == 1 then map fst (pairs w) else [ v | (0, v) <- singles w ]
        bs = if k == 1 then map snd (pairs w) else [ v | (1, v) <- singles w ]
        r = if k == 1 then tOne (zipWith (flip (-)) as bs) else tTwo as bs

-- ---------- やってみよう ----------
-- 1. ρ を 0 から 0.9 へ。同じ人の線は、どう平行になる？ 要る人数は？
-- 2. C で慣れを 8 秒に、Z で「全員 A が先」に。★ gain を 0 にしても、差があるように見える？
-- 3. 「はじめて使う人の迷い」を知りたい。同じ人に 2 回ためしてもらってよい？
-- 4. ρ = 0 でも同じ人のほうが要る人数が少ないのは、なぜ？（1 人から記録が何回とれる？）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("差のばらつきは 2σ²(1 − ρ)、平均は本当の差（2 万人）", and [ near (varOf d / (200 * (1 - r))) 1 0.06 && near (meanOf d) gain 0.5 | r <- [0, 0.5, 0.9], let d = diffs (same 3 20000 r 0 False) ])
  , ("全員 A が先なら、慣れの 4 秒がそのまま差にのる", near (m 4 False - m 0 False) (-4) 1e-9)
  , ("半分ずつなら、慣れは打ち消しあう", near (m 4 True - m 0 True) 0 1e-9)
  , ("ただし、差のばらつきには c² が足される", near ((v 6 - v 0) / 36) 1 0.12)
  , ("同じ回数の記録（A と B を 20 回ずつ）でくらべると、得になるのは ρ > 0 のとき。ρ = 0 では、わずかに損", sm 20 0 < two 20 && two 20 - sm 20 0 < 0.03 && sm 20 0.4 > two 20 + 0.05)
  , ("同じ人数でくらべると、ρ = 0 でも同じ人のほうが得（記録が 2 倍とれる）", power True 40 0 0 > power False 40 0 0 + 0.1)
  , ("検出力の計算は、3000 回の実験で数えた割合と合う", near (i2d hit / 3000) (powerT (5 * 4 / 10) 15) 0.035)
  , ("差が 0 なら、検出力は 5 %", near (powerT 0 20) 0.05 0.002) ]
  where
    diffs = map (\(a, b) -> b - a)
    m c hf = meanOf (diffs (same 5 20000 0.7 c hf))
    v c = varOf (diffs (same 5 20000 0.7 c True))
    sm n r = powerT (5 * sqrt (i2d n) / (10 * sqrt (2 * (1 - r)))) (n - 1)
    two n = powerT (5 / (10 * sqrt (2 / i2d n))) (2 * n - 2)
    hit = length (filter id (withSeed 9 (replicateR 3000 (fmap (\z -> tP (tOne (map (\q -> -5 + 10 * q) (U.toList z))) < 0.05) (randnVec 16)))))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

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

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let n = length a in if n > 1 then sqrt (varOf a * i2d n / i2d (n - 1)) else 0
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
-- ---- t 分布（少ない人数の平均をくらべるための分布）
lnGamma :: Double -> Double                   -- ガンマ関数の対数
lnGamma z = log (2.5066282746310005 * s / z) - t
  where
    t = z + 5.5 - (z + 0.5) * log (z + 5.5)
    s = foldl' (\q (k, v) -> q + v / (z + k)) 1.000000000190015 (zip [1 ..] [76.18009172947146, -86.50532032941677, 24.01409824083091, -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5])

betaInc :: Double -> Double -> Double -> Double   -- 不完全ベータ関数（連分数）
betaInc x a b
  | x <= 0 = 0
  | x >= 1 = 1
  | x > (a + 1) / (a + b + 2) = 1 - betaInc (1 - x) b a
  | otherwise = front * (go (0 :: Int) 1 1 0 - 1)
  where
    front = exp (lnGamma (a + b) - lnGamma a - lnGamma b + a * log x + b * log (1 - x)) / a
    tiny v = if abs v < 1e-300 then 1e-300 else v
    go i !f !c !d
      | i > 200 = f
      | abs (1 - c' * d') < 1e-12 = f'
      | otherwise = go (i + 1) f' c' d'
      where
        m = i2d (i `div` 2)
        u | i == 0 = 1
          | even i = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m))
          | otherwise = -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1))
        d' = 1 / tiny (1 + u * d)
        c' = tiny (1 + u / c)
        f' = f * c' * d'

tCdf :: Double -> Double -> Double            -- 自由度 nu の t 分布の、t より下の確率
tCdf t nu = let p = 0.5 * betaInc (nu / (nu + t * t)) (nu / 2) 0.5 in if t > 0 then 1 - p else p

tInv :: Double -> Double -> Double            -- その逆（2 分探索）
tInv p nu = go (0 :: Int) (-400) 400
  where go i a b = let m = (a + b) / 2 in if i >= 70 then m else if tCdf m nu < p then go (i + 1) m b else go (i + 1) a m

tCrit :: Int -> Double                        -- 両側 5 % の点（一度計算したら覚えておく）
tCrit nu = fromMaybe (tInv 0.975 (i2d nu)) (tCritBox V.!? nu)

tCritBox :: V.Vector Double
tCritBox = V.generate 1200 (\nu -> tInv 0.975 (i2d (max 1 nu)))

data TT = TT { tD, tSe, tLo, tHi, tP :: !Double }   -- 差、標準誤差、95 % 区間、p 値

ttOf :: Double -> Double -> Int -> TT
ttOf d se nu = let h = tCrit nu * se in TT d se (d - h) (d + h) (if se > 0 then 2 * tCdf (negate (abs (d / se))) (i2d nu) else 1)

tTwo :: [Double] -> [Double] -> TT            -- 2 つの組の平均の差（b − a）の t 検定。同じばらつきを仮定
tTwo a b = ttOf (meanOf b - meanOf a) (sp * sqrt (1 / na + 1 / nb)) (max 1 (length a + length b - 2))
  where { na = i2d (max 1 (length a)); nb = i2d (max 1 (length b)); sp = sqrt ((varOf a * na + varOf b * nb) / max 1 (na + nb - 2)) }

tOne :: [Double] -> TT                        -- 1 つの組（同じ人の差）の t 検定
tOne x = ttOf (meanOf x) (sdOf x / sqrt (i2d (max 1 (length x)))) (max 1 (length x - 1))
-- ---- 検出力：本当に差があるとき、t 検定が「差がある」と言える確率。shift = 本当の差 ÷ 標準誤差、nu = 自由度
powerT :: Double -> Int -> Double             -- ばらつきの見つもり s が、本当の何倍になるか（カイ 2 乗分布）で平均する
powerT shift nu0 = tot / wt
  where
    nu = i2d nu0
    c = tCrit nu0
    sd = 1 / sqrt (2 * nu)
    lo = max 1e-4 (1 - 7 * sd)
    hi = 1 + 8 * sd
    (tot, wt) = foldl' one (0, 0) [0 .. 159 :: Int]
    one (!p, !w) i = let { u = lo + (hi - lo) * (i2d i + 0.5) / 160; f = exp ((nu - 1) * log u - nu * (u * u - 1) / 2) } in (p + f * (1 - normCdf (c * u - shift) + normCdf (-c * u - shift)), w + f)
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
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
