-- ============================================
-- 10 慣れの曲線 ─ くり返すほど速くなる。1 人ずつは指数の曲線でも、おおぜいを平均すると、べき乗の曲線に見えることがある。
-- 1 人ぶん：T(n) = A + B·e^(−α(n − 1))。慣れる速さ α は人によってちがう（合成の 200 人、1 人も「べき乗」の人はいない）。
-- 平均に、指数 A + B·e^(−α(n − 1)) と、べき乗 A + B·n^(−c) をあてはめて、残りの 2 乗和でくらべる（どちらも、決める数は 3 つ）。
-- α のちがいが小さいと指数が、大きいとべき乗が勝つ。グラフの形だけでは、1 人の慣れ方はわからない。数の範囲は、この教材で決めた模型。
-- ← → α の散らばり　Z めもり（ふつう / 対数）　M 平均 / 1 人　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate, try)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

people, tries :: Int
people = 200                                  -- 人数
tries = 60                                    -- くり返しの回数

spreads :: [Double]
spreads = [1, 2, 3, 6, 9]                     -- ★ α の散らばり：いちばん速く慣れる人の α は、まん中の人の何倍か

midAl :: Double
midAl = 0.17                                  -- ★ まん中の人の α

data One = One { alP, aP, bP :: !Double }

timeAt :: One -> Double -> Double
timeAt p n = aP p + bP p * exp (-(alP p) * (n - 1))

crowd :: Double -> Int -> Int -> [One]
crowd s seed n = withSeed (1210 + seed) (mapM one [0 .. n - 1] >>= shuffleL)
  where
    one i = do
      r <- rnd
      a <- rnd
      b <- rnd
      pure (One (midAl * s ** (2 * ((i2d i + r) / i2d n) - 1)) (1 + a) (6 + 4 * b))

phiE, phiP :: Double -> Double -> Double      -- 指数の形と、べき乗の形
phiE n p = exp (-p * (n - 1))
phiP n p = n ** (-p)

data Curve = Curve { rss, pC, aC, bC :: !Double }

fitCurve :: [Double] -> (Double -> Double -> Double) -> Curve      -- y(n) ≒ A + B·φ(n; p)。p は 0.01〜3 をしらみつぶし → まわりを細かく
fitCurve y phi = foldl' zoom (foldl' try' (Curve 1e99 0 0 0) [ 0.01 * 300 ** (i2d i / 120) | i <- [0 .. 120 :: Int] ]) (takeWhile (> 1e-5) (iterate (/ 3) 0.05))
  where
    zoom b w = foldl' try' b [ pC b * exp (k * w / 3) | k <- [-6 .. 6] ]
    try' b p = if r < rss b then Curve r p (fa l) (fb l) else b
      where { x = [ phi (i2d i) p | (i, _) <- zip [1 :: Int ..] y ]; l = fitLine x y; r = foldl' (\s (u, v) -> let e = v - fa l - fb l * u in s + e * e) 0 (zip x y) }

triesOf :: One -> [Double]
triesOf p = [ timeAt p (i2d i) | i <- [1 .. tries] ]

average :: [One] -> [Double]
average c = [ meanOf [ timeAt p (i2d i) | p <- c ] | i <- [1 .. tries] ]

data World = World { wide, seed, demo :: !Int, logS, single :: !Bool, clock :: !Double, crew :: [One], ys :: [Double], fitE, fitP :: !Curve, auto :: !Bool }

start10 :: World
start10 = renew (World 4 1 0 False False 0 [] [] (Curve 0 0 0 0) (Curve 0 0 0 0) True)

spreadOf :: World -> Double
spreadOf w = at' spreads (wide w) 1

renew :: World -> World
renew w = w { crew = c, ys = y, fitE = fitCurve y phiE, fitP = fitCurve y phiP, clock = 0 }
  where { c = crowd (spreadOf w) (seed w) people; y = if single w then concatMap triesOf (take 1 c) else average c }

main :: IO ()
main = runSketch (sketch "112-10 Learning curves" start10)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> evaluate start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "learning_curve" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 13 = let { d = demo w + 1; q = d `mod` 4 } in renew w { demo = d, wide = at' [4, 0, 2, 4] q 4, single = q == 3, logS = odd d }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start10
  Ch 'z' -> w { logS = not (logS w), auto = False }
  Ch 'm' -> hand w { single = not (single w) }
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { wide = max 0 (wide w - 1) }
  ArrR -> hand w { wide = min 4 (wide w + 1) }
  _ -> w
  where hand v = renew v { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Learning curves" "LEFT RIGHT spread of alpha   Z scale (normal / log)   M mean / one person   N new people   A auto   R restart   S save"
  , folk w n 40 92 (envW env * 0.36) h, graph w n (40 + envW env * 0.36 + 24) 92 (envW env * 0.64 - 104) h, autoBadge env (auto w), drawSelfTest env ]
  where { h = envH env - 134; n = min (i2d tries) (1 + clock w * 7) }

folk :: World -> Double -> Float -> Float -> Float -> Float -> Picture     -- 左：24 人が同じ折り紙をくり返す。輪 1 周 = 1 回ぶんの作業
folk w n x y wd h = Pictures (
  [ panelBox x y wd h, sayFit "24 synthetic people repeat a job" (x + 18) (y + 28) ink 15 L (wd - 130), say ("try " ++ show (floorI n)) (x + wd - 18) (y + 28) shu 16 R ]
  ++ [ Pictures [ ringAt 255 5 linec cx cy (r * 2), arcL 255 5 (mixCol namari shu q) cx cy (r * 2) (r * 2) (-pi / 2) (-pi / 2 + max 0.02 (u * 2 * pi)), crane cx cy (r * 0.72) u (mixCol (190, 200, 205) shu q)
                , say (fmtN t 1 ++ " s") cx (cy + r + 18) (if me then shu else dimc) 14 C, if me then frameR 2.5 aoi 8 (cx - cw * 0.46) (cy - ch * 0.42) (cw * 0.92) (ch * 0.92) else Blank ]
     | (i, p) <- ixs (take 24 (crew w)), let { cx = x + 12 + (i2f (i `mod` 4) + 0.5) * cw; cy = y + 42 + (i2f (i `div` 4) + 0.42) * ch; t = timeAt p n; u0 = clock w * 6 / t + i2d i * 0.13; u = u0 - i2d (floorI u0); q = 1 - (t - aP p) / bP p; me = i == 0 && single w } ]
  ++ [ sayFit "deeper colour = nearer to own best (6x speed)" (x + 18) (y + h - 16) dimc 14 L (wd - 36) ])
  where { cw = (wd - 24) / 4; ch = (h - 86) / 6; r = min cw ch * 0.34 }

crane :: Float -> Float -> Float -> Double -> RGB -> Picture       -- 紙が折られて、小さな鳥になる
crane x y s u c = Pictures [ polyA 255 c [ (x + s * (a + (d - a) * k), y + s * (b + (e - b) * k)) | ((a, b), (d, e)) <- zip [(-1, -0.7), (1, -0.7), (1, 0.7), (-1, 0.7)] [(-1.05, -0.35), (0.15, -0.95), (0.75, 0.15), (-0.15, 0.55)] ]
  , polyA 255 (mixCol c ink 0.25) [(x + s * 0.75 * k, y + s * 0.15 * k), (x + s * 1.1 * k, y - s * 0.45 * k), (x + s * 0.3 * k, y + s * 0.3 * k)] ]
  where k = d2f (smooth01 (u * 1.25))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

graph :: World -> Double -> Float -> Float -> Float -> Float -> Picture
graph w n x y wd h = Pictures (
  [ panelBox x y wd h, say (if single w then "time of one person" else "mean time of " ++ show people ++ " people") (x + 18) (y + 28) ink 16 L, say ("spread of alpha x" ++ fmtN (spreadOf w) 0) (x + wd - 18) (y + 28) ink 15 R
  , plotAxes g ("number of tries n" ++ sc) ("time of one try [s]" ++ sc) (if logS w then [] else [1, 10, 20, 30, 40, 50, 60]) (if logS w then [] else [0, 4, 8, 12]) ]
  ++ (if logS w then [ say (fmtN v 0) (px v) (gy g + gh g + 18) dimc 14 C | v <- [1, 2, 5, 10, 20, 50] ] ++ [ say (fmtN v 0) (gx g - 6) (py v + 5) dimc 14 R | v <- [1, 2, 5, 10] ] else [])
  ++ [ linePA 90 1 namari [ (px v, py (timeAt p v)) | v <- ns ] | not (single w), p <- take 40 (crew w) ]
  ++ [ lineP 3 aoi (curve (fitE w) phiE), dashPath 9 6 3 shu (curve (fitP w) phiP) ] ++ [ dotA 255 ink (px (i2d i)) (py v) 6.5 | (i, v) <- zip [1 :: Int ..] (ys w), i2d i <= n ]
  ++ [ legend (gx g + gw g - 200) (gy g + 18) [(ink, if single w then "one person" else "mean time"), (aoi, "exponential fit"), (shu, "power-law fit")]
     , sayFit "what is left over (sum of squares; smaller = better)" (x + 18) q ink 15 L (wd - 36) ]
  ++ [ Pictures [say s (x + 18) (yy + 16) ink 14 L, hbar (x + 130) (yy + 6) (wd - 270) 12 (rss f / m) c, say (fmtN (rss f) 3 ++ (if i == win then " *" else "")) (x + wd - 18) (yy + 17) (if i == win then shu else ink) 14 R] | (i, (s, f, c)) <- ixs [("exponential", fitE w, aoi), ("power law", fitP w, shu)], let yy = q + 12 + i2f i * 28 ]
  ++ [ sayBox note (x + 18) (q + 98) (wd - 36) dimc ])
  where
    sc = if logS w then " (log scale)" else ""
    lx v = if logS w then logBase 10 v else v
    g = G { gx = x + 50, gy = y + 58, gw = wd - 70, gh = h * 0.55, gx0 = lx 1 - (if logS w then 0.03 else 1), gx1 = lx (i2d tries), gy0 = if logS w then logBase 10 0.9 else 0, gy1 = if logS w then logBase 10 13 else 12 }
    px v = gX g (lx v)
    py v = gY g (if logS w then logBase 10 (max 0.5 v) else v)
    ns = [1, 1.5 .. 60]
    curve f phi = [ (px v, py (aC f + bC f * phi v (pC f))) | v <- ns ]
    q = gy g + gh g + 62
    m = max 1e-9 (max (rss (fitE w)) (rss (fitP w)))
    win = if rss (fitE w) < rss (fitP w) then 0 else 1 :: Int
    note | single w = "Person by person, the exponential fits perfectly, because everybody was made that way."
         | win == 1 = "The power law wins, yet nobody here follows a power law. Quick learners make the steep start, slow learners make the long tail."
         | otherwise = "If everybody has a similar alpha, the mean stays exponential. It looks like a power law only when people differ a lot."

-- ---------- やってみよう ----------
-- 1. ← → で α の散らばりを変えると、勝つ曲線はどこで入れかわる？
-- 2. M で 1 人だけを見よう。平均と、形はどうちがう？
-- 3. 「平均の人は 30 回で慣れる」という文は、何を見落としている？
-- 4. ★ crowd の aP を全員 0 にすると、残りはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 人ずつなら、12 人とも指数の勝ち", length ones == 12 && and [ rss a < rss b | (_, a, b) <- ones ])
  , ("1 人のあてはめから、植えつけた α がもどる（1 % 以内）", and [ near (pC a / alP q) 1 0.01 | (q, a, _) <- ones ])
  , ("α の散らばりが大きい（×9）と、平均にはべき乗のほうがずっと合う", rss (fitCurve y phiP) < 0.3 * rss (fitCurve y phiE))
  , ("α がみんな同じなら、平均も指数。べき乗は合わない（原因を消すと、消える）", let n = average (crowd 1 11 200) in rss (fitCurve n phiE) < 1e-3 && rss (fitCurve n phiP) > 1)
  , ("散らばりを広げると、勝つ曲線が、指数からべき乗へ 1 回だけ入れかわる", at' s 0 0 < 0 && at' s 4 0 > 0 && and (zipWith (<) s (drop 1 s)))
  , ("平均の時間は、くり返すほど短くなる", and (zipWith (>) y (drop 1 y)))
  , ("平均の曲線は、平均の α を持つ 1 人の曲線とは一致しない", abs (timeAt (One (meanOf (map alP c)) (meanOf (map aP c)) (meanOf (map bP c))) 20 - at' y 19 0) > 0.3) ]
  where
    c = crowd 9 11 200
    y = average c
    ones = [ (q, fitCurve t phiE, fitCurve t phiP) | q <- take 12 c, let t = triesOf q ]
    s = [ rss (fitCurve t phiE) - rss (fitCurve t phiP) | v <- spreads, let t = average (crowd v 12 200) ]

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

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

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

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

-- ---- 直線のあてはめ（最小二乗法）とばらつき
data Fit = Fit { fa, fb :: !Double }          -- y ≒ fa + fb·x

fitLine :: [Double] -> [Double] -> Fit
fitLine xs ys = Fit (my - b * mx) b
  where
    (mx, my) = (meanOf xs, meanOf ys)
    (sxy, sxx) = foldl' (\(!p, !q) (x, y) -> let u = x - mx in (p + u * (y - my), q + u * u)) (0, 0) (zip xs ys)
    b = if sxx > 0 then sxy / sxx else 0

shuffleL :: [a] -> Rand [a]                   -- リストをでたらめな順に（後ろから入れかえる方法）
shuffleL xs = fmap (\m -> [ v | i <- [0 .. n - 1], Just v <- [IM.lookup i m] ]) (go (n - 1) (IM.fromList (ixs xs)))
  where
    n = length xs
    go i m = if i <= 0 then pure m else do
      j <- rndInt (i + 1)
      go (i - 1) (case (IM.lookup i m, IM.lookup j m) of { (Just a, Just b) -> IM.insert i b (IM.insert j a m); _ -> m })

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 線の色と名前
legend x y items = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]

dashPath :: Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture    -- 点線の折れ線（on だけ描いて off だけあける）
dashPath on off wt c = Pictures . go True on
  where
    go pen left ((x1, y1) : (x2, y2) : r)
      | l <= left = [ s | pen, l > 0, let s = seg 255 wt c x1 y1 x2 y2 ] ++ go pen (left - l) ((x2, y2) : r)
      | otherwise = let { t = left / l; p@(mx, my) = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t) } in [ seg 255 wt c x1 y1 mx my | pen ] ++ go (not pen) (if pen then off else on) (p : (x2, y2) : r)
      where l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
    go _ _ _ = []

arcL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Double -> Double -> Picture   -- だ円の弧の線（透明度、太さ、色、中心、横と縦の直径、角度）
arcL a wt c x y w h t0 t1 = linePA a wt c (arcPts x y w h t0 t1)

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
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
