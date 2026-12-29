-- ============================================
-- 06 速さと長調・短調 ─ 同じ旋律を、速さ・調（長調／短調）・音域だけ変えて、「快さ × 覚醒」の平面の上で動かす。
-- 平面での場所は、この教材で決めた模型：覚醒 = 0.75·速さ + 0.2·音域 + 0.05·調、快さ = 0.55·調 + 0.25·速さ + 0.1·音域（−1〜1）。
-- 調の手がかりをどう受けとるかは、文化や経験で変わる。グループ B は「調の手がかりを使わない」合成の評価者。人の事実ではなく、確かめるための模型。
-- ← → 速さ　M 長調／短調　↑↓ 音域（オクターブ）　G 評価者のグループ　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

tune, majS, minS :: [Int]
tune = [1, 3, 5, 3, 6, 5, 4, 3, 2, 4, 3, 2, 0, 2, 1, 1]   -- ★ 旋律（音階の何番目か。0 は 1 つ下の 7 番目）。8 分音符 16 個
majS = [0, 2, 4, 5, 7, 9, 11]                 -- 長音階と自然短音階（半音の数）
minS = [0, 2, 3, 5, 7, 8, 10]

demo :: [(Double, Int, Int)]                  -- 自動デモ：(速さ, 調 +1 / −1, 音域)
demo = [(120, 1, 0), (120, -1, 0), (66, -1, 0), (66, 1, 0), (168, 1, 1), (168, -1, -1)]

midi :: Int -> Int -> Int -> Int              -- 音階の番号 → 鍵盤の番号（60 = 中央のド）
midi d maj reg = 60 + 12 * (o + reg) + at' (if maj > 0 then majS else minS) i 0
  where { i = (d + 6) `mod` 7; o = if d < 1 then -1 else (d - 1) `div` 7 }

hz :: Int -> Double
hz m = 440 * 2 ** (i2d (m - 69) / 12)

tuneAt :: Int -> Int
tuneAt q = at' tune (q `mod` 16) 1

onsets :: Double -> Double -> [Double]        -- dur 秒間の、音の始まりの時刻
onsets b dur = takeWhile (< dur - 1e-9) [ i2d k * (60 / b / 2) | k <- [0 :: Int ..] ]

plane :: Double -> Int -> Int -> Int -> Pt'   -- ★ 模型：(快さ, 覚醒)。速さは 100 を中心に、2 倍で +1
plane b maj reg grp = (clampv (0.55 * m + 0.25 * t + 0.1 * i2d reg) (-1) 1, clampv (0.75 * t + 0.2 * i2d reg + 0.05 * m) (-1) 1)
  where { t = clampv (logBase 2 (b / 100)) (-1) 1; m = if grp == 0 then i2d maj else 0 }

type Pt' = (Double, Double)

panel :: Int -> Int -> [(Double, Double, Double, Double)]   -- 40 人：効き方の倍率と、答えのばらつき
panel grp s = withSeed (600 + s + 17 * grp) (replicateR 40 (do { a <- randn; b <- randn; c <- randn; d <- randn; pure (1 + 0.25 * a, 0.13 * b, 1 + 0.2 * c, 0.13 * d) }))

answers :: Pt' -> [(Double, Double, Double, Double)] -> [Pt']
answers (p, q) pan = [ (clampv (p * a + b) (-1) 1, clampv (q * c + d) (-1) 1) | (a, b, c, d) <- pan ]

data World = World
  { com :: !Com, bpm :: !Double, maj, reg, grp :: !Int, pos :: !Double, lastN' :: !Int
  , di :: !Int, tNext :: !Double, pt :: !Pt', trail :: ![Pt'], pan :: [(Double, Double, Double, Double)] }

main :: IO ()
main = runSketch (sketch "107-06 Tempo and mode" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> pure (startW com0 0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "tempo_mode" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> Double -> World
startW c now = World c { cAuto = True } 120 1 0 0 0 (-1) 0 (now + 5) (plane 120 1 0 0) [] (panel 0 1)

step :: Env -> Double -> World -> (World, [Snd])
step env dt w0 = (w1 { pos = p1, lastN' = ni, pt = q, trail = take 220 (q : trail w1) }, if ni /= lastN' w1 then notes else [])
  where
    now = nowS env
    w1 | cAuto (com w0) && now > tNext w0 =
           let { d = (di w0 + 1) `mod` length demo; (b, m, r) = at' demo d (120, 1, 0); g = if d == 0 then 1 - grp w0 else grp w0 } in w0 { di = d, bpm = b, maj = m, reg = r, tNext = now + 5, grp = g, pan = panel g 1 }
       | otherwise = w0
    r2 = bpm w1 / 60 * 2                      -- 1 秒に鳴る 8 分音符の数
    p1 = pos w1 + min 0.1 dt * r2
    ni = floorI p1
    f = hz (midi (tuneAt ni) (maj w1) (reg w1))
    notes = Tone [(f, 1), (2 * f, 0.4), (3 * f, 0.2), (4 * f, 0.08)] 0 (1.6 / r2) 0.012 0.5
      : [ Tone [(hz (midi d (maj w1) (min 0 (reg w1))), 1)] 0 (4 / r2) 0.05 0.14 | ni `mod` 4 == 0, d <- [-6, -4, -2] ]
    (vx, vy) = plane (bpm w1) (maj w1) (reg w1) (grp w1)
    q = let { (x, y) = pt w1; e = ease dt 0.4; !x' = x + (vx - x) * e; !y' = y + (vy - y) * e } in (x', y')

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Tempo and mode: the same tune on the plane pleasant x aroused" "LEFT RIGHT tempo   M major / minor   UP DOWN register   G group of raters   A auto   R restart   Q sound   S save"
  -- ---- 左：流れる旋律（色 = 快さ、明るさ = 覚醒）
  , panelBox x0 y0 ww h ]
  ++ [ Pictures [seg 90 1 (if key3 then rose else linec) x0 y (x0 + ww) y, if k == 1 || key3 then say (show k) (x0 + (if k == 7 then 24 else 8)) (y - 2) (if key3 then rose else dimc) 14 L else Blank]
     | d <- [-6 .. 15], let { k = (d + 6) `mod` 7 + 1; y = yAt (midi d (maj w) (reg w)); key3 = k `elem` [3, 6, 7] }, y > y0 + 14, y < y0 + h - 2 ]
  ++ [ linePA 120 3 c (clipX [ (x, y) | (q, x, y) <- pts, q <= ni ]), linePA 60 1.5 dimc (clipX [ (x, y) | (q, x, y) <- pts, q >= ni ]) ]
  ++ [ if q == ni then glowDot x y (15 + 5 * d2f (exp (negate (pos w - i2d ni) * 3))) hot 90
       else if q < ni then glowDot x y 9 (mixCol hall c (clampv (1 - i2d (ni - q) * 0.08) 0.15 1)) 20 else ringAt 130 1.5 dimc x y 15
     | (q, x, y) <- pts, x > x0 + 24, x < x0 + ww - 10 ]
  ++ [ seg 90 1 ink (x0 + ww * 0.68) y0 (x0 + ww * 0.68) (y0 + h)
     , say (if maj w > 0 then "major" else "minor") (x0 + 4) (y0 + h + 46) c 28 L
     , say ("tempo " ++ fmtN (bpm w) 0 ++ " beats/min (" ++ fmtN r2 1 ++ " eighth notes per second)") (x0 + 112) (y0 + h + 33) ink 15 L
     , say ("register " ++ (if reg w > 0 then "high (+1 octave)" else if reg w < 0 then "low (-1 octave)" else "middle")) (x0 + 112) (y0 + h + 56) dimc 14 L
     , sayBox "Rose lines = degrees 3, 6 and 7, which the mode changes (one semitone lower in minor). The shape of the tune stays the same." (x0 + 4) (y0 + h + 88) (ww - 10) dimc
  -- ---- 右：快さ × 覚醒の平面
     , radial 24 (\t -> let c1 = mixCol (36, 23, 43) hot t in colA (230 - 174 * d2f t) c1) cx cy r, Color (colA 56 hot) (Pictures corners)
     , frameR 1 linec 2 (cx - r) (cy - r) (2 * r) (2 * r), seg 255 1 linec (cx - r) cy (cx + r) cy, seg 255 1 linec cx (cy - r) cx (cy + r)
     , say "pleasant ->" (cx + r - 8) (cy - 8) dimc 14 R, say "<- unpleasant" (cx - r + 8) (cy - 8) dimc 14 L, say "aroused (up)" (cx + 8) (cy - r + 20) dimc 14 L, say "calm (down)" (cx + 8) (cy + r - 10) dimc 14 L ]
  ++ [ dotA 130 dimc x y 6 | (x, y) <- map toP an ]
  ++ [ dotA (90 * (1 - i2f i / i2f (max 1 (length (trail w))))) hot x y 8 | (i, p) <- ixs (trail w), let (x, y) = toP p ]
  ++ [ glowDot (fst now') (snd now') 10 hot 90, seg 255 2 ink (mx - 8) my (mx + 8) my, seg 255 2 ink mx (my - 8) mx (my + 8)
     , sayFit ("Group " ++ (if grp w == 0 then "A" else "B") ++ " (40 synthetic raters): " ++ (if grp w == 0 then "uses the cue of the mode" else "does not use the mode")) (cx - r) ty ink 14 L (2 * r + 16)
     , say ("mean answer (+)  pleasant " ++ fmtN m0 2 ++ "  aroused " ++ fmtN m1 2) (cx - r) (ty + 26) brass 14 L
     , sayBox "Large dot = the model of this sketch, small dots = single answers (synthetic ratings). \"Minor = sad\" does not hold for every culture or every person." (cx - r) (ty + 54) (2 * r + 10) dimc
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    r2 = bpm w / 60 * 2
    ni = floorI (pos w)
    c = mixCol mist brass ((fst (pt w) + 1) / 2)
    hot = mixCol c rose (clampv (snd (pt w)) 0 1 * 0.7)
    (x0, ww, y0, h) = (40, envW env * 0.56, 100, envH env * 0.6)
    yAt m = y0 + h * (1 - i2f (m - 44) / 46)
    pts = [ (q, x0 + ww * 0.68 + d2f (i2d q - pos w) * ww / 13, yAt (midi (tuneAt q) (maj w) (reg w))) | k <- [-10 .. 5], let q = ni + k, q >= 0 ]
    clipX ps = case ps of                     -- パネルの左右のはしで切る
      ((xa, ya) : (xb, yb) : t)
        | xb <= x0 -> clipX ((xb, yb) : t)
        | xa < x0 -> clipX ((x0, ya + (yb - ya) * (x0 - xa) / (xb - xa)) : (xb, yb) : t)
        | xb > x0 + ww -> [(xa, ya), (x0 + ww, ya + (yb - ya) * (x0 + ww - xa) / (xb - xa))]
        | otherwise -> (xa, ya) : clipX ((xb, yb) : t)
      _ -> ps
    r = min ((envW env - x0 - ww - 80) / 2) (envH env * 0.29)
    (cx, cy) = (x0 + ww + 40 + r, 124 + r)
    toP (a, b) = (cx + d2f a * r, cy - d2f b * r)
    corners = [ Polygon [(cx + sx * r, cy + sy * r), p a, p (a + 0.1)] | (sx, sy, a0) <- [(1, 1, 0), (-1, 1, 1), (-1, -1, 2), (1, -1, 3)], k <- [0 .. 9 :: Int], let { a = i2f k / 10; p u = (cx + r * cos ((a0 + u) * pi / 2), cy + r * sin ((a0 + u) * pi / 2)) } ]
    an = answers (plane (bpm w) (maj w) (reg w) (grp w)) (pan w)
    (m0, m1) = (meanOf (map fst an), meanOf (map snd an))
    (mx, my) = toP (m0, m1)
    now' = toP (pt w)
    ty = cy + r + 34

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c, tNext = nowS env + 5 }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) }, tNext = nowS env + 5 }
  Ch 'r' -> startW c (nowS env)
  ArrR -> manual { bpm = clampv (bpm w + 6) 48 208 }
  ArrL -> manual { bpm = clampv (bpm w - 6) 48 208 }
  Ch 'm' -> manual { maj = negate (maj w) }
  ArrU -> manual { reg = min 1 (reg w + 1) }
  ArrD -> manual { reg = max (-1) (reg w - 1) }
  Ch 'g' -> let g = 1 - grp w in manual { grp = g, pan = panel g 1 }
  _ -> case clickOf env ev of { Just _ -> w { com = firstClick c }; Nothing -> w }
  where
    c = com w
    manual = w { com = c { cAuto = False } }

-- ---------- やってみよう ----------
-- 1. M だけを何度か押そう。動く音は何番目？ 点は、平面のどちらの向きに動く？
-- 2. 速さと調のどちらが、あなたの聞こえ方を大きく変える？ 模型の重み（plane）は、あなたに合っている？
-- 3. G でグループ B にしてから M を押すと、平均の + はどうなる？ これは何を言うための模型だろう
-- 4. ★ tune を自分の旋律に変えよう。3・6・7 番目の音を使わないと、M を押しても何も変わらない

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("長調と短調でちがうのは 3・6・7 番目だけで、どれも半音 1 つ低い", map diff [1 .. 7] == [0, 0, -1, 0, 0, -1, -1])
  , ("この旋律で動く音は 3・6・0（1 つ下の 7）番目だけ。動く音は 6 個以上ある", all (\d -> (diff d /= 0) == (d `elem` [3, 6, 0])) tune && length (filter ((/= 0) . diff) tune) >= 6)
  , ("1 番目はド（60）、0 番目は 1 つ下のシ（59）、8 番目は 1 オクターブ上（72）", midi 1 1 0 == 60 && midi 0 1 0 == 59 && midi 8 1 0 == 72)
  , ("速さを 2 倍にすると、30 秒間の音の数も 2 倍（" ++ show a ++ " → " ++ show b ++ "）", a == 60 && b == 2 * a)
  , ("模型の点はいつも平面の中。速くすると、覚醒は下がらない"
    , and [ all (\(p, q) -> abs p <= 1 && abs q <= 1) ps && and (zipWith (\(_, p) (_, q) -> q >= p - 1e-12) ps (drop 1 ps)) | g <- [0, 1], m <- [-1, 1], r <- [-1, 0, 1], let ps = [ plane t m r g | t <- [48, 56 .. 208] ] ] && snd (plane 180 1 0 0) > snd (plane 60 1 0 0) + 0.5)
  , ("グループ A は調で快さが 1.1 変わり、グループ B では変わらない", near (fst (plane 100 1 0 0) - fst (plane 100 (-1) 0 0)) 1.1 1e-9 && fst (plane 100 1 0 1) == fst (plane 100 (-1) 0 1))
  , ("40 人の平均は模型の値から ±0.12 以内、1 人ずつはばらつく", near (meanOf an) (fst v) 0.12 && maxOf an - minOf an > 0.3) ]
  where
    diff d = midi d (-1) 0 - midi d 1 0
    a = length (onsets 60 30)
    b = length (onsets 120 30)
    v = plane 100 1 0 0
    an = map fst (answers v (panel 0 1))

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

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

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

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

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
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

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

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

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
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
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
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
