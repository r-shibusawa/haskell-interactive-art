-- ============================================
-- 06 情報のにおいをたどる ─ 役に立つことを集めて、ページからページへ。読むほど新しいことは減る。いつあきらめて次へ行く？
-- 1 ページで t 秒読んで得る量 g(t) = G·(1 − e^(−t/τ))。次のページまで移る時間は m 秒。平均の得る速さ R = 得た量 ÷（読む + 移る）。
-- 限界価値の定理：その場の得る速さ g′(t) が、全体の平均の速さ R まで落ちたら去る。はじめから R より遅いページは、読まずに去る。
-- リンクの「におい」が強いほど、良いページへ行ける割合が上がる。g の形、G、τ、においの効き方は、この教材で決めた模型。
-- ← → 移る時間　↑↓ においの強さ　1〜4 あきらめ方　N 別のページ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

goodG, poorG, tau' :: Double
goodG = 10                                    -- ★ 良いページの量 G
poorG = 3                                     -- ★ うすいページの量 G
tau' = 5                                      -- ★ 読み終わりの速さ τ [秒]

rules :: [String]
rules = ["leave at the average rate", "always 3 seconds", "always 20 seconds", "same time on every page (best)"]

gain :: Double -> Double -> Double
gain t g = g * (1 - exp (-t / tau'))

pGood :: Double -> Double                     -- においの強さ 0〜1 → 良いページへ行ける割合
pGood s = 0.35 + 0.6 * clampv s 0 1

stay :: Double -> Double -> Double            -- その場の速さが R に落ちるまでの時間
stay g r = if g / tau' > r then tau' * log (g / tau' / r) else 0

rate :: Double -> Double -> Double -> Double -> Double    -- 平均の得る速さ
rate p m t1 t2 = (p * gain t1 goodG + (1 - p) * gain t2 poorG) / (m + p * t1 + (1 - p) * t2)

data Best = Best { rB, t1B, t2B :: !Double }

mvt :: Double -> Double -> Best               -- R をくり返しで求める
mvt p m = Best r (stay goodG r) (stay poorG r)
  where r = foldl' (\q _ -> rate p m (stay goodG q) (stay poorG q)) 0.01 [1 .. 200 :: Int]

same :: Double -> Double -> Double            -- 1 種類だけのときの接線の条件（二分法）
same p m = fst (foldl' half (0, 60) [1 .. 60 :: Int])
  where
    g = p * goodG + (1 - p) * poorG
    half (a, b) _ = let t = (a + b) / 2 in if g / tau' * exp (-t / tau') * (m + t) - g * (1 - exp (-t / tau')) > 0 then (t, b) else (a, t)

data Page = Page { good :: !Bool, linesP :: [Double], kP :: !Int }

data World = World { move, scent :: !Double, rule, seed :: !Int, pages :: V.Vector Page, at :: !Int, reading :: !Bool, clock, got, total, spin :: !Double, best :: !Best, auto :: !Bool }

start06 :: World
start06 = renew (World 4 0.4 0 1 V.empty 0 True 0 0 0 0 (Best 1 0 0) True)

renew :: World -> World
renew w = w { pages = V.fromList (withSeed (1206 + seed w * 31) (replicateR 60 one)), at = 0, reading = True, clock = 0, got = 0, total = 0, spin = 0, best = mvt p (move w) }
  where
    p = pGood (scent w)
    one = Page <$> fmap (< p) rnd <*> replicateR 9 (fmap (\u -> 0.45 + 0.5 * u) rnd) <*> rndInt 5

pageAt :: World -> Int -> Page
pageAt w i = fromMaybe (Page True [] 0) (pages w V.!? (i `mod` 60))

massOf :: Page -> Double
massOf p = if good p then goodG else poorG

limit :: World -> Bool -> Double              -- このあきらめ方で、1 ページを読む時間
limit w g = case rule w of { 0 -> if g then t1B (best w) else t2B (best w); 1 -> 3; 2 -> 20; _ -> same (pGood (scent w)) (move w) }

advance :: Double -> World -> World           -- dt 秒進める（読む → 移る → 読む …）
advance = go (50 :: Int)
  where
    go n left w
      | n <= 0 || left <= 1e-9 = w
      | clock w + d >= lim - 1e-9 = go (n - 1) (left - d) w1 { at = if reading w then at w else at w + 1, reading = not (reading w), clock = 0 }
      | otherwise = go (n - 1) (left - d) w1
      where
        p = pageAt w (at w)
        lim = if reading w then limit w (good p) else move w
        d = min left (max 0 (lim - clock w))
        w1 = w { clock = clock w + d, total = total w + d, got = if reading w then got w + gain (clock w + d) (massOf p) - gain (clock w) (massOf p) else got w }

main :: IO ()
main = runSketch (sketch "112-06 Following the scent of information" start06)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "foraging" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | total w <= 150 = w
  | auto w = let s = seed w + 1 in renew w { seed = s, rule = (rule w + 1) `mod` 3, move = at' [4, 4, 12, 2] (s `mod` 4) 4, scent = at' [0.4, 0.9, 0.1] (s `mod` 3) 0.4 }
  | otherwise = renew w { seed = seed w + 1 }
  where w = advance (dt * 3) w0 { spin = spin w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start06
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { move = max 1 (move w - 1) }
  ArrR -> hand w { move = min 14 (move w + 1) }
  ArrU -> hand w { scent = min 1 (toFixed 1 (scent w + 0.1)) }
  ArrD -> hand w { scent = max 0 (toFixed 1 (scent w - 0.1)) }
  _ | d >= 1 && d <= 4 -> hand w { rule = d - 1 }
  _ -> w
  where { hand v = renew v { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Following the scent of information" "LEFT RIGHT time to move   UP DOWN scent   1-4 when to leave   N new pages   A auto   R restart   S save"
  , desk w 40 92 wd h, side w (40 + wd + 24) 92 (envW env - wd - 104) h, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env * 0.56; h = envH env - 134 }

desk :: World -> Float -> Float -> Float -> Float -> Picture
desk w x y wd h = Pictures (
  [ panelBox x y wd h, clipBox (x + 1) (y + 1) (wd - 2) (h - 2) 11 ([ page i pg xx (cw * s) (ch * s) k | (k, i, pg, xx, s) <- shownP ]
      ++ [ softDot (x1 + (x2 - x1) * d2f v) (cy - ch * 0.42 + 16 * d2f (sin (v * 9 + i2d k))) 15 kin (0.75 * scent w * (1 - abs (2 * v - 1)))
         | k <- [0 .. 11 :: Int], let { v0 = i2d k / 12 + spin w * 0.13; v = v0 - i2d (floorI v0) } ]) ]
  ++ [ say s1 xx (cy + ch * s / 2 + 20) (if good pg then shu else dimc) 14 C | (_, _, pg, xx, s) <- shownP, let { s1 = if good pg then "a rich page" else "a thin page"; m = textW s1 14 / 2 + 6 }, xx - m > x, xx + m < x + wd ]
  ++ [ say ((if reading w then "reading for " else "moving on for ") ++ fmtN (clock w) 1 ++ " s") bx q ink 16 L, say ("played 3 times faster   page " ++ show (at w + 1)) (bx + bw) q dimc 14 R
     , say "rate here" bx (q + 33) dimc 14 L, hbar (bx + 100) (q + 21) (bw - 160) 13 (inst / 2) kin, say (fmtN inst 2) (bx + bw) (q + 33) ink 14 R
     , seg 255 3 shu xr (q + 14) xr (q + 42), say ("leave when it falls to here: average rate " ++ fmtN r 2) (max (bx + 100) (min (bx + bw - 400) xr)) (q + 60) shu 14 L
     , sayFit ("scent " ++ fmtN (scent w) 1 ++ ": you reach a rich page " ++ fmtN (pGood (scent w) * 100) 0 ++ " % of the time") bx (q + 88) dimc 14 L bw ])
  where
    (cw, ch) = (wd * 0.36, h * 0.62)
    (cx, cy) = (x + wd * 0.5, y + h * 0.44)
    u = if reading w then 0 else d2f (minJerk (clock w / move w))
    shownP = [ (k, i, pageAt w i, cx + (i2f k - u) * wd * 0.46, 1 - 0.22 * min 1 (abs (i2f k - u))) | k <- [-1 .. 2 :: Int], let i = at w + k, i >= 0 ]
    (x1, x2) = (cx + cw * 0.4, cx + wd * 0.46 - cw * 0.3)
    (q, bx, bw) = (y + h - 104, x + 24, wd - 48)
    inst = if reading w then massOf (pageAt w (at w)) / tau' * exp (-clock w / tau') else 0
    r = rB (best w)
    xr = bx + 100 + (bw - 160) * d2f (r / 2)
    page _ p xx pw ph k =                     -- 1 枚のページ：読んだ所は色がつく
      let { px = xx - pw / 2; py = cy - ph / 2; lh = ph * 0.78 / 9
          ; t | k == 0 && reading w = clock w
              | k <= 0 = limit w (good p)
              | otherwise = 0
          ; done = 1 - exp (-t / tau') }
      in Pictures ([ roundA 24 ink 8 (px + 4) (py + 7) pw ph, rectSF (if k == 0 then 2 else 1.4) (if k == 0 then ink else linec) panelc 8 px py pw ph
                   , roundA 255 (if good p then shu else namari) 3 (px + pw * 0.08) (py + ph * 0.05) (pw * (0.4 + 0.08 * i2f (kP p))) (ph * 0.035) ]
         ++ [ Pictures [ roundA 255 (226, 231, 233) 3 lx ly l (lh * 0.45), if on > 0 then roundA 255 (if good p || i `mod` 3 == 0 then (243, 176, 146) else (200, 208, 212)) 3 lx ly (l * on) (lh * 0.45) else Blank ]
            | (i, v) <- ixs (linesP p), let { on = d2f (clampv (done * 9 - i2d i) 0 1); l = pw * 0.84 * d2f v; lx = px + pw * 0.08; ly = py + ph * 0.15 + i2f i * lh } ])

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say "reading time and what you gain" bx (y + 28) ink 15 L, plotAxes g "<- moving  |  reading time [s] ->" "gained" [-10, 0, 10, 20] [0, 5, 10]
  , seg 255 1.5 linec (gX g 0) (gy g) (gX g 0) (gy g + gh g), drawCurve g shu 3 [ (t, gain t goodG) | t <- ts ], drawCurve g namari 3 [ (t, gain t poorG) | t <- ts ] ]
  ++ [ dashPath 6 5 2 aoi [(gX g l, gY g (v + r * (l - t))), (gX g e, gY g (v + r * (e - t)))] | (t, v) <- leave, t > 0, let { l = max (-14) (t - v / r); e = min 24 (t + 5) } ]
  ++ [ dotA 255 (if t > 0 then aoi else badc) (gX g t) (gY g v) 11 | (t, v) <- leave ]
  ++ [ sayFit "blue dashes: slope = average rate R" (gx g + gw g) (gy g + gh g + 57) aoi 14 R (wd - 40), say "when to leave, and the average rate (computed)" bx q ink 14 L ]
  ++ [ Pictures [ sayFit (show (i + 1) ++ " " ++ nm) bx (yy + 16) c 14 L (wd - 96), hbar bx (yy + 22) (wd - 96) 10 (v / 1.4) (if i == rule w then shu else aoi), say (fmtN v 2) (x + wd - 18) (yy + 32) ink 14 R ]
     | (i, (nm, v)) <- ixs (zip rules [r, rate p (move w) 3 3, rate p (move w) 20 20, rate p (move w) s s]), let { yy = q + 10 + i2f i * 40; c = if i == rule w then shu else ink } ]
  ++ [ sayFit ("rate of this walk " ++ fmtN (if total w > 0 then got w / total w else 0) 2 ++ " (" ++ fmtN (got w) 0 ++ " in " ++ fmtN (total w) 0 ++ " s)") bx (q + 190) ink 14 L (wd - 36)
     , sayBox ("Leave a rich page after " ++ fmtN (t1B (best w)) 1 ++ " s, a thin one after " ++ fmtN (t2B (best w)) 1 ++ " s. The harder it is to move, the longer you stay.") bx (q + 214) (wd - 36) dimc ])
  where
    bx = x + 18
    g = G { gx = x + 44, gy = y + 60, gw = wd - 64, gh = h * 0.36, gx0 = -14, gx1 = 24, gy0 = 0, gy1 = 10.5 }
    ts = [0, 0.25 .. 24]
    r = rB (best w)
    leave = [(t1B (best w), gain (t1B (best w)) goodG), (t2B (best w), gain (t2B (best w)) poorG)]
    q = gy g + gh g + 88
    p = pGood (scent w)
    s = same p (move w)

-- ---------- やってみよう ----------
-- 1. 移る時間を 1 秒と 14 秒にすると、去る時機はどう変わる？
-- 2. においを 0 から 1 に上げると、うすいページは何秒読む？ 0 秒になるのはなぜ？
-- 3. 2（3 秒）と 3（20 秒）で、いちばん損をするのはどんなとき？
-- 4. ★ goodG と poorG を両方 2 倍にすると、去る時機は変わる？ 予想してからためそう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("限界価値の定理の答えは、総当たり（200 × 100 通り）でいちばん速い去り方と一致", and [ top <= rB b + 1e-9 && near top (rB b) (2e-3 * rB b) && near a1 (t1B b) 0.3 && near a2 (t2B b) 0.4 | (p, m) <- cs, let { b = mvt p m; (top, a1, a2) = brute p m } ])
  , ("読む価値のあるページでは、去る時の速さ = 平均の速さ R", and [ t <= 0 || near (g / tau' * exp (-t / tau') / rB b) 1 1e-6 | (p, m) <- cs, let b = mvt p m, (g, t) <- [(goodG, t1B b), (poorG, t2B b)] ])
  , ("1 種類だけなら、移る時間のぶん左の点から引いた接線の接点で去る", near (gain s1 goodG / (4 + s1)) (goodG / tau' * exp (-s1 / tau')) 1e-9 && near s1 (t1B (mvt 1 4)) 1e-6)
  , ("移る時間が長いほど、長くとどまり、平均の速さは下がる", steps (\a b -> t1B b > t1B a && rB b < rB a) (map (mvt 0.6) [1, 3, 6, 10, 14]))
  , ("においが強いほど平均の速さが上がり、うすいページには長くいない", steps (\a b -> rB b > rB a && t2B b <= t2B a) [ mvt (pGood v) 4 | v <- [0, 0.3, 0.6, 1] ])
  , ("はじめの速さが R より遅いページは、読まずに去る", t2B (mvt 0.8 2) == 0 && poorG / tau' < rB (mvt 0.8 2))
  , ("どの「いつも同じ秒数」も、定理の去り方より速くはならない", and [ rate p m t t <= rB (mvt p m) + 1e-9 | (p, m) <- cs, t <- [0.5, 1 .. 39.5] ]) ]
  where
    cs = [(0.5, 2), (0.5, 6), (0.8, 4), (0.35, 14)]
    brute p m = foldl' (\q@(t, _, _) (a, b) -> let v = rate p m a b in if v > t then (v, a, b) else q) (0, 0, 0) [ (i2d i * 0.125, i2d j * 0.125) | i <- [0 .. 200 :: Int], j <- [0 .. 100 :: Int] ]
    s1 = same 1 4
    steps f l = and (zipWith f l (drop 1 l))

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

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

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

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

dashPath :: Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture    -- 点線の折れ線（on だけ描いて off だけあける）
dashPath on off wt c = Pictures . go True on
  where
    go pen left ((x1, y1) : (x2, y2) : r)
      | l <= left = [ s | pen, l > 0, let s = seg 255 wt c x1 y1 x2 y2 ] ++ go pen (left - l) ((x2, y2) : r)
      | otherwise = let { t = left / l; p@(mx, my) = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t) } in [ seg 255 wt c x1 y1 mx my | pen ] ++ go (not pen) (if pen then off else on) (p : (x2, y2) : r)
      where l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
    go _ _ _ = []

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
