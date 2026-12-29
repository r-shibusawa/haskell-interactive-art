-- ============================================
-- 12 いま声をかけてよい？ ─ 積み木を組む生きものに、鳥が手紙を届ける。作業の途中で声をかけるとじゃまになり、区切りまで待つとじゃまは小さい。
-- けれど、待たせすぎると用事に間に合わない。急ぎの手紙はすぐに、のんびりした手紙は区切りまで。
-- 「つり合い」の決まり：待たせた損が、途中でじゃまする損の差（1 − 0.1）と同じになったら、もう待たずに届ける。
-- 区切りがいつ来るかを知らなくても、あとから全部を知って決めた「いちばん良い届け方」の 2 倍より悪くならない。
-- 損の数字は、この教材で決めた模型。1〜4 決まり　← → 急ぎの重み　N 別の 1 分　A 自動　R はじめから　S 画像を保存（SVG）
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

midCost, edgeCost, lenS :: Double
midCost = 1                                   -- ★ 途中でじゃまする損
edgeCost = 0.1                                -- ★ 区切りで声をかける損
lenS = 60                                     -- 1 回の長さ [秒]

data Kind = Kind { kName :: String, kMax, kRate :: Double, kCol :: RGB }

kinds :: [Kind]                               -- ★ 種類、待ってよい長さ（秒）、1 秒待たせる損、色
kinds = [Kind "urgent" 0.3 5 badc, Kind "normal" 9 0.16 kaki, Kind "relaxed" 22 0.03 tatami]

kindOf :: Int -> Kind
kindOf k = fromMaybe (Kind "" 9 0.16 kaki) (listToMaybe (drop k kinds))

rules :: [(String, String)]
rules =
  [ ("deliver at once", "No waiting, but it keeps disturbing."), ("wait for a break", "But never longer than the letter allows.")
  , ("balance", "Until the cost of waiting equals the extra cost of disturbing."), ("in batches", "Every 15 s (never longer than the letter allows).") ]

data Mail = Mail { mT :: !Double, mK :: !Int } deriving (Eq, Show)
data Day = Day { cuts :: ![Double], mails :: ![Mail] } deriving (Eq, Show)     -- 作業の区切りの時刻と、12 通の手紙

makeDay :: Int -> Day
makeDay seed = withSeed (1200 + seed) (do
  cs <- grow 0
  ms <- mapM (\i -> do { u <- rnd; v <- rnd; pure (Mail ((i2d i + 0.15 + 0.7 * v) * (lenS - 6) / 12) (if u < 0.2 then 0 else if u < 0.65 then 1 else 2)) }) [0 .. 11 :: Int]
  pure (Day cs ms))
  where grow c | c < lenS + 40 = rnd >>= \u -> fmap (c :) (grow (c + 3.5 + 7 * u))
               | otherwise = pure [c]

nextCut :: Day -> Double -> Double
nextCut d t = fromMaybe (1 / 0) (listToMaybe (dropWhile (< t) (cuts d)))

-- いつ届けるか。区切りの時刻は、来るまでわからない前提（min で書けるのは、来たらその場で届けるという意味）
whenTo :: Day -> Mail -> Int -> Double -> Double
whenTo d m rule pr = case rule of
  0 -> mT m
  1 -> min c (mT m + l)
  2 -> min c (mT m + min l ((midCost - edgeCost) / (kRate k * pr)))
  _ -> min (mT m + l) (15 * i2d (ceiling (mT m / 15) :: Int))
  where { k = kindOf (mK m); l = kMax k; c = nextCut d (mT m) }

data Sent = Sent { sMail :: !Mail, sT :: !Double, sMid :: !Bool, sWait, sDis, sLate :: !Double }   -- 届けた時刻、途中か、待たせた長さ、じゃまの損、待たせた損

costOf :: Day -> Mail -> Double -> Double -> Sent
costOf d m pr t = Sent m t mid (t - mT m) (if mid then midCost else edgeCost) (kRate (kindOf (mK m)) * pr * (t - mT m))
  where mid = not (any (\c -> abs (c - t) < 1e-9) (cuts d))

total :: Sent -> Double
total s = sDis s + sLate s

bestOf :: Day -> Double -> Mail -> Double     -- あとから全部を知って決めたときの、いちばん小さい損
bestOf d pr m = if c <= mT m + kMax (kindOf (mK m)) then min now (total (costOf d m pr c)) else now
  where { c = nextCut d (mT m); now = total (costOf d m pr (mT m)) }

data Result = Result { rList :: ![Sent], rMid :: !Int, rDis, rLate, rBest :: !Double }

deliver :: Day -> Int -> Double -> Result
deliver d rule pr = Result l (length (filter sMid l)) (sumOf (map sDis l)) (sumOf (map sLate l)) (sumOf (map (bestOf d pr) (mails d)))
  where l = [ costOf d m pr (whenTo d m rule pr) | m <- mails d ]

data World = World { rule, seed :: !Int, press, clock :: !Double, day :: !Day, res :: ![Result], auto :: !Bool }

start12 :: World
start12 = renew (World 2 1 1 6 (Day [] []) [] True)

renew :: World -> World
renew w = w { day = d, res = [ deliver d r (press w) | r <- [0 .. 3] ] }
  where d = makeDay (seed w)

main :: IO ()
main = runSketch (sketch "111-12 Is it a good time to talk?" start12)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "gentle_interrupt" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | c > lenS + 2 = let r = (rule w + 1) `mod` 4 in if not (auto w) then w { clock = 0 } else if r == 0 then renew w { clock = 0, rule = 0, seed = seed w + 1 } else w { clock = 0, rule = r }
  | auto w && q /= floorI (clock w / 15) && c > 1 = w { clock = c, rule = at' [2, 0, 1, 3] (q `mod` 4) 2 }
  | otherwise = w { clock = c }
  where { c = clock w + dt; q = floorI (c / 15) }

rowsY :: Env -> (Float, Float)                -- 下の 4 段の上の端と、1 段の高さ
rowsY env = let ty = 90 + envH env * 0.45 + 38 in (ty, (envH env - ty - 40) / 4)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = let { (ty, th) = rowsY env; i = floorI (f2d ((my - ty) / th)) } in if mx > 34 && mx < 50 + envW env * 0.62 && i >= 0 && i < 4 then m { rule = i } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start12
      Ch 'n' -> renew m { seed = seed w + 1, clock = 0 }
      ArrL -> renew m { press = max 0.25 (press w / 2) }
      ArrR -> renew m { press = min 8 (press w * 2) }
      _ | d >= 1 && d <= 4 -> m { rule = d - 1 }
      _ -> w
  where { m = w { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env, hudTitle env "Is it a good time to talk?" "1-4 rule   LEFT RIGHT weight of urgency   N another minute   A auto   R restart   S save"
  , clipBox x y wd h 16 (
      [ hills x y wd (h * 0.72) 1, gradBox x (y + h * 0.68) wd (h * 0.32) (216, 178, 124) (180, 138, 88) ]
      ++ [ tower (x + wd * (0.05 + 0.055 * i2f k)) (by - h * 0.13) (h * 0.05) 6 (ci - 1 - k) 0 | k <- [0 .. min 4 ci - 1] ]
      ++ [ tower bx by bs done ci sh ]
      ++ [ roundA 255 (mixCol (blockCol (done + ci)) (255, 250, 230) 0.2) 4 (x + wd * 0.31 + (bx - x - wd * 0.31) * q - bs / 2 + sh) (by - bs * (1.4 + i2f done * q + 1.6 * sin (pi * q)) + bs * 0.4) bs (bs * 0.96) | done < 6, let q = d2f (smooth01 hold) ]
      ++ [ critter (x + wd * 0.28 + sh) by (h * 0.42) (232, 186, 134) calm { look = if hit then (1, -1) else (0.7, 0.2 - 0.1 * i2d done), open = if hit then 0.9 else 0, arm = (0, if hit then 0.9 else 0.4 + 0.3 * sin (hold * pi)), blink = if fmod t 3.7 < 0.12 then 1 else 0 }
         , seg 255 7 branch px (py + 6) (x + wd) (py - 8), seg 255 3 branch (px + wd * 0.12) py (px + wd * 0.16) (py - 26) ]
      ++ [ bird (px + 34 + i2f i * 62) (py - 5 - 2.4 * i2f i) (h * 0.085) (kCol (kindOf (mK (sMail s)))) 0 | (i, s) <- ixs waiting ]
      ++ concat [ [ bird sx sy (h * 0.085) (kCol (kindOf (mK (sMail s)))) (t * 22), say (if sMid s then "Now!?" else "Time for a break") sx (sy - 40) (if sMid s then badc else okc) 16 C ]
                | s <- just, let { g = d2f (clampv ((t - sT s) / 0.5) 0 1); sx = px + 40 + (x + wd * 0.42 - px - 40) * g; sy = py - 20 - 30 * sin (pi * g) + (y + h * 0.4 - py) * g } ]
      ++ [ say ("tower " ++ show (ci + 1) ++ ":  " ++ fmtN (a1 - t) 0 ++ " s to the next break (the birds do not know)") (x + 16) (y + 26) ink 14 L ]
      ++ [ say (show (length waiting) ++ " waiting") (x + wd - 16) (y + 26) ink 14 R | not (null waiting) ])
  , frameP x y wd h
  -- ---- 下：4 つの決まりの 1 分間
  , sayFit "the same minute under 4 rules (bar = a break,  ring = letter arrives,  dot = delivered,  cross = disturbed)" x (ty - 12) ink 14 L wd ]
  ++ concat [ [ if on then roundA 32 kaki 8 (x - 6) q (wd + 12) (th - 2) else Blank, say (show (k + 1) ++ " " ++ nm) x (q + 14) (if on then kaki else dimc) 14 L, seg 255 6 linec x my (x + wd) my ]
              ++ [ seg 255 1.5 ink (tX c) (my - 9) (tX c) (my + 9) | c <- cuts (day w), c <= lenS ]
              ++ [ Pictures (seg 255 3 c xa my xb my : ringAt 255 1.5 c xa my 7 : if sMid s then [seg 255 3 c (xb - 5) (my - 5) (xb + 5) (my + 5), seg 255 3 c (xb - 5) (my + 5) (xb + 5) (my - 5)] else [dotA 255 c xb my 12])
                 | s <- rList r, let { c = kCol (kindOf (mK (sMail s))); xa = tX (mT (sMail s)); xb = tX (sT s) } ]
              ++ [ seg 160 1.5 kaki (tX (min t lenS)) (q + 2) (tX (min t lenS)) (q + th - 4) ]
            | (k, (r, (nm, _))) <- ixs (zip (res w) rules), let { q = ty + i2f k * th; my = q + th * 0.66; on = k == rule w } ]
  -- ---- 右：損の内わけ
  ++ [ say "cost of the minute (smaller is better)" rx (y + 16) ink 15 L ]
  ++ [ Pictures [ panelR 10 rx q rw (sp - 8), if on then frameR 2.5 kaki 10 rx q rw (sp - 8) else Blank, say (show (k + 1) ++ " " ++ nm) (rx + 12) (q + 22) (if on then kaki else ink) 14 L, say ("disturbed " ++ show (rMid r)) (rx + rw - 12) (q + 22) dimc 14 R
                , roundA 255 kuwa 3 (rx + 12) (q + 32) a 14, roundA 255 aiiro 3 (rx + 12 + a) (q + 32) b 14, say (fmtN (rDis r + rLate r) 1) (rx + rw - 12) (q + 46) ink 16 R ]
     | (k, (r, (nm, _))) <- ixs (zip (res w) rules), let { q = y + 34 + i2f k * sp; on = k == rule w; a = d2f (rDis r / mx) * (rw - 84); b = d2f (rLate r / mx) * (rw - 84) } ]
  ++ [ roundA 255 kuwa 3 rx (q0 - 10) 12 12, say "disturbing" (rx + 18) (q0 + 1) ink 14 L, roundA 255 aiiro 3 (rx + 124) (q0 - 10) 12 12, say "waiting" (rx + 142) (q0 + 1) ink 14 L
     , sayFit ("smallest possible, known afterwards: " ++ fmtN (maybe 0 rBest cur) 1) rx (q0 + 26) okc 14 L rw, say ("weight of urgency x " ++ fmtN (press w) 2) rx (q0 + 50) ink 14 L ]
  ++ [ Pictures [dotA 255 (kCol k) (rx + 6 + 92 * i2f i) (q0 + 70) 11, say (kName k) (rx + 16 + 92 * i2f i) (q0 + 75) ink 14 L] | q0 + 74 < envH env - 70, (i, k) <- ixs kinds ]
  ++ [ sayBox (maybe "" snd (listToMaybe (drop (rule w) rules))) rx (q0 + 104) rw dimc | q0 + 130 < envH env - 30 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 90, envW env * 0.62, envH env * 0.45)
    t = clock w
    ci = max 0 (length (takeWhile (<= t) (cuts (day w))) - 1)
    a0 = at' (cuts (day w)) ci 0
    a1 = at' (cuts (day w)) (ci + 1) (a0 + 5)
    u = (t - a0) / (a1 - a0)
    cur = listToMaybe (drop (rule w) (res w))
    sent = maybe [] rList cur
    just = filter (\s -> t >= sT s && t - sT s < 1.4) sent
    waiting = filter (\s -> t >= mT (sMail s) && t < sT s) sent
    hit = any sMid just
    by = y + h * 0.9
    done = min 6 (floorI (u * 6 + 0.0001))
    hold = u * 6 - i2d done
    bx = x + wd * 0.42
    bs = h * 0.105
    sh = if hit then d2f (3 * sin (t * 50)) else 0
    (px, py) = (x + wd * 0.62, y + h * 0.36)
    branch = mixCol kigi ink 0.35
    (ty, th) = rowsY env
    tX v = x + d2f (v / lenS) * wd
    rx = x + wd + 40
    rw = envW env - rx - 36
    mx = foldl' max 1 [ rDis r + rLate r | r <- res w ]
    sp = min 78 ((h + 130) / 4)
    q0 = y + 34 + 4 * sp + 14

blockCol :: Int -> RGB
blockCol k = at' [(214, 120, 70), (120, 146, 84), (84, 108, 160)] (k `mod` 3) kaki

tower :: Float -> Float -> Float -> Int -> Int -> Float -> Picture     -- 積み木の塔
tower x y s n c sh = Pictures (concat [ [roundA 255 (blockCol (k + c)) 4 bx (y - s * i2f (k + 1)) s (s * 0.96), roundA 50 (255, 255, 255) 4 bx (y - s * i2f (k + 1)) s (s * 0.24)] | k <- [0 .. n - 1], let bx = x - s / 2 + sh * i2f k / 6 + 3 * sin (i2f k * 2.3 + i2f c) ])

bird :: Float -> Float -> Float -> RGB -> Double -> Picture             -- 手紙をくわえた鳥（fl = 羽ばたき）
bird x y s c fl = Pictures
  [ ell 255 light x (y - s * 0.7) (s * 1.7) (s * 1.35), polyA 255 light [(x + s * 0.7, y - s * 0.8), (x + s * 1.5, y - s * 1.1), (x + s * 0.8, y - s * 0.4)]
  , turnAt (x + s * 0.1) (y - s * 0.75) (if fl /= 0 then sin fl * 0.9 - 0.4 else 0.25) [ell 255 (mixCol c ink 0.3) (s * 0.3) 0 (s * 1.1) (s * 0.6)]
  , ell 255 ink (x - s * 0.45) (y - s * 0.95) (s * 0.16) (s * 0.18), polyA 255 (230, 170, 60) [(x - s * 0.8, y - s * 0.86), (x - s * 1.12, y - s * 0.72), (x - s * 0.8, y - s * 0.62)]
  , roundA 255 (255, 252, 244) 2 (x - s * 1.7) (y - s * 0.72) (s * 0.8) (s * 0.56), frameR 1.5 c 2 (x - s * 1.7) (y - s * 0.72) (s * 0.8) (s * 0.56)
  , linePA 255 1.5 c [(x - s * 1.7, y - s * 0.72), (x - s * 1.3, y - s * 0.42), (x - s * 0.9, y - s * 0.72)] ]
  where light = mixCol c (255, 250, 236) 0.2

-- ---------- やってみよう ----------
-- 1. 1 と 2 をくらべよう。じゃまの回数と、待たせた長さは、どう入れかわる？
-- 2. 急ぎの重みを 8 倍にすると、いちばん良い決まりは変わる？
-- 3. ★ kinds に「電話」や「ゲームの知らせ」を足すとしたら、待ってよい長さは？ それを決めるのは、送る人？ 受ける人？
-- 4. 作業の区切りを機械に見張られるのは、うれしいことだろうか。どこまでなら知られてよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの決まりも、待ってよい長さをこえない（" ++ show n ++ " 通）", and [ sWait s <= kMax (kindOf (mK (sMail s))) + 1e-9 && sWait s >= -1e-9 | (_, _, _, s) <- every ] && all (\(_, _, _, r) -> length (rList r) == 12) runs && n == 60 * 3 * 4 * 12)
  , ("区切りまで待つと、途中でじゃまする回数は、すぐ届けるときの 6 割以下", mids 1 < 0.6 * mids 0 && mids 0 > 600)
  , ("つり合いの決まりは、あとから知って決めた最小の 2 倍をこえない（1 通ごと）", and [ total s <= 2 * bestOf d pr (sMail s) + 1e-9 | (d, pr, 2, s) <- every ])
  , ("その最小より小さい損の届け方はなかった（決まり 1〜3）", and [ total s >= bestOf d pr (sMail s) - 1e-9 | (d, pr, r, s) <- every, r /= 3 ])
  , ("急ぎの手紙は、どの決まりでも 0.3 秒以内", all ((<= 0.31) . sWait) urgent && length urgent > 200)
  , ("60 回の合計では、つり合いの損は、すぐ届けるより小さい", tot 2 < 0.9 * tot 0)
  , ("同じ種なら同じ 1 分、ちがう種ならちがう 1 分", makeDay 4 == makeDay 4 && makeDay 4 /= makeDay 5) ]
  where
    runs = [ (d, pr, r, deliver d r pr) | s <- [1 .. 60], let d = makeDay s, pr <- [0.25, 1, 4], r <- [0 .. 3 :: Int] ]
    every = [ (d, pr, r, s) | (d, pr, r, o) <- runs, s <- rList o ]
    n = length every
    urgent = [ s | (_, _, _, s) <- every, mK (sMail s) == 0 ]
    mids k = sumOf [ i2d (rMid o) | (_, 1, r, o) <- runs, r == k ]
    tot k = sumOf [ rDis o + rLate o | (_, 1, r, o) <- runs, r == k ]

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
