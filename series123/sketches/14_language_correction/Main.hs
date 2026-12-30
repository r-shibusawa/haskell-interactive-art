-- ============================================
-- 14 「もう少し左、ゆっくり」 ─ ことばの手直しを、動きの数字の変化になおす。「左」「右」「ゆっくり」「速く」は向き、「もう少し」「もっと」「ずっと」は大きさ。知らないことばは、何も変えない。
-- でも、「もう少し」が何 cm かは、人によってちがう。いつも同じ幅で動くロボットは、大またの人にはおそすぎ、小またの人には行きすぎる。
-- 青いロボットは、次に言われたことばから「この人のもう少しは、どれくらい？」も推し量る。横の動きで分かった大きさは、速さの手直しにも役立つ。ことばの選び方は、この教材で決めた模型。
-- 1〜4 左・右・ゆっくり・速く　Z X 大きさのことば　← → 先生の「もう少し」　N 別の先生　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (foldM, forM)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

-- ことばの表（日本語、画面のローマ字、英語のめやす）
degrees :: [(String, String, String, Int)]    -- 大きさのことば：何倍か
degrees = [("もう少し", "mou sukoshi", "a bit more", 1), ("もっと", "motto", "more", 2), ("ずっと", "zutto", "much more", 4)]

turns :: [(String, String, String, (Int, Int))]              -- 向きのことば：(どの数字か、向き)。数字 0 = 道のふくらみ、1 = 速さ
turns = [("左", "hidari", "left", (0, 1)), ("右", "migi", "right", (0, -1)), ("ゆっくり", "yukkuri", "slowly", (1, -1)), ("速く", "hayaku", "fast", (1, 1))]

fixed, fuzz :: Double                         -- ★ いつも同じロボットの「もう少し」、ことばの選び方のゆらぎ
fixed = 0.12
fuzz = 0.6

says :: [Int]                                 -- 先生が言えることば（「もう少し」いくつ分か。0 = いいね）
says = [-4, -2, -1, 0, 1, 2, 4]

ng, nt :: Int                                 -- 「もう少し」の大きさの候補と、望みの場所の候補
ng = 14
nt = 61

gs, ts :: U.Vector Double
gs = U.generate ng (\i -> 0.04 * 9 ** (i2d i / i2d (ng - 1)))
ts = U.generate nt (\i -> -1 + i2d i / 30)

type P2 = (Double, Double)

-- ---- ことば → 数字の変化
parse :: String -> (Int, Int)                 -- 「もう少し左、もっとゆっくり」→ (ふくらみの変化, 速さの変化)（単位は「もう少し」）
parse s = foldl' add (0, 0) [ (d, k * v) | part <- pieces s, let k = foldl' (\q (w, _, _, m) -> if w `inside` part then m else q) 1 degrees, (w, _, _, (d, v)) <- turns, w `inside` part ]
  where
    add (a, b) (d, v) = if d == 0 then (a + v, b) else (a, b + v)
    pieces t = case break (== '、') t of { (a, _ : r) -> a : pieces r; (a, _) -> [a] }
    inside w t = any (\n -> take (length w) (drop n t) == w) [0 .. length t - length w]

phrase :: (Int, Int) -> (String, String)      -- 数字の変化 → 画面のことば（ローマ字と、英語のめやす）
phrase (a, b) = if null ws then ("ii ne", "good") else (joinWith ", " (map fst ws), joinWith ", " (map snd ws))
  where ws = [ (r ++ " " ++ r', e ++ " " ++ e') | (d, v) <- [(0, a), (1, b)], v /= 0, (_, r, e, m) <- degrees, m == abs v, (_, r', e', (d', s)) <- turns, d' == d, s == signum v ]

-- ---- 先生（合成）：のこりのずれ gap を、自分の「もう少し」size で数えて、近いことばを選ぶ
wordP :: Double -> Double -> [Double]
wordP gap size = if s > 1e-200 then map (/ s) e else [ if a == (if gap > 0 then 4 else -4) then 1 else 0 | a <- says ]
  where { e = [ exp (-(gap / size - i2d a) * (gap / size - i2d a) / (2 * fuzz * fuzz)) | a <- says ]; s = sumOf e }

speak :: P2 -> P2 -> Double -> Rand (Int, Int)
speak x want size = (,) <$> one (fst want - fst x) <*> one (snd want - snd x)
  where { one gap = fmap (\u -> go (0 :: Int) u (wordP gap size)) rnd
        ; go k u (p : r) | k < 6 && u > p = go (k + 1) (u - p) r
        ; go k _ _ = at' says k 0 }

memo :: U.Vector Double                       -- ことばの確率の表（計算しておく）：[大きさ][ずれの番号][ことば]
memo = U.fromList [ p | g <- U.toList gs, i <- [0 .. 400 :: Int], p <- wordP (i2d (i - 200) / 100) g ]

-- ---- ロボット：「もう少し」の大きさと、望みの場所を、いっしょに推し量る
data Bot = Bot { smart :: !Bool, pos :: !P2, w0, w1 :: !(U.Vector Double), logs :: [P2], heard :: [(Int, Int)] }

newBot :: Bool -> Bot
newBot s = Bot s (0, 0) one one [(0, 0)] [] where one = U.replicate (ng * nt) 1

hear :: (Maybe Int, Maybe Int) -> Bot -> Bot  -- Nothing = その数字のことは、何も言われていない
hear (a, b) q = x `seq` q' { pos = x, logs = logs q ++ [x], heard = heard q ++ [(fromMaybe 0 a, fromMaybe 0 b)] }
  where
    (x0, x1) = pos q
    q' = if smart q then q { w0 = learn x0 a (w0 q), w1 = learn x1 b (w1 q) } else q
    x | smart q = let (_, _, p) = belief q' in p
      | otherwise = let { !u = plain x0 a; !v = plain x1 b } in (u, v)
    plain v c = clampv (v + i2d (fromMaybe 0 c) * fixed) (-1) 1

learn :: Double -> Maybe Int -> U.Vector Double -> U.Vector Double
learn _ Nothing w = w
learn x (Just a) w = U.map (/ top) new
  where
    k = fromMaybe (if a > 0 then 5 else 1) (elemIndex (max (-4) (min 4 a)) says)
    cols = U.map (\t -> jsRound (clampv (t - x) (-2) 2 * 100) + 200) ts
    new = U.imap (\i v -> let (g, t) = i `divMod` nt in v * (memo U.! ((g * 401 + cols U.! t) * 7 + k) + 1e-6)) w
    top = U.foldl' max 0 new

belief :: Bot -> ([Double], Double, P2)       -- 「もう少し」の大きさの確からしさ、その見積もり、望みの場所の見積もり
belief q = (g, exp (sumOf (zipWith (\v s -> v * log s) g (U.toList gs))), (x, y))
  where
    rows w = [ (U.sum r, U.sum (U.zipWith (*) r ts)) | i <- [0 .. ng - 1], let r = U.slice (i * nt) nt w ]
    (ra, rb) = (rows (w0 q), rows (w1 q))
    g0 = zipWith (\(a, _) (b, _) -> a * b) ra rb
    g = map (/ sumOf g0) g0
    place r = clampv (sumOf (zipWith (\v (s, m) -> v * m / s) g r)) (-1) 1
    !x = place ra
    !y = place rb

miss :: P2 -> P2 -> Double
miss (a, b) (c, d) = hyp (a - c) (b - d)

wish :: Rand P2
wish = do { a <- rnd; b <- rnd; u <- rnd; v <- rnd; pure ((if a < 0.5 then 1 else -1) * (0.35 + 0.5 * u), (if b < 0.5 then 1 else -1) * (0.3 + 0.5 * v)) }

data Race = Race { runs :: !Int, sums :: [[Double]] }        -- 8 回の手直しの、ずれの合計（学ぶ、いつも同じ）

race0 :: Race
race0 = Race 0 (replicate 2 (replicate 9 0))

run1 :: Double -> Race -> Race
run1 size r = sumOf (map sumOf new) `seq` Race (runs r + 1) new
  where
    new = [ zipWith (+) s (withSeed (runs r * 17 + 300) (wish >>= \w -> go w (8 :: Int) (newBot (m == 0)))) | (m, s) <- ixs (sums r) ]
    go w n q | n == 0 = pure [miss (pos q) w]
             | otherwise = do { a <- speak (pos q) w size; fmap (miss (pos q) w :) (go w (n - 1) (hear (both a) q)) }

both :: (Int, Int) -> (Maybe Int, Maybe Int)
both (a, b) = (Just a, Just b)

data World = World { auto :: !Bool, size' :: !Double, seed :: !Int, want' :: !P2, bots :: [Bot], lap :: !Int, clock :: !Double, race :: !Race, own :: !Bool, word :: !Int, next :: [(Int, Int)], turn' :: !Int, wait :: !Double, dice :: !Rng }

begin :: World -> World
begin w = w { want' = a, dice = g, bots = [newBot True, newBot False], lap = 0, clock = 0, next = [], wait = 0 } where (a, g) = runRand wish (rngOf (seed w * 83 + 1))

start :: World
start = begin (World True 0.24 1 (0, 0) [] 0 0 race0 False 0 [] 0 0 (rngOf 1))

lapSec :: Double -> Double                    -- 1 周の時間 [秒]
lapSec v = 2.7 * 2 ** (-0.9 * v)

step :: Double -> World -> World
step dt w0'
  | own w = if clock w > t + 0.6 then w { clock = 0 } else w
  | clock w <= t = w
  | wait v <= 1.5 = v
  | lap u < 7 = u
  | auto u = let n = turn' u + 1 in begin u { turn' = n, size' = at' [0.24, 0.05, 0.14] (n `mod` 3) 0.24, race = race0, seed = seed u + 1 }
  | otherwise = begin u
  where
    w = w0' { clock = clock w0' + dt, race = if runs (race w0') < 40 then run1 (size' w0') (race w0') else race w0' }
    t = maxOf [ lapSec (snd (pos q)) | q <- bots w ] + 0.35
    v0 = if null (next w) then let (a, g) = runRand (forM (bots w) (\q -> speak (pos q) (want' w) (size' w))) (dice w) in w { next = a, dice = g, wait = 0 } else w
    v = v0 { wait = wait v0 + dt }
    u = v { bots = zipWith (hear . both) (next v) (bots v), next = [], clock = 0, lap = lap v + 1 }

main :: IO ()
main = runSketch (sketch "123-14 A little more left, slowly" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "language-correction" env (scene env w) >> pure w
      k -> pure (onKey k w) }

onKey :: Btn -> World -> World
onKey k w
  | Just (_, _, _, (d, s)) <- listToMaybe (drop (digitOf k - 1) turns), digitOf k >= 1 =
      let { m' = if own w then m else begin m { own = True }; v = Just (s * at' [1, 2, 4] (word w) 1) } in m' { bots = map (hear (if d == 0 then (v, Nothing) else (Nothing, v))) (bots m'), clock = 0 }
  | otherwise = case k of
      Ch 'a' -> if auto w then w { auto = False } else if own w then start else w { auto = True }
      Ch 'r' -> start
      Ch 'x' -> m { word = min 2 (word w + 1) }
      Ch 'z' -> m { word = max 0 (word w - 1) }
      ArrR -> size (size' w * 1.25)
      ArrL -> size (size' w * 0.8)
      Ch 'n' -> begin m { seed = seed w + 1, own = False }
      _ -> w
  where { m = w { auto = False }; size v = begin m { size' = clampv v 0.04 0.36, own = False, race = race0 } }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "A little more left, slowly" "1-4 left, right, slowly, fast   Z X word of amount   LEFT RIGHT the teacher's \"a bit\"   N another teacher   A auto   R restart   S save"
  , garden (30, 84, ww, hs) w, boardPic (30, 96 + hs, ww, h - hs - 12) w
  , note env (if own w then "1-4: say a word (amount now: " ++ maybe "" (\(_, r, e, _) -> r ++ " = " ++ e) (listToMaybe (drop (word w) degrees)) ++ "). Your words are never saved" else "synthetic teacher; how it picks its words is a model"), autoBadge env (auto w), drawSelfTest env ]
  where { ww = envW env - 60; h = envH env - 124; hs = h * 0.56 }

garden :: Box -> World -> Picture
garden bx@(x, y, w, h) s = Pictures
  [ keepPic (show ("garden", bx)) (clipBox x y w h 10 (
      [ boxA 255 (188, 206, 150) x y w h, boxA 255 (226, 210, 176) x (y + h * 0.1) w (h * 0.8) ]
      ++ [ ell 255 (if odd i then (216, 198, 162) else (234, 220, 190)) (x + fmod (i2f i * 173.3) w) (y + h * 0.14 + fmod (i2f i * 61.7) (h * 0.72)) 16 8 | i <- [0 .. 59 :: Int] ]
      ++ concat [ [ blob px py 30 24 moss, blob (px + 7 * sin (i2f i * 2)) (py - 3) 13 13 (at' [(232, 130, 140), (250, 214, 120), (240, 236, 224)] (i `mod` 3) must) ] | v <- [0.045, 0.955], i <- [0 .. ceiling (w / 34) - 1 :: Int], let { px = x + 16 + i2f i * 34; py = y + h * v } ]))
  , say "left (hidari)" (x + 20) (y + h * 0.24) dimc 15 L, say "right (migi)" (x + 20) (y + h * 0.82) dimc 15 L
  , if own s then Blank else Pictures [ dashPath 6 3 mustd (line b0), say "the path the teacher wants" (px' 0.5) (py' b0 0.5 + (if b0 > 0 then -12 else 24)) mustd 14 C ]
  , Pictures (concatMap bot (reverse (bots s)))
  , manTop (x + w - 62) (y + h * 0.5) pi 60 (nendo 0)
  , Pictures [ Pictures [ bubble r (x + w - 70) (y + h * 0.5 - 38) ink panelc 19 (-0.85), say ("(" ++ e ++ ")") (x + w - 24) (y + h * 0.5 + 52) dimc 15 R ] | Just a <- [listToMaybe (next s)], let (r, e) = phrase a ]
  , say "a dot every 0.2 s (wider apart = faster)" (x + 20) (y + h * 0.89) dimc 14 L, say ("lap " ++ show (lap s + 1)) (x + w - 24) (y + h * 0.88) ink 15 R ]
  where
    fmod a m = a - m * i2f (floor (a / m) :: Int)
    px' u = x + 120 + d2f u * (w - 260)
    py' b u = y + h * 0.5 - d2f (b * sin (pi * u)) * h * 0.36
    line b = [ (px' u, py' b u) | i <- [0 .. 40 :: Int], let u = i2d i / 40 ]
    b0 = fst (want' s)
    bot q | not (smart q) && own s = path
          | smart q = path ++ [ botTop ax ay th 50 1 ]
          | otherwise = path ++ [ botTop ax ay th 38 0.2, dotA 128 ash ax ay 38 ]
      where
        c = if smart q then cob else ash
        (b, v) = pos q
        t = lapSec v
        u = clampv (clock s / t) 0 1
        (ax, ay) = (px' u, py' b u)
        u2 = min 1 (u + 0.01)
        th = if u >= 1 then 0 else f2d (atan2 (py' b u2 - ay) (px' u2 - ax))
        old = drop (length (logs q) - 5) (take (length (logs q) - 1) (logs q))
        path = [ linePA (26 + i2f k * 16) 3 c (line (fst o)) | (k, o) <- ixs old ] ++ [ linePA 170 4 c (line b) ] ++ [ dotA 255 c (px' (k / t)) (py' b (k / t)) 8 | i <- [0 .. floorI (t / 0.2)], let k = i2d i * 0.2, k < t ]

boardPic :: Box -> World -> Picture
boardPic (x, y, w, h) s = Pictures (
  [ board x y w h "", plotAxes g "number of corrections" ("distance from the wish (mean of " ++ show (runs (race s)) ++ ")") [0, 2, 4, 6, 8] [0, 0.3, 0.6, 0.9] ]
  ++ [ drawCurve g c z (zip [0 ..] (map (/ i2d (max 1 (runs (race s)))) v)) | (v, c, z) <- reverse (zip3 (sums (race s)) [chB, chalkd] [4, 3]) ]
  ++ [ legend (gx g + gw g * 0.3) (gy g + 14) [(chB, "learns \"a bit\" too"), (chalkd, "always the same")], plotAxes g2 "size of \"a bit more\"" "how big is this teacher's \"a bit more\"?" [] [] ]
  ++ [ roundA 255 chB 2 (lx v - bw * 0.42) (gy g2 + gh g2 - z) (bw * 0.84) z | (v, p) <- zip (U.toList gs) bel, let z = d2f (p / maxOf bel) * gh g2 * 0.86 ]
  ++ [ say (fmtN v (if v == 0.1 || v == 0.2 then 1 else 2)) (lx v) (gy g2 + gh g2 + 17) chalkd 14 C | v <- [0.05, 0.1, 0.2, 0.35] ] ++ [ dashLine 5 2 chalkd (lx fixed) (gy g2) (lx fixed) (gy g2 + gh g2) ]
  ++ [ starAt chY (lx (size' s)) (gy g2 + 14) 10 | not (own s) ]
  ++ [ say "Table of words" x1 (y + 36) chalk 15 L, sayFit "mou sukoshi x1   motto x2   zutto x4" x1 (y + 60) chalkd 14 L w1, sayFit "hidari +, migi - / hayaku (fast) +, yukkuri (slow) -" x1 (y + 80) chalkd 14 L w1, say "words the blue robot heard" x1 (y + 110) chalk 14 L ]
  ++ [ sayFit (let (r, e) = phrase a in r ++ " (" ++ e ++ ")") x1 (y + 133 + i2f i * 21) (if i == length recent - 1 then chY else chalkd) 14 L w1 | (i, a) <- ixs recent ]
  ++ [ sayFit ("bulge " ++ fmtN (fst (pos q)) 2 ++ "  speed " ++ fmtN (snd (pos q)) 2 ++ (if own s then "" else "   wish " ++ fmtN (fst (want' s)) 2 ++ ", " ++ fmtN (snd (want' s)) 2)) x1 (y + 230) chB 14 L w1 | q <- take 1 (bots s) ]
  ++ [ sayFit ("the teacher's \"a bit\" " ++ fmtN (size' s) 2 ++ "   estimate " ++ fmtN est 2) x1 (y + 252) chalk 14 L w1 | h > 262, not (own s) ])
  where
    g = G (x + 54) (y + 44) (w * 0.26) (h - 100) 0 8 0 0.9
    g2 = G (gx g + gw g + 70) (gy g) (w * 0.24) (h - 100) (log 0.036) (log 0.4) 0 1
    (bel, est, _) = maybe ([1], 0, (0, 0)) belief (listToMaybe (bots s))
    lx v = gX g2 (log v)
    bw = gw g2 / 15
    x1 = gx g2 + gw g2 + 46
    w1 = x + w - 26 - x1
    recent = maybe [] (\q -> drop (length (heard q) - 4) (heard q)) (listToMaybe (bots s))

-- ---------- やってみよう ----------
-- 1. ← で先生の「もう少し」を小さく。灰色のロボットは、どうなる？
-- 2. 1〜4 で自分のことばを言ってみよう。「もう少し」は、思ったとおりの大きさだった？
-- 3. turns に「高く」「低く」を足すには、何を決めればいい？
-- 4. となりの人と、「もう少し」「かなり」を同じ長さの線でかいて、くらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ことばの表：「もう少し左、もっとゆっくり」→ [+1, −2]", parse "もう少し左、もっとゆっくり" == (1, -2))
  , ("反対のことばは、打ち消しあう", parse "もっと左、もっと右" == (0, 0) && parse "もう少し速く、もう少しゆっくり" == (0, 0))
  , ("知らないことばは、何も変えない", parse "もう少しふわっと、きらきら" == (0, 0) && pos (hear (both (parse "ずっとふわふわ")) (newBot False)) == (0, 0))
  , ("ことばの確率の合計は 1。ずれが 0 なら「いいね」がいちばん", and [ all (\d -> near (sumOf (wordP d g)) 1 1e-9) [-1.5, -0.2, 0, 0.4] && argMax (wordP 0 g) == 3 | g <- [0.05, 0.12, 0.3] ])
  , ("植えた「もう少し」の大きさが、6 回の手直しでおよそもどる（1.6 倍以内、大小の順も同じ）", and [ v / g < 1.6 && v / g > 1 / 1.6 | (v, g) <- zip est sizes ] && and (zipWith (<) est (drop 1 est)))
  , ("大また・小またの先生では、大きさも学ぶほうが、4 回の手直しのあと近い", at4 big 0 < at4 big 1 * 0.75 && at4 small 0 < at4 small 1 * 0.9)
  , ("先生の「もう少し」が、ロボットの決めた幅とちょうど同じなら、差は小さい（0.06 より下）", abs (after 6 same 0 - after 6 same 1) < 0.06)
  , ("何も聞いていないとき、望みの見積もりはまん中", let (g, _, (x, _)) = belief (newBot True) in near x 0 1e-9 && near (sumOf g) 1 1e-9) ]
  where
    sizes = [0.06, 0.12, 0.25]
    est = [ exp (meanOf [ log e | k <- [0 .. 19], let (_, e, _) = belief (withSeed (k * 9 + 4) (wish >>= \w -> foldM (\q _ -> fmap (\a -> hear (both a) q) (speak (pos q) w g)) (newBot True) [1 .. 6 :: Int])) ]) | g <- sizes ]
    races g = map (map (/ 30)) (sums (foldl' (\r _ -> run1 g r) race0 [1 .. 30 :: Int]))
    after n r m = at' (at' r m []) n 9
    at4 = after 4
    (big, small, same) = (races 0.3, races 0.05, races fixed)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 同じ絵を作り直さないための、小さな引き出し（名前が同じなら、前に作った絵を使う）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}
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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where { t = a - b; d = t - 2 * pi * i2d (truncate (t / (2 * pi))) }

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- 人とロボット（上から）。th = 向き、s = 直径
botTop :: Float -> Float -> Double -> Float -> Double -> Picture   -- 三角の側の灯りが前。最後は灯りの強さ 0〜1
botTop x y th s li = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) (s * 1.06) s, turnAt x y th [ roundA 255 (60, 58, 64) (s * 0.1) (-s * 0.26) (-s * 0.55) (s * 0.52) (s * 1.1) ], blob x y s s cob
  , turnAt x y th [ roundA 255 (28, 34, 52) (s * 0.1) (s * 0.1) (-s * 0.28) (s * 0.22) (s * 0.56), dotA 255 e (s * 0.21) (-s * 0.13) (s * 0.12), dotA 255 e (s * 0.21) (s * 0.13) (s * 0.12) ] ]
  where e = mixCol (110, 130, 150) (255, 236, 160) li

manTop :: Float -> Float -> Double -> Float -> RGB -> Picture
manTop x y th s c = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) s s, turnAt x y th
  [ blob 0 0 (s * 0.56) s c, blob 0 0 (s * 0.5) (s * 0.5) (mixCol c (255, 240, 220) 0.45), polyA 255 (mixCol c (40, 24, 24) 0.2) [(s * 0.4, 0), (s * 0.27, -s * 0.1), (s * 0.27, s * 0.1)] ] ]
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
dashLine :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 点線（線と間の長さ d、太さ、色）
dashLine d wt c x1 y1 x2 y2 = dashPath d wt c [(x1, y1), (x2, y2)]

dashPath :: Float -> Float -> RGB -> [(Float, Float)] -> Picture   -- 折れ線にそった点線
dashPath d wt c ps0 = Pictures (go 0 True ps0)
  where
    go r on ((x1, y1) : (x2, y2) : ps)
      | l < 1e-3 = go r on ((x2, y2) : ps)
      | l <= left = pic (x2, y2) ++ go (r + l) on ((x2, y2) : ps)
      | otherwise = pic m ++ go 0 (not on) (m : (x2, y2) : ps)
      where
        l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
        left = max 0.01 (d - r)
        m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l)
        pic q = [ lineP wt c [(x1, y1), q] | on ]
    go _ _ _ = []

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture     -- 点線の円（太さ、色、中心、直径）
dashRing wt c x y d = dashPath 5.5 wt c (arcPts x y d d 0 (2 * pi))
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
