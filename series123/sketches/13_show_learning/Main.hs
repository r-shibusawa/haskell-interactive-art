-- ============================================
-- 13 分かったことを見せる ─ テーブルの用意を教わるロボット。8 つのうち 3 つを、まちがえて覚えている。でも先生には、どれか分からない。だから、もう知っていることまで何度も教えてしまう。
-- ロボットが「いま、こう分かっています」と動いて見せれば、先生は足りない所だけを教えられる。教える回数の見こみは、見せないとき（でたらめな順）K/q ×(1 + 1/2 + 1/3)、見せるとき 3/q。
-- ただし、見せるのにも時間がかかる。見せる手間が大きすぎると、だまって教わったほうが早いこともある（そのときも、「いつ終わってよいか」は分からない）。
-- 1〜3 教わり方　← → まちがえている数　↑↓ 見せる手間（つまみでも）　Z X 1 回で覚える割合　N 別のまちがい　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Exception (try)
import Control.Monad (foldM, forM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, foldl', nub, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

things :: [(String, String, (Double, Double))]               -- 物、短い名前、正しい場所
things = [ ("the dish", "dish", (0, 0.1)), ("the cup", "cup", (0.42, -0.34)), ("the spoon", "spn", (0.46, 0.14)), ("the fork", "fork", (-0.44, 0.14)), ("the napkin", "nap", (-0.7, 0.2)), ("the flower", "flw", (0, -0.52)), ("the bread", "brd", (-0.46, -0.32)), ("the salt", "salt", (0.72, -0.26)) ]

nameOf, shortOf :: Int -> String
nameOf i = maybe "" (\(a, _, _) -> a) (listToMaybe (drop i things))
shortOf i = maybe "" (\(_, a, _) -> a) (listToMaybe (drop i things))

kinds :: Int
kinds = length things

ways :: [(String, String, RGB)]               -- 教わり方（札、黒板）
ways = [("hide, random order", "not shown (random order)", (250, 172, 140)), ("hide, all in turn", "not shown (all in turn)", (252, 222, 120)), ("show what it knows", "shows what it has learned", (172, 226, 160))]

chips :: [String]
chips = [ a | (a, _, _) <- ways ]

-- ---- 生徒ロボット：know の i 番 = 覚えているか。先生は、見せてもらわないと知らない
data Pupil = Pupil { know :: [Bool], off :: [(Double, Double)], order :: [Int], count, waste :: !Int, logs :: [(Int, Bool, Bool)] }

pupilR :: Int -> Rand Pupil                   -- m 個を、まちがえて覚えている生徒
pupilR m = do
  js <- forM [kinds - 1, kinds - 2 .. 1] (\i -> fmap ((,) i) (rndInt (i + 1)))
  as <- replicateR kinds rnd
  let p = foldl' (\q (i, j) -> [ at' q (if k == i then j else if k == j then i else k) 0 | k <- [0 .. kinds - 1] ]) [0 .. kinds - 1] js
  pure (Pupil [ k `notElem` take m p | k <- [0 .. kinds - 1] ] [ (0.26 * cos (2 * pi * a), 0.2 * sin (2 * pi * a)) | a <- as ] (sortBy (comparing (\a -> (a * 5 + 3) `mod` 8)) p) 0 0 [])

choice :: Pupil -> Int -> Rand Int            -- 先生が次に教える物
choice q way
  | way == 0 = rndInt kinds
  | way == 1 = pure (at' (order q) (count q `mod` kinds) 0)
  | otherwise = let l = [ i | (i, False) <- ixs (know q) ] in if null l then pure (-1) else fmap (\j -> at' l j 0) (rndInt (length l))

teach :: Pupil -> Int -> Bool -> Pupil
teach q i ok
  | at' (know q) i True = q { count = count q + 1, waste = waste q + 1 }
  | ok = let k = modifyAt i (const True) (know q) in foldr seq () k `seq` q { know = k, count = count q + 1 }
  | otherwise = q { count = count q + 1 }

done :: Pupil -> Bool
done = and . know

whole :: Int -> Int -> Double -> Rand Pupil   -- 全部覚えるまで
whole way m hit = pupilR m >>= go
  where go q | done q || count q >= 2000 = pure q
             | otherwise = do { i <- choice q way; u <- rnd; let { !q' = teach q i (u < hit) }; go q' }

harmonic :: Int -> Double
harmonic m = sumOf [ 1 / i2d i | i <- [1 .. m] ]

expect :: Int -> Int -> Double -> Double      -- 教える回数の見こみ（way 1 の、順番に全部は、下の実験で）
expect way m hit = if way == 0 then i2d kinds / hit * harmonic m else i2d m / hit

minutes :: Int -> Double -> Double -> Double  -- かかる時間（1 回教える = 1。見せるなら、その前に毎回 show）
minutes way lessons sh = lessons * (if way == 2 then 1 + sh else 1)

data World = World { auto :: !Bool, way' :: !Int, lack :: !Int, showing, hit' :: !Double, seed :: !Int, q' :: !Pupil, now :: !Int, okay, was, did :: !Bool, t' :: !Double, turn, tries :: !Int, sums :: [Double], dice :: !Rng, held :: !Int }

begin, next, fresh :: World -> World
begin w = next w { q' = p { off = [ if k then (0, 0) else o | (k, o) <- zip (know p) (off p) ] }, dice = g } where (p, g) = runRand (pupilR (lack w)) (rngOf (seed w * 71 + 5))
next w = w { now = i, okay = u < hit' w, was = i < 0 || at' (know (q' w)) i True, did = False, t' = 0, dice = g }
  where ((i, u), g) = runRand ((,) <$> (if done (q' w) then pure (-1) else choice (q' w) (way' w)) <*> rnd) (dice w)
fresh w = w { tries = 0, sums = [0, 0, 0] }

lessonT :: World -> Double                    -- 1 回の長さ [秒]
lessonT w = 0.9 + (if way' w == 2 then 0.5 + showing w * 0.9 else 0)

start :: World
start = begin (World True 2 3 0.5 0.8 1 (Pupil [] [] [] 0 0 []) (-1) False True False 0 0 0 [0, 0, 0] (rngOf 1) 0)

race :: World -> World                        -- 3 通りの教わり方を、同じ生徒で（1 コマに 40 人ずつ）
race w = foldr seq () s `seq` w { tries = tries w + 40, sums = s }
  where s = [ foldl' (\a n -> a + i2d (count (withSeed (n * 7 + 40000) (whole k (lack w) (hit' w))))) v [tries w .. tries w + 39] | (k, v) <- ixs (sums w) ]

step :: Double -> World -> World
step dt w0
  | now w >= 0 = let w2 = if t' w > d * 0.8 && not (did w) then w { did = True, q' = (teach (q' w) (now w) (okay w)) { logs = logs (q' w) ++ [(now w, was w, okay w)] } } else w in if t' w2 > d then next w2 else w2
  | t' w > 3 = begin (if auto w then let n = turn w + 1 in w { turn = n, way' = at' [2, 0, 1] (n `mod` 3) 2, seed = if n `mod` 3 == 0 then seed w + 1 else seed w } else w)
  | otherwise = w
  where
    w1 = if tries w0 < 3000 then race w0 else w0
    w = w1 { t' = t' w1 + dt }
    d = lessonT w

main :: IO ()
main = runSketch (sketch "123-13 Showing what was understood" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "show-learning" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

boardBox :: Env -> Box
boardBox env = (46 + w * 0.58, 122, w * 0.42 - 16, envH env - 164) where w = envW env - 60

knobs :: Env -> [Knob]
knobs env = [Knob (x + 24) (y + 442) (w * 0.4) 0 6] where (x, y, w, _) = boardBox env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev, Just c <- chipHit chips 30 84 p = begin w { auto = False, way' = c }
  | otherwise = case knobEvent (knobs env) env ev (held w) of
      Grab i v -> (setK v) { held = i, auto = False }
      Slide _ v -> setK v
      Drop -> w { held = 0 }
      NoKnob
        | digitOf k >= 1 && digitOf k <= 3 -> begin m { way' = digitOf k - 1 }
        | otherwise -> case k of
            Ch 'a' -> w { auto = not (auto w) }
            Ch 'r' -> start
            ArrR -> begin m { lack = min 8 (lack w + 1) }
            ArrL -> begin m { lack = max 1 (lack w - 1) }
            ArrU -> begin m { showing = min 6 (i2d (jsRound (showing w * 2 + 1)) / 2) }
            ArrD -> begin m { showing = max 0 (i2d (jsRound (showing w * 2 - 1)) / 2) }
            Ch 'x' -> begin m { hit' = min 1 (i2d (jsRound (hit' w * 10 + 1)) / 10) }
            Ch 'z' -> begin m { hit' = max 0.2 (i2d (jsRound (hit' w * 10 - 1)) / 10) }
            Ch 'n' -> begin m { seed = seed w + 1 }
            _ -> w
  where { m = fresh w { auto = False }; setK v = w { showing = i2d (jsRound (v * 10)) / 10 } }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Showing what was understood" "1-3 how it is taught   LEFT RIGHT number of mistakes   UP DOWN trouble of showing   Z X learned at one try   N other mistakes   A auto   R restart   S save"
  , drawChips chips (way' w) 30 84, table (30, 122, (envW env - 60) * 0.58, envH env - 164) w, boardPic env (boardBox env) w
  , note env "synthetic teacher and pupil; \"learned at one try\" is a model", autoBadge env (auto w), drawSelfTest env ]

item :: Int -> Float -> Float -> Float -> Double -> Picture    -- 食器など。最後は、はっきりさ（1 = はっきり）
item i x y s a = Pictures (ell (36 * d2f a) (70, 44, 24) (x + 3) (y + 5) (s * z) (s * z) : case i of
  0 -> [ ell 255 (f panelc) x y (s * 1.7) (s * 1.7), ringAt 255 3 (f cob) x y (s * 1.3) ]
  1 -> [ blob x y (s * 0.8) (s * 0.8) (f (150, 190, 214)), ell 255 (f (90, 130, 160)) x y (s * 0.5) (s * 0.5) ]
  2 -> [ limb [(x, y - s * 0.1), (x, y + s * 0.5)] 7 (f (170, 172, 180)), blob x (y - s * 0.32) (s * 0.32) (s * 0.46) (f (190, 192, 200)) ]
  3 -> limb [(x, y - s * 0.1), (x, y + s * 0.5)] 7 (f (170, 172, 180)) : [ limb [(x + k * 6, y - s * 0.12), (x + k * 6, y - s * 0.5)] 4 (f (180, 182, 190)) | k <- [-1, 0, 1] ]
  4 -> [ turnAt x y 0.1 [ roundA 255 (f clay) 4 (-s * 0.26) (-s * 0.42) (s * 0.52) (s * 0.84), boxA 255 (f (mixCol clay white' 0.35)) (-s * 0.26) (-s * 0.06) (s * 0.52) (s * 0.1) ] ]
  5 -> [ blob (x + s * 0.24 * cos (k * 1.05)) (y + s * 0.24 * sin (k * 1.05)) (s * 0.32) (s * 0.32) (f (236, 150, 160)) | k <- [0 .. 5] ] ++ [ blob x y (s * 0.28) (s * 0.28) (f must) ]
  6 -> blob x y s (s * 0.62) (f (214, 158, 92)) : [ seg 255 2 (f (150, 100, 50)) (x + k * s * 0.22 - 4) (y - s * 0.14) (x + k * s * 0.22 + 4) (y + s * 0.12) | k <- [-1, 0, 1] ]
  _ -> blobR 5 x y (s * 0.42) (s * 0.5) (f (240, 240, 236)) : [ dotA 255 (f (120, 120, 120)) (x + k * 5) (y - s * 0.1) 3 | k <- [-1, 0, 1] ])
  where { z = if i == 0 then 1.7 else 0.8; f c = mixCol desk c a }

table :: Box -> World -> Picture
table (x, y, w, h) c = Pictures (
  [ sheet x y w h "", deskTop (x + 20) (y + 16) (w - 40) (h * 0.76) ]
  ++ [ dashRing 2 (mixCol desk panelc 0.55) px py (s * (if i == 0 then 1.85 else 1.15)) | i <- [0 .. kinds - 1], let (px, py) = place i (0, 0) ]
  ++ concat [ item i px py s (if seen || i == i0 then 1 else 0.3) : [ ringAt 255 2.5 badc px py (s * 1.4) | seen, not k, v < 0.5 ] ++ [ ringAt 255 4 must px py (s * (if i == 0 then 2 else 1.55)) | i == i0 ]
            | (i, (k, (ox, oy))) <- ixs (zip (know q) (off q)), let { v = if i == i0 && not (was c) then smooth01 ((u - 0.55) / 0.25) * (if okay c then 1 else 0.55 * (1 - smooth01 ((u - 0.82) / 0.16))) else if k then 1 else 0; (px, py) = place i (ox * (1 - v), oy * (1 - v)) } ]
  ++ [ clayBot (x + w * 0.24) by bh pose0 { armR = if shows then 1.4 else 0.4, armL = if shows then 1.4 else 0.4, look = 0.5 }, clayMan (x + w * 0.76) by (bh * 0.95) (nendo 0) (if i0 >= 0 && not shows then 1.3 else 0.3) 0.3 ]
  ++ [ if shows then bubble "this is what I know now" (x + w * 0.24) (by - bh * 1.04) cobd (226, 234, 250) 15 0 else bubble (nameOf i0 ++ " goes here") (x + w * 0.76) (by - bh * 0.95) ink panelc 15 0 | i0 >= 0 ]
  ++ [ bubble (if was c then "I already know that" else if okay c then "I see" else "once more, please") (x + w * 0.24) (by - bh * 1.04) (if was c then badc else okc) panelc 15 0 | i0 >= 0, u > 0.6, not shows ]
  ++ [ bubble ("all done! " ++ show (count q) ++ " lessons") (x + w * 0.5) (by - bh * 0.7) okc panelc 18 0 | i0 < 0 ]
  ++ [ if seen then say "red ring = still in a wrong place" (x + 34) (y + 38) badc 14 L else say "pale = the teacher cannot see if it is learned" (x + 34) (y + 38) clayd 14 L ])
  where
    q = q' c
    s = min (w * 0.12) (h * 0.15)
    u = clampv (t' c / lessonT c) 0 1
    i0 = now c
    shows = way' c == 2 && i0 >= 0 && u < 0.45
    seen = way' c == 2 || i0 < 0
    (by, bh) = (y + h * 0.99, h * 0.34)
    place i (ox, oy) = let (px, py) = maybe (0, 0) (\(_, _, p) -> p) (listToMaybe (drop i things)) in (x + w * 0.5 + d2f (px + ox) * w * 0.42, y + h * 0.4 + d2f (py + oy) * h * 0.44)

boardPic :: Env -> Box -> World -> Picture
boardPic env (x, y, w, h) c = Pictures (
  [ board x y w h "The lessons of this pupil" ]
  ++ concat [ [ roundA 255 k 5 cx cy cw 27, sayFit (shortOf i) (cx + cw / 2) (cy + 18) boardc 14 C (cw - 2) ] | (n, (i, a, b)) <- ixs (drop (length (logs q) - 24) (logs q)), let { cw = (w - 44) / 12 - 5; cx = x + 26 + i2f (n `mod` 12) * ((w - 44) / 12); cy = y + 50 + i2f (n `div` 12) * 34; k = if a then chR else if b then chG else chY } ]
  ++ concat [ [ roundA 255 k 3 lx (y1 - 11) 13 13, say t (lx + 19) y1 chalkd 14 L ] | (lx, k, t) <- [(x + 24, chG, "learned"), (x + 116, chY, "once more"), (x + 226, chR, "knew it already")] ]
  ++ [ say (show (count q) ++ " lessons, " ++ show (waste q) ++ " wasted") (x + w - 24) (y1 + 24) chalk 14 R, say ("until all is learned (mean of " ++ show (tries c) ++ ")") (x + 20) y2 chalk 15 L ]
  ++ concat [ [ say t (x + 22) yy k 14 L, hbarB (x + 22) (yy + 9) bw 11 (m / top) k, say (fmtN m 1 ++ " times") (x + w - 22) (yy + 19) chalk 14 R, hbarB (x + 22) (yy + 27) bw 7 (mi / top) (mixCol k boardc 0.35), say ("time " ++ fmtN mi 1) (x + w - 22) (yy + 36) chalkd 14 R ]
            | (i, ((_, t, k), v)) <- ixs (zip ways (sums c)), let { yy = y2 + 32 + i2f i * 66; m = v / i2d (max 1 (tries c)); mi = minutes i m (showing c); bw = w - 122 } ]
  ++ [ drawKnob True k (held c == 1) (showing c) "trouble of showing" (fmtN (showing c) 1) | k <- knobs env ]
  ++ [ sayFit ("learned at one try " ++ fmtN (hit' c) 1) (x + w * 0.52) (z - 11) chalkd 14 L (w * 0.46), say ("number of mistakes " ++ show (lack c)) (x + w * 0.52) (z + 9) chalkd 14 L ]
  ++ [ sayBox ("Formula: random order " ++ fmtN (expect 0 (lack c) (hit' c)) 1 ++ " times, shown " ++ fmtN (expect 2 (lack c) (hit' c)) 1 ++ ". If showing costs over " ++ fmtN (i2d kinds * harmonic (lack c) / i2d (max 1 (lack c)) - 1) 1 ++ " (a lesson = 1), random order takes less time.") (x + 22) (z + 40) (w - 44) chalkd | h > 600 ])
  where
    q = q' c
    y1 = y + 134
    y2 = y1 + 58
    z = y2 + 250
    top = maxOf [4, expect 0 (lack c) (hit' c) * 1.1, minutes 2 (expect 2 (lack c) (hit' c)) (showing c)]

-- ---------- やってみよう ----------
-- 1. 1 と 3 で、赤い札（もう知っていた）の数をくらべよう
-- 2. ← → で、まちがえている数を 1 と 8 に。見せる得が大きいのは、どちら？
-- 3. ↑ で見せる手間をふやす。どこで逆転する？
-- 4. あなたが人に教わるとき、「どこまで分かったか」をどうやって見せる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("見せると、教える回数がへる（でたらめ ＞ 順番に全部 ＞ 見せる）", a > b + 1 && b > c + 1)
  , ("でたらめな順の回数は、式 K/q ×(1 + 1/2 + 1/3) と合う", near (a / expect 0 3 0.8) 1 0.05)
  , ("見せるときの回数は、式 m/q と合う", near (c / expect 2 3 0.8) 1 0.05)
  , ("見せれば、もう知っていることを教えるむだは 0", waste q == 0 && done q && done p)
  , ("覚えたことの数は、へらない", and (zipWith (<=) grows (drop 1 grows)) && maximum' grows > 3)
  , ("見せる手間には境目があり、こえると、でたらめな順のほうが短い", near (minutes 2 (expect 2 3 0.8) s) (expect 0 3 0.8) 1e-9 && minutes 2 (expect 2 3 0.8) (s + 0.5) > expect 0 3 0.8)
  , ("原因を消す（全部まちがい、1 回で必ず覚える、順番に全部）と、見せても見せなくても 8 回", near all1 8 1e-9 && near all2 8 1e-9)
  , ("同じ種なら、同じ結果", twenty == withSeed 4 (replicateR 20 (fmap count (whole 0 3 0.8))) && length (nub twenty) > 1) ]
  where
    -- 乱数は、p5.js 版と同じ 1 本の列を、上から順に使う
    (a, b, c, q, p, grows, all1, all2) = withSeed 13 (do
      { a' <- mean' 0 3 0.8; b' <- mean' 1 3 0.8; c' <- mean' 2 3 0.8; q1 <- whole 2 4 0.6; p1 <- whole 0 3 0.8
      ; r <- pupilR 5; g <- run (60 :: Int) r; x <- mean' 1 8 1; y <- mean' 2 8 1; pure (a', b', c', q1, p1, g, x, y) })
    mean' k m hit = fmap (\n -> i2d n / 5000) (foldM (\v _ -> fmap (\r -> let !n = v + count r in n) (whole k m hit)) 0 [1 .. 5000 :: Int])
    run n v = if n == 0 then pure [known v] else do { i <- choice v 0; u <- rnd; fmap (known v :) (run (n - 1) (teach v i (u < 0.5))) }
    known = length . filter id . know
    maximum' = foldl' max 0
    s = i2d kinds * harmonic 3 / 3 - 1
    twenty = withSeed 4 (replicateR 20 (fmap count (whole 0 3 0.8)))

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then boardc else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then chalk else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]

chipsEnd :: [String] -> Float -> Float         -- 札の右どなりの x
chipsEnd items x = maxOf' [ l + w | (l, _, w, _) <- chipBoxes items x 0 ] + 14 where maxOf' = foldl' max x
-- ---- 横のつまみ。(kx, ky) = 線の左はし。はじめの Bool は、黒板の上かどうか
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Bool -> Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob dark k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) (if dark then chalkd else dimc) 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) (if dark then chalk else ink) 14 R
  , capSeg 255 5 (if dark then boardl else linec) (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 c (kx k) (ky k) x (ky k), dotA 255 (if hold then clay else c) x (ky k) 16 ]
  where { x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1); c = if dark then chB else cob }

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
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
-- ---- 人とロボット（前から）
data Pose = Pose { armL, armR, look, lit, tilt :: !Double }        -- うで：0 = 下、1 = 横、2 = 上。目の向き −1〜1、灯り 0〜1、かたむき

pose0 :: Pose
pose0 = Pose 0.35 0.35 0 1 0

botArm :: Float -> Double -> [(Float, Float)]                      -- うでの 3 点（高さ 100、足もとが原点）。d = −1 左、1 右
botArm d v = [(d * 20, -48), (ex, ey), (ex + d * 13 * cos (a - 0.25), ey + 13 * sin (a - 0.25))]
  where { a = pi / 2 - d2f v * pi / 2; ex = d * (22 + 14 * cos a); ey = -48 + 14 * sin a }

clayBot :: Float -> Float -> Float -> Pose -> Picture              -- (x, y) = 足もと、s = 高さ
clayBot x y s o = Pictures [ softShade x y (62 * u) (13 * u), turnAt x y (tilt o)
  [ blobR (7 * u) 0 (-7 * u) (40 * u) (14 * u) (70, 66, 70), arm (-1) (armL o), arm 1 (armR o), blobR (15 * u) 0 (-34 * u) (44 * u) (46 * u) cob, blobR (13 * u) 0 (-73 * u) (50 * u) (32 * u) (mixCol cob white' 0.12)
  , limb [(0, -88 * u), (0, -96 * u)] (3.5 * u) cob, blob 0 (-98 * u) (8 * u) (8 * u) clay, roundA 255 (28, 34, 52) (8 * u) (-19 * u) (-82 * u) (38 * u) (18 * u)
  , ell 255 eye ((-8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 255 eye ((8 + 4 * k) * u) (-73 * u) (6.5 * u) (7.5 * u), ell 190 cream 0 (-36 * u) (13 * u) (13 * u) ] ]
  where { u = s / 100; k = d2f (look o); eye = mixCol (110, 130, 150) (255, 236, 160) (lit o); arm d v = limb [ (p * u, q * u) | (p, q) <- botArm d v ] (9 * u) cob }

clayMan :: Float -> Float -> Float -> RGB -> Double -> Double -> Picture       -- 粘土の人（顔は描かない）。最後は、左と右のうで
clayMan x y s c l r = Pictures ([ softShade x y (52 * u) (12 * u) ] ++ [ limb (manArm x y s d v) (9 * u) (mixCol c (40, 24, 24) 0.08) | (d, v) <- [(-1, l), (1, r)] ]
  ++ [ blobR (18 * u) x (y - 32 * u) (38 * u) (62 * u) c, blob x (y - 78 * u) (33 * u) (34 * u) (mixCol c (255, 240, 220) 0.45) ])
  where u = s / 100

manArm :: Float -> Float -> Float -> Float -> Double -> [(Float, Float)]
manArm x y s d v = [(x + d * 13 * u, y - 54 * u), (ex, ey), (ex + d * 12 * cos (a - 0.2) * u, ey + 12 * sin (a - 0.2) * u)]
  where { u = s / 100; a = pi / 2 - d2f v * pi / 2; ex = x + d * (15 + 15 * cos a) * u; ey = y + (-54 + 15 * sin a) * u }
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
-- ---- 木の机（上から）
deskTop :: Float -> Float -> Float -> Float -> Picture
deskTop x y w h = Pictures ([ roundA 40 (90, 66, 40) 12 (x + 4) (y + 6) w h, roundA 255 deskd 12 x y w h, roundA 255 desk 12 x y w (h - 7) ]
  ++ [ linePA 43 1.5 (150, 110, 66) (bez 14 (x + 2, q) (x + w * 0.3, q + 9) (x + w * 0.6, q - 9) (x + w - 2, q + 4)) | i <- [0 .. ceiling (h / 26) - 1 :: Int], let q = y + 14 + i2f i * 26, q < y + h - 12 ])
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
