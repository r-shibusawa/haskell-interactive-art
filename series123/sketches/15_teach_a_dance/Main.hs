-- ============================================
-- 15 ロボットに踊りを教える ─ 手直し・比べる・ほめるを混ぜて、自分好みの踊りに育てる。踊りは 5 つの数字（うで・ゆれ・はずみ・速さ・ひねり）で決まり、関節の限界はかならず守る。
-- ロボットは「先生の好みは、この辺り」という 900 個の候補の点を持ち、教わるたびに、つじつまの合う点を重くする。いまの踊りは、その平均。質問は、まだ分からない数字を選んで作る。
-- はじめは自動の先生（合成。好みの点を 1 つ決めてある）。手の跡は、踊りの絵になる。教え方のよしあしを決めるものではない。好みの式は、この教材で決めた模型。
-- 1〜5 その数字を大きく（Z で小さく）　← → A か B　↑ いいね ↓ もどして　N 別の先生　Q・クリック 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (foldM, forM, unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

parts :: [(String, RGB)]
parts = [("arms", (250, 172, 140)), ("sway", (160, 198, 252)), ("bounce", (252, 222, 120)), ("speed", (172, 226, 160)), ("twist", (222, 170, 226))]

tintOf :: Int -> RGB
tintOf i = maybe chalk snd (listToMaybe (drop (i `mod` 5) parts))

partOf :: Int -> String
partOf i = maybe "" fst (listToMaybe (drop i parts))

armLo, armHi, tiltM, hopM, turnM :: Double    -- ★ 関節の限界（うで 0 = 下、1 = 横、2 = 上。かたむきはラジアン。はずみは背の高さの割合）
(armLo, armHi, tiltM, hopM, turnM) = (0.1, 1.9, 0.3, 0.2, 0.9)

np :: Int                                     -- ★ 候補の点の数
np = 900

sureP :: Double                               -- ★ 答えのはっきりさ
sureP = 4

scale' :: [Double]                            -- 音の高さ [Hz]
scale' = [196, 220, 261.63, 293.66, 329.63, 392, 440, 523.25]

type Dance = U.Vector Double                  -- 5 つの数字（−1〜1）

-- ---- 踊り：5 つの数字 x と、拍 b → 関節の角度（限界の中）
data Move = Move { mL, mR, mTilt, mHop, mTurn :: !Double }

poseAt :: Dance -> Double -> Move
poseAt x b = Move (clampv (1 + big * sin w) armLo armHi) (clampv (1 - big * sin (w + late)) armLo armHi) (clampv (sway * sin w) (-tiltM) tiltM) (clampv (hop * abs (sin w)) 0 hopM) (clampv (0.45 * (v 4 + 1) * sin (w / 2)) (-turnM) turnM)
  where { v i = fromMaybe 0 (x U.!? i); big = 0.15 + 0.4 * (v 0 + 1); sway = 0.14 * (v 1 + 1); hop = 0.1 * (v 2 + 1); late = (v 4 + 1) * 0.5 * pi; w = pi * b }

tempo :: Dance -> Double                      -- 1 分の拍（70〜120）
tempo x = 95 + 25 * fromMaybe 0 (x U.!? 3)

-- ---- 好みの候補の点：教わるたびに、重みを直す
data Mind = Mind { pts :: !(U.Vector Double), wts :: !(U.Vector Double), now :: !Dance, prev :: !(Maybe Dance) }

ptOf :: U.Vector Double -> Int -> Dance
ptOf p i = U.slice (i * 5) 5 p

fresh :: Rand Mind
fresh = fmap (\u -> let { p = U.map (\v -> 2 * v - 1) u; w = U.replicate np (1 / i2d np) } in Mind p w (center p w) Nothing) (rndVec (np * 5))

center :: U.Vector Double -> U.Vector Double -> Dance
center p w = U.generate 5 (\d -> U.ifoldl' (\s i v -> s + v * U.unsafeIndex p (i * 5 + d)) 0 w)

spread :: Mind -> Dance                       -- 数字ごとの、まだ分からない幅
spread m = U.generate 5 (\d -> let c = center (pts m) (wts m) U.! d in sqrt (U.ifoldl' (\s i v -> let e = U.unsafeIndex (pts m) (i * 5 + d) - c in s + v * e * e) 0 (wts m)))

gap, like :: Dance -> Dance -> Double         -- like p x = 好みの点 p の人にとっての、踊り x の良さ
gap a b = sqrt (U.sum (U.zipWith (\u v -> (u - v) * (u - v)) a b))
like p x = let g = gap p x in -g * g

fixP :: Dance -> Int -> Double -> Double -> Dance -> Double    -- 手直し：いちばんずれた数字ほど、直されやすい（10 通りの中から）
fixP x d s ease p = me / z
  where { e = U.zipWith (\a b -> ease * (a - b)) p x; z = U.foldl' (\q v -> q + exp (-v) + exp v) 0 e; me = exp (s * e U.! d) }

pickP :: Dance -> Dance -> Double -> Dance -> Double           -- 比べる・ほめる：良さの差のロジスティック
pickP a b ease p = sigm (ease * (like p a - like p b))

hear :: (Dance -> Double) -> Mind -> Rand Mind                 -- 候補の点の重みに、答えの確率をかける。かたよりすぎたら、重い点のまわりにまき直す
hear f m = do
  (p, w) <- if 1 / q < i2d np * 0.4 then spreadAgain else pure (pts m, w1)
  pure (Mind p w (center p w) (Just (now m)))
  where
    w0 = U.imap (\i v -> v * f (ptOf (pts m) i)) (wts m)
    s = U.foldl' (+) 0 w0
    w1 = if s > 1e-300 then U.map (/ s) w0 else U.replicate np (1 / i2d np)
    q = U.foldl' (\a v -> a + v * v) 0 w1
    spreadAgain = do
      u <- rnd
      e <- randnVec (np * 5)
      let { sd = spread m { wts = w1 }
          ; js = U.fromListN np (walk (0 :: Int) 0 (w1 U.! 0))
          ; walk i j c | i >= np = []
                       | otherwise = let (j', c') = go j c (u / i2d np + i2d i / i2d np) in j' : walk (i + 1) j' c'
          ; go j c t = if c < t && j < np - 1 then go (j + 1) (c + w1 U.! (j + 1)) t else (j, c) }
      pure (U.generate (np * 5) (\k -> let (i, d) = k `divMod` 5 in clampv (pts m U.! ((js U.! i) * 5 + d) + 0.25 * sd U.! d * e U.! k) (-1) 1), U.replicate np (1 / i2d np))

question :: Mind -> (Dance, Dance, Int)       -- いちばん分かっていない数字だけがちがう、2 つの踊り
question m = (put (-1), put 1, d)
  where { sd = spread m; d = argMax (U.toList sd); h = max 0.35 (sd U.! d); put k = U.imap (\i v -> if i == d then clampv (v + k * h) (-1) 1 else v) (now m) }

-- ---- 自動の先生：手直し・比べる・ほめる を順番に
lesson :: Int -> Dance -> Mind -> Rand (Mind, String)
lesson k love m
  | k == 0 = do
      u <- rnd
      let { (d, s) = pick u [ (i, z) | i <- [0 .. 4], z <- [-1, 1] ]
          ; pick v ((i, z) : r@(_ : _)) = let p = fixP x i z sureP love in if v < p then (i, z) else pick (v - p) r
          ; pick _ ((i, z) : _) = (i, z)
          ; pick _ [] = (0, 1) }
      m' <- hear (fixP x d s sureP) m
      pure (m', fixWords d s)
  | k == 1 = do
      u <- rnd
      let { (a, b, _) = question m; isA = u < pickP a b sureP love }
      m' <- hear (if isA then pickP a b sureP else pickP b a sureP) m
      pure (m', likeWords isA)
  | otherwise = do
      u <- rnd
      let { y = fromMaybe x (prev m); ok = u < pickP x y sureP love }
      m' <- if isJust (prev m) then hear (if ok then pickP x y sureP else pickP y x sureP) m else pure m
      pure (m', praise ok)
  where x = now m

fixWords :: Int -> Double -> String
fixWords d s = partOf d ++ (if s > 0 then ": a bit more" else ": a bit less")

likeWords, praise :: Bool -> String
likeWords a = (if a then "A" else "B") ++ " is better"
praise ok = if ok then "nice!" else "I liked the last one"

-- ---- 手の跡：8 コマごとに 1 かけら。古いほど、うすくなる
type P2 = (Double, Double)                    -- 足もとからの位置（背の高さ = 1）

data Bit = Bit { tone :: !Int, lefts, rights :: [P2] }

handOf :: Move -> Double -> P2                -- 手の先（d = −1 左、1 右）
handOf p d = (mTurn p * 0.08 + x * cos t - y * sin t, -mHop p + x * sin t + y * cos t)
  where { t = mTilt p; (x, y) = maybe (0, 0) (\(a, b) -> (f2d a / 100, f2d b / 100)) (listToMaybe (drop 2 (botArm (d2f d) (if d < 0 then mL p else mR p)))) }

data World = World { com :: !Com, seed :: !Int, love' :: !Dance, mind :: !Mind, ask :: !(Maybe (Dance, Dance, Int)), own, less :: !Bool, stepN :: !Int, clock, beat :: !Double, said :: String, logs :: [Double], bits :: [Bit], frames :: !Int, kinds :: [Int], shown :: !Dance, last' :: !Int, joy, cards :: !Double, dice :: !Rng }

begin :: World -> World
begin w = w { love' = a, mind = m, dice = g, stepN = 0, clock = 0, said = "", logs = [gap (now m) a], kinds = [0, 0, 0], ask = Nothing, shown = now m, joy = 0, bits = [], frames = 0 }
  where ((a, m), g) = runRand (do { u <- rndVec 5; q <- fresh; pure (U.map (\v -> 1.7 * v - 0.85) u, q) }) (rngOf (seed w * 137 + 11))

start :: World
start = begin (World com0 1 U.empty (Mind U.empty U.empty U.empty Nothing) Nothing False False 0 0 0 "" [] [] 0 [0, 0, 0] U.empty (-1) 0 0 (rngOf 1))

step :: Double -> World -> (World, [Snd])
step dt w0
  | own w = (if isJust (ask w) then w else w { ask = Just (question (mind w)) }, ss)
  | stepN w < 27 = (close (teachNow (askNow w)), ss)
  | clock w > 9 && cAuto (com w) = (begin w { seed = seed w + 1 }, ss)
  | otherwise = (w, ss)
  where
    s' = U.zipWith (\v n -> v + (n - v) * min 1 (dt * 2.2)) (shown w0) (now (mind w0))
    b' = beat w0 + dt * tempo s' / 60
    n' = floorI (b' * 2)
    ss = if n' /= floorI (beat w0 * 2) then noteOf n' (poseAt s' b') else []
    w = draw w0 { clock = clock w0 + dt, cards = cards w0 + dt, joy = max 0 (joy w0 - dt), shown = s', beat = b', frames = frames w0 + 1 }
    k = stepN w `mod` 3
    askNow v = if k == 1 && isNothing (ask v) && clock v > 0.5 then v { ask = Just (question (mind v)) } else v
    teachNow v | clock v > (if k == 1 then 2.1 else 1.3) && null (said v) = let ((m, t), g) = runRand (lesson k (love' v) (mind v)) (dice v) in v { mind = m, dice = g, said = t, kinds = modifyAt k (+ 1) (kinds v), last' = k, joy = 1.2, logs = logs v ++ [gap (now m) (love' v)] }
               | otherwise = v
    close v = if clock v > (if k == 1 then 3.4 else 2.6) then v { said = "", ask = Nothing, clock = 0, stepN = stepN v + 1 } else v

draw :: World -> World                        -- 手の跡をのばす
draw w = case bits w of
  (b : r) | frames w `mod` 8 /= 0 -> w { bits = b { lefts = put a (lefts b), rights = put c (rights b) } : r }
          | otherwise -> w { bits = Bit hue (a : take 1 (lefts b)) (c : take 1 (rights b)) : take 150 (b : r) }
  _ -> w { bits = [Bit hue [a] [c]] }
  where { p = poseAt (shown w) (beat w); !a = handOf p (-1); !c = handOf p 1; hue = floorI (beat w / 4) `mod` 5; put q l = if even (frames w) then q : l else l }

noteOf :: Int -> Move -> [Snd]                -- 半拍ごとの、小さな音。高さは手の高さ、低い音は拍の頭
noteOf n p = pluck (at' scale' i 196) 0.34 0.5 : [ pluck 98 0.5 0.7 | n `mod` 4 == 0 ]
  where { i = clampI (jsRound ((if odd n then mL p else mR p) * 3.6)) 0 7; pluck hz vol sec = Tone [(hz, 1), (3 * hz, 1 / 9), (5 * hz, 1 / 25)] 0 (sec * 0.6) 0.012 vol }

main :: IO ()
main = runSketch (sketch "123-15 Teaching a robot to dance" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> runW com w (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "teach-a-dance" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

mine :: World -> World                        -- 自分で教えはじめる
mine w | own w = w { com = c }
       | otherwise = let (m, g) = runRand fresh (dice w) in w { com = c, own = True, mind = m, dice = g, shown = now m, kinds = [0, 0, 0], said = "" }
  where c = (com w) { cAuto = False }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just _ <- clickOf env ev = w { com = firstClick c }
  | digitOf k >= 1 && digitOf k <= 5 = let { m = mine w; d = digitOf k - 1; s = if less w then -1 else 1 } in tell 0 (fixWords d s) (fixP (now (mind m)) d s sureP) m
  | otherwise = case k of
      Ch 'q' -> w { com = toggleSound c }
      Ch 'a' | cAuto c -> w { com = c { cAuto = False } }
             | own w -> again
             | otherwise -> w { com = c { cAuto = True } }
      Ch 'r' -> again
      Ch 'z' -> w { less = not (less w), com = c { cAuto = False } }
      Ch 'n' -> begin w { seed = seed w + 1, own = False }
      ArrL -> better True
      ArrR -> better False
      ArrU -> thumbs True
      ArrD -> thumbs False
      _ -> w
  where
    c = com w
    again = begin w { com = c { cAuto = True }, seed = 1, own = False, less = False }
    tell i t f m = let (q, g) = runRand (hear f (mind m)) (dice m) in m { mind = q, dice = g, kinds = modifyAt i (+ 1) (kinds m), last' = i, said = t, joy = 1.2, ask = Nothing }
    better isA = case ask w of
      Just (a, b, _) | own w -> tell 1 (likeWords isA) (if isA then pickP a b sureP else pickP b a sureP) (mine w)
      _ -> let m = mine w in m { ask = Just (question (mind m)) }
    thumbs ok = let m = mine w in case prev (mind m) of
      Just y -> let x = now (mind m) in tell 2 (praise ok) (if ok then pickP x y sureP else pickP y x sureP) m
      Nothing -> m

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Teaching a robot to dance" "1-5 more of that number (Z: less)   LEFT RIGHT A or B   UP nice, DOWN go back   N another teacher   Q or click: sound   A auto   R restart   S save"
  , hall (30, 84, wl, h) w, boardPic (46 + wl, 84, envW env - 76 - wl, h) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where { wl = (envW env - 60) * 0.6; h = envH env - 124 }

dancer :: Float -> Float -> Float -> Dance -> Double -> Picture
dancer x y s d b = clayBot (x + d2f (mTurn p) * s * 0.08) (y - d2f (mHop p) * s) s pose0 { armL = mL p, armR = mR p, tilt = mTilt p, look = mTurn p } where p = poseAt d b

hall :: Box -> World -> Picture
hall bx@(x, y, w, h) s = Pictures (
  [ keepPic (show ("hall", bx)) (clipBox x y w h 10 (
      gradBox x y w h (70, 52, 60) (120, 78, 62) : [ polyA 12 (255, 236, 190) [(x + w * (0.1 + 0.2 * i), y), (cx - w * 0.3 + i * 30, by + 30), (cx + w * 0.12 + i * 34, by + 30)] | i <- [0 .. 4] ]
      ++ [ ell 255 (150, 104, 70) cx (by + 14) (w * 0.8) (h * 0.2), ell 255 (206, 160, 108) cx (by + 4) (w * 0.78) (h * 0.18), ell 255 (222, 182, 130) cx by (w * 0.6) (h * 0.12) ]))
  , Pictures [ blob (x + w * (0.06 + i2f i * 0.11)) (y + 14 + 7 * sin (i2f i * 1.3)) 12 14 (mixCol (tintOf i) (90, 70, 70) (0.35 * (0.5 + 0.5 * sin (pi * beat s + i2d i)))) | i <- [0 .. 8] ]
  , Pictures (reverse [ linePA a (sz * 0.017) (mixCol (tintOf (tone b + j)) white' 0.1) (map place q) | (k, b) <- ixs (bits s), let a = 162 * 0.98 ^ k, a > 9, (j, q) <- [(0, lefts b), (2, rights b)], length q > 1 ])
  , dancer cx by sz (shown s) (beat s) ]
  ++ concat [ [ roundA 235 (if on then (255, 232, 170) else (255, 251, 241)) 14 (px - 62) (py - 132) 124 160, dancer px (py - 8) 92 d (cards s * tempo d / 60), say (if o == 1 then "B" else "A") (px - 50) (py - 108) (if o == 1 then cobd else clayd) 20 L, say (partOf i ++ (if o == 1 then ": more" else ": less")) px (py + 20) dimc 14 C ]
            | Just (a, b, i) <- [ask s], o <- [0, 1 :: Int], let { px = x + w * (if o == 1 then 0.87 else 0.13); py = y + h * 0.42; on = take 1 (said s) == (if o == 1 then "B" else "A"); d = if o == 1 then b else a } ]
  ++ [ clayMan mx my (h * 0.3) (nendo 1) (if joy s > 0 then 1.4 else 0.4) (if joy s > 0 && last' s == 2 then 1.4 else 0.4) ]
  ++ [ bubble t mx (my - h * 0.29) k panelc 16 (-0.75) | (t, k) <- take 1 ([ (said s, ink) | not (null (said s)) ] ++ [ ("you are the teacher", ink) | own s ] ++ [ ("I love this dance", okc) | stepN s >= 27 ]) ])
  where
    cx = x + w * 0.5
    by = y + h * 0.8
    sz = min (h * 0.52) (w * 0.42)
    place (a, b) = (cx + d2f a * sz, by + d2f b * sz)
    (mx, my) = (x + w * 0.88, y + h * 0.97)

boardPic :: Box -> World -> Picture
boardPic (x, y, w, h) s = Pictures (
  [ board x y w h (if own s then "What you like, as the robot sees it" else "What the teacher likes, as the robot sees it") ]
  ++ concat [ [ say (show (d + 1) ++ " " ++ t) (x + 20) (yy + 5) c 14 L, bar 255 boardl x0 (x0 + ww) yy, bar 130 c (px (clampv (v - e) (-1) 1)) (px (clampv (v + e) (-1) 1)) yy, dotA 255 c (px v) yy 15 ] ++ [ starAt chY (px l) (yy - 14) 7 | not (own s), Just l <- [love' s U.!? d] ]
            | (d, ((t, c), (v, e))) <- ixs (zip parts (zip (U.toList (now (mind s))) (U.toList (spread (mind s))))), let yy = y + 66 + i2f d * 46 ]
  ++ [ sayFit ("thick band = not known yet" ++ (if own s then "" else "   yellow star = planted taste")) (x + 20) (y + 298) chalkd 14 L (w - 40) ]
  ++ (if own s then [sayBox "The answers are your own record. They are never saved or sent. As the bands get narrow, your taste gets settled." (x + 20) (y + 340) (w - 40) chalk] else [plotAxes g "number of lessons" "distance from the taste" [0, 9, 18, 27] [0, 0.5, 1, 1.5], drawCurve g chG 3.5 (zip [0 ..] (logs s))])
  ++ concat [ [ roundA 255 (if on then chY else boardl) 13 x2 (y2 - 18) cw 26, sayFit (t ++ " " ++ show n) (x2 + cw / 2) y2 (if on then boardc else chalk) 14 C (cw - 10) ] | (k, (t, n)) <- ixs (zip ["correct", "compare", "praise"] (kinds s)), let { cw = (w - 40) / 3 - 8; x2 = x + 20 + i2f k * ((w - 40) / 3); on = not (null (said s)) && last' s == k } ]
  ++ [ if own s then say ("1-5 mean \"" ++ (if less s then "less" else "more") ++ "\" (Z: switch)") (x + 20) (y2 + 30) chY 14 L else sayFit (fmtN (tempo (shown s)) 0 ++ " beats a minute; always within the joint limits") (x + 20) (y2 + 30) chalkd 14 L (w - 40) ])
  where
    (x0, ww) = (x + 102, w - 132)
    px v = x0 + d2f ((v + 1) / 2) * ww
    bar a c p q yy = roundA a c 4 (p - 4) (yy - 4) (q - p + 8) 8
    g = G (x + 52) (y + 338) (w - 78) (max (h * 0.18) (h - 474)) 0 27 0 1.6
    y2 = gy g + gh g + 64

-- ---------- やってみよう ----------
-- 1. ← → だけ、1〜5 だけ、↑↓ だけ。どの教え方が、いちばん楽に好みへ近づく？
-- 2. 音を入れて、速さを変えてみよう。同じ踊りが、ちがって見える？
-- 3. 関節の限界（armLo など）をせまくすると、踊りはどう変わる？ 本物の関節だったら？
-- 4. となりの人の育てた踊りと、手の跡の絵をくらべよう（S で保存）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どんな数字でも、関節の限界をこえない", and [ inside (poseAt x (i2d b * 0.13)) | x <- wild, b <- [0 .. 30 :: Int] ])
  , ("踊りは 4 拍でひとまわり。速さは 1 分に 70〜120 拍", and [ and (zipWith (\a c -> near a c 1e-9) (nums (poseAt x4 b)) (nums (poseAt x4 (b + 4)))) | b <- [0, 0.3, 1.7] ] && tempo (U.fromList [0, 0, 0, -1, 0]) == 70 && tempo (U.fromList [0, 0, 0, 1, 0]) == 120)
  , ("27 回教わると、好みとのずれは平均で半分より小さい（合成の先生 8 人）", meanOf [ b | (_, b, _) <- runs ] < meanOf [ a | (a, _, _) <- runs ] * 0.5)
  , ("重みの合計は 1、候補の点は −1〜1 の中", and [ near (U.sum (wts m)) 1 1e-9 && U.all (\q -> q >= -1 && q <= 1) (pts m) | (_, _, m) <- runs ])
  , ("「うでを大きく」と言われると、うでの見積もりだけが大きく上がる", let v = after (fixP c0 0 1 sureP) in v U.! 0 > c0 U.! 0 + 0.08 && and [ abs (v U.! d - c0 U.! d) < 0.08 | d <- [1 .. 4] ])
  , ("B が好きと答えると、その数字が B のほうへ動く", after (pickP qb qa sureP) U.! qd > c0 U.! qd + 0.08)
  , ("はっきりさ 0 の答えでは、見積もりは動かない", U.and (U.zipWith (\a b -> near a b 1e-9) (after (\p -> fixP c0 2 1 0 p * pickP qa qb 0 p)) c0))
  , ("同じ種なら、同じ踊りに育つ", let h k = (\(_, _, m) -> intHash (now m)) (run k) in h 7 == h 7 && h 7 /= h 8) ]
  where
    inside p = all (\v -> v >= armLo && v <= armHi) [mL p, mR p] && abs (mTilt p) <= tiltM && mHop p >= 0 && mHop p <= hopM && abs (mTurn p) <= turnM
    wild = withSeed 15 (forM [0 .. 399 :: Int] (\k -> fmap (U.map (\u -> if k < 200 then (if u < 0.5 then -1 else 1) else 3 * (2 * u - 1))) (rndVec 5)))
    nums p = [mL p, mR p, mTilt p, mHop p, mTurn p]
    x4 = U.fromList [0.4, -0.2, 0.9, 0, 0.3]
    run s = withSeed s (do { u <- rndVec 5; m <- fresh; let { love = U.map (\v -> 1.7 * v - 0.85) u }; e <- foldM (\q i -> fmap fst (lesson (i `mod` 3) love q)) m [0 .. 26 :: Int]; pure (gap (now m) love, gap (now e) love, e) })
    runs = map (run . (+ 20)) [0 .. 7]
    m3 = withSeed 3 fresh
    c0 = now m3
    after f = now (withSeed 3 (fresh >>= hear f))
    (qa, qb, qd) = question m3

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
rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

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
sigm :: Double -> Double                      -- ロジスティック関数
sigm z = 1 / (1 + exp (negate (clampv z (-500) 500)))
-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then ink else dimc) 14 L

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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
