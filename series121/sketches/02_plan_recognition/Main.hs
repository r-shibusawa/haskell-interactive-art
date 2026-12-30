-- ============================================
-- 02 次の手順は？ ─ お茶のしたくを見て、「何を作っているか」と「次に何をするか」を同時に推定する。とばした手順にも気づく。
-- 4 つの献立は、手順と「これが先」のつながりでできた小さな図。人は、いまできる手順から 1 つを同じ確率で選び、ときどき（確率 e で）うっかりとばす（模型）。
-- ありうる進み方を全部おぼえておき、見た手順に合わないものを消していく。「先にするはずの手順」が見えないまま先へ進んだら、とばした、とわかる。
-- 1〜9 か クリック 手順をする　F 終わる　← → とばす確率 e　N 別の人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM, forM)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

acts :: [String]                              -- 水をくむ、火にかける、急須を出す、茶葉を入れる、お湯をそそぐ、湯のみを出す、牛乳を入れる、こし器を出す、粉を入れる
acts = ["fill water", "heat it", "get teapot", "add leaves", "pour water", "get cups", "add milk", "get filter", "add coffee"]

type Steps = [(Int, [Int])]                   -- [(手順, 先にする手順の一覧)]

menus :: [(String, Steps)]                    -- ★ 献立：緑茶、ミルクティー、コーヒー、さ湯
menus =
  [ ("Green tea", [(0, []), (1, [0]), (2, []), (3, [2]), (5, []), (4, [1, 3])])
  , ("Milk tea", [(0, []), (1, [0]), (2, []), (3, [2]), (5, []), (4, [1, 3]), (6, [4, 5])])
  , ("Coffee", [(0, []), (1, [0]), (7, []), (8, [7]), (5, []), (4, [1, 8, 5])])
  , ("Hot water", [(0, []), (1, [0]), (5, []), (4, [1, 5])]) ]

skip0, paceS :: Double                        -- ★ とばす確率 e（模型）と、1 手順の時間（秒）
skip0 = 0.06
paceS = 1.7

-- ---- 献立の図をたどる計算。状態 = 献立ごとの「すんだ手順」と「とばした手順」（番号の 2 進数の旗）
type Mind = [Map.Map (Int, Int) Double]

flag :: Int -> Int
flag = (2 ^)

ready :: Steps -> Int -> [Int]                -- いまできる手順
ready m past = [ s | (s, pre) <- m, past .&. flag s == 0, all (\q -> past .&. flag q /= 0) pre ]

mind0 :: Mind
mind0 = [ Map.singleton (0, 0) (1 / i2d (length menus)) | _ <- menus ]

silent :: Double -> Steps -> Map.Map (Int, Int) Double -> Map.Map (Int, Int) Double      -- だまってとばすぶんを広げる：見える手順をするか終わるかの、直前までの重み
silent e m q0 = if e > 0 then foldl' level q0 [0 .. 9] else q0
  where
    level q n = foldl' spread q [ kv | kv@((past, _), _) <- Map.toList q, bits past == n ]     -- すんだ手順の少ないほうから
    spread q ((past, sk), p) = let r = ready m past in foldl' (\t s -> Map.insertWith (+) (past .|. flag s, sk .|. flag s) (p * e / i2d (length r)) t) q r
    bits v = length [ () | i <- [0 .. 8], v .&. flag i /= 0 ]

watch :: Double -> Mind -> Int -> Maybe (Mind, Double)          -- 手順 act を見た（−1 は「終わった」）。合わない進み方は消える。返すのは、直した状態と、その手順の出やすさ
watch e mind act = if tot > 0 then Just (map (Map.map (/ tot)) out, tot) else Nothing
  where
    out = zipWith (\(_, m) st -> Map.fromListWith (+) [ kw | kp <- Map.toList (silent e m st), Just kw <- [next m kp] ]) menus mind
    tot = sumOf (map (sumOf . Map.elems) out)
    next m ((past, sk), p)
      | act < 0 = if null r && p > 0 then Just ((past, sk), p) else Nothing
      | act `elem` r && w > 0 = Just ((past .|. flag act, sk), w)
      | otherwise = Nothing
      where { r = ready m past; w = p * (1 - e) / i2d (length r) }

menuProb, skipProb :: Mind -> [Double]        -- 献立の確率、手順ごとの「とばした」確率
menuProb = map (sumOf . Map.elems)
skipProb mind = [ sumOf [ p | n <- mind, ((_, sk), p) <- Map.toList n, sk .&. flag s /= 0 ] | s <- [0 .. 8] ]

nextProb :: Double -> Mind -> [Double]        -- 0〜8 次の手順、9 終わり
nextProb e mind = [ maybe 0 snd (watch e mind (if s == 9 then -1 else s)) | s <- [0 .. 9] ]

perform :: Steps -> Double -> Rand ([Int], [Int])               -- 合成の人が 1 回作る：（した手順、とばした手順）
perform m e = go 0 [] []
  where go past d sk = case ready m past of
          [] -> pure (reverse d, reverse sk)
          r -> do { i <- rndInt (length r); u <- rnd; let { s = at' r i 0 }; if u < e then go (past .|. flag s) d (s : sk) else go (past .|. flag s) (s : d) sk }

data World = World { skipE :: !Double, seed :: !Int, did, todo :: ![Int], menu :: !Int, ended, lost :: !Bool, mind :: !Mind, pNext, pSkip, pMenu :: ![Double], tick, handX :: !Double, held :: !Int, auto :: !Bool }   -- did は新しい順

start02 :: World
start02 = begin True (World skip0 1 [] [] 0 False False mind0 [] [] [] 0 0.5 0 True)

eUse :: World -> Double
eUse w = max (skipE w) 0.002

think :: World -> World                       -- 推定から、画面に出す確率を計算しておく
think w = w { pNext = nextProb (eUse w) (mind w), pSkip = skipProb (mind w), pMenu = menuProb (mind w) }

begin :: Bool -> World -> World               -- True = 合成の人が、1 つの献立を作る
begin play w = think w { did = [], todo = if play then run else [], menu = if play then k else -1, ended = False, lost = False, mind = mind0, tick = 0 }
  where
    (k, run) = withSeed (910 + seed w) (do
      i <- if seed w == 1 then pure 1 else rndInt 4
      (d, _) <- perform (snd (at' menus i ("", []))) (if odd (seed w) then 0 else 0.05)
      pure (i, if odd (seed w) then drop1 d else d))
    drop1 d = let { c = take (length d - 1) d; s = if 3 `elem` c then 3 else 1 } in if s `elem` c then filter (/= s) d else d      -- 奇数の種では、茶葉か火をかならずとばす

act1 :: Int -> World -> World                 -- 手順 s をする（−1 = 終わる）
act1 s w0
  | s >= 0 && s `elem` did w = w
  | otherwise = think w2 { lost = isNothing q, mind = fromMaybe (mind w) q }
  where
    w = if ended w0 then begin False w0 else w0
    q = fmap fst (watch (eUse w) (mind w) s)
    w2 = if s < 0 then w { ended = True } else w { did = s : did w }

redo :: World -> World                        -- e を変えたら、見た手順を初めから考え直す
redo w = think w { mind = foldl' (\m s -> maybe m fst (watch (eUse w) m s)) mind0 (reverse (did w) ++ [ -1 | ended w ]) }

byHand :: World -> World                      -- 自分で動かすときは、まっさらな台所から
byHand w = (if auto w || not (null (todo w)) then begin False w else w) { auto = False }

main :: IO ()
main = runSketch (sketch "121-02 What is the next step?" start02)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start02
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "plan-recognition" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0 = w2 { handX = handX w2 + (aimX - handX w2) * min 1 (dt * 7) }
  where
    w = w0 { tick = tick w0 + dt }
    aimX = maybe 0.5 (\s -> (i2d s + 0.5) / 9) (listToMaybe (did w2))
    w2 | (auto w || not (null (todo w))) && tick w > paceS * (if ended w then 2.4 else 1) = turn w { tick = 0 }
       | otherwise = w
    turn q | ended q = if auto q then begin True q { seed = seed q + 1 } else q
           | (s : rest) <- todo q = act1 s q { todo = rest }
           | auto q = act1 (-1) q
           | otherwise = q

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent [knobAt env] env ev (held w) of
  Grab i v -> redo w { held = i, skipE = v, auto = False }
  Slide _ v -> redo w { skipE = v }
  Drop -> w { held = 0 }
  NoKnob -> case clickOf env ev of
    Just p | (i : _) <- [ i | (i, b) <- ixs (benchBoxes env), inBox p b ] -> act1 i (byHand w)
    _ -> w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start02
  Ch 'f' -> if null (todo w) && not (ended w) then act1 (-1) m else m { todo = [], ended = True }
  Ch 'n' -> begin True m { seed = seed w + 1 }
  ArrR -> redo m { skipE = min 0.3 (skipE w + 0.02) }
  ArrL -> redo m { skipE = max 0 (skipE w - 0.02) }
  _ | digitOf k >= 1 -> act1 (digitOf k - 1) (byHand w)
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
benchBox, planBox, sideBox :: Env -> Box
benchBox env = (30, 84, envW env - 60, (envH env - 124) * 0.47)
planBox env = let { w = envW env - 60; h = envH env - 124 } in (30, 100 + h * 0.47, w * 0.66, h * 0.53 - 16)
sideBox env = let { w = envW env - 60; h = envH env - 124 } in (48 + w * 0.66, 100 + h * 0.47, w * 0.34 - 18, h * 0.53 - 16)

benchBoxes :: Env -> [Box]                    -- 手順ごとの、クリックできる場所
benchBoxes env = [ (x + 23 + i2f i * cw, y + 36, cw - 6, h - 46) | i <- [0 .. 8 :: Int] ]
  where { (x, y, w, h) = benchBox env; cw = (w - 190) / 9 }

knobAt :: Env -> Knob
knobAt env = let (x, y, w, h) = sideBox env in Knob (x + 22) (y + 170 + h * 0.24) (w - 44) 0 0.3

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "What is the next step?" "1-9 or click: do a step   F finish   LEFT RIGHT skip chance e   N another person   A auto   R restart   S save"
  , bench env w, plans (planBox env) w, side env w, autoBadge env (auto w), drawSelfTest env ]

tool :: Int -> Float -> Float -> Float -> Bool -> Picture       -- 台所の道具。on = もう使った
tool i x y s on = Pictures (ell 30 kage x y (s * 0.9) (s * 0.12) : pic)
  where
    c = if on then aoi else (150, 150, 154)
    bx l t w h = roundA 255 c 3 (x + s * l) (y + s * t) (s * w) (s * h)
    pt (a, b) = (x + s * a, y + s * b)
    tri p q r = polyA 255 c (map pt [p, q, r])
    pic = case i of
      0 -> [ bx (-0.4) (-0.1) 0.8 0.1, lineP (s * 0.09) c (map pt [(-0.2, -0.1), (-0.2, -0.76)]), lineP (s * 0.09) c (map pt [(-0.2, -0.72), (0.185, -0.72)]), lineP (s * 0.09) c (map pt [(0.14, -0.72), (0.14, -0.56)]) ] ++ [ ell 255 (140, 180, 214) (x + s * 0.14) (y - s * 0.34) (s * 0.07) (s * 0.24) | on ]
      1 -> [ bx (-0.36) (-0.12) 0.72 0.12, roundA 255 c (s * 0.12) (x - s * 0.26) (y - s * 0.56) (s * 0.52) (s * 0.4), tri (0.24, -0.4) (0.24, -0.26) (0.42, -0.52), lineP (s * 0.05) c (arcPts x (y - s * 0.54) (s * 0.4) (s * 0.4) pi (2 * pi)) ]
           ++ [ polyA 255 kaki (map pt [(k * 0.13 - 0.05, -0.1), (k * 0.13 + 0.05, -0.1), (k * 0.13, -0.2)]) | on, k <- [-1, 0, 1] ]
      2 -> [ ell 255 c x (y - s * 0.22) (s * 0.56) (s * 0.44), bx (-0.07) (-0.52) 0.14 0.1, tri (0.2, -0.16) (0.2, -0.32) (0.46, -0.42), bx (-0.5) (-0.3) 0.26 0.08 ]
      3 -> [ bx (-0.2) (-0.56) 0.4 0.56, boxA 255 (if on then koke else (190, 190, 186)) (x - s * 0.2) (y - s * 0.4) (s * 0.4) (s * 0.22), ell 255 panelc x (y - s * 0.29) (s * 0.12) (s * 0.16) ]
      4 -> [ bx (-0.1) (-0.24) 0.2 0.06 ] ++ [ lineP (s * 0.06) (if on then (120, 168, 208) else c) [pt (k * 0.11, -0.74), pt (k * 0.09, -0.32)] | k <- [-1, 0, 1] ] ++ [ polyA 255 c (arcPts x (y - s * 0.22) (s * 0.56) (s * 0.4) 0 pi) ]
      5 -> [ roundA 255 c (s * 0.06) (x - s * 0.18) (y - s * 0.42) (s * 0.36) (s * 0.4), boxA 255 panelc (x - s * 0.18) (y - s * 0.32) (s * 0.36) (s * 0.05) ]
      6 -> [ polyA 255 c (map pt [(-0.18, 0), (0.18, 0), (0.18, -0.46), (0, -0.66), (-0.18, -0.46)]), dotA 255 panelc x (y - s * 0.22) (s * 0.2) ]
      7 -> [ tri (-0.32, -0.5) (0.32, -0.5) (0, -0.12), bx (-0.2) (-0.1) 0.4 0.1 ]
      _ -> [ roundA 255 c (s * 0.1) (x - s * 0.24) (y - s * 0.5) (s * 0.48) (s * 0.5), dotA 255 (if on then (120, 84, 60) else (184, 184, 182)) x (y - s * 0.26) (s * 0.24) ]

bench :: Env -> World -> Picture
bench env st = Pictures (
  [ sheet x y w h "Making a drink (darker shadow = more likely to be touched next)", personSide (x + 20 + d2f (handX st) * 9 * cw) (top + h * 0.2) (h * 0.68) aoi 0 Nothing
  , roundA 255 kir 3 (x + 14) top (w - 28) (h * 0.4 - 14), boxA 255 (mixCol kir ink 0.2) (x + 14) top (w - 28) 7 ]
  ++ concat [ [ Pictures [ ell (15 + 165 * p) kage xx (top + 6) (cw * 0.94) (h * 0.16 * (0.4 + p)), roundA (255 * min 1 (p * 1.6)) kaki 3 (xx - cw * 0.32 * p) (y + h - 26) (cw * 0.64 * p) 6 ] | p > 0.01, open' ]
              ++ [ tool i xx (top + 5) s (i `elem` did st), sayFit (show (i + 1) ++ " " ++ n) xx (top + h * 0.17) ink 14 C (cw - 6) ]
              ++ (if sk > 0.6 then [ ringAt 255 3 badc xx (top - s * 0.3) (s * 1.2), say "skipped?" xx (top - s * 0.98) badc 14 C ] else [ say (pc (f2d p)) xx (y + h - 34) kakid 14 C | p > 0.01, open' ])
            | (i, (n, p', sk)) <- ixs (zip3 acts (pNext st) (pSkip st)), let { xx = x + 20 + (i2f i + 0.5) * cw; p = d2f p' } ]
  ++ [ robotSide rx ry (h * 0.42) (-1) 0.8, sayTag env talk (rx - 34) (ry - h * 0.44) (if missed then badc else ink) palk ])
  where
    (x, y, w, h) = benchBox env
    open' = not (ended st)
    top = y + h * 0.6
    cw = (w - 190) / 9
    s = min (cw * 0.72) (h * 0.3)
    (rx, ry) = (x + w - 84, top + h * 0.3)
    miss = argMax (pSkip st)
    missed = not (lost st) && at' (pSkip st) miss 0 > 0.6
    nx = argMax (pNext st)
    talk | lost st = "I do not know this recipe"
         | missed = "What about \"" ++ at' acts miss "" ++ "\"?"
         | ended st = "It is " ++ fst (at' menus (argMax (pMenu st)) ("", [])) ++ "!"
         | at' (pNext st) nx 0 > 0.45 = if nx == 9 then "Is that all?" else "Next: \"" ++ at' acts nx "" ++ "\""
         | otherwise = "I am not sure yet"

plans :: Box -> World -> Picture              -- 4 つの献立の図
plans (x, y, w, h) st = Pictures (sheet x y w h "Recipes as graphs (arrow = must come first)" : zipWith row [0 ..] (zip menus (pMenu st)))
  where
    rh = (h - 44) / 4
    row r ((nm, m), p) = Pictures (
      [ roundA (160 * d2f p) pala 4 (x + 8) (yy - rh / 2 + 2) (w - 16) (rh - 4), say nm (x + 18) (yy - 2) ink 15 L, hbar (x + 18) (yy + 8) 88 8 p aoi, say (pc p) (x + 112) (yy + 17) ink 14 L ]
      ++ [ arrowTo (ax + 50) ay (bx - 52) by (mixCol panelc dimc (a * 0.8)) 1.4 8 | (s, pre) <- m, q <- pre, let { (ax, ay) = place q; (bx, by) = place s } ]
      ++ [ Pictures [ roundA 255 (mixCol panelc fillC a) 4 (px - 50) (py - bh / 2) 100 bh, frameR (if miss then 2.5 else 1) (mixCol panelc edge a) 4 (px - 50) (py - bh / 2) 100 bh, sayFit (at' acts s "") px (py + 5) (if on then panelc else mixCol panelc edge (max a 0.6)) 14 C 94 ]
         | (s, _) <- m, let { on = s `elem` did st; miss = at' (pSkip st) s 0 > 0.6 && not on; (px, py) = place s; fillC = if on then aoi else if miss then (250, 214, 210) else panelc; edge = if miss then badc else ink } ])
      where
        yy = y + 38 + rh * (i2f r + 0.5)
        a = 0.25 + 0.75 * min 1 (p * 2)
        bh = min 24 (rh * 0.3)
        lev s = case fromMaybe [] (lookup s m) of { [] -> 0; pre -> 1 + foldl' max 0 (map lev pre) } :: Int
        place s = let { l = lev s; same = [ q | (q, _) <- m, lev q == l ]; k = length (takeWhile (/= s) same) + 1 } in (x + 236 + i2f l * (w - 306) / 3, yy + (i2f k - (i2f (length same) + 1) / 2) * rh * 0.32)

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "Robot's estimate", say "what is being made" (x + 18) (y + 52) dimc 14 L, say "thick frame = truth" (x + w - 18) (y + 52) dimc 14 R, beliefBars (x + 18) (y + 62) (w - 36) (h * 0.24) (pMenu st) (map fst menus) (map five [0 .. 3]) (menu st)
  , say ("Uncertainty: recipe " ++ fmtN (bits (pMenu st)) 2 ++ " bits") (x + 18) y2 ink 14 L, say ("Uncertainty: next step " ++ fmtN (if ended st then 0 else bits (pNext st)) 2 ++ " bits") (x + 18) (y2 + 22) ink 14 L
  , drawKnob (knobAt env) (held st > 0) (skipE st) "Skip chance e (used by the robot)" (fmtN (skipE st) 2) ]
  ++ [ sayFit ("steps seen: " ++ show (length (did st)) ++ "    steps thought skipped: " ++ fmtN (sumOf (pSkip st)) 1) (x + 18) (y2 + 94) dimc 14 L (w - 36) | y2 + 100 < y + h ])
  where
    (x, y, w, h) = sideBox env
    y2 = y + 106 + h * 0.24
    bits p = negate (sumOf [ v * logBase 2 v | v <- p, v > 0 ])

-- ---------- やってみよう ----------
-- 1. 1 → 2 → 3 とすると、まだ 2 つの献立が残る。どの手順で 1 つに決まる？
-- 2. 急須を出して（3）、茶葉を入れずにお湯をそそいで（5）みよう。ロボットは何と言う？
-- 3. e を 0 に近づけると、図に合わない作り方をした人は「知らない作り方」になる。本当の台所では、どちらがよい？
-- 4. menus に、自分の家の作り方を 1 つ足してみよう。先にする手順の決まりは、本当に必要？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("それぞれの献立の、進み方の確率を全部足すと 1", all (\a -> near (sumOf [ p | (_, _, p) <- a ]) 0.25 1e-9) allRuns)
  , ("献立の推定 = 進み方の全列挙の答え（8 回ぶん）", and (map fst tries) && length tries == 8)
  , ("とばした手順の推定も、全列挙と同じ", and (map snd tries))
  , ("次の手順の確率は、「終わり」も入れて足すと 1", near (sumOf (nextProb 0.05 (see [0, 1]))) 1 1e-9)
  , ("茶葉を見ないままお湯をそそいだら、とばしたとわかる", let s = skipProb (see [0, 1, 2, 4]) in near (at' s 3 0) 1 1e-9 && at' s 0 1 < 1e-9)
  , ("ミルクを見たら、ミルクティーに決まる", near (at' (menuProb (see [0, 1, 5, 6])) 1 0) 1 1e-9)
  , ("とばさない人（e = 0）と決めると、水なしで火にかける人は説明できない", isNothing (watch 0 mind0 1) && isJust (watch 0.05 mind0 1))
  , ("とばさなかった人の献立は、最後にはかならず当たる", wins == (60 :: Int)) ]
  where
    e = 0.12
    follow e' = foldM (\m s -> fmap fst (watch e' m s)) mind0
    see = fromMaybe mind0 . follow 0.05
    allRuns = [ walk m 0 [] 0 0.25 | (_, m) <- menus ]               -- 進み方の全列挙：（見える手順、とばした旗、確率）
    walk m past sq sk p = case ready m past of
      [] -> [(reverse sq, sk, p)]
      r -> concat [ walk m (past .|. flag s) (s : sq) sk (p * (1 - e) / i2d (length r)) ++ walk m (past .|. flag s) sq (sk .|. flag s) (p * e / i2d (length r)) | s <- r ]
    (tries, wins) = withSeed 77 (do
      a <- forM [0 .. 7] (\r -> do
        (d, _) <- perform (recipe r) 0.15
        let { m = fromMaybe [] (follow e (d ++ [-1])); hit = [ filter (\(q, _, _) -> q == d) a' | a' <- allRuns ]; prob xs = sumOf [ p | (_, _, p) <- xs ]; z = sumOf (map prob hit)
            ; ok1 = not (null m) && and (zipWith (\q v -> near (prob q / z) v 1e-9) hit (menuProb m)); ok2 = and [ near (sumOf [ prob (filter (\(_, sk, _) -> sk .&. flag s /= 0) q) | q <- hit ] / z) (at' (skipProb m) s (-1)) 1e-9 | s <- [0 .. 8] ] }
        pure (ok1, ok2))
      b <- forM [0 .. 59] (\r -> do
        (d, _) <- perform (recipe r) 0
        pure (fmap (argMax . menuProb) (follow 0.05 (d ++ [-1])) == Just (r `mod` 4)))
      pure (a, length (filter id b)))
    recipe r = snd (at' menus (r `mod` 4) ("", []))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 aoi (kx k) (ky k) x (ky k), dotA 255 (if hold then kaki else aoi) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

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
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
sayTag :: Env -> String -> Float -> Float -> RGB -> RGB -> Picture      -- ふきだしの札。(x, y) = 下のまん中
sayTag env s x0 y c bg = Pictures [ roundA 255 bg 4 (x - w / 2) (y - 31) w 25, triA 255 bg (x - 5) (y - 7) (x + 5) (y - 7) x y, say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 18; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0) }
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- 矢印（最後の 2 つは、線の太さと、先の大きさ）
arrowTo x1 y1 x2 y2 c sw s0 = if l < 1 then Blank else Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), triA 255 c x2 y2 (x2 - ux * s - uy * s * 0.5) (y2 - uy * s + ux * s * 0.5) (x2 - ux * s + uy * s * 0.5) (y2 - uy * s - ux * s * 0.5) ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
beliefBars :: Float -> Float -> Float -> Float -> [Double] -> [String] -> [RGB] -> Int -> Picture   -- 推定（確率）を影の柱で。最後は本当の番号（なければ −1）
beliefBars x y w h b names cols mark = Pictures [ Pictures (
  [ boxA 20 kage l y (bw - 6) h, boxA 255 (at' cols (i `mod` max 1 (length cols)) aoi) l (y + h - hh) (bw - 6) hh, sayFit nm (l + bw / 2 - 3) (y + h + 17) (if i == mark then ink else dimc) 14 C (bw - 3) ]
  ++ [ frameR 1.8 ink 2 l y (bw - 6) h | i == mark ]) | (i, (p, nm)) <- ixs (zip b names), let { l = x + i2f i * bw + 3; hh = max 2 (h * d2f p) } ]
  where bw = w / i2f (max 1 (length b))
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
