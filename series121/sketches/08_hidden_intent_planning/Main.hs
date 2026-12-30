-- ============================================
-- 08 分からないまま動く ─ 庭のせまい橋に、人とロボットが同時に来た。相手は「ゆずる人」？ 「いそぐ人」？ ロボットは確率 b しか知らない。
-- 手は 4 つ：わたる（ゆずる人なら得、いそぐ人なら鉢合わせの損）、ゆずる、待って見る（安いが、手がかりは弱い）、少し出て止まる（反応が見える）。
-- 先の先まで読むと、b がまん中のときだけ「少し出る」がいちばんになる。動くことが、質問になる。得と損と当たりやすさは、この教材で決めた模型。
-- ← → はじめの b　↑↓ 鉢合わせの損　Z X 少し出たときの手がかりの当たりやすさ　P「少し出る」を使う・使わない　1〜3 相手　N 次の人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

goPay, givePay, waitC, pokeC, crash0, eyeW, eyeP :: Double
goPay = 10                                    -- ★ わたれた得、ゆずる（少し損）、待つ手間、少し出る手間、鉢合わせの損
givePay = -3
waitC = 1
pokeC = 1.6
crash0 = 20
eyeW = 0.6                                    -- ★ 手がかりが正しい確率（待つ、少し出る）
eyeP = 0.85

deepN :: Int                                  -- ★ 残り何回まで見られるか
deepN = 4

doName :: Int -> String                       -- わたる、ゆずる、待って見る、少し出る
doName i = at' ["cross", "give way", "wait, watch", "edge out"] i ""

doCol :: Int -> RGB
doCol i = at' [kaki, aoi, karashi, koke] i ink

-- ---- 先読み：b = 相手がゆずる人である確率、h = あと何回見られるか
data Rule = Rule { crash, eye :: !Double, poke :: !Bool }

learn :: Bool -> Double -> Double -> (Double, Double)          -- 「ゆずりそう」（True）か「来そう」を見たあとの b と、それが見える確率
learn good e b = (if z > 0 then a * b / z else b, z)
  where { a = if good then e else 1 - e; c = if good then 1 - e else e; z = a * b + c * (1 - b) }

actsV :: Rule -> Int -> Double -> [Double]    -- 4 つの手の、これからの得の期待値（使えない手は −∞）
actsV r h b = [ b * goPay - (1 - b) * crash r, givePay, look waitC eyeW True, look pokeC (eye r) (poke r) ]
  where look c e ok = if h > 0 && ok then sumOf (negate c : [ z * value r (h - 1) b2 | g <- [True, False], let (b2, z) = learn g e b ]) else -1 / 0

value :: Rule -> Int -> Double -> Double
value r h b = foldl' max (-1 / 0) (actsV r h b)

data Table = Table { vAll, vBlind :: [Double], bestA :: [Int] }          -- b = 0, 0.01, …, 1 での値と、いちばんよい手

tableOf :: Rule -> Table
tableOf r = Table [ value r { poke = True } deepN b | b <- grid ] [ value r { poke = False } deepN b | b <- grid ] [ argMax (actsV r deepN b) | b <- grid ]

grid :: [Double]
grid = [ i2d i / 100 | i <- [0 .. 100 :: Int] ]

data World = World { first :: !Double, rule :: !Rule, who, seed :: !Int, tab :: !Table, sumN :: !Int, sumG :: !Double, demo :: !Int
                   , bNow :: !Double, left :: !Int, yields :: !Bool, act :: !Int, obs :: !Bool, tm :: !Double, over :: !Bool, got :: !Double, path, qs :: ![Double], held :: !Int, auto :: !Bool }   -- 後ろの 2 行めは、いま会っている人のこと（path = 新しい順の b）

start08 :: World
start08 = meet (World 0.5 r0 2 1 (tableOf r0) 0 0 0 0.5 0 True 0 True 0 False 0 [] [] 0 True)
  where r0 = Rule crash0 eyeP True

meet :: World -> World                        -- 次の人が来る
meet w = choose w { bNow = first w, left = deepN, yields = case who w of { 0 -> True; 1 -> False; _ -> withSeed (4000 + seed w) rnd < first w }, over = False, got = 0, path = [first w] }

choose :: World -> World                      -- いまの b で、いちばんよい手をえらぶ
choose w = w { qs = q, act = a, tm = 0, obs = if a > 1 then (withSeed (seed w * 97 + left w * 13 + 5) rnd < (if a == 3 then eye (rule w) else eyeW)) == yields w else obs w }
  where { q = actsV (rule w) (left w) (bNow w); a = argMax q }

main :: IO ()
main = runSketch (sketch "121-08 Acting while unsure" start08)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "hidden-intent" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0
  | over w1 && tm w1 > 4.4 = let q = w1 { seed = seed w1 + 1 } in meet (if auto w1 then q { demo = demo w1 + 1, first = at' [0.5, 0.62, 0.35, 0.92, 0.15, 0.55] ((demo w1 + 1) `mod` 6) 0.5, who = 2 } else q)
  | otherwise = w1
  where
    w = w0 { tm = tm w0 + dt }
    w1 | act w > 1 && tm w > 2.1 = let b = fst (learn (obs w) (if act w == 3 then eye (rule w) else eyeW) (bNow w)) in choose w { got = got w - (if act w == 3 then pokeC else waitC), bNow = b, path = b : path w, left = left w - 1 }
       | act w < 2 && not (over w) && tm w > 2.2 = let g = got w + (if act w == 1 then givePay else if yields w then goPay else negate (crash (rule w))) in w { over = True, got = g, sumN = sumN w + 1, sumG = sumG w + g }
       | otherwise = w

slide :: Int -> Double -> World -> World      -- 1 はじめの b、2 鉢合わせの損、3 手がかりの当たりやすさ
slide i v w = meet w { first = if i == 1 then clampv v 0 1 else first w, rule = r, tab = if i == 1 then tab w else tableOf r, sumN = 0, sumG = 0 }
  where r = case i of { 2 -> (rule w) { crash = clampv v 2 40 }; 3 -> (rule w) { eye = clampv v 0.5 0.98 }; _ -> rule w }

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent (knobs env) env ev (held w) of
  Grab i v -> slide i v w { held = i, auto = False }
  Slide i v -> slide i v w
  Drop -> w { held = 0 }
  NoKnob -> w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start08
  ArrR -> slide 1 (first w + 0.05) m
  ArrL -> slide 1 (first w - 0.05) m
  ArrU -> slide 2 (crash (rule w) + 2) m
  ArrD -> slide 2 (crash (rule w) - 2) m
  Ch 'x' -> slide 3 (eye (rule w) + 0.05) m
  Ch 'z' -> slide 3 (eye (rule w) - 0.05) m
  Ch 'p' -> let r = (rule w) { poke = not (poke (rule w)) } in meet m { rule = r, tab = tableOf r, sumN = 0, sumG = 0 }
  Ch 'n' -> meet m { seed = seed w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> meet m { who = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
sideBox :: Env -> Box
sideBox env = let { w = envW env - 60; h = envH env - 140 } in (48 + w * 0.58, 116 + h * 0.52, w * 0.42 - 18, h * 0.48 - 16)

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 22) (y2 + i * k) (w - 44) a b | (i, a, b) <- [(0, 0, 1), (1, 2, 40), (2, 0.5, 0.98)] ]
  where { (x, y, w, h) = sideBox env; y2 = y + 72 + 4 * min 27 (h * 0.085); k = min 40 ((y + h - y2 - 44) / 2.4) }

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Acting while unsure" "LEFT RIGHT first b   UP DOWN cost of blocking   Z X clue accuracy   P allow edging out   1-3 who comes   N next person   A auto   R restart   S save"
  , bridge env (30, 100, wd, h * 0.52) w, plot (30, 116 + h * 0.52, wd * 0.58, h * 0.48 - 16) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; h = envH env - 140 }

bridge :: Env -> Box -> World -> Picture
bridge env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (222, 226, 224) x y w h, dotA 255 (250, 240, 214) (cx + w * 0.28) (y + h * 0.2) (h * 0.24) ]
      ++ [ ell 255 (176, 190, 176) (x + i2f i * w / 8) (y + h * 0.56) (w * 0.2) (h * (0.3 + 0.12 * i2f ((i * 5) `mod` 3))) | i <- [0 .. 8 :: Int] ]
      ++ [ boxA 255 (150, 176, 194) x (y + h * 0.78) w (h * 0.3) ] ++ [ boxA 70 (255, 255, 255) (x + fr (i2f i * 0.618) * w) (y + h * (0.81 + 0.011 * i2f i)) (60 + i2f (i `mod` 4) * 26) 2 | i <- [0 .. 15 :: Int] ]
      ++ zipWith (\(a, p) (b, q) -> polyA 46 kage [(a, p), (b, q), (b, y + h * 0.86), (a, y + h * 0.86)]) shade (drop 1 shade)
      ++ concat [ [ boxA 255 koke l base ww h, boxA 255 (mixCol koke ink 0.2) l base ww 6 ] | (l, ww) <- [(x, w / 2 - len + 14), (cx + len - 14, w)] ]
      ++ zipWith (\a b -> polyA 255 (mixCol red' ink 0.12) [(a, arch a), (b, arch b), (b, arch b + 13), (a, arch a + 13)]) deck (drop 1 deck)
      ++ [ seg 255 4 red' q (arch q) q (arch q - h * 0.1) | i <- [0 .. 8], let q = cx - len + 2 * len * i / 8 ] ++ [ lineP 4 red' [ (q, arch q - h * 0.1) | i <- [0 .. 24], let q = cx - len + 2 * len * i / 24 ] ])
  , robotSide rx (arch rx + 2) (s * 0.8) 1 (if act st == 3 && t > 0.3 && t < 1.7 then 1 else 0.6), personSide px (arch px + 2) s aoi (-1) (if abs (px - p0) > 40 && act st < 2 && t < 3.8 then Just (f2d px * 0.1) else Nothing), sayTag env msgR rx (arch rx - s * 0.86) kakid palk ]
  ++ [ sayTag env msgP px (arch px - s * 1.05) aoid panelc | not (null msgP) ]
  ++ [ say ("Robot's b (chance that this person gives way) = " ++ fmtN (bNow st) 2) (x + 24) (y + 36) ink 16 L, hbar (x + 24) (y + 46) 250 10 (bNow st) koke
     , say (if over st then "In truth: " ++ (if yields st then "gives way" else "in a hurry") ++ ".  Gain this time " ++ fmtN (got st) 1 else "In truth... (the robot does not know)") (x + w - 24) (y + 36) (if over st then ink else dimc) 14 R ])
  where
    t = tm st
    e01 a b = d2f (smooth01 ((t - a) / b))
    fr v = v - i2f (floor v)
    red' = (178, 70, 48)
    cx = x + w / 2
    len = w * 0.27
    base = y + h * 0.72
    arch q = let u = (q - cx) / len in if abs u >= 1 then base else base - h * 0.2 * (1 - u * u)
    shade = [ (q, 2 * (y + h * 0.8) - arch q + 8) | i <- [0 .. 20], let q = cx - len + 2 * len * i / 20 ]
    deck = [ cx - len - 8 + (2 * len + 16) * i / 24 | i <- [0 .. 24] ]
    r0 = cx - len * 1.2
    p0 = cx + len * 1.2
    s = h * 0.36
    -- ロボットと人の場所、ことば
    (rx, px, msgR, msgP) = case act st of
      0 | yields st -> (r0 + (p0 - r0 + 190) * e01 0 3.4, p0 + 34, "I will cross", "Please")
        | otherwise -> let { m = e01 0 1.7; b = e01 2.5 1.5 } in (r0 + (cx - 34 - r0) * m * (1 - b), if t > 2.5 then cx + 34 + (r0 - 90 - cx) * b * 0.55 else p0 + (cx + 34 - p0) * m, if t > 2.5 then "I will go back" else "I will cross", if t > 1.6 then "Oh!" else "")
      1 -> (r0 - 60 * e01 0 0.7, p0 + (x + 60 - p0) * e01 0 3.8, "After you", "")
      a -> let c = e01 0.7 0.4 * (1 - e01 1.7 0.4) in (if a == 3 then r0 + len * 0.45 * e01 0 0.5 * (1 - e01 1.5 0.5) else r0, p0 + (if obs st then 14 else -len * 0.24) * c * (if a == 3 then 1 else 0.5), doName a ++ "...", if t > 0.8 then (if obs st then "(stopped walking)" else "(stepped forward)") else "")

plot :: Box -> World -> Picture
plot (x, y, w, h) st = Pictures (
  [ sheet x y w h ("Expected gain V(b), looking ahead up to " ++ show deepN ++ " looks"), plotAxes g "chance b that the person gives way" "" [0, 0.25, 0.5, 0.75, 1] [-5, 0, 5, 10] ]
  ++ concat [ boxA 62 (doCol a) l (gy g) (r - l) (gh g) : [ sayFit (doName a) ((l + r) / 2) (gy g + 19) ink 14 C (r - l - 6) | r - l > 0.09 * gw g ] | (a, i, j) <- runs 0 (bestA t), let { l = gX g (max 0 (i2d i / 100 - 0.005)); r = gX g (min 1 (i2d j / 100 - 0.005)) } ]
  ++ [ clipBox (gx g) (gy g) (gw g) (gh g) 0 [ linePA 150 1.5 kaki [(gX g 0, gy g + gh g - d2f ((negate (crash (rule st)) - lo) / (10.5 - lo)) * gh g), (gX g 1, gY g goPay)], linePA 150 1.5 aoi [(gX g 0, gY g givePay), (gX g 1, gY g givePay)] ]
     , drawCurve g karashi 2.5 (zip grid (vBlind t)), drawCurve g ink 3 (zip grid (vAll t)) ]
  ++ [ dotA (if i == 0 then 255 else 110) kaki (gX g b) (gY g (at' (if poke (rule st) then vAll t else vBlind t) (jsRound (b * 100)) 0)) (if i == 0 then 14 else 9) | (i, b) <- reverse (ixs (path st)) ]
  ++ [ legend (gx g) (gy g + gh g + 32) [(ink, "with edging out")], legend (gx g + 150) (gy g + gh g + 32) [(karashi, "waiting only")] ])
  where
    lo = -6
    t = tab st
    g = G (x + 46) (y + 62) (w - 66) (h - 112) 0 1 lo 10.5
    runs :: Int -> [Int] -> [(Int, Int, Int)]
    runs _ [] = []
    runs i (a : as) = let n = 1 + length (takeWhile (== a) as) in (a, i, i + n) : runs (i + n) (drop (n - 1) as)

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "The 4 moves at the present b" ]
  ++ concat [ [ roundA 255 palk 4 (x + 10) (yy - 15) (w - 20) (rh - 3) | i == act st ] ++ [ boxA 255 (doCol i) (x + 18) (yy - 9) 11 11, say (doName i) (x + 38) (yy + 1) ink 14 L ]
              ++ [ hbar (x + 132) (yy - 8) (w - 224) 9 ((v + 10) / 20) (doCol i) | isFin v ] ++ [ say (if isFin v then fmtN v 2 else "not used") (x + w - 20) (yy + 1) (if isFin v then ink else dimc) 14 R ]
            | (i, v) <- ixs (qs st), let yy = y + 48 + i2f i * rh ]
  ++ [ drawKnob k (held st == i) v nm s | (i, (k, (v, nm, s))) <- zip [1 ..] (zip (knobs env) [(first st, "first b", fmtN (first st) 2), (crash (rule st), "cost of blocking each other", fmtN (crash (rule st)) 0), (eye (rule st), "chance the clue is right, when edging out", fmtN (eye (rule st)) 2)]) ]
  ++ [ sayFit ((if poke (rule st) then "P edging out: allowed" else "P edging out: not allowed") ++ (if sumN st > 0 then "     mean gain over " ++ show (sumN st) ++ (if sumN st == 1 then " person " else " people ") ++ fmtN (sumG st / i2d (sumN st)) 1 else "")) (x + 20) (y + h - 12) (if poke (rule st) then okc else dimc) 14 L (w - 40) ])
  where { (x, y, w, h) = sideBox env; rh = min 27 (h * 0.085) }

-- ---------- やってみよう ----------
-- 1. b を 0.05 と 0.95 にすると、「少し出る」は選ばれる？ なぜ？
-- 2. Z で手がかりの当たりやすさを 0.6 まで下げると、「少し出る」の色の帯はどうなる？
-- 3. 黒い線と、からし色の線の間が、いちばん開くのは b がいくつのとき？ それが「試せること」の値うち
-- 4. 人どうしでも、少し出て止まることがある。相手をこわがらせない「少し」とは、どれくらい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("V(b) は下にふくらむ（凸）", and (zipWith3 (\a b c -> b <= (a + c) / 2 + 1e-9) v3 (drop 1 v3) (drop 2 v3)))
  , ("先読みの V = 作戦を全部ならべて直線の最大をとった答え（あと 2 回）", and [ near (value w 2 b) (foldl' max (-1e9) [ b * p + (1 - b) * q | (p, q) <- plans (2 :: Int) ]) 1e-9 | b <- grid ])
  , ("「少し出る」は、b のまん中の、ひとつづきの所でだけ選ばれる", i0 > 5 && i1 < 95 && i1 - i0 > 25 && all (== 3) (take (i1 - i0 + 1) (drop i0 as)))
  , ("はしでは、すぐに決める（b が小さければゆずる、大きければわたる）", take 1 as == [1] && drop 100 as == [0])
  , ("使える手や、見る回数がふえても、得の期待値は下がらない", and [ value w 3 b >= value w { poke = False } 3 b - 1e-12 && value w 3 b >= value w 2 b - 1e-12 | b <- grid ] && value w 3 0.5 > value w { poke = False } 3 0.5 + 0.5)
  , ("見たあとの b の平均は、見る前の b と同じ", and marts)
  , ("手がかりがでたらめ（0.5）なら、少し出る値うちはない", not (any (\b -> argMax (actsV w { eye = 0.5 } deepN b) == 3) grid))
  , ("4000 人と会ったときの平均の得が、V(0.5) と合う", near (total / 4000) (value w 3 0.5) 0.6) ]
  where
    w = Rule crash0 eyeP True
    v3 = [ value w 3 b | b <- grid ]
    as = [ argMax (actsV w deepN b) | b <- grid ]
    i0 = fromMaybe (-1) (elemIndex 3 as)
    i1 = 100 - fromMaybe 100 (elemIndex 3 (reverse as))
    ends = [(goPay, negate crash0), (givePay, givePay)]
    plans d = if d <= 0 then ends else let g = plans (d - 1) in ends ++ [ (-c + e * a1 + (1 - e) * b1, -c + (1 - e) * a2 + e * b2) | (c, e) <- [(waitC, eyeW), (pokeC, eyeP)], (a1, a2) <- g, (b1, b2) <- g ]      -- 作戦 1 つ = b の直線 1 本
    (marts, total) = withSeed 88 ((,) <$> replicateR 60 mart <*> foldM (\s _ -> do { y <- (< 0.5) <$> rnd; g <- play y 0.5 3 0; let { !r = s + g }; pure r }) 0 [1 .. 4000 :: Int])
    mart = do { b <- rnd; e <- rndRange 0.5 0.98; let { (b1, z1) = learn True e b; (b2, z2) = learn False e b }; pure (near (z1 + z2) 1 1e-12 && near (z1 * b1 + z2 * b2) b 1e-12) }
    play :: Bool -> Double -> Int -> Double -> Rand Double
    play y b h s = case argMax (actsV w h b) of
      0 -> pure (s + (if y then goPay else negate crash0))
      1 -> pure (s + givePay)
      a -> do { u <- rnd; let { e = if a == 3 then eyeP else eyeW }; play y (fst (learn ((u < e) == y) e b)) (h - 1) (s - (if a == 3 then pokeC else waitC)) }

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
