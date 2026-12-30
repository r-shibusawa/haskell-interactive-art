-- ============================================
-- 10 次に通る所を床に描く ─ ロボットが、これから通る道を、光の帯で床に映す。長く映せば、人は早くよけられる。でも、道が書き直されると、よけ直しになる。
-- 書き直しは、1 秒あたり r 回の割合でばらばらに起きる。L 秒先の道がそのまま残る割合は exp(−r × L) で小さくなるので、役に立つ早さ L × 残る割合は、L = 1 ÷ r のあたりが頂上。
-- 人の「信用」は、約束どおりなら少しずつ増え、書き直されると、映していた長さのうち消えた分だけ減る（この教材で決めた模型）。信用が低い人は、帯を見ても動かない。
-- ← → 映す長さ L　↑↓ 書き直しの割合 r　スペース 今すぐ書き直す　B ちょうどよい長さ　N 別の道　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

show0, rate0, knotS, speed, dtS, hurry, upT, downT :: Double
show0 = 2.4                                   -- ★ 映す長さ L（秒）と、書き直しの割合 r（回/秒）
rate0 = 0.25
knotS = 0.8                                   -- 道の節の間（秒）、速さ（m/秒）、計算のきざみ（秒）、人が落ちついてよけるのに要る時間（秒）
speed = 1.1
dtS = 0.02
hurry = 0.9
upT = 0.10                                    -- ★ 信用のふえ方（1 秒あたり）と、へり方
downT = 0.45

-- ---- 道：0.8 秒ごとの節（左右の位置）を、なめらかにつなぐ。書き直しは、いま向かっている節の、次の節から先
data Man = Man { mT, mY' :: !Double, sideM :: !Double, waitM :: !Int, late, redo, gone :: !Bool, coat :: !Int }      -- すれちがう時刻、左右の位置、よける側（0 はまだ）、待つか（−1 はまだ決めていない）
data Ghost = Ghost { gAge, gFrom :: !Double, gPts :: [(Double, Double)] }       -- 書き直す前の道

data Run = Run { tNow :: !Double, knots :: !(Map.Map Int Double), nKnot, nRe :: !Int, rng :: !Rng, ghost :: !(Maybe Ghost), trust :: !Double, men :: ![Man], nMen :: !Int, tally :: !(Int, Int, Int), hist :: ![Double], nextMan :: !Double }   -- hist は新しい順

startRun :: Int -> Run
startRun s = Run 0 (Map.fromList [(0, 0), (1, 0)]) 2 0 (rngOf s) Nothing 0.5 [] 0 (0, 0, 0) [] 3

draw' :: Rand a -> Run -> (a, Run)            -- この道の乱数を使う
draw' m r = let (a, g) = runRand m (rng r) in (a, r { rng = g })

need :: Double -> Run -> Run                  -- 時刻 t まで、道の節を決めておく
need t r
  | nKnot r > floorI (t / knotS) + 1 = r
  | otherwise = let { (u, q) = draw' (rndRange (-1.1) 1.1) r; v = clampv (Map.findWithDefault 0 (nKnot r - 1) (knots r) + u) (-1.1) 1.1 } in need t q { knots = Map.insert (nKnot r) v (knots r), nKnot = nKnot r + 1 }

yAt :: Run -> Double -> Double                -- 時刻 t の左右の位置
yAt r t = a + (b - a) * smooth01 (t / knotS - i2d k)
  where { k = floorI (t / knotS); knot i = Map.findWithDefault 0 (min (nKnot r - 1) i) (knots r); a = knot k; b = knot (k + 1) }

rewrite :: Double -> Run -> Run               -- 書き直す：次の節より先を、離れた値にする。映していた分のうち、消えた割合だけ信用がへる
rewrite l r0 = r2 { nRe = nRe r + 1, trust = trust r * (1 - downT * lost), ghost = Just (Ghost 0 from [ (q, yAt r q) | i <- [0 .. 40 :: Int], let q = tNow r + l * i2d i / 40 ]) }
  where
    r = need (tNow r0 + l) r0
    k0 = ceiling (tNow r / knotS + 1e-9) :: Int
    from = i2d k0 * knotS
    lost = clampv ((tNow r + l - from) / l) 0 1
    r2 = foldl' (\q k -> let { o = Map.findWithDefault 0 k (knots q); (v, q') = draw' (if o > 0 then rndRange (-1.1) (o - 0.8) else rndRange (o + 0.8) 1.1) q } in q' { knots = Map.insert k v (knots q') }) r [k0 + 1 .. nKnot r - 1]

stepRun :: Double -> Double -> Run -> Run     -- 0.02 秒だけ進める
stepRun l rate r0 = r5 { hist = if floorI (t * 4) /= floorI ((t - dtS) * 4) then take 240 (trust r5 : hist r5) else hist r5 }
  where
    t = tNow r0 + dtS
    (u, r1') = draw' rnd r0 { tNow = t, trust = trust r0 + upT * dtS * (1 - trust r0) }
    r2' = if u < rate * dtS then rewrite l r1' else r1'
    r3 = come r2' { ghost = case ghost r2' of { Just g | gAge g + dtS <= 1.2 -> Just g { gAge = gAge g + dtS }; _ -> Nothing } }
    come r | nextMan r < t + 12 = let (v, q) = draw' (rndRange 0 0.8) r in come q { men = men r ++ [Man (nextMan r) 0 0 (-1) False False False (nMen r `mod` 3)], nMen = nMen r + 1, nextMan = nextMan r + 2.6 + v }
           | otherwise = r
    r4 = let (ms, q) = foldl' one ([], r3) (men r3) in q { men = reverse ms }
    r5 = if length (men r4) > 40 then r4 { men = filter (\m -> mT m > t - 8) (men r4) } else r4
    one (ms, r) m
      | gone m = (m : ms, r)
      | lead < -0.2 = let (a, b, c) = tally r in (m { gone = True } : ms, r { tally = if redo m then (a, b, c + 1) else if late m then (a, b + 1, c) else (a + 1, b, c) })
      | otherwise = (m3 { mY' = mY' m + clampv (goal - mY' m) (-1.6 * dtS) (1.6 * dtS) } : ms, rb)
      where
        lead = mT m - t
        ra = need (mT m) r
        py = yAt ra (mT m)
        away = if py > 0 then -1 else 1
        see = lead <= l && lead > 0
        ask = sideM m == 0 && see && waitM m < 0
        (v, rb) = if ask then draw' rnd ra else (0, ra)
        m1 = if ask then m { waitM = if v < 0.25 + 0.75 * trust ra then 0 else 1 } else m
        m2 | sideM m1 == 0 && see = if waitM m1 == 0 || lead < hurry then m1 { sideM = away, late = lead < hurry - 0.03 } else m1
           | sideM m1 == 0 && lead < 0.45 = m1 { sideM = away, late = True }
           | otherwise = m1
        m3 = if sideM m2 /= 0 && lead > 0 && lead < l && py * sideM m2 > 0.35 && not (redo m2) then m2 { redo = True, sideM = away } else m2
        s = sideM m3
        goal = if s /= 0 then clampv (s * 0.95 + (if py * s > -0.2 then s * 0.25 else 0)) (-1.3) 1.3 else 0

keepP :: Double -> Double -> Double           -- L 秒先が、書き直されずに残る割合。すぐ次の節までは変えないので、その分（0〜0.8 秒の平均）だけ長持ちする
keepP l r = sumOf [ exp (-r * max 0 (l - knotS * (i2d i + 0.5) / 200)) | i <- [0 .. 199 :: Int] ] / 200

useful :: Double -> Double -> Double
useful l r = l * keepP l r

bestL :: Double -> Double
bestL r = let ls = [ 0.2 + i2d i * 0.1 | i <- [0 .. 59 :: Int] ] in at' ls (argMax [ useful v r | v <- ls ]) 1

data World = World { shown, rate :: !Double, seed :: !Int, run :: !Run, spare, clock, bestNow :: !Double, curves :: ![(Double, Double, Double)], held :: !Int, auto :: !Bool }   -- curves = L ごとの (L, 役に立つ早さ, 残る割合)

start10 :: World
start10 = begin (setRate rate0 (World show0 rate0 1 (startRun 1) 0 0 0 [] 0 True))

begin, clearT :: World -> World
begin w = w { run = need (shown w + 0.1) (startRun (1500 + seed w)), spare = 0 }
clearT w = w { run = (run w) { tally = (0, 0, 0) } }

setRate, setShow :: Double -> World -> World
setRate v w = let r = clampv v 0.02 1 in clearT w { rate = r, bestNow = bestL r, curves = [ (l, useful l r, keepP l r) | i <- [0 .. 65 :: Int], let l = 0.05 + i2d i * 0.1 ] }
setShow v w = clearT w { shown = clampv v 0.3 6.5 }

main :: IO ()
main = runSketch (sketch "121-10 Drawing the path ahead" start10)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "floor-projection" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0 = go w1 { spare = spare w1 + dt }
  where
    w1 = if auto w0 then let c = clock w0 + dt in w0 { clock = c, shown = at' [2.4, 0.7, 6, bestNow w0] (floorI (c / 13) `mod` 4) 2.4 } else w0
    go w | spare w >= dtS = go w { spare = spare w - dtS, run = stepRun (shown w) (rate w) (run w) }
         | otherwise = let { r = run w; k = floorI ((tNow r - 12) / knotS) } in if maybe False ((< k) . fst) (Map.lookupMin (knots r)) then w { run = r { knots = snd (Map.split (k - 1) (knots r)) } } else w     -- 通りすぎた古い節は忘れる

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent (knobs env) env ev (held w) of
  Grab i v -> slide i v w { held = i, auto = False }
  Slide i v -> slide i v w
  Drop -> w { held = 0 }
  NoKnob -> w
  where slide i = if i == 1 then setShow else setRate

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start10
  ArrR -> setShow (shown w + 0.3) m
  ArrL -> setShow (shown w - 0.3) m
  ArrU -> setRate (rate w + 0.05) m
  ArrD -> setRate (rate w - 0.05) m
  Spc -> m { run = rewrite (shown w) (run w) }
  Ch 'b' -> setShow (bestNow w) m
  Ch 'n' -> begin m { seed = seed w + 1 }
  _ -> w
  where m = w { auto = False }

-- ---- 画面
sideBox :: Env -> Box
sideBox env = let { w = envW env - 60; h = envH env - 124 } in (48 + w * 0.62, 100 + h * 0.52, w * 0.38 - 18, h * 0.48 - 16)

knobs :: Env -> [Knob]
knobs env = let (x, y, w, _) = sideBox env in [Knob (x + 22) (y + 148) (w - 44) 0.3 6.5, Knob (x + 22) (y + 192) (w - 44) 0.02 1]

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Drawing the path ahead" "LEFT RIGHT projected length L   UP DOWN rewrite rate r   SPACE rewrite now   B best length   N another path   A auto   R restart   S save"
  , floorP env (30, 84, wd, h * 0.52) w, graph (30, 100 + h * 0.52, wd * 0.62, h * 0.48 - 16) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; h = envH env - 124 }

floorP :: Env -> Box -> World -> Picture
floorP env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (170, 164, 146) x y w h ]
      ++ concat [ [ boxA 255 (if odd (i + j) then (182, 178, 156) else (174, 170, 148)) xx yy (2 * k) k, boxA 120 (84, 88, 84) xx yy (2 * k) (0.05 * k) ] | i <- [i0 .. i0 + ceiling (w / k / 2) + 3], j <- [0 .. 3 :: Int], let { xx = cx + d2f ((i2d (i * 2 + j `mod` 2) - tNow r * speed) * f2d k); yy = cy - 2 * k + i2f j * k } ]
      ++ [ ribbon (128 * d2f (1 - gAge g / 1.2)) (0.5 * k) badc [ (px t, py v) | (t, v) <- gPts g, t >= gFrom g - 0.1 ] | Just g <- [ghost r] ]
      ++ [ ribbon 107 (0.72 * k) (255, 214, 130) road, ribbon 204 (0.5 * k) (255, 240, 190) road ]
      ++ [ turnAt (px q) (py (yAt r q)) (atan2 (f2d (py (yAt r (q + 0.02)) - py (yAt r q))) (0.02 * speed * f2d k)) [ triA 190 kaki (0.13 * k) 0 (-0.06 * k) (-0.13 * k) (-0.06 * k) (0.13 * k) ] | q <- takeWhile (< tNow r + shown st) (iterate (+ 0.5) (i2d (ceiling (tNow r / 0.5) :: Int) * 0.5)) ]
      ++ [ ribbon 71 (0.06 * k) kakid [ (px t, py (yAt r t)) | i <- [0 .. 49 :: Int], let t = max 0 (tNow r - 3 + 3 * i2d i / 49) ] ]
      ++ [ personTop (px (mT m)) (py (mY' m)) pi (k * 1.05) (at' [aoi, sumire, koke] (coat m) aoi) (if sideM m /= 0 && abs (mY' m) < 0.9 then Just (tNow r * 14) else Nothing) | m <- near' ]) ]
  ++ [ sayTag env s xx (py (mY' m) - 0.32 * k) (if redo m then badc else if late m then kakid else okc) panelc | m <- near', mT m > tNow r - 2, let { xx = px (mT m); s = if redo m then "dodged twice" else if late m then "hurried" else "dodged early" }, sideM m /= 0, xx > x + 60, xx < x + w - 60 ]
  ++ [ robotTop (px (tNow r)) (py (yAt r (tNow r))) (atan2 (yAt r (tNow r + 0.02) - yAt r (tNow r)) (0.02 * speed)) (k * 1.1) 0.9, say ("light band = the next " ++ fmtN (shown st) 1 ++ " s") (x + 24) (y + 34) ink 15 L ]
  ++ [ say "path rewritten" (x + w - 24) (y + 34) badc 15 R | isJust (ghost r) ])
  where
    r = run st
    k = (h - 20) / 3.7
    cx = x + w * 0.2
    cy = y + h / 2
    px t = cx + d2f ((t - tNow r) * speed) * k
    py v = cy + d2f v * k
    i0 = floorI ((tNow r * speed - f2d (w * 0.25 / k)) / 2) - 1
    road = [ (px t, py (yAt r t)) | i <- [0 .. 60 :: Int], let t = tNow r + shown st * i2d i / 60 ]
    near' = [ m | m <- men r, px (mT m) > x - 60, mT m < tNow r + f2d (w * 0.8 / k) / speed + 1 ]

graph :: Box -> World -> Picture
graph (x, y, w, h) st = Pictures
  [ sheet x y w h "Projected length L and useful warning time", plotAxes g "length L (s)" "L x share kept (s)" [0 .. 6] [0, prec1 (top * 0.45), prec1 (top * 0.9)]
  , drawCurve g kaki 3.5 [ (l, u) | (l, u, _) <- curves st ], drawCurve g aoi 2 [ (l, p * top * 0.9) | (l, _, p) <- curves st ]
  , dashSeg 255 1.4 ink (gX g (bestNow st)) (gy g) (gX g (bestNow st)) (gy g + gh g), dotA 255 ink (gX g (shown st)) (gY g (useful (shown st) (rate st))) 13
  , legend (gx g) (gy g + gh g + 30) [(kaki, "useful warning"), (aoi, "share kept (shape only)")]
  , plotAxes g2 "last 60 s" "trust (a model made here)" [0, 30, 60] [0, 0.5, 1], drawCurve g2 koke 3 [ (60 - i2d i / 4, v) | (i, v) <- ixs (hist (run st)) ], say ("rewritten " ++ show (nRe (run st)) ++ " times") (gx g2) (gy g2 + gh g2 + 37) ink 14 L ]
  where
    top = max 1 (maxOf [ u | (_, u, _) <- curves st ]) * 1.12
    g = G (x + 44) (y + 56) (w * 0.52 - 40) (h - 116) 0 6.5 0 top
    g2 = G (x + w * 0.52 + 54) (y + 56) (w * 0.48 - 76) (h - 116) 0 60 0 1
    prec1 v = let e = 10 ^^ (floorI (logBase 10 (max 1e-9 v))) in i2d (jsRound (v / e)) * e

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "People who passed by" ]
  ++ concat [ [ say s (x + 18) yy ink 14 L, hbar (x + 122) (yy - 9) (w - 190) 10 (if n > 0 then i2d q / i2d n else 0) c, say (show q) (x + w - 18) yy ink 14 R ] | (i, (s, q, c)) <- ixs [("dodged early", a, koke), ("hurried", b, kaki), ("dodged twice", c', badc)], let yy = y + 50 + i2f i * 24 ]
  ++ [ drawKnob k (held st == i) v nm s | (i, (k, (v, nm, s))) <- zip [1 ..] (zip (knobs env) [(shown st, "projected length L (s)", fmtN (shown st) 1), (rate st, "rewrite rate r (per s)", fmtN (rate st) 2)]) ]
  ++ [ say ("best L is " ++ fmtN (bestNow st) 1 ++ " s   (1 / r = " ++ fmtN (1 / rate st) 1 ++ ")") (x + 20) (y + 224) ink 14 L ] ++ [ sayFit "Below 0.9 s there is no time to step aside calmly" (x + 20) (y + 247) dimc 14 L (w - 36) | y + 268 < y + h ])
  where { (x, y, w, h) = sideBox env; (a, b, c') = tally (run st); n = a + b + c' }

-- ---------- やってみよう ----------
-- 1. L を 0.5 と 6 にして、「あわてた」と「よけ直し」をくらべよう
-- 2. r を 0.02 にすると、ちょうどよい L は？ 書き直さないロボットなら、いくらでも長く映してよい？
-- 3. スペースを続けて押すと、信用はどうなる？ もどるのに、何秒かかる？
-- 4. 遠くほど、うすく・ぼんやり描いたら？ 「まだ決まっていない」は、どう見せるとよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("書き直さなければ、映した道と、実際に通った道は同じ", and [ k && n >= 10 | (k, _, n) <- plain ])
  , ("書き直しても、すぐ次の節までは変わらず、その先はかならず変わる", and (map changed [1 .. 60]) && and [ c | (_, c, _) <- plain ])
  , ("2 秒先が残った割合が、式と合う", near (i2d hit / i2d allN) (keepP 2 0.4) 0.05)
  , ("役に立つ早さの頂上は、L = 1 ÷ r", and [ near (bestL r) (1 / r) 0.11 | r <- [0.2, 0.25, 0.4, 0.5] ])
  , ("書き直しが多いほど、信用は低い（模型）", let v = map trustAfter [0, 1, 2, 4, 8] in and (zipWith (>) v (drop 1 v)) && all (\q -> q > 0 && q < 1) v)
  , ("短すぎると、あわてる人がふえる", at' a 1 0 > at' c 1 0 + 0.2)
  , ("長すぎると、よけ直しがふえる", at' b 2 0 > at' a 2 0 + 0.1 && at' b 2 0 > at' c 2 0)
  , ("同じ種なら、同じ道と同じ人たち", print' 4 == print' 4 && print' 4 /= print' 5) ]
  where
    times n f r = foldl' (\q _ -> f q) r [1 .. n :: Int]
    plain = [ follow 1500 (startRun s) [] True True (0 :: Int) (0 :: Int) | s <- [1 .. 8] ]
    -- 書き直さない道：映した点 (時刻, 位置) を、その時刻に実際の位置とくらべる
    follow :: Int -> Run -> [(Double, Double)] -> Bool -> Bool -> Int -> Int -> (Bool, Bool, Int)
    follow n r q ok cont seen i
      | i >= n = (ok, cont, seen)
      | otherwise =
          let { r' = if i `mod` 100 == 0 then need (tNow r + 3) r else r; q1 = if i `mod` 100 == 0 then q ++ [(tNow r + 3, yAt r' (tNow r + 3))] else q; y0 = yAt r' (tNow r'); s = stepRun 3 0 r'
              ; (done, rest) = span ((<= tNow s) . fst) q1; !ok' = ok && nRe s == nRe r && and [ near (yAt s t) v 1e-12 | (t, v) <- done ]; !cont' = cont && abs (yAt s (tNow s) - y0) <= 0.1 }
          in follow n s rest ok' cont' (seen + length done) (i + 1)
    changed s = and [ near (yAt z t) (yAt r t) 1e-12 | u <- [0, 0.3, 0.9], let t = tNow r + u * (from - tNow r) ] && and [ abs (Map.findWithDefault 0 k (knots z) - Map.findWithDefault 0 k (knots r)) >= 0.79 | k <- [k0 + 1 .. nKnot r - 1] ]
      where { r0 = times (100 + s) (stepRun 3 0) (startRun s); r = need (tNow r0 + 5) r0; k0 = ceiling (tNow r / knotS + 1e-9) :: Int; from = i2d k0 * knotS; z = rewrite 3 r }
    (hit, allN) = foldl' (\(!p, !q) s -> let (m, n) = kept (startRun (50 + s)) [] 0 0 0 in (p + m, q + n)) (0, 0) [1 .. 12] :: (Int, Int)
    kept :: Run -> [(Double, Double)] -> Int -> Int -> Int -> (Int, Int)        -- 2 秒先に映した位置が、そのとき残っていた数
    kept r q !h !n i
      | i >= (6000 :: Int) = (h, n)
      | otherwise = let { r' = if i `mod` 7 == 0 then need (tNow r + 2) r else r; q1 = if i `mod` 7 == 0 then q ++ [(tNow r + 2, yAt r' (tNow r + 2))] else q; s = stepRun 2 0.4 r'; (done, rest) = span ((<= tNow s) . fst) q1 }
                    in kept s rest (h + length [ () | (t, v) <- done, abs (yAt s t - v) < 1e-9 ]) (n + length done) (i + 1)
    trustAfter n = trust (foldl' (\r i -> stepRun 3 0 (if n > 0 && i `mod` jsRound (500 / i2d n) == 5 then rewrite 3 r else r)) (startRun 3) [0 .. 499 :: Int])
    share l q = let { ts = [ tally (times 4000 (stepRun l q) (startRun (s * 7))) | s <- [1 .. 4] ]; tot f = i2d (sum (map f ts)); v = [tot (\(p, _, _) -> p), tot (\(_, p, _) -> p), tot (\(_, _, p) -> p)] } in map (/ sumOf v) v
    a = share 0.5 0.25
    b = share 6 0.25
    c = share 2.4 0.25
    print' s = let { r = times 1500 (stepRun 2 0.3) (startRun s); (p, q, u) = tally r } in hash6 (Map.elems (knots r) ++ hist r ++ [i2d p, i2d q, i2d u])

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
hash6 :: [Double] -> Word32                   -- リストのハッシュ
hash6 = intHash . U.fromList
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
ribbon :: Float -> Float -> RGB -> [(Float, Float)] -> Picture   -- 太い帯（つぎ目が濃くならないように、となりの四角と辺を合わせる）
ribbon a wt c ps0 = case ps of { (_ : _ : _) -> Color (colA a c) (Pictures (zipWith (\(p, q) (r, s) -> Polygon [p, r, s, q]) es (drop 1 es))); _ -> Blank }
  where
    ps = thin ps0
    thin (p : q : r) | dist2 p q < 0.5 = thin (p : r)
                     | otherwise = p : thin (q : r)
    thin r = r
    dirs = zipWith (\(x1, y1) (x2, y2) -> let l = dist2 (x1, y1) (x2, y2) in ((x2 - x1) / l, (y2 - y1) / l)) ps (drop 1 ps)
    es = zipWith3 edge ps (take 1 dirs ++ dirs) (dirs ++ take 1 (reverse dirs))
    edge (x, y) (ax, ay) (bx, by) = let { mx = ax + bx; my = ay + by; l = max 0.3 (sqrt (mx * mx + my * my)); (nx, ny) = (negate my / l * wt / 2, mx / l * wt / 2) } in ((x + nx, y + ny), (x - nx, y - ny))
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
