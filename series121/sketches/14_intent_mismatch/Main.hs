-- ============================================
-- 14 食い違いに気づく ─ ロボットは「ざぶとんは、まん中に丸く」と思っている。人は、いつのまにか「少し窓の方へ寄せて」並べはじめた。1 枚のずれは、手のゆらぎかもしれない。
-- ずれの証拠を足しためる：S ← max(0, S + 証拠)。証拠 = 対数（寄せた計画での出やすさ ÷ 思っていた計画での出やすさ）。S が h をこえたら、止まって聞く（累積和の検出）。
-- h を下げると早く気づくが、食い違っていないのに聞くことが増える。まちがって聞くまでの平均の枚数は、かならず e の h 乗より長い。
-- ← → 聞く境目 h　↑↓ 寄せる幅 δ　スペース 今すぐ人の計画を変える　C 1 枚ごとに決めるやり方　N 別の人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

line0, shift0, wob, pace, midX, midY, rad, roomW, roomH :: Double
line0 = 3.5                                   -- ★ 聞く境目 h、寄せる幅 δ（m）
shift0 = 0.5
wob = 0.45                                    -- ★ 手のゆらぎ σ（m）、1 枚の時間（秒）
pace = 0.75
midX = 4.6                                    -- 輪のまん中と半径（m）、部屋の広さ
midY = 3.1
rad = 1.75
roomW = 9
roomH = 6.2

ringN :: Int
ringN = 12

-- ---- 証拠と、累積和。x = 窓の方へのずれ（m）。いまの考え（0 か δ）と、もう一方の計画とをくらべる
proof :: Double -> Double -> Double -> Double
proof x from to = ((x - from) * (x - from) - (x - to) * (x - to)) / (2 * wob * wob)

pile :: Double -> Double -> Double
pile s z = max 0 (s + z)

oneCut :: Double -> Double                    -- 1 枚ごとに決めるやり方：まちがって聞く間隔が run 枚になる境目（m）
oneCut run = normInv (1 - 1 / run) * wob

oneLate :: Double -> Double -> Double         -- 1 枚ごとに決めるやり方で、気づくまでの平均の枚数
oneLate d run = 1 / (1 - normCdf ((oneCut run - d) / wob))

arl :: Double -> Double -> Bool -> Double     -- S が h をこえるまでの平均の枚数。S を 40 の段に分けた連立方程式（証拠は正規分布：平均 ±K、分散 2K、K = δ² ÷ 2σ²）
arl h d changed = at' (solveLin [ [ (if i == j then 1 else 0) - (up (j - i) - (if j > 0 then up (j - i - 1) else 0)) | j <- [0 .. m - 1] ] | i <- [0 .. m - 1] ] (replicate m 1)) 0 0
  where
    m = 40
    k = d * d / (2 * wob * wob)
    mu = if changed then k else -k
    w = 2 * h / (2 * i2d m - 1)
    tab = U.generate (2 * m) (\q -> normCdf (((i2d (q - m) + 0.5) * w - mu) / sqrt (2 * k)))
    up q = tab U.! (q + m)

data Row = Row { rH, rRun, rLate, rOne :: !Double }             -- 境目、まちがって聞くまで、気づくまで、1 枚ごとの気づくまで

rowOf :: Double -> Double -> Row
rowOf d h = let run = arl h d False in Row h run (arl h d True) (oneLate d run)

data Mark = Mark { mS :: !Double, mReal, mThink :: !Int, mAsk, mTurn :: !Bool }

data Crew = Crew { idx, nPut, realP, think, next, since, rightN, wrongN :: !Int, pileS, asking :: !Double, okA :: !Bool, puts :: ![(Double, Double, Double)], logs :: ![Mark], late :: ![Double], rng :: !Rng }     -- puts（角度、ずれ x、y）と logs は新しい順。since = 計画が変わってからの枚数

data World = World { lineH, shiftD :: !Double, single :: !Bool, seed :: !Int, crew :: !Crew, tick, clock :: !Double, now :: Row, table :: [Row], held :: !Int, auto :: !Bool }

start14 :: World
start14 = begin (curve (World line0 shift0 False 1 (newCrew 1) 0 0 (Row 0 0 0 0) [] 0 True))

newCrew :: Int -> Crew
newCrew s = let (n, r) = runRand (rndInt 6) (rngOf (1400 + s)) in Crew 0 0 0 0 (9 + n) (-1) 0 0 0 0 False [] [] [] r

begin, curve, renow, clearC, put :: World -> World
begin w = w { crew = newCrew (seed w), tick = 0 }
curve w = renow w { table = map (rowOf (shiftD w)) [0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 5, 6] }
renow w = w { now = rowOf (shiftD w) (lineH w) }
clearC w = w { crew = (crew w) { pileS = 0, rightN = 0, wrongN = 0, late = [] } }

turnPlan :: Crew -> Crew                      -- 人が計画を変える
turnPlan c = c { realP = r, next = nPut c + 20 + n, rng = g, since = if r /= think c then 0 else -1, logs = case logs c of { (m : ms) -> m { mTurn = True } : ms; _ -> [] } }
  where { r = 1 - realP c; (n, g) = runRand (rndInt 14) (rng c) }

put w = w { crew = c2 }                       -- 1 枚おく
  where
    c = let q = crew w in if nPut q == next q then turnPlan q else q
    d = shiftD w
    ((x, y), g) = runRand (do { a <- randn; b <- randn; pure (a * wob + i2d (realP c) * d, b * wob * 0.35) }) (rng c)
    from = i2d (think c) * d
    s | single w = max 0 ((if think c == 0 then 1 else -1) * (x - from))
      | otherwise = pile (pileS c) (proof x from (i2d (1 - think c) * d))
    cut = if single w then oneCut (rRun (now w)) else lineH w
    over = s >= cut
    sn = if since c >= 0 then since c + 1 else since c
    c1 = c { rng = g, pileS = s, since = sn, puts = take ringN ((2 * pi * i2d (idx c) / i2d ringN - pi / 2, x, y) : puts c), logs = take 90 (Mark (s / cut) (realP c) (think c) over False : logs c), idx = (idx c + 1) `mod` ringN, nPut = nPut c + 1 }
    c2 | not over = c1
       | realP c /= think c = c1 { asking = 2.6, okA = True, rightN = rightN c + 1, late = [ i2d sn | sn >= 0 ] ++ late c }
       | otherwise = c1 { asking = 2.6, okA = False, wrongN = wrongN c + 1 }

main :: IO ()
main = runSketch (sketch "121-14 Noticing a mismatch" start14)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "intent-mismatch" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0
  | asking c > 0 = let a = asking c - dt in w { crew = if a <= 0 then c { asking = 0, think = realP c, pileS = 0, since = -1 } else c { asking = a } }
  | tick w + dt > pace = put w { tick = 0 }
  | otherwise = w { tick = tick w + dt }
  where
    c = crew w
    w | auto w0 = let { t = clock w0 + dt; q = floorI (t / 22) `mod` 4; l = at' [3.5, 1, 6, 3.5] q 3.5; w1 = w0 { clock = t } } in if lineH w1 /= l || single w1 /= (q == 3) then renow (clearC w1 { lineH = l, single = q == 3 }) else w1
      | otherwise = w0

slide :: Int -> Double -> World -> World
slide i v w = clearC (if i == 1 then renow w { lineH = clampv v 0.5 7 } else curve w { shiftD = clampv v 0.2 1.2 })

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent (knobs env) env ev (held w) of
  Grab i v -> slide i v w { held = i, auto = False }
  Slide i v -> slide i v w
  Drop -> w { held = 0 }
  NoKnob -> w

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  ArrR -> slide 1 (lineH w + 0.25) m
  ArrL -> slide 1 (lineH w - 0.25) m
  ArrU -> slide 2 (shiftD w + 0.05) m
  ArrD -> slide 2 (shiftD w - 0.05) m
  Spc -> if asking (crew w) <= 0 then m { crew = turnPlan (crew w) } else m
  Ch 'c' -> clearC m { single = not (single w) }
  Ch 'n' -> begin m { seed = seed w + 1 }
  _ -> w
  where m = w { auto = False }

-- ---- 画面
sideBox :: Env -> Box
sideBox env = let w = envW env - 60 in (48 + w * 0.58, 84, w * 0.42 - 18, envH env - 124)

knobs :: Env -> [Knob]
knobs env = [Knob (x + 22) y2 (w - 44) 0.5 7, Knob (x + 22) (y2 + 44) (w - 44) 0.2 1.2]
  where { (x, y, w, h) = sideBox env; y2 = y + 166 + h * 0.3 }

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Noticing a mismatch" "LEFT RIGHT line h   UP DOWN shift d   SPACE person changes the plan   C decide one by one   N another person   A auto   R restart   S save"
  , hall env (30, 84, lw, h * 0.68) w, pilePlot (30, 100 + h * 0.68, lw, h * 0.32 - 16) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where { lw = (envW env - 60) * 0.58; h = envH env - 124 }

cushion :: Float -> Float -> Float -> Double -> RGB -> Float -> Picture      -- ざぶとん（うすいときは影だけ）
cushion x y s a c al = turnAt x y a (roundA al c (s * 0.2) (-s / 2) (-s / 2) s s : (if al > 200 then [ roundA 255 (mixCol c panelc 0.35) (s * 0.14) (-s * 0.34) (-s * 0.34) (s * 0.68) (s * 0.68), dotA 255 karashi 0 0 (s * 0.12) ] else []))

hall :: Env -> Box -> World -> Picture
hall env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", tatami v roomW roomH, inRoom v roomW roomH (
      [ boxA 255 panelc (mX v (roomW - 0.35)) (mY v 0) (0.35 * k) (d2f roomH * k) ] ++ [ boxA 255 ink (mX v (roomW - 0.35)) (mY v (i * 0.75)) (0.35 * k) 3 | i <- [0 .. 8] ]
      ++ [ polyA 60 (255, 250, 228) [ (mX v a, mY v b) | (a, b) <- [(8.6, 0.4), (8.6, 5.6), (5.2, 6.2), (5.2, 1)] ] ]
      ++ [ cushion (mX v (midX + off + rad * cos a)) (mY v (midY + rad * sin a)) (0.62 * k) a kage 62 | i <- [0 .. ringN - 1], let a = 2 * pi * i2d i / i2d ringN - pi / 2 ])
  , say "window" (mX v (roomW - 0.45)) (mY v 0.5) ink 14 R, arrowTo (mX v midX) (mY v midY) (mX v (midX + shiftD st)) (mY v midY) dimc 2 9, say "shift d" (mX v midX - 8) (mY v midY + 5) dimc 14 R ]
  ++ [ cushion (mX v (midX + a1 + rad * cos a)) (mY v (midY + b1 + rad * sin a)) (0.6 * k) a (if i >= ringN - 3 then mixCol aoi panelc 0.35 else aoi) 255 | (i, (a, a1, b1)) <- reverse (ixs (puts c)) ]
  ++ [ personTop hx hy (t + pi) k aoi (if stop then Nothing else Just (i2d (nPut c) * 3 + u * 3)), robotTop rx ry (atan2 (f2d (mY v midY - ry)) (f2d (mX v midX - rx))) (k * 1.15) (if stop then 1 else 0.5) ]
  ++ [ sayTag env (if think c > 0 then "Back to the centre?" else "Move toward the window?") (rx + 60) (ry - 0.4 * k) kakid palk | stop ]
  ++ [ sayTag env (if okA c then "Yes, let's do that" else "No, leave it as it is") hx (hy - 0.35 * k) (if okA c then okc else badc) panelc | stop, asking c < 1.7 ]
  ++ [ say "shadow = where the robot expects them" (mX v 0.2) (mY v 0.42) ink 14 L ])
  where
    c = crew st
    v = fitView (x + 10, y + 10, w - 20, h - 20) roomW roomH
    k = vk v
    off = i2d (think c) * shiftD st
    stop = asking c > 0
    u = if stop then 0 else tick st / pace
    t = 2 * pi * (i2d (idx c) - 0.6 + u * 0.6) / i2d ringN - pi / 2
    (hx, hy) = (mX v (midX + i2d (realP c) * shiftD st + (rad + 0.85) * cos t), mY v (midY + (rad + 0.85) * sin t))
    (rx, ry) = (mX v 1.0, mY v 5.2)

pilePlot :: Box -> World -> Picture
pilePlot (x, y, w, h) st = Pictures (
  [ sheet x y w h (if single st then "Shift of one" else "Piled evidence S"), roundA 255 (246, 244, 237) 3 x0 y0 ww hh ]
  ++ [ boxA 255 palk (px i) y0 (bw + 0.5) hh | (i, m) <- ms, mReal m /= mThink m ]
  ++ concat [ boxA 255 (if mAsk m then kaki else aoi) (px i + 1) (yy (mS m)) (bw - 2) (y0 + hh - yy (mS m)) : [ triA 255 ink (px i + bw - 5) y0 (px i + bw + 5) y0 (px i + bw) (y0 + 9) | mTurn m ] | (i, m) <- ms ]
  ++ [ dashSeg 255 2 kakid x0 (yy 1) (x0 + ww) (yy 1), say "ask here" (x0 + ww - 4) (yy 1 - 6) kakid 14 R, triA 255 dimc (x + 200) (y + 15) (x + 210) (y + 15) (x + 205) (y + 24), sayFit "plan changed    orange ground = mismatch" (x + 216) (y + 25) dimc 14 L (w - 232) ])
  where { ms = ixs (reverse (logs (crew st))); (x0, y0, ww, hh) = (x + 20, y + 42, w - 40, h - 62); bw = ww / 90; px i = x0 + i2f i * bw; yy s = y0 + hh - d2f (min 1.12 s) * hh * 0.86 }

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "Noticing early, and asking by mistake", plotAxes g "" "cushions until noticed (up), until a false ask (across)" [] [0, i2d (jsRound (gy1 g / 2)), i2d (jsRound (gy1 g))] ]
  ++ [ say s (gX g e) (gy g + gh g + 17) dimc 14 C | (e, s) <- zip [1 ..] ["10", "100", "1000", "10000"] ]
  ++ [ clipBox (gx g) (gy g) (gw g) (gh g) 3 [ drawCurve g dimc 2.5 [ (lg r, rOne r) | r <- table st ], drawCurve g kaki 3.5 [ (lg r, rLate r) | r <- table st ] ], dotA 255 ink (gX g (lg n)) (gY g lt) 13
     , legend (gx g) (gy g + gh g + 38) [(kaki, "pile up, then decide"), (dimc, "decide one by one")] ]
  ++ [ drawKnob k (held st == i) v nm s | (i, k, (v, nm, s)) <- zip3 [1 ..] (knobs env) [(lineH st, "line h for asking", fmtN (lineH st) 1), (shiftD st, "shift d (m); the hand wobbles by " ++ fmtN wob 2 ++ " m", fmtN (shiftD st) 2)] ]
  ++ [ sayFit s (x + 20) (y3 + d) c' 14 L (w - 36) | (d, s, c') <-
        [ (0, "computed: false ask after " ++ fmtN (rRun n) 0 ++ ", noticed after " ++ fmtN lt 1, ink), (22, "e to the power h = " ++ fmtN (exp (lineH st)) 0 ++ " (false asks are rarer)", dimc)
        , (54, "so far: asked rightly " ++ show (rightN c) ++ ", asked by mistake " ++ show (wrongN c), ink), (76, "mean cushions until noticed: " ++ (if null (late c) then "-" else fmtN (meanOf (late c)) 1), ink)
        , (108, if single st then "C decide one by one: on (same time between false asks)" else "C decide one by one: off", if single st then kakid else dimc) ] ])
  where
    (x, y, w, h) = sideBox env
    c = crew st
    n = now st
    lt = if single st then rOne n else rLate n
    lg = logBase 10 . rRun
    g = G (x + 48) (y + 60) (w - 70) (h * 0.3) 0.6 4 0 (max 8 (min 40 (maxOf (map rLate (drop 9 (table st))) * 1.15)))
    y3 = y + 252 + h * 0.3

-- ---------- やってみよう ----------
-- 1. h を 1 にすると、ロボットはどれくらい聞いてくる？ h = 6 では？
-- 2. スペースで計画を変えて、何枚で気づくかを数えよう。δ を 0.3 にすると？
-- 3. C で 1 枚ごとに決めるやり方にして、同じ「まちがって聞く間隔」でくらべよう
-- 4. 人どうしの作業では、食い違いにどう気づく？ 「あれ？」と言いやすい場を作るには？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("S は、「どこから変わったとしたら」の証拠の合計の、いちばん大きい値", and rec')
  , ("証拠は、2 つの計画の出やすさの比の対数", near (proof 0.3 0 0.5) ((0.09 - 0.04) / (2 * wob * wob)) 1e-9 && near (proof 0.25 0 0.5) 0 1e-9 && near (proof 0.4 0.5 0) (negate (proof 0.4 0 0.5)) 1e-9)
  , ("まちがって聞くまでの枚数が、計算とくじで合う（1 割 5 分の幅）", near (r0 / arl 2.5 0.5 False) 1 0.15)
  , ("気づくまでの枚数も合う", near (r1' / arl 2.5 0.5 True) 1 0.08)
  , ("まちがって聞く間隔は、e の h 乗より長い", and [ arl h d False > exp h | h <- [1, 2, 3, 4.5], d <- [0.3, 0.5, 0.9] ])
  , ("h を上げると、まちがいはへり、気づくのはおそくなる", let ts = [ (arl h 0.5 False, arl h 0.5 True) | h <- [1 .. 5] ] in and (zipWith (\(a, b) (c, d) -> c > a && d > b) ts (drop 1 ts)))
  , ("同じ間隔なら、ためるほうが、1 枚ごとより早く気づく（δ = 0.5 m）", arl 3.5 0.5 True < oneLate 0.5 (arl 3.5 0.5 False) * 0.7)
  , ("寄せる幅が 0 なら、証拠はいつも 0", near (proof 1.3 0 0) 0 1e-9) ]
  where
    (rec', r0, r1') = withSeed 141 ((,,) <$> replicateR 60 once <*> run False 500 <*> run True 1500)
    once = do
      z <- replicateR 25 (rndRange (-1.5) 1.2)
      pure (and [ near s (foldl' max 0 [ sumOf (drop k (take i z)) | k <- [0 .. i - 1] ]) 1e-9 | (i, s) <- zip [1 ..] (drop 1 (scanl pile 0 z)) ])
    run ch n = fmap ((/ i2d n) . i2d . sum) (replicateR n (walk ch 0 0)) :: Rand Double
    walk :: Bool -> Double -> Int -> Rand Int
    walk ch s k | s < 2.5 && k < 4000 = do { x <- randn; let { !s2 = pile s (proof (x * wob + (if ch then 0.5 else 0)) 0 0.5) }; walk ch s2 (k + 1) }
                | otherwise = pure k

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
forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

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
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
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
-- ---- 直線や曲線のあてはめ（最小二乗法）
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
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
-- ---- 部屋を上から見る：(vx, vy) = 部屋の原点が画面のどこか、vk = 1 m が何ピクセルか
data Vw = Vw { vx, vy, vk :: !Float }

mX, mY :: Vw -> Double -> Float               -- 部屋（m）→ 画面
mX v x = vx v + d2f x * vk v
mY v y = vy v + d2f y * vk v

unXY :: Vw -> (Float, Float) -> (Double, Double)      -- 画面 → 部屋（m）
unXY v (sx, sy) = (f2d ((sx - vx v) / vk v), f2d ((sy - vy v) / vk v))

fitView :: Box -> Double -> Double -> Vw      -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = Vw (x + (w - d2f wm * k) / 2) (y + (h - d2f hm * k) / 2) k
  where k = min (w / d2f wm) (h / d2f hm)

inRoom :: Vw -> Double -> Double -> [Picture] -> Picture      -- 部屋の中だけに描く
inRoom v wm hm = clipBox (mX v 0) (mY v 0) (d2f wm * vk v) (d2f hm * vk v) 4

tatami :: Vw -> Double -> Double -> Picture   -- たたみの部屋（1 枚は 2 × 1 m）と、床に落ちる障子ごしの光
tatami v wm hm = keepPic (show ("tatami", vx v, vy v, vk v, wm, hm)) (inRoom v wm hm (
  boxA 255 (214, 214, 186) (mX v 0) (mY v 0) (d2f wm * k) (d2f hm * k)
  : concat [ [ if even (i + j) then boxA 13 (120, 128, 90) x y (2 * k) k else boxA 41 (255, 255, 240) x y (2 * k) k, boxA 107 (70, 84, 84) x y (2 * k) (0.045 * k), boxA 107 (70, 84, 84) x (y + 0.955 * k) (2 * k) (0.045 * k) ]
           | j <- [0 .. ceiling hm - 1 :: Int], i <- [-1 .. ceiling (wm / 2) :: Int], let { x = mX v (i2d (i * 2 + j `mod` 2)); y = mY v (i2d j) } ]
  ++ [ Color (colA 46 (255, 250, 232)) (Polygon [ (mX v (wm * (a + 0.13 * i2d i) + (i2d j + b) * hm * 0.1), mY v (hm * (c + 0.2 * i2d j))) | (a, b, c) <- [(0.12, 0, 0.08), (0.235, 0, 0.08), (0.235, 0.9, 0.26), (0.12, 0.9, 0.26)] ])
     | i <- [0 .. 3 :: Int], j <- [0 .. 2 :: Int] ]))
  where k = vk v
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
