-- ============================================
-- 03 どれだけ早く当てる ─ 人は左の部屋へ？ 右の部屋へ？ 早く戸を開けると、まちがえる。よく見てからだと、待たせる。
-- 1 歩ごとに、足は行き先の側へ確率 q で寄る。「右への歩数 − 左への歩数」が ±k になったら戸を開ける（逐次検定）。まちがいは 1 ÷（1 + (q ÷ (1 − q))^k）。
-- 同じ確かさなら、歩数を決めて待つより、平均でずっと早い。はっきり歩く人には早く、迷う人にはゆっくり決めるから。待つ損とまちがいの損で、ちょうどよい k が決まる。
-- ← → 決める差 k　↑↓ まちがいの損　Z X 歩きのはっきりさ q　B ちょうどよい k に　F 決まった歩数で待つやり方　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

lean0, loss0, paceS :: Double
lean0 = 0.65                                  -- ★ 足が行き先の側へ寄る確率 q
loss0 = 60                                    -- ★ まちがい 1 回の損（1 歩ぶん待つ損 = 1）
paceS = 0.13                                  -- 1 歩の時間（秒）

far :: Int                                    -- 戸までの歩数（そこで必ず決める）
far = 41

-- ---- ちょうどの計算（くじを使わない）
wrongP, waitN :: Int -> Double -> Double
wrongP k q = 1 / (1 + (q / (1 - q)) ^ k)                        -- 逐次：戸までの長さに限りがないときの、まちがいの割合
waitN k q = i2d k * (1 - 2 * wrongP k q) / (2 * q - 1)          -- そのときの平均の歩数

runDP :: Int -> Double -> Int -> (Double, Double)               -- 限りがあるとき：差の分布を 1 歩ずつ進める → (まちがい, 平均の歩数)。最後は多いほう、同じなら半々
runDP k q lim = go 1 (U.generate (2 * k + 1) (\i -> if i == k then 1 else 0)) 0 0 1
  where
    go :: Int -> U.Vector Double -> Double -> Double -> Double -> (Double, Double)
    go t p !err !n !left
      | t > lim = (err + sumOf [ if i < k then p U.! i else if i == k then p U.! i / 2 else 0 | i <- [1 .. 2 * k - 1] ], n)
      | otherwise = go (t + 1) (U.imap (\i v -> if i == 0 || i == 2 * k then 0 else v) r) (err + r U.! 0) (n + left) (left - (r U.! 0 + r U.! (2 * k)))
      where { at0 i = if i < 1 || i > 2 * k - 1 then 0 else p U.! i; r = U.generate (2 * k + 1) (\i -> at0 (i - 1) * q + at0 (i + 1) * (1 - q)) }

fixErr :: Int -> Double -> Double             -- 決めた n 歩を見て多いほう、のまちがい
fixErr n q = sumOf [ if 2 * i < n then v else if 2 * i == n then v / 2 else 0 | (i, v) <- ixs dist ]
  where dist = foldl' (\p _ -> forceD (zipWith (+) (map (* (1 - q)) p ++ [0]) (0 : map (* q) p))) [1] [1 .. n]

data Tab = Tab { seqs :: [(Double, Double)], fixs :: [(Int, Double)], sameAs :: [Int] }    -- k = 1〜12 の (まちがい, 歩数)、決めた歩数ごとのまちがい、同じ確かさに要る歩数

tabOf :: Double -> Tab
tabOf q = Tab s f [ maybe far fst (find ((<= e) . snd) f) | (e, _) <- s ]
  where { s = [ runDP k q far | k <- [1 .. 12] ]; f = [ (n, fixErr n q) | n <- [1, 3 .. far] ] }

bestK :: Tab -> Double -> Int                 -- 損がいちばん小さい k
bestK t l = argMin [ n + l * e | (e, n) <- seqs t ] + 1

data Man = Man { aim :: !Int, feet :: ![Int], total, steps, opened, atStep, endT :: !Int }     -- feet は新しい順（−1 左、1 右）、opened = 開けた戸（0 はまだ）

data World = World { lean, loss :: !Double, kNow :: !Int, fixed :: !Bool, seed :: !Int, tab :: !Tab, tick, clock :: !Double, man :: !Man, tally :: !(Map.Map (Bool, Int) (Int, Int, Int)), rng :: !Rng, held :: !Int, auto :: !Bool }

start03 :: World
start03 = fresh (World lean0 loss0 1 False 1 (tabOf lean0) 0 0 (Man 1 [] 0 0 0 0 0) Map.empty (rngOf 1) 0 True)

fresh, begin :: World -> World
fresh w = begin w { rng = rngOf (520 + seed w), tally = Map.empty }
begin w = let (u, g) = runRand rnd (rng w) in w { man = Man (if u < 0.5 then -1 else 1) [] 0 0 0 0 0, rng = g, tick = 0 }

sameK :: World -> Int                         -- 同じ確かさに必要な、決まった歩数
sameK w = at' (sameAs (tab w)) (kNow w - 1) far

main :: IO ()
main = runSketch (sketch "121-03 How early is early enough?" start03)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "early-enough" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0 = go w1 { tick = tick w1 + dt }
  where
    w1 | auto w0 = let { c = clock w0 + dt; i = floorI (c / 14) `mod` 4; b = bestK (tab w0) (loss w0) } in w0 { clock = c, kNow = at' [1, 9, b, b] i 1, fixed = i == 3 }
       | otherwise = w0
    go w | tick w < paceS = w
         | otherwise = go (one w { tick = tick w - paceS })
    one w
      | steps m < far && endT m == 0 =
          let ((f, open), g) = runRand (do
                u <- rnd
                let { f' = if u < lean w then aim m else negate (aim m); s = total m + f'; n = steps m + 1 }
                o <- if (if fixed w then n >= sameK w else abs s >= kNow w || n >= far) then (if s == 0 then (\v -> if v < 0.5 then -1 else 1) <$> rnd else pure (signum s)) else pure 0
                pure (f', o)) (rng w)
              m' = m { feet = f : feet m, total = total m + f, steps = steps m + 1, opened = open, atStep = if open /= 0 then steps m + 1 else 0, endT = if open /= 0 then 1 else 0 }
          in w { man = m', rng = g, tally = if open == 0 then tally w else Map.insertWith (\(a, b, c) (d, e, h) -> (a + d, b + e, c + h)) (fixed w, kNow w) (1, if open /= aim m then 1 else 0, steps m') (tally w) }
      | endT m > 8 = begin w
      | endT m > 0 = w { man = m { endT = endT m + 1 } }
      | otherwise = w
      where m = man w

setK :: Int -> World -> World
setK k0 w = let k = clampI k0 1 12 in if k == kNow w then w else begin w { kNow = k }

setLean :: Double -> World -> World
setLean q w = fresh w { lean = q, tab = tabOf q }

onMouse :: Env -> Event -> World -> World
onMouse env ev w = case knobEvent (knobs env) env ev (held w) of
  Grab i v -> slide i v w { held = i, auto = False }
  Slide i v -> slide i v w
  Drop -> w { held = 0 }
  NoKnob -> w
  where slide i v = case i of { 1 -> setK (jsRound v); 2 -> \q -> q { loss = v }; _ -> setLean v }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start03
  ArrR -> setK (kNow w + 1) m
  ArrL -> setK (kNow w - 1) m
  ArrU -> m { loss = min 300 (loss w * 1.25) }
  ArrD -> m { loss = max 5 (loss w / 1.25) }
  Ch 'z' -> setLean (max 0.55 (lean w - 0.02)) m
  Ch 'x' -> setLean (min 0.9 (lean w + 0.02)) m
  Ch 'b' -> setK (bestK (tab w) (loss w)) m
  Ch 'f' -> begin m { fixed = not (fixed w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  _ -> w
  where m = w { auto = False }

-- ---- 画面
hallBox, sideBox :: Env -> Box
hallBox env = (30, 84, (envW env - 60) * 0.55, envH env - 124)
sideBox env = let w = envW env - 60 in (48 + w * 0.55, 84, w * 0.45 - 18, envH env - 124)

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 22) (y + h * 0.45 + 212 + 42 * i) (w - 44) a b | (i, a, b) <- [(0, 1, 12), (1, 5, 300), (2, 0.55, 0.9)] ]
  where (x, y, w, h) = sideBox env

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "How early is early enough?" "LEFT RIGHT deciding gap k   UP DOWN cost of an error   Z X clearness q   B best k   F fixed waiting   N other people   A auto   R restart   S save"
  , hall env w, side env w, autoBadge env (auto w), drawSelfTest env ]

hall :: Env -> World -> Picture               -- 正面から見た廊下：奥の 2 つのふすまへ、人が歩いていく足あと
hall env st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (226, 219, 203) x y w h, boxA 255 kir x dy w h ]
      ++ [ polyA 255 (mixCol kir ink 0.12) [(cx + i * w * 0.075, dy), (cx + i * w * 0.075 + 2, dy), (cx + i * w * 0.17 + 4, y + h), (cx + i * w * 0.17, y + h)] | i <- [-7 .. 7] ]
      ++ concatMap door [-1, 1]
      ++ [ ell 235 (if f < 0 then aoi else koke) (cx + off * w * 0.504 * z + (if odd i then 12 else -12) * z) yy (15 * z) (26 * z) | (i, (f, off)) <- ixs (zip fs offs), let (z, yy) = place (i2f i) ]
      ++ [ personSide (cx + offN * w * 0.5 * zN) yN (h * 0.42 * zN + 14) aoi 2 (if endT m > 0 then Nothing else Just ((i2d (steps m) + u) * 1.6)) ])
  , robotSide cx (dy + 34) (h * 0.19) (opened m) (if opened m /= 0 then 1 else 0.4), say "left room" (cx - w * 0.25) (dy + 24) ink 14 C, say "right room" (cx + w * 0.25) (dy + 24) ink 14 C
  , say ("steps to the left " ++ show (length (filter (< 0) fs))) (x + 26) (y + h * 0.6) ink 14 L, say ("steps to the right " ++ show (length (filter (> 0) fs))) (x + w - 26) (y + h * 0.6) ink 14 R ]
  ++ [ sayTag env ((if good then "Correct! " else "Wrong room... ") ++ "opened at step " ++ show (atStep m)) cx (dy + 34 - h * 0.185) (if good then okc else badc) panelc | opened m /= 0, let good = opened m == aim m ]
  ++ [ roundA 235 panelc 4 (bx - 10) (by - 26) 220 66, say (if fixed st then "waited " ++ show (steps m) ++ " / " ++ show (sameK st) ++ " steps" else "gap now " ++ show (total m) ++ " (opens at +-" ++ show (kNow st) ++ ")") bx (by - 6) ink 14 L, capSeg 255 5 linec bx (by + 16) (bx + bw) (by + 16)
     , if fixed st then capSeg 255 5 kaki bx (by + 16) (bx + bw * d2f (clampv (i2d (steps m) / i2d (sameK st)) 0 1)) (by + 16) else capSeg 255 5 kaki (bx + bw / 2) (by + 16) (bx + bw / 2 + d2f (clampv (i2d (total m) / i2d (kNow st)) (-1) 1) * bw / 2) (by + 16) ])
  where
    (x, y, w, h) = hallBox env
    m = man st
    fs = reverse (feet m)
    cx = x + w / 2
    dy = y + h * 0.3
    fw = w * 0.36
    slide = if opened m /= 0 then min 1 (i2f (endT m - 1) / 5) else 0
    u = if endT m > 0 then 0 else clampv (tick st / paceS) 0 1
    place i = let { t = i / i2f far; z = 1 / (1 + 3.4 * t) } in (z, dy + 26 + (y + h - 66 - dy) * ((z - 1 / 4.4) / (1 - 1 / 4.4))) :: (Float, Float)
    offs = drop 1 (scanl (\o f -> o * 0.94 + i2f f * 0.085) 0 fs)
    offN = foldl' (\_ o -> o) 0 offs
    (zN, yN) = place (i2f (steps m) + d2f u - (if steps m > 0 then 1 else 0))
    (bx, by, bw) = (x + 24, y + h - 58, 200)
    door s = let { dx = cx + i2f s * w * 0.25; o = if opened m == s then slide else 0; dh = dy - y - 28 } in
      [ boxA 255 (if o > 0 then (255, 224, 168) else ink) (dx - fw / 2) (y + 26) fw (dy - y - 26), boxA 255 ink (dx - fw / 2 - 6) (y + 20) (fw + 12) 8 ]
      ++ [ clipBox (dx - fw / 2) (y + 28) fw dh 0 (
             [ boxA 255 panelc (px + 2) (y + 28) (fw / 2 - 4) dh ]
             ++ [ ell 70 (if s < 0 then aoi else koke) (px + fw * (0.1 + 0.1 * i2f r)) (dy - 6) (fw * 0.3) (fw * (0.2 + 0.07 * i2f ((r + q) `mod` 3))) | r <- [0 .. 3 :: Int] ]
             ++ [ frameR 2 ink 0 (px + 2) (y + 28) (fw / 2 - 4) (dh - 2), dotA 255 ink (px + (if q == 1 then 14 else fw / 2 - 14)) (y + 28 + (dy - y) * 0.45) 9 ])
         | q <- [0, 1 :: Int], let px = dx - fw / 2 + (if q == 1 then fw / 2 + o * 0.46 * fw else -o * 0.46 * fw) ]

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "Early or correct (exact calculation)", plotAxes g "mean steps before the door opens" "error rate" [0, 10, 20, 30, 40] [0, 0.2, 0.4]
  , drawCurve g dimc 2.5 [ (i2d n, e) | (n, e) <- fixs t, n <= 39 ], drawCurve g kaki 3 [ (n, e) | (e, n) <- rs ] ]
  ++ [ dotA 255 kaki (gX g n) (gY g e) 7 | (e, n) <- rs ]
  ++ [ ringAt 255 1.5 (if f then dimc else kakid) (gX g (i2d s / i2d n)) (gY g (i2d bad / i2d n)) 16 | ((f, _), (n, bad, s)) <- Map.toList (tally st), n >= 4 ]
  ++ [ dotA 255 ink (gX g curN) (gY g curE) 13, legend (gx g + gw g - 226) (gy g + 18) [(kaki, "open when the gap is k"), (dimc, "wait a fixed number")]
     , plotAxes g2 "deciding gap k" "cost = steps waited + cost of an error x rate" [1, 3, 5, 7, 9, 11] [] ]
  ++ concat [ [ boxA 255 (if i == kNow st then aoi else pala) l (yb - hn) (bw - 6) hn, boxA 255 (if i == kNow st then kaki else palk) l (yb - hn - he) (bw - 6) he ] ++ [ triA 255 ink (l + bw / 2 - 9) (yb - hn - he - 14) (l + bw / 2 + 3) (yb - hn - he - 14) (l + bw / 2 - 3) (yb - hn - he - 4) | i == b ]
            | (i, (e, n)) <- zip [1 ..] rs, let { l = gx g2 + i2f (i - 1) * bw + 3; hn = d2f (n / gy1 g2) * gh g2; he = d2f (loss st * e / gy1 g2) * gh g2 } ]
  ++ [ legend (gx g2) (yb + 30) [(aoi, "waiting")], legend (gx g2 + 100) (yb + 30) [(kaki, "errors")] ]
  ++ [ drawKnob kn (held st == i) v nm s | (i, (kn, (v, nm, s))) <- zip [1 ..] (zip (knobs env) [ (i2d (kNow st), "Deciding gap k (triangle = smallest cost, " ++ show b ++ ")", show (kNow st)), (loss st, "Cost of one error (one step of waiting = 1)", fmtN (loss st) 0), (lean st, "Chance q that a foot leans to the goal", fmtN (lean st) 2) ]) ]
  ++ [ sayFit ("Now: mean " ++ fmtN curN 1 ++ " steps, errors " ++ fmtN (curE * 100) 1 ++ " %" ++ maybe "" (\(n, bad, _) -> "  (seen: " ++ show bad ++ " in " ++ show n ++ " people)") (Map.lookup (fixed st, kNow st) (tally st))) (x + 20) (y + h * 0.45 + 324) ink 14 L (w - 40) | y + h * 0.45 + 320 < y + h ])
  where
    (x, y, w, h) = sideBox env
    t = tab st
    rs = seqs t
    b = bestK t (loss st)
    g = G (x + 50) (y + 56) (w - 72) (h * 0.27) 0 42 0 0.45
    g2 = G (x + 50) (y + 134 + h * 0.27) (w - 72) (h * 0.18) 0.5 12.5 0 (maxOf [ n + loss st * e | (e, n) <- rs ] * 1.1)
    yb = gy g2 + gh g2
    bw = gw g2 / 12
    nf = sameK st
    (curE, curN) = if fixed st then (fromMaybe 0 (lookup nf (fixs t)), i2d nf) else at' rs (kNow st - 1) (0, 0)

-- ---------- やってみよう ----------
-- 1. k = 1 だと、何歩で開く？ まちがいは？ k = 9 では？
-- 2. まちがいの損を 5 と 300 にして、三角の印がどう動くかを見よう
-- 3. X で q を 0.9 にすると、印の k は大きくなる？ 小さくなる？
-- 4. 「待たせる損」と「まちがいの損」は、だれが決めるとよい？ 自動ドア、病院の案内、エレベーターで考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 歩ずつ進めた計算が、まちがいと平均歩数の式に合う（限りなし）", and [ near e (wrongP k q) 1e-9 && near n (waitN k q) 1e-6 | (q, k, (e, n)) <- long ])
  , ("まちがいは、逐次検定の上限（証拠の比から決まる）をこえない", and [ e <= (1 - e) / (q / (1 - q)) ^ k + 1e-9 | (q, k, (e, _)) <- long ])
  , ("k を大きくすると、まちがいはへり、待つ歩数はふえる", and [ e2 < e1 && n2 > n1 | ((e1, n1), (e2, n2)) <- zip (take 8 (seqs t)) (drop 1 (seqs t)) ])
  , ("同じ確かさなら、逐次のほうが平均で早い（k = 2〜5 で 1.4 倍より）", and [ i2d (at' (sameAs t) (k - 1) 0) >= snd (at' (seqs t) (k - 1) (0, 1e9)) * 1.4 | k <- [2 .. 5] ])
  , ("4000 人を歩かせた割合と平均が、計算に合う", near (i2d bad / 4000) (wrongP 3 0.65) 0.025 && near (i2d n / 4000) (waitN 3 0.65) 0.35)
  , ("まちがいの損が大きいほど、ちょうどよい k は大きい", bestK t 10 < bestK t 60 && bestK t 60 <= bestK t 300)
  , ("決まった歩数のまちがいも、多いほど小さい", let es = [ fixErr v 0.65 | v <- [1, 3, 5, 11, 21] ] in and (zipWith (>) es (drop 1 es))) ]
  where
    long = [ (q, k, runDP k q 3000) | q <- [0.6, 0.65, 0.8], k <- [1 .. 6] ]
    t = tabOf 0.65
    (bad, n) = withSeed 8 (foldM (\(!b, !c) _ -> (\(e, s) -> (b + e, c + s)) <$> walk 0 0) (0, 0) [1 .. 4000 :: Int]) :: (Int, Int)
    walk s c = if abs s >= (3 :: Int) then pure (if s < 0 then 1 else 0, c) else rnd >>= \u -> let { !s' = if u < 0.65 then s + 1 else s - 1; !c' = c + 1 } in walk s' c'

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
