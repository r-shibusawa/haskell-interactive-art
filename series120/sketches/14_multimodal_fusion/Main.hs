-- ============================================
-- 14 合わせ技 ─ 「あの青いの」と言いながら、指さして、ちらっと見る。指・ことば・目を、確率でかけ合わせると、1 つずつより、ずっと当たる。
-- 机の上の 9 つの物から、どれのことかを当てる。物ごとに、指の角度・目の角度・聞こえた色のありそうさをかけ、合計が 1 になるようにする。割れたり、食い違ったりしたら、聞き返す。
-- 落とし穴：体がゆれると、指も目も同じ方へずれる（相関 ρ）。それを別々の証拠としてかけると、同じ証拠を 2 度数えて、自信だけが大きくなる。ずれも割合も、この教材で決めた模型。
-- 1〜3 指・目・ことばを切る　← → ずれの大きさ　↑↓ 指と目の相関 ρ　M 相関を計算に入れる　C わざと食い違わせる　N もう 1 度　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

tints :: [(String, RGB)]                      -- 青いの、ばら色の、黄色いの
tints = [("blue", (96, 134, 190)), ("rose", (214, 96, 100)), ("yellow", (246, 200, 108))]

cueNames :: [String]                          -- 指、目、ことば
cueNames = ["finger", "eyes", "word"]

nThing :: Int                                 -- 物の数
nThing = 9

eyeS, hearS, askS, clashS :: Double
eyeS = 1.4                                    -- ★ 目のずれ（指の何倍か）
hearS = 0.88                                  -- ★ 色が正しく聞こえる割合
askS = 0.55                                   -- ★ 聞き返す境目（確率）
clashS = 0.3                                  -- ★ 聞き返す境目（合いぐあい）

data Item = Item { deg, far :: !Double, tint, kind :: !Int }    -- 向き（度）、遠さ（0〜1）、色、形

-- ---- 計算
items :: [Item]                               -- 机の上の 9 つの物
items = withSeed (5 * 23 + 14) (do
  a <- mapM (\i -> do { d <- rndRange (-3) 3; f <- if odd i then rndRange 0.88 1 else rndRange 0.6 0.74; k <- rndInt 4; pure (Item (-52 + i2d i * 13 + d) f (i `mod` 3) k) }) [0 .. nThing - 1]
  ts <- foldM (\t i -> fmap (\j -> let { p = at' t i 0; q = at' t j 0 } in modifyAt i (const q) (modifyAt j (const p) t)) (rndInt (i + 1))) (map tint a) [nThing - 1, nThing - 2 .. 1]
  pure (zipWith (\o t -> o { tint = t }) a ts))

itemAt :: Int -> Item
itemAt k = at' items k (Item 0 0.8 0 0)

data Cue = Cue { hand, eye :: !Double, word :: !Int }

sense :: Int -> Double -> Double -> Int -> Rand Cue   -- 1 回の合図：指と目の角度（ずれの相関 ρ）と、聞こえた色。eyeAt = 目が見ている物
sense k err rho eyeAt = do
  z <- randn
  e <- randn
  u <- rnd
  let t = tint (itemAt k)
  pure (Cue (deg (itemAt k) + err * z) (deg (itemAt eyeAt) + eyeS * err * (rho * z + sqrt (1 - rho * rho) * e)) (if u < hearS then t else (t + (if u < hearS + (1 - hearS) / 2 then 1 else 2)) `mod` 3))

toProb :: [Double] -> [Double]                -- 対数のありそうさ → 合計 1 の確率
toProb e = let { m = maxOf e; p = map (\v -> exp (v - m)) e; !t = sum p } in map (/ t) p

logOf :: Cue -> Double -> Int -> Item -> Double       -- 1 つの証拠（0 指、1 目、2 ことば）から見た、物 o のありそうさ（対数）
logOf c err j o = case j of
  0 -> let a = (hand c - deg o) / err in negate (a * a) / 2
  1 -> let b = (eye c - deg o) / (eyeS * err) in negate (b * b) / 2
  _ -> log (if tint o == word c then hearS else (1 - hearS) / 2)

fuse :: Cue -> Double -> [Bool] -> Double -> [Double]           -- かけ合わせる。rho = 計算に入れる相関（0 なら、別々の証拠としてかける）
fuse c err on rho = toProb [ body o + (if w then logOf c err 2 o else 0) | o <- items ]
  where
    (h, e, w) = case on of { [a, b, d] -> (a, b, d); _ -> (True, True, True) }
    body o | h && e && rho > 0 = let { a = (hand c - deg o) / err; b = (eye c - deg o) / (eyeS * err) } in negate (a * a - 2 * rho * a * b + b * b) / (2 * (1 - rho * rho))
           | otherwise = (if h then logOf c err 0 o else 0) + (if e then logOf c err 1 o else 0)

agree :: [Double] -> [Double] -> Double       -- 2 つの確率の合いぐあい（1 = 同じ、0 = 重ならない）
agree p q = sum (zipWith (\a b -> sqrt (a * b)) p q)

singles :: Cue -> Double -> [[Double]]
singles c err = [ toProb (map (logOf c err j) items) | j <- [0, 1, 2] ]

data Judge = Judge { post :: ![Double], one :: ![[Double]], best :: !Int, worst :: !Double, back :: !Bool }   -- 合わせた確率、1 つずつの確率、答え、いちばん低い合いぐあい、聞き返すか

judge :: Cue -> Double -> [Bool] -> Double -> Judge
judge c err on rho = Judge p os b w (maxOf p < askS || w < clashS)
  where
    p = fuse c err on rho
    os = singles c err
    b = argMax p
    w = minOf (1 : [ agree q r | (i, (a, q)) <- zs, (j, (d, r)) <- zs, j > i, a, d ])
    zs = ixs (zip on os)

data Trust = Trust { sure, okay :: !Double }  -- 自信の平均、当たった割合

trust :: Double -> [Bool] -> Double -> Double -> Int -> Rand Trust
trust err on rho used n = go 0 0 0
  where
    go i !s !k | i >= n = pure (Trust (s / i2d n) (k / i2d n))
               | otherwise = do { let { t = i `mod` nThing }; c <- sense t err rho t; let { p = fuse c err on used; b = argMax p }; go (i + 1) (s + at' p b 0) (if b == t then k + 1 else k) }

allOn :: [Bool]
allOn = [True, True, True]

data World = World { on0 :: ![Bool], err0, rho0 :: !Double, fair, clash :: !Bool, seed, want :: !Int, cue :: !Cue, res :: !Judge, clock :: !Double, calib :: [Trust], rng :: !Rng, auto :: !Bool }

start14 :: World
start14 = measure (ask 3 (World allOn 9 0.8 False False 1 3 (Cue 0 0 0) (Judge [] [] 0 1 False) 0 [] (rngOf 134) True))

ask :: Int -> World -> World                  -- k 番の物を、指とことばと目で伝える
ask k w = rejudge w { want = k, clock = 0, cue = c, rng = g }
  where (c, g) = runRand (sense k (err0 w) (rho0 w) (if clash w then (k + 4) `mod` nThing else k)) (rng w)

rejudge, measure :: World -> World
rejudge w = w { res = judge (cue w) (err0 w) (on0 w) (if fair w then rho0 w else 0) }
measure w = w { calib = withSeed 66 (mapM (\(o, u) -> trust (err0 w) o (rho0 w) u 1800) [([True, False, False], 0), ([False, True, False], 0), ([False, False, True], 0), (allOn, 0), (allOn, rho0 w)]) }

main :: IO ()
main = runSketch (sketch "120-14 All cues together" start14)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "multimodal-fusion" env (scene env w) >> pure w
      k -> pure (case clickOf env ev of
        Just (mx, my) -> case [ i | (i, o) <- ixs items, let (px, py) = place (deskBox env) (deg o) (far o), (mx - px) ^ (2 :: Int) + (my - py) ^ (2 :: Int) < 784 ] of { (i : _) -> ask i w { auto = False }; _ -> w }
        Nothing -> onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 3.6 = let { s = seed w; q = (s `div` 2) `mod` 5; (k, g) = runRand (rndInt nThing) (rng w) } in ask k w { seed = s + 1, clash = q == 3, on0 = [True, q /= 1, q /= 2], fair = even (s + 1), rng = g }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  ArrR -> again (measure m { err0 = clampv (err0 w + 1) 2 25 })
  ArrL -> again (measure m { err0 = clampv (err0 w - 1) 2 25 })
  ArrU -> again (measure m { rho0 = clampv (r1 (rho0 w + 0.1)) 0 0.9 })
  ArrD -> again (measure m { rho0 = clampv (r1 (rho0 w - 0.1)) 0 0.9 })
  Ch 'm' -> rejudge m { fair = not (fair w) }
  Ch 'c' -> again m { clash = not (clash w) }
  Ch 'n' -> again m
  _ | digitOf k >= 1 && digitOf k <= 3 -> let o = modifyAt (digitOf k - 1) not (on0 w) in rejudge (if or o then m { on0 = o } else m)
    | otherwise -> w
  where { m = w { auto = False }; again = ask (want w) }

-- ---- 画面
deskBox :: Env -> Box
deskBox env = (30, 84, max 440 (envW env * 0.55), envH env - 124)

place :: Box -> Double -> Double -> (Float, Float)    -- 向き（度）と遠さ → 画面
place (x, y, w, h) d r = (x + w * 0.45 + d2f (1.06 * r * sin (d * pi / 180)) * q, y + h * 0.86 - d2f (0.95 * r * cos (d * pi / 180)) * q)
  where q = min (w * 0.46) (h * 0.68)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "All cues together" "1-3 finger, eyes, word off   LEFT RIGHT error   UP DOWN link of finger and eyes   M count the link   C clash   N once more   A auto   R restart   S save"
  , desk b w, bars (x + wd + 16, y, bw, hh * 0.54) w, trustView (x + wd + 16, y + hh * 0.54 + 14, bw, hh * 0.46 - 14) w, autoBadge env (auto w), drawSelfTest env ]
  where { b@(x, y, wd, hh) = deskBox env; bw = envW env - wd - 76 }

tintCol :: Item -> RGB
tintCol o = snd (at' tints (tint o) ("", spot))

desk :: Box -> World -> Picture
desk b@(x, y, w, h) st = Pictures (
  [ theaterF x y w h 0.56 ] ++ [ fan (hand c) (err0 st) rose | on 0 ] ++ [ fan (eye c) (eyeS * err0 st) sora | on 1 ]
  ++ concat [ [ if q > 0.02 then softDot px py (24 + 36 * d2f q) mint q else Blank, if i == want st then ringAt 255 3 spot px py 52 else Blank, toy (kind o) px py 15 (tintCol o) ]
              ++ (if q > 0.03 then [ roundA 255 kami 10 (px - 23) (py + 26) 46 20, say (pc q) px (py + 41) ink 14 C ] else [])
            | (i, o) <- ixs items, let { (px, py) = place b (deg o) (far o); q = if go then at' (post v) i 0 else 0 } ]
  ++ (if on 0 then [ seg 255 11 (mixCol spot ink 0.45) (ox + 16) oy tx ty, dotA 255 (250, 226, 178) tx ty 17 ] else [])
  ++ [ headTop ox oy 30 ((eye c * 0.6 - 90) * pi / 180) ((if on 1 then eye c else 0) * pi / 180 - pi / 2) spot ]
  ++ (if on 2 then [ bubble (ox - 192) (oy - 24) 142 40 (255, 252, 243) 0, say ("\"the " ++ fst (at' tints (word c) ("", ink)) ++ " one\"") (ox - 121) (oy + 2) ink 16 C ] else [])
  ++ [ puppet (x + w - 98) (y + h * 0.985) (h * 0.3) robot0 { look = (-0.7, -0.5), turn = -0.4, lamp = if go then 1 else 0.1, lampCol = if go && back v then spot else mint, talk = if go && t < 2.2 then abs (sin (t * 15)) else 0 } ]
  ++ (if go then [ bubble (x + w - 372) (y + 44) 316 38 (if back v then (255, 238, 196) else if ok then (206, 238, 224) else (250, 214, 206)) 0, sayFit msg (x + w - 214) (y + 69) ink 16 C 300 ] else [])
  ++ [ say "rose fan: finger   blue fan: eyes   yellow ring: really meant" (x + 46) (y + h - 12) kami 14 L, if clash st then say "eyes on another thing, on purpose" (x + 60) (y + 104) spot 14 L else Blank ])
  where
    v = res st
    c = cue st
    t = clock st
    go = t > 1.4
    on j = at' (on0 st) j True
    (ox, oy) = place b 0 0
    (tx, ty) = place b (hand c) 0.3
    fan d sd cl = fanA (66 * d2f (smooth01 ((t - 0.3) / 0.6))) cl (ox, oy) [ place b (d + sd * i / 8) 1.12 | i <- [-8 .. 8] ]
    ok = best v == want st
    msg | back v = if worst v < clashS then "The cues do not match. Which one?" else "Which one? Please show me again"
        | ok = "This one! (" ++ pc (maxOf (post v)) ++ ")"
        | otherwise = "This one?  ... wrong"

bars :: Box -> World -> Picture
bars (x, y, w, h) st = Pictures (
  [ sheet x y w h "Each thing", say ("lowest match " ++ fmtN (worst v) 2 ++ (if worst v < clashS then " (clash)" else "")) (x + w - 16) (y + 25) (if worst v < clashS then rosed else dimc) 14 R ]
  ++ concat [ [ if r == 3 then roundA 255 (230, 246, 238) 6 (x + 8) (yy - 2) (w - 16) (rh - 2) else Blank, say ((if r < 3 then show (r + 1) ++ " " else "") ++ n) (x + 12) (yy + bh * 0.6) (if off then (170, 150, 162) else ink) 14 L ]
              ++ concat [ [ boxA 255 (244, 235, 222) (xx + i2f i * cw) yy (cw - 4) bh, if off then Blank else boxA 255 (at' [rose, sora, spot, mintd] r ink) (xx + i2f i * cw) (yy + bh * (1 - d2f q)) (cw - 4) (bh * d2f q) ] | (i, q) <- ixs p ]
              ++ [ say "off" (xx + cw * 4.5) (yy + bh * 0.62) (150, 130, 142) 14 C | off ]
            | (r, (n, p)) <- ixs (zip (cueNames ++ ["together"]) (one v ++ [post v])), let { yy = y + 40 + i2f r * rh; off = r < 3 && not (at' (on0 st) r True); bh = rh - 12 } ]
  ++ concat [ [ if i == want st then dotA 255 (255, 232, 178) cx (y + h - 20) 28 else Blank, toy (kind o) cx (y + h - 20) 8 (tintCol o) ] | (i, o) <- ixs items, let cx = xx + i2f i * cw + cw / 2 - 2 ])
  where
    v = res st
    xx = x + 78
    cw = (w - 94) / i2f nThing
    rh = (h - 76) / 4

trustView :: Box -> World -> Picture
trustView (x, y, w, h) st = Pictures (
  [ sheet x y w h "Confidence and hits (1800 runs each)" ]
  ++ concat [ [ if i > 2 && (i == 4) == fair st then roundA 255 (255, 246, 222) 6 (x + 8) (yy - 3) (w - 16) rh else Blank, say n (x + 14) (yy + rh * 0.55) ink 14 L, hbar xx (yy + rh * 0.12) bw (rh * 0.26) (sure r) spot, hbar xx (yy + rh * 0.48) bw (rh * 0.26) (okay r) mintd
                , say ((if d >= 0 then "+" else "") ++ fmtN (d * 100) 0) (x + w - 14) (yy + rh * 0.58) (if abs d > 0.05 then rosed else dimc) 14 R ]
            | (i, (n, r)) <- ixs (zip ["finger only", "eyes only", "word only", "as separate", "with the link"] (calib st)), let { yy = y + 42 + i2f i * rh; d = sure r - okay r } ]
  ++ [ sayFit "yellow: mean confidence   mint: hits   right: gap (%)" (x + 14) (y + h - 58) dimc 14 L (w - 26), sayFit ("error " ++ fmtN (err0 st) 0 ++ " deg   link rho = " ++ fmtN (rho0 st) 1 ++ "   " ++ (if fair st then "link counted" else "multiplied as separate")) (x + 14) (y + h - 36) ink 14 L (w - 26)
     , sayFit "Clues that fail for the same reason count as about one." (x + 14) (y + h - 14) dimc 14 L (w - 26) ])
  where { xx = x + 122; bw = w - 198; rh = (h - 116) / 5 }

-- ---------- やってみよう ----------
-- 1. 1〜3 で 1 つずつ切ろう。どれを切ると、いちばん困る？
-- 2. ↑ で ρ を 0.9 にすると、「別々としてかける」（as separate）の自信と当たりの差は？　↓ で 0 にすると？
-- 3. C で目だけ別の物を見ると、ロボットは何と言う？　ずれが大きいときは、気づける？
-- 4. ★ askS（聞き返す境目）を 0.9 にすると、安全？　それとも、うるさい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 91 (do
  cs <- mapM (\i -> let k = i `mod` nThing in sense k 8 0.3 k) [0 .. 199]
  ss <- mapM (\k -> trust 9 [ j == k | j <- [0, 1, 2] ] 0 0 3000) [0, 1, 2 :: Int]
  a <- trust 9 allOn 0 0 6000
  b <- trust 9 allOn 0.9 0 6000
  c <- trust 9 allOn 0.9 0.9 6000
  ds <- mapM (\i -> do { let { k = i `mod` nThing }; p <- sense k 5 0 k; q <- sense k 5 0 ((k + 4) `mod` nThing); let { miss u = if worst (judge u 5 allOn 0) < clashS then 1 else 0 }; pure (miss p, miss q) }) [0 .. 399 :: Int]
  let runs = [ (fuse u 8 allOn 0, singles u 8, fuse u 8 allOn 1e-9) | u <- cs ]
  pure
    [ ("合わせた確率の合計は 1", and [ near (sum p) 1 1e-9 | (p, _, _) <- runs ])
    , ("合わせた確率 = 1 つずつの確率のかけ算を、合計 1 にしたもの", and [ and (zipWith (\u r -> near u (r / sum q) 1e-9) p q) | (p, l, _) <- runs, let q = foldr (zipWith (*)) (replicate nThing 1) l ])
    , ("相関 0 の式は、別々にかけた答えと同じ。合いぐあいは 0〜1 で、同じ確率どうしなら 1", and [ and (zipWith (\u r -> near u r 1e-6) p z) && near (agree l0 l1) (agree l1 l0) 1e-12 && agree l0 l2 <= 1 + 1e-9 && near (agree l0 l0) 1 1e-9 | (p, l, z) <- runs, let { l0 = at' l 0 []; l1 = at' l 1 []; l2 = at' l 2 [] } ])
    , ("3 つ合わせると、どの 1 つよりも当たる", all (\s -> okay a > okay s + 0.05) ss)
    , ("ほんとうに別々のずれなら、自信の平均 = 当たった割合（±3 %）", near (sure a) (okay a) 0.03)
    , ("同じ理由でずれる指と目を別々にかけると、自信だけが大きくなる", sure b > okay b + 0.06)
    , ("相関も計算に入れると、自信と当たりがまた合う（±3 %）", near (sure c) (okay c) 0.03 && okay c >= okay b - 0.02)
    , ("目だけ別の物を見ていると、食い違いに気づく割合がずっと高い", meanOf (map snd ds) > meanOf (map fst ds) + 0.4) ])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
-- ---- 人形（人とロボット）。(x, y) = 足もと、s = 高さ
data Hand = HandL | HandR | NoHand deriving Eq

data Pup = Pup
  { bot :: !Bool                              -- ロボットか
  , look :: !(Double, Double)                 -- 目の向き（−1〜1）
  , turn, nod, talk, lamp :: !Double          -- 首の左右、首の上下（−1〜1）、口、光（0〜1）
  , armL, armR :: !(Double, Double)           -- (上うで, 前うで) の角度（0 = 右、π/2 = 下）
  , lampCol, suit :: !RGB                     -- 光の色、服の色
  , finger :: !Hand                           -- 指を出す手
  , noArms :: !Bool }                         -- うでを描かない

person0, robot0 :: Pup                        -- ふつうに立っている人とロボット
person0 = Pup False (0, 0) 0 0 0 0 (2.2, 1.75) (0.94, 1.39) spot spot NoHand False
robot0 = person0 { bot = True, suit = mint }

limbEnd :: Float -> Float -> (Double, Double) -> Float -> ((Float, Float), (Float, Float))   -- 肩から 2 本の棒：ひじと手の場所
limbEnd x y (a1, a2) len = ((ex, ey), (ex + len * d2f (cos a2), ey + len * d2f (sin a2)))
  where { ex = x + len * d2f (cos a1); ey = y + len * d2f (sin a1) }

limb :: Float -> Float -> (Double, Double) -> Float -> RGB -> Float -> Picture
limb x y a len c sw = Pictures [ capSeg 255 sw c x y ex ey, capSeg 255 sw c ex ey hx hy ]
  where ((ex, ey), (hx, hy)) = limbEnd x y a len

puppet :: Float -> Float -> Float -> Pup -> Picture
puppet x y s o = Translate x y (Pictures (
  el 60 (30, 10, 30) 0 0 0.52 0.07
  : [ arm i | (i, False) <- front ]
  ++ [ pg c [(-0.1, -0.57), (0.1, -0.57), (0.21, -0.03), (-0.21, -0.03)]
     , Pictures [ pg c [(0.21 - 0.084 * i2f k, -0.03), (0.21 - 0.084 * i2f k - 0.042, 0), (0.21 - 0.084 * i2f (k + 1), -0.03)] | k <- [0 .. 4 :: Int] ] ]
  ++ [ el 255 (mixCol c kami 0.75) (i2f i * 0.045) (-0.555) 0.06 0.06 | i <- [-2 .. 2 :: Int] ]
  ++ [ el 255 dk 0 (-0.4) 0.026 0.026, el 255 dk 0 (-0.3) 0.026 0.026 ]
  ++ (if bot o then
        [ bar dk 0.014 hx (hy - 0.15) hx (hy - 0.215), if lamp o > 0 then softDot' hx (hy - 0.23) 0.16 (lampCol o) (0.75 * clampv (lamp o) 0 1) else Blank
        , el 255 (mixCol (120, 96, 116) (lampCol o) (lamp o)) hx (hy - 0.23) 0.055 0.055, bx dk (hx - hw - 0.025) (hy - 0.05) 0.05 0.1, bx dk (hx + hw - 0.025) (hy - 0.05) 0.05 0.1
        , roundA 255 skin (0.09 * s) ((hx - hw) * s) ((hy - 0.155) * s) (hw * 2 * s) (0.31 * s) ]
      else [ el 255 (mixCol c ink 0.62) hx (hy - 0.02) (hw * 2.16) 0.37, el 255 skin (hx + tn * 0.012) (hy + 0.022) (hw * 1.9) 0.305 ])
  ++ concat [ eye (fx + k * 0.075 * (1 - 0.18 * abs tn)) (fy - 0.012) | k <- [-1, 1] ]
  ++ (if bot o then [ bx (mixCol (190, 196, 190) mintd (tk * (1 - abs (i2d k) * 0.2))) (fx + i2f k * 0.024 - 0.008) (fy + 0.07 - t * 0.014 * q) 0.016 (0.024 + t * 0.028 * q) | k <- [-2 .. 2 :: Int], let q = 2 - abs (i2f k) ]
      else [ el 255 rosed fx (fy + 0.092) 0.06 (0.014 + 0.05 * t), el 90 rose (fx - 0.115) (fy + 0.06) 0.05 0.034, el 90 rose (fx + 0.115) (fy + 0.06) 0.05 0.034 ])
  ++ [ arm i | (i, True) <- front ]))
  where
    c = suit o
    dk = mixCol c ink 0.45
    skin = if bot o then (234, 240, 232) else (250, 226, 178)
    tn = d2f (clampv (turn o) (-1) 1)
    nd = d2f (clampv (nod o) (-1) 1)
    tk = clampv (talk o) 0 1
    t = d2f tk
    hw = 0.19
    hy = -0.77 + nd * 0.02
    hx = tn * 0.025
    (fx, fy) = (hx + tn * 0.075, hy + nd * 0.045)
    -- 高さを 1 とした長さで書けるように、s 倍して描く
    el a q px py w h = ell a q (px * s) (py * s) (w * s) (h * s)
    bx q px py w h = boxA 255 q (px * s) (py * s) (w * s) (h * s)
    pg q ps = polyA 255 q [ (px * s, py * s) | (px, py) <- ps ]
    bar q wt x1 y1 x2 y2 = Color (col q) (thickLine (wt * s) (x1 * s, y1 * s) (x2 * s, y2 * s))
    softDot' px py r q a = softDot (px * s) (py * s) (r * s) q a
    front = [ (i, sin (fst a) + sin (snd a) < 0.9) | (i, a) <- [(False, armL o), (True, armR o)], not (noArms o) ]   -- 上げた手は、体より手前に描く
    arm i =
      let a = if i then armR o else armL o
          sx = if i then 0.1 else -0.1
          ((ex, ey), (px, py)) = limbEnd sx (-0.52) a 0.17
          ca = d2f (cos (snd a))
          sa = d2f (sin (snd a))
      in Pictures ([ bar dk 0.052 sx (-0.52) ex ey, bar dk 0.052 ex ey px py, el 255 dk sx (-0.52) 0.052 0.052, el 255 dk ex ey 0.052 0.052, el 255 skin px py 0.085 0.085 ]
         ++ [ g | finger o == (if i then HandR else HandL), g <- [bar skin 0.026 px py (px + 0.085 * ca) (py + 0.085 * sa), el 255 skin (px + 0.085 * ca) (py + 0.085 * sa) 0.026 0.026] ])
    eye ex ey =
      let er = 0.052
          lx = d2f (clampv (fst (look o)) (-1) 1) * er * 0.5
          ly = d2f (clampv (snd (look o)) (-1) 1) * er * 0.5
          b = max 1 (s * 0.008) / s
          wh = (255, 255, 255)
      in [ el 255 dk ex ey (er * 2 + b) (er * 2.1 + b), el 255 wh ex ey (er * 2 - b) (er * 2.1 - b), el 255 ink (ex + lx) (ey + ly) (er * 1.05) (er * 1.05), el 255 wh (ex + lx - er * 0.18) (ey + ly - er * 0.2) (er * 0.3) (er * 0.3) ]

handAt :: Float -> Float -> Float -> Pup -> Bool -> (Float, Float)      -- 手の場所（True = 右の手）
handAt x y s o r = snd (limbEnd (x + (if r then 0.1 else -0.1) * s) (y - s * 0.52) (if r then armR o else armL o) (s * 0.17))
headTop :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture   -- 上から見た頭：鼻の向き = 首、黒目の向き = 目（角度は画面の向き）
headTop x y r headA eyeA c = Translate x y (Pictures (
  [ ell 60 (30, 10, 30) 2 4 (r * 3.1) (r * 2.2)
  , turnAt 0 0 headA [ roundA 255 (mixCol c ink 0.35) (r * 0.6) (-r * 0.75) (-r * 1.5) (r * 1.2) (r * 3), ell 255 c 0 0 (r * 2) (r * 2), triA 255 c (r * 0.88) (-r * 0.28) (r * 0.88) (r * 0.28) (r * 1.32) 0 ] ]
  ++ concat [ [ell 255 (255, 255, 255) ex ey (r * 0.62) (r * 0.62), ell 255 ink (ex + r * 0.15 * d2f (cos eyeA)) (ey + r * 0.15 * d2f (sin eyeA)) (r * 0.32) (r * 0.32)]
            | k <- [-1, 1], let { ca = d2f (cos headA); sa = d2f (sin headA); ex = r * 0.62 * ca - k * r * 0.45 * sa; ey = r * 0.62 * sa + k * r * 0.45 * ca } ]))
bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture        -- ふきだし（しっぽ：−1 左下、1 右下）
bubble x y w h c side = Pictures ([ roundA 255 c 12 x y w h ]
  ++ [ triA 255 c (x + w * 0.2) (y + h - 2) (x + w * 0.36) (y + h - 2) (x + w * 0.16) (y + h + 13) | side < 0 ]
  ++ [ triA 255 c (x + w * 0.64) (y + h - 2) (x + w * 0.8) (y + h - 2) (x + w * 0.84) (y + h + 13) | side > 0 ])
toy :: Int -> Float -> Float -> Float -> RGB -> Picture                    -- 小さな物：0 丸　1 四角　2 三角　3 星
toy kind x y r c = Pictures (case kind of
  0 -> [ ell 255 dk x y (r * 2 + sw) (r * 2 + sw), ell 255 c x y (r * 2 - sw) (r * 2 - sw) ]
  1 -> [ roundA 255 dk (r * 0.16) (x - r * 0.88 - sw / 2) (y - r * 0.88 - sw / 2) (r * 1.76 + sw) (r * 1.76 + sw), roundA 255 c (r * 0.1) (x - r * 0.88 + sw / 2) (y - r * 0.88 + sw / 2) (r * 1.76 - sw) (r * 1.76 - sw) ]
  2 -> let ps = [(x, y - r), (x + r, y + r * 0.8), (x - r, y + r * 0.8)] in [ polyA 255 c ps, edge ps ]
  _ -> let ps = [ (x + q * sin a, y - q * cos a) | i <- [0 .. 9 :: Int], let { q = if odd i then r * 0.48 else r * 1.08; a = i2f i * pi / 5 } ] in [ fanA 255 c (x, y) (ps ++ take 1 ps), edge ps ])
  where { dk = mixCol c ink 0.5; sw = max 1 (r * 0.1); edge ps = Color (col dk) (thickPath sw (ps ++ take 1 ps)) }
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
