-- ============================================
-- 14 気配の音 🔊 ─ 静かなロボットは、うしろから来ると気づかれにくい。でも、いつも大きな音は、まわりじゅうのじゃまになる。
-- 3 では、人までの距離と向きで音を変える。遠ければ小さく、近づくと少し大きく。こちらが見えていそうな人には、ひかえめに。静かな部屋では、上限も下げる。
-- 音は、壁のない所なら、距離が 2 倍で約 6 dB 小さくなる。dB の数字はこの画面の中だけの目盛りで、本当の大きさは測っていない。気づきやすさは、この教材で決めた模型。
-- 音に気づきにくい人もいる。光・動き・ゆっくりさと組み合わせて使う。
-- 1 モーターだけ　2 いつも大きく　3 距離と向きで　← → まわりのざわめき　Q・クリック 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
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

lowS, topS, overS, farD, closeD :: Double
lowS = 34                                     -- ★ 出す音の、いちばん小さい値と上限（1 m の所での dB。この画面の目盛り）
topS = 58
overS = 13                                    -- ★ ざわめきより何 dB 大きい所までにするか
farD = 3.2                                    -- ★ 大きくし始める距離と、上限になる距離（m）
closeD = 1.4

ways :: [String]
ways = ["motor only", "always loud", "by distance and direction"]

loopP :: [P2]                                 -- ロボットが 1 周する道
loopP = [(1.2, 1.3), (12.8, 1.3), (12.8, 5.7), (1.2, 5.7), (1.2, 1.3)]

data Man = Man { mx, my, mth :: !Double, knew :: !(Maybe Double), shock, met :: !Bool, wear :: !Int }

data Sim = Sim { men :: [Man], ss, sx, sy, sth :: !Double, dice :: !Rng, noisy, src :: !Double, done :: !Bool }

-- ---- 音の模型
atEar :: Double -> Double -> Double           -- 1 m で s dB の音が、r m 先で何 dB か（壁のはね返りなし）
atEar s r = s - 20 * logBase 10 (max 0.3 r)

sees :: Man -> Double -> Double -> Bool
sees p x y = hyp (x - mx p) (y - my p) < 4 && abs (angDiff (atan2 (y - my p) (x - mx p)) (mth p)) < 1.05

emit' :: Double -> Bool -> Double -> Double   -- 距離 d の人のために出す大きさ。静かな所では、上限も下げる
emit' d seen room = lowS + (clampv (room + overS) lowS topS - lowS) * smooth01 ((farD - d) / (farD - closeD)) * (if seen then 0.35 else 1)

sourceOf :: [Man] -> Double -> Double -> Int -> Double -> Double       -- いちばん要る人に合わせる
sourceOf a x y way room = case way of { 0 -> lowS; 1 -> topS; _ -> foldl' max lowS [ emit' (hyp (mx p - x) (my p - y)) (sees p x y) room | p <- a ] }

heed :: Double -> Double -> Bool -> Double    -- 1 秒あたりの気づきやすさ
heed l room seen = 1.6 / (1 + exp (-(l - room - 2) / 1.5)) + (if seen then 1.2 else 0)

startSim :: Int -> Sim
startSim seed = Sim a 0 1.2 1.3 0 st 0 lowS False
  where
    (a, st) = runRand (mapM one [0 .. 8]) (rngOf (seed * 211))
    one i = do { u <- rnd; v <- rnd; t <- rnd; b <- rnd; c <- rndInt 8
               ; let (x, y) = if i < 5 then (2.6 + 2.2 * i2d i, 2.35) else (3.7 + 2.2 * i2d (i - 5 :: Int), 4.7)
               ; pure (Man (x + 0.5 * (u - 0.5)) (y + 0.3 * (v - 0.5)) ((if i < 5 then pi / 2 else -pi / 2) + 0.9 * (t - 0.5) + (if b < 0.15 then pi else 0)) Nothing False False c) }

stepSim :: Double -> Int -> Double -> Sim -> Sim               -- 固定 0.05 秒
stepSim dt way room s
  | done s = s
  | otherwise = s { men = forceL a, ss = s', sx = x, sy = y, sth = sth s + clampv (angDiff th (sth s)) (-4 * dt) (4 * dt), src = lv, dice = st, noisy = n, done = s' >= lenPts loopP }
  where
    s' = ss s + 0.9 * dt
    (x, y, th) = alongPts loopP s'
    lv = sourceOf (men s) x y way room
    ears = [ (q, d, atEar lv d) | q <- men s, let d = hyp (mx q - x) (my q - y) ]
    n = foldl' (\u (_, _, l) -> u + max 0 (l - room - 3) * dt) (noisy s) ears
    (a, st) = runRand (mapM hear ears) (dice s)
    hear (q, d, l) = fmap (\u -> let { k = if isNothing (knew q) && u < 1 - exp (-(heed l room (sees q x y) * dt)) then Just d else knew q; new = d < 1.3 && not (met q) }
                                 in q { knew = k, met = met q || new, shock = if new then isNothing k else shock q }) rnd
    forceL xs = foldr seq xs xs

data Sum = Sum { know, noise :: !Double } deriving Eq          -- 1.3 m まで来る前に気づいていた割合、じゃまの合計

many :: Int -> Double -> Int -> Sum
many way room n = Sum (i2d (length [ () | q <- near', not (shock q) ]) / i2d (length near')) (sumOf [ noisy s / i2d n | s <- ends ])
  where
    ends = [ go (startSim (k + 20)) | k <- [0 .. n - 1] ]
    go s = if done s then s else (let !s' = stepSim 0.05 way room s in go s')
    near' = [ q | s <- ends, q <- men s, met q ]

table42 :: [Sum]                              -- はじめのざわめき（42 dB）での表。自己テストと画面で使う
table42 = [ many w 42 12 | w <- [0 .. 2] ]

data World = World { com :: !Com, way :: !Int, room :: !Double, sim :: !Sim, clock, left :: !Double, waves :: [(Double, Double, Double, Double)], frames :: !Int, sums :: [Sum], held :: !Bool, tPlay :: !Double }

startW :: Com -> World
startW c = World c 0 42 (startSim 1) 0 0 [] 0 table42 False 0

main :: IO ()
main = runSketch (sketch "119-14 The sound of presence" (startW com0))
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure (startW com0)
  , skStep = \env dt w -> runW com w (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "sound-presence" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

step :: Env -> Double -> World -> (World, [Snd])               -- 鳴りつづける音は、0.5 秒のかけらを順に鳴らす
step env dt w0 = (w3 { tPlay = if play then now + 0.6 else tPlay w0 }, [ Bank [(294, 1), (440, 0.6), (587, 0.25)] now 0.5 (0.55 * min 1 (10 ** ((min topS heard - topS) / 20))) | play ])
  where
    now = nowS env
    play = cOn (com w0) && now >= tPlay w0
    t = clock w0 + dt
    w1 = go w0 { clock = t, way = if cAuto (com w0) then floorI (t / 13) `mod` 3 else way w0, left = min (left w0 + dt * 1.2) 0.2 }
    go w = if left w >= 0.05 then (let !s = stepSim 0.05 (way w) (room w) (sim w) in go w { sim = s, left = left w - 0.05 }) else w
    w2 = if done (sim w1) then w1 { sim = startSim (floorI t + 2) } else w1
    s2 = sim w2
    fr = frames w2 + 1
    !rings = let l = [ (x, y, r', q) | (x, y, r, q) <- waves w2 ++ [ (sx s2, sy s2, 0, src s2) | fr `mod` 26 == 0 ], let r' = r + dt * 2.4, r' < reach (room w2) q ] in foldr (\(a, _, r, _) z -> a `seq` r `seq` z) l l
    k = length (sums w2)
    !more = if k < 3 then (let !m = many k (room w2) 12 in [m]) else []        -- ざわめきを変えたら、1 コマに 1 つずつ計算し直す
    w3 = w2 { frames = fr, waves = rings, sums = sums w2 ++ more }
    heard = maxOf [ atEar (src s2) (hyp (mx p - sx s2) (my p - sy s2)) | p <- men s2 ]

setRoom :: Double -> World -> World
setRoom r w = if r == room w then w else w { room = r, sums = if r == 42 then table42 else [] }

scoreBox :: Env -> Box
scoreBox env = (44 + w * 0.36, y2, w * 0.64 - 14, envH env - 44 - y2) where { w = envW env - 60; y2 = 134 + (envH env - 166) * 0.6 }

roomKnob :: Env -> Knob
roomKnob env = let (x, y, w, h) = scoreBox env in Knob (x + 20) (y + h - 20) (w * 0.42) 34 56

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = let q = case chipHit ways 30 80 p of { Just c -> m { way = c }; _ -> if knobHit (roomKnob env) p then drag p m { held = True } else w } in q { com = firstClick (com q) }
  | releaseOf ev = w { held = False }
  | motionOf ev = if held w then drag (mouseP env) w else w
  | digitOf k >= 1 && digitOf k <= 3 = m { way = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { com = c0 { cAuto = not (cAuto c0) } }
      Ch 'r' -> startW c0 { cAuto = True }
      Ch 'q' -> w { com = toggleSound c0, tPlay = 0 }
      ArrR -> setRoom (min 56 (room w + 2)) m
      ArrL -> setRoom (max 34 (room w - 2)) m
      _ -> w
  where
    c0 = com w
    m = w { com = c0 { cAuto = False } }
    drag p u = setRoom (2 * i2d (jsRound (knobValue (roomKnob env) p / 2))) u

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "The sound of presence" "1-3 way of making sound   LEFT RIGHT murmur of the room   Q or click: sound   A auto   R restart   S save"
  , drawChips ways (way w) 30 80, gallery (30, 120, ww, h1) w
  , law (30, y2, ww * 0.36, envH env - 44 - y2) w, score env (scoreBox env) w
  , soundBadge env (com w), say "dB: a scale of this screen only" 525 (envH env - 14) dimc 14 L
  , autoBadge env (cAuto (com w)), drawSelfTest env ]
  where { ww = envW env - 60; h1 = (envH env - 166) * 0.6; y2 = 134 + h1 }

reach :: Double -> Double -> Double           -- ざわめきより 2 dB 大きく聞こえる距離
reach rm s = clampv (10 ** ((s - rm - 2) / 20)) 0.25 9

gallery :: Box -> World -> Picture
gallery b@(x0, y0, _, h0) w = Pictures
  [ clipB b 10 (
      [ floorTilesC (240, 238, 230) b v ]
      ++ concat [ [ roundA 36 (52, 76, 108) 4 (mX v x + 5) (mY v 3.2 + 4) (mL v 1) (mL v 0.62), roundA 255 panelc 4 (mX v x) (mY v 3.2) (mL v 1) (mL v 0.62)
                  , dotA 210 c (mX v (x + 0.36)) (mY v 3.51) (mL v 0.34), boxA 255 (mixCol c panelc 0.4) (mX v (x + 0.52)) (mY v 3.36) (mL v 0.26) (mL v 0.3) ]
                | (i, c) <- ixs [sora, ume, yama, leaf, (130, 104, 160), orng], let x = 3 + i2d i * 1.7 ]      -- まん中の展示台
      ++ [ linePA 255 3 linec [ (mX v a, mY v c) | (a, c) <- loopP ], dotA 34 yama (mX v (sx s)) (mY v (sy s)) (mL v (2 * reach (room w) (src s))) ]
      ++ [ ringAt (d2f (190 * (1 - r / reach (room w) q))) 2.5 (214, 150, 20) (mX v x) (mY v y) (mL v (2 * r)) | (x, y, r, q) <- waves w ]
      ++ [ robotTop v (sx s) (sy s) (sth s) ]
      ++ [ personTop v (mx p) (my p) (mth p + (if isJust (knew p) && dist p < 4 then clampv (angDiff (atan2 (sy s - my p) (sx s - mx p)) (mth p)) (-1) 1 else 0)) (fukuOf (wear p)) Nothing | p <- men s ])
  , Pictures [ sayTag b t (mX v (mx p)) (mY v (my p) - mL v 0.34) c | p <- men s, Just (t, c) <- [tagOf p (dist p)] ]
  , say ("orange disc = where it can be heard above the murmur      now " ++ fmtN (src s) 0 ++ " dB (at 1 m)") (x0 + 16) (y0 + h0 - 12) ink 14 L ]
  where
    v = fitView b 14 7
    s = sim w
    dist p = hyp (mx p - sx s) (my p - sy s)
    tagOf p d | isJust (knew p) && not (shock p) && d < 2.6 = Just ("noticed", okc)
              | shock p && d < 1.7 = Just ("startled", badc)
              | atEar (src s) d > room w + 9 && d > 2 = Just ("noisy...", umed)
              | otherwise = Nothing

law :: Box -> World -> Picture
law (x, y, w, h) s = Pictures (
  [ sheet x y w h "Distance to the person and the level", plotAxes g "distance (m)" "" [0, 2, 4, 6] [30, 40, 50, 60]
  , drawCurve g orng 3.5 [ (d, case way s of { 0 -> lowS; 1 -> topS; _ -> emit' d False (room s) }) | d <- ds ] ]
  ++ [ drawCurve g sora 2.5 [ (d, emit' d True (room s)) | d <- ds ] | on ]
  ++ [ dashSeg 255 1.5 dimc (gx g) (gY g (room s)) (gx g + gw g) (gY g (room s)), say "murmur" (gx g + gw g - 6) (gY g (room s) - 6) dimc 14 R
     , sayFit (if on then "orange = not seeing it   blue = seeing it" else "orange = level (dB)") (x + 44) (y + 45) dimc 14 L (w - 58) ])
  where { g = G (x + 44) (y + 52) (w - 62) (h - 102) 0 7 25 65; ds = [ i2d i / 10 | i <- [0 .. 70 :: Int] ]; on = way s == 2 }

score :: Env -> Box -> World -> Picture
score env (x, y, w, h) s = Pictures (
  [ sheet x y w h "Compared with 108 synthetic people (9 people x 12 times)", say "noticed before it came" (x + 0.27 * w) (y + 50) okc 14 L, say "amount of noise" (x + 0.64 * w) (y + 50) umed 14 L ]
  ++ [ sayFit nm (x + 16) (yOf i) (if i == way s then ornd else ink) 14 L (0.27 * w - 22) | (i, nm) <- ixs ways ]
  ++ concat [ [ hbar (x + 0.27 * w) (yOf i - 11) (w * 0.25) 12 (know q) leaf, say (show (jsRound (know q * 100)) ++ " %") (x + 0.54 * w) (yOf i) ink 14 L
              , hbar (x + 0.64 * w) (yOf i - 11) (w * 0.25) 12 (noise q / top) ume, say (fmtN (noise q) 0) (x + 0.91 * w) (yOf i) ink 14 L ] | (i, q) <- ixs (sums s) ]
  ++ [ drawKnob (roomKnob env) (held s) (room s) "murmur of the room" (fmtN (room s) 0 ++ " dB") ]
  ++ [ sayBox "Sound alone does not always reach everyone." (x + 0.52 * w) (y + h - 44) (w * 0.46) dimc | h > 180 ])
  where { top = max 1 (maxOf (map noise (sums s))); yOf i = y + 76 + i2f i * 27 }

-- ---------- やってみよう ----------
-- 1. 音を入れて、1・2・3 を聞きくらべよう（音量は小さめから）
-- 2. → でざわめきを 52 に。3 でも気づかれない人が出てくる。どうする？
-- 3. 上限 topS を上げると、気づく割合とうるささは、どちらが先に大きく変わる？
-- 4. 音のほかに、気配を伝えるものを 3 つ考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("距離が 2 倍で、約 6 dB 小さくなる", near (atEar 50 2 - atEar 50 4) (20 * logBase 10 2) 1e-9 && abs (20 * logBase 10 2 - 6.02) < 0.01)
  , ("出す音は、近いほど大きいか同じで、上限をこえない（どのざわめきでも）", and [ and (zipWith (\c d -> emit' d u m <= emit' c u m + 1e-12) ds (drop 1 ds)) && and [ emit' d u m <= min topS (m + overS) + 1e-9 && emit' d u m >= lowS - 1e-9 | d <- ds ] | m <- [36, 42, 56], u <- [True, False] ])
  , ("耳に届く音も、近づくほど大きい", and [ atEar (emit' d False 42) d < atEar (emit' c False 42) c | (c, d) <- drop 3 (zip ds (drop 1 ds)) ])
  , ("見えている人への音は、見えていない人への音より大きくない", and [ emit' d True 42 <= emit' d False 42 | d <- ds ])
  , ("来る前に気づいた割合：モーターだけ ＜ 距離と向きで（差は 0.15 より大きい）", know (t 2) > know (t 0) + 0.15)
  , ("うるさかった量：距離と向きで ＜ いつも大きく の 7 割", noise (t 2) < 0.7 * noise (t 1))
  , ("モーターだけなら、うるさくはない", noise (t 0) < 0.1 * noise (t 2))
  , ("同じ種なら同じ結果", many 2 42 3 == many 2 42 3) ]
  where { ds = [ i2d i * 0.1 | i <- [0 .. 79 :: Int] ]; t i = at' table42 i (Sum 0 0) }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（朝の駅前：うすいコンクリート、洗った空、だいだいのロボット、街路樹）
type RGB = (Float, Float, Float)

conc, skyw, panelc, ink, dimc, linec, orng, ornd, leaf, leafd, sora, sorad, ume, umed, yama, okc, badc :: RGB
conc = (230, 230, 224)                        -- 広場の床
skyw = (196, 222, 240)                        -- 朝の空
panelc = (252, 252, 249)                      -- 白い板
ink = (38, 50, 66)                            -- 文字
dimc = (88, 98, 108)                          -- 小さい文字
linec = (207, 211, 208)
orng = (238, 110, 30)                         -- ロボットのだいだいと、文字用のこいだいだい
ornd = (178, 72, 8)
leaf = (92, 150, 90)
leafd = (48, 104, 58)
sora = (66, 128, 182)
sorad = (36, 92, 148)
ume = (198, 74, 112)
umed = (160, 40, 80)
yama = (230, 176, 50)
okc = (30, 108, 66)
badc = (180, 32, 40)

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

box, cardBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = Pictures [roundA 255 (244, 246, 244) 6 x y w h, Color (col linec) (poly (roundPts 6 x y w h))]
cardBox x y w h = panelR 14 x y w h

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 朝の広場：左上から空の色がうすくかかる（ふつうの大きさのときは 1 回だけ作って使いまわす）
asaBg :: Env -> Picture
asaBg env = if envW env == 1280 && envH env == 800 then asa1280 else asaOf (envW env) (envH env)

asa1280 :: Picture
asa1280 = asaOf 1280 800

asaOf :: Float -> Float -> Picture
asaOf w h = gradPoly 72 (0, 0) (w * 0.5, h * 0.8) (\t -> col (mixCol skyw conc t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（駅の案内板のように）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 orng 38 31 18, dotA 255 panelc 38 31 8, say t 56 39 ink 20 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then ornd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (60, 80, 100) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 sora (kx k) (ky k) x (ky k), dotA 255 (if hold then orng else sora) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe (reverse [ i | (i, k) <- ixs ks, knobHit k p ])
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
-- ---- 広場を上から見る：(oX, oY) = 広場の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 広場（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 広場（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

floorTiles :: Box -> View -> Picture          -- 1 m ごとの敷石
floorTiles = floorTilesC (238, 238, 232)

floorTilesC :: RGB -> Box -> View -> Picture
floorTilesC c (x, y, w, h) v = Pictures (
  boxA 255 c x y w h
  : [ ln [(p, y), (p, y + h)] | i <- [ceiling (unX v x) .. ceiling (unX v (x + w)) - 1 :: Int], let p = mX v (i2d i) ]
  ++ [ ln [(x, p), (x + w, p)] | j <- [ceiling (unY v y) .. ceiling (unY v (y + h)) - 1 :: Int], let p = mY v (i2d j) ])
  where ln = Color (colA 41 (120, 130, 135)) . Line

-- ---- 絵の道具：人・ロボット・木（上から見た形）。th = 向き（ラジアン）
fukuOf :: Int -> RGB                          -- 服の色（色に意味はない）
fukuOf i = at' [(92, 126, 160), (150, 120, 160), (196, 150, 96), (108, 150, 134), (172, 108, 104), (120, 128, 140), (206, 180, 110), (88, 110, 118)] (i `mod` 8) ink

dropShade :: View -> Double -> Double -> Double -> Picture     -- 朝の長い影
dropShade v x y r = Color (colA 43 (52, 76, 108)) (Polygon ([ (a + q * cos t, b + q * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ] ++ [ (a + dx + q * cos t, b + dy + q * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ]))
  where { a = mX v x; b = mY v y; q = mL v (r * 0.85); dx = mL v (r * 2.6); dy = mL v (r * 1.7); th = atan2 dy dx }

personTop :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture    -- 人：足・肩・頭。明るい三角が前。最後は歩みの位相
personTop v x y th c gait = Pictures [dropShade v x y 0.17, personBody v x y th c gait]

personBody :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture   -- 影なし
personBody v x y th c gait = turnAt (mX v x) (mY v y) th (
  concat [ [ell 255 foot q (-0.09 * k) (0.24 * k) (0.1 * k), ell 255 foot (-q) (0.09 * k) (0.24 * k) (0.1 * k)] | Just g <- [gait], let q = d2f (sin g) * 0.13 * k ]
  ++ [ ell 255 c 0 0 (0.27 * k) (0.5 * k), ell 255 (74, 62, 58) (0.01 * k) 0 (0.23 * k) (0.22 * k), polyA 255 (255, 240, 214) [(0.2 * k, 0), (0.09 * k, -0.06 * k), (0.09 * k, 0.06 * k)] ])
  where { k = d2f (oK v); foot = (70, 76, 86) }

robotTop :: View -> Double -> Double -> Double -> Picture      -- ロボット：まるい体と、前の 2 つの灯り
robotTop v x y th = robotLit v x y th 1 1

robotLit :: View -> Double -> Double -> Double -> Double -> Double -> Picture        -- 灯りの明るさ 0〜1 と、大きさの倍率つき
robotLit v x y th lit sz = Pictures [ dropShade v x y (0.24 * sz), turnAt (mX v x) (mY v y) th
  [ roundA 255 (60, 66, 76) (0.05 * k) (-0.14 * k) (-0.31 * k) (0.28 * k) (0.62 * k), dotA 255 orng 0 0 (0.56 * k), dotA 255 (255, 246, 232) (-0.03 * k) 0 (0.36 * k)
  , roundA 255 ink (0.05 * k) (0.06 * k) (-0.15 * k) (0.12 * k) (0.3 * k), dotA 255 eye (0.12 * k) (-0.075 * k) (0.07 * k), dotA 255 eye (0.12 * k) (0.075 * k) (0.07 * k) ] ]
  where { k = d2f (oK v * sz); eye = mixCol (120, 160, 170) (150, 240, 255) lit }

treeTop :: View -> Double -> Double -> Double -> Picture       -- 街路樹
treeTop v x y r = Pictures (dropShade v x y (r * 0.6)
  : [ ell 225 (mixCol leaf (if odd i then (150, 188, 110) else leafd) 0.35) (mX v (x + q * cos a)) (mY v (y + q * sin a)) (mL v (r * 1.05)) (mL v r)
    | i <- [0 .. 8 :: Int], let { a = i2d i * 2.4 + x * 3; q = r * (0.25 + 0.5 * jsRem (i2d i * 0.37 + y) 1) } ])

benchTop :: View -> Double -> Double -> Double -> Double -> Picture
benchTop v x y w h = Pictures [ roundA 40 (52, 76, 108) 4 (a + 5) (b + 4) p q, roundA 255 (188, 152, 108) 4 a b p q, if w > h then ln a (b + q / 2) (a + p) (b + q / 2) else ln (a + p / 2) b (a + p / 2) (b + q) ]
  where { a = mX v x; b = mY v y; p = mL v w; q = mL v h; ln = seg 255 1 (150, 116, 78) }

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, polyA 255 panelc [(cx - 5, y - 7), (cx + 5, y - 7), (cx, y)], say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 18; cx = max (bx + w / 2 + 3) (min (bx + bw - w / 2 - 3) x) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }

dashRing :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture              -- 点線の円（透明度、太さ、色、中心、直径）
dashRing a wt c x y d = dashArc a wt c x y d 0 (2 * pi)

dashArc :: Float -> Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
dashArc a wt c x y d t0 t1 = Pictures [ linePA a wt c [ (x + d / 2 * d2f (cos t), y + d / 2 * d2f (sin t)) | q <- [0, 0.27, 0.55 :: Double], let t = t0 + (i2d i + q) * h ] | i <- [0 .. n - 1] ]
  where { n = max 3 (min 90 (jsRound (f2d d / 2 * abs (t1 - t0) / 12))); h = (t1 - t0) / i2d n }
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
type P2 = (Double, Double)

alongPts :: [P2] -> Double -> (Double, Double, Double)         -- 折れ線にそって s 進んだ所（場所と向き）
alongPts pts s0 = case pts of
  [] -> (0, 0, 0)
  [(x, y)] -> (x, y, 0)
  _ -> go (zip pts (drop 1 pts)) s0
  where
    go ((((ax, ay)), (bx, by)) : r) s
      | s <= l || null r = let u = if l > 0 then clampv (s / l) 0 1 else 1 in (ax + (bx - ax) * u, ay + (by - ay) * u, atan2 (by - ay) (bx - ax))
      | otherwise = go r (s - l)
      where l = hyp (bx - ax) (by - ay)
    go [] _ = (0, 0, 0)

lenPts :: [P2] -> Double                      -- 折れ線の長さ
lenPts pts = sumOf (zipWith (\(ax, ay) (bx, by) -> hyp (bx - ax) (by - ay)) pts (drop 1 pts))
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
