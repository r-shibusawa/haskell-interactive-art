-- ============================================
-- 10 歩き方の気分 ─ 13 個の点だけの、歩く人。速さ・はずみ・前かがみ・うでのふりを変えると、印象が変わる
-- 足は地面をすべらない：足が地面についている間、足の点は世界の中で止まっている（そうなるように体を進める）
-- 1〜4（クリック） 見本　← → 歩幅　↑↓ 歩数の速さ　Z X 前かがみ　B M はずみ　V 線でつなぐ　C 点の場所をまぜる　A 自動　R 最初から　S 保存
-- （歩き方 → 印象 の対応は、この教材で決めた模型。本人がどんな気持ちで歩いているかは、歩き方からは分からない）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy, transpose)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

duty :: Double                                -- 1 周期のうち、足が地面についている割合
duty = 0.62

type P2 = (Double, Double)

data Gait = Gait { halfStep, cadence, bounce, lean, armSwing :: !Double } deriving Eq    -- 歩幅の半分, 1 秒の周期の数, はずみ, 前かがみ [rad], うでのふり

presets :: [(String, Gait)]                   -- ★ 見本：ふつうに・はずむように・とぼとぼと・せかせかと
presets = [("futsuu ni (as usual)", Gait 0.25 0.9 0.5 0.04 0.5), ("hazumu you ni (bouncing)", Gait 0.29 1.05 1 (-0.05) 0.9), ("tobotobo to (plodding)", Gait 0.14 0.6 0.1 0.34 0.12), ("sekaseka to (hurried)", Gait 0.27 1.45 0.35 0.16 0.6)]

looks :: [(String, String, [Double])]         -- ★ 印象の模型：(左のことば, 右のことば, [切片, 歩幅, 速さ, はずみ, 前かがみ, うでのふり])
looks = [("looks gloomy", "looks lively", [-1.6, 2, 0.5, 0.8, -2.4, 0.6]), ("looks relaxed", "looks in a hurry", [-2.4, 2, 1.9, -0.2, 0.9, 0.2])]

data World = World { autoOn :: !Bool, cur, aim :: !Gait, preset :: !Int, ph, way, tm :: !Double, bones, mixUp :: !Bool }

main :: IO ()
main = runSketch (sketch "109-10 Moods of walking" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True (gaitAt 0) (gaitAt 0) 0 0 0 0 True False

gaitAt :: Int -> Gait
gaitAt k = snd (at' presets k ("", Gait 0.25 0.9 0.5 0.04 0.5))

zipGait :: (Double -> Double -> Double) -> Gait -> Gait -> Gait
zipGait f (Gait a b c d e) (Gait p q r s t) = Gait (f a p) (f b q) (f c r) (f d s) (f e t)

-- 足首の場所（腰から見て）。ついている間は一定の速さで後ろへ、あとは持ち上げて前へ
foot :: Double -> Double -> P2
foot half phase
  | p < duty = (half * (1 - 2 * p / duty), 0)
  | otherwise = (half * (2 * s - 1), 0.32 * half * sin (pi * u) ^ (2 :: Int))
  where p = fmod1 phase
        u = (p - duty) / (1 - duty)
        s = 0.5 - 0.5 * cos (pi * u)

strideOf :: Double -> Double                  -- 1 周期に進む長さ（足が止まって見えるための条件）
strideOf half = 2 * half / duty

pose :: Gait -> Double -> [P2]                -- 13 個の点（足の長さを 1 とする。x 前、y 上）
pose (Gait half _ bou le arm) phase = up (tr + 0.3) : concatMap limb [0, 1]
  where
    h0 = min (0.955 + 0.03 * bou * cos (4 * pi * (phase - duty / 2))) (sqrt (0.996 - half * half))
    tr = 0.62
    up d = (d * sin le, h0 + d * cos le)
    (sx, sy) = up tr
    limb k = [(sx, sy), (ex, ey), (ex + 0.3 * sin e, ey - 0.3 * cos e), (0, h0), (0.5 * sin b, h0 - 0.5 * cos b), (fx, fy)]
      where
        a = -(arm * 0.75 * cos (2 * pi * (phase + 0.5 * k))) + le * 0.4
        e = a + 0.25 + 0.5 * arm * max 0 (sin a + 0.4)
        (ex, ey) = (sx + 0.32 * sin a, sy - 0.32 * cos a)
        (fx, fy) = foot half (phase + 0.5 * k)
        dy = fy - h0
        l = min 0.9999 (sqrt (fx * fx + dy * dy))
        b = atan2 fx (-dy) + acos (clampv l 0 1)      -- ひざ：太ももとすねの長さ 0.5 ずつの三角形

boneList :: [(Int, Int)]
boneList = [(0, 1), (1, 2), (2, 3), (1, 4), (4, 5), (5, 6), (7, 8), (8, 9), (10, 11), (11, 12)]

rowOf :: Gait -> [Double]                     -- 印象の式に入れる数（切片 1 をふくむ）
rowOf (Gait a b c d e) = [1, a * 4, b, c, d * 1.6, e]

look :: [Double] -> Gait -> Double
look w q = clampv (sumOf (zipWith (*) w (rowOf q))) (-3) 3

livelyW :: [Double]                           -- 「元気に見える」の植えた重み
livelyW = case looks of { ((_, _, w) : _) -> w; _ -> [] }

panel :: Int -> Int -> Int -> [Double]        -- 合成の評価者 n 人 × 歩き方 m 個 →「元気に見える」の重みを、回帰で取りもどす
panel n m s = lsFit (map fst o) (map snd o)
  where o = withSeed s (replicateR m one)
        one = do
          q <- Gait <$> rndRange 0.12 0.3 <*> rndRange 0.5 1.5 <*> rnd <*> rndRange (-0.05) 0.4 <*> rnd
          let t = sumOf (zipWith (*) livelyW (rowOf q))
          zs <- replicateR n randn
          pure (rowOf q, sumOf [ t + 0.9 * z | z <- zs ] / i2d n)

fit :: [Double]
fit = panel 40 120 3

offsets :: [P2]                               -- 点の場所をまぜるときの、ずらす量
offsets = withSeed 10 (replicateR 13 ((,) <$> rndRange (-0.55) 0.55 <*> rndRange (-0.75) 0.75))

step :: Double -> World -> World
step dt w0 = w { cur = c, ph = ph w + dt * cadence c, way = way w + dt * cadence c * strideOf (halfStep c) }
  where
    w | not (autoOn w0) = w0
      | tm w0 + dt > 5 = let k = (preset w0 + 1) `mod` 4 in w0 { tm = 0, preset = k, aim = gaitAt k, mixUp = if k == 0 then not (mixUp w0) else mixUp w0 }
      | otherwise = w0 { tm = tm w0 + dt }
    c = zipGait (\a b -> a + (b - a) * min 1 (dt * 3)) (cur w) (aim w)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Moods of walking: only 13 points of light" "1-4 samples   LEFT RIGHT step length   UP DOWN speed   Z X lean   B M bounce   V join the points   C mix the places   A auto   R restart   S save"
  -- ---- 夜の道
  , boxC cl 255 (34, 26, 62) 40 104 wd (envH env - 194), glowC cl (40 + wd * 0.75) gy' (s * 1.6) coral 0.35, glowC cl (40 + wd * 0.2) gy' (s * 1.2) lilac 0.25, boxC cl 255 (26, 20, 48) 40 (gy' + 8) wd 200
  , Pictures [ Pictures [ if x > 42 && x < 38 + wd then seg 4 (80, 64, 110) x (gy' + 8) x (gy' - 1.25 * s) else Blank, glowC cl x (gy' - 1.3 * s) 64 c 0.55, polyC cl 255 c (ellPts x (gy' - 1.3 * s) 26 34) ]
             | i <- [-2 .. 6 :: Int], let { x = cx + d2f (i2d i * gap - (way w - gap * i2d (floorI (way w / gap)))) * s; c = if even (floorI (way w / gap) + i) then amberc else coral } ]    -- 道の灯り：進んだ分だけ後ろへ
  , if bones w && not (mixUp w) then Pictures [ linePA (if a > 6 then 50 else 90) 3 cream [scr a, scr b] | (a, b) <- boneList ] else Blank
  , Pictures [ Pictures [glowC cl x y (if i == 0 then 40 else 24) (if i > 6 then skyc else amberc) 0.7, dot (if i > 6 then (190, 214, 236) else (255, 236, 200)) x y (if i == 0 then 24 else 11)] | i <- [0 .. 12], let (x, y) = scr i ]
  , if mixUp w then Pictures [note "places mixed" 60 134 cream 18 L, note "each point moves as before," 60 158 cream 14 L, note "but is it a person?" 60 178 cream 14 L] else note (case [ nm | (nm, q) <- presets, and (zipWith (\a b -> abs (a - b) < 1e-9) (rowOf q) (rowOf (aim w))) ] of { (nm : _) -> nm; _ -> "your own way of walking" }) 60 134 cream 18 L
  -- ---- 右
  , Pictures [ Pictures [note nm x0 y dimc 14 L, note (fmtN v 2) (x0 + rw) y cream 14 R, hbar x0 (y + 8) rw 7 (v / top) amberc] | (i, (nm, v, top)) <- ixs numbers, let y = 122 + i2f i * 40 ]
  , note "impression (a model of this lesson)" x0 346 cream 15 L
  , Pictures [ Pictures [note l x0 (y - 14) dimc 14 L, note r (x0 + rw) (y - 14) dimc 14 R, boxR 255 3 linec x0 (y - 3) rw 6, glowAt px y 28 coral 0.6, dot coral px y 16]
             | (k, (l, r, ws)) <- ixs looks, let { y = 396 + i2f k * 60; px = x0 + rw * d2f (0.5 + 0.5 * look ws (cur w) / 3) } ]
  , note "weights of 'lively' from 40 synthetic raters" x0 y3 cream 14 L
  , Pictures [ Pictures [note nm x0 y dimc 14 L, boxR 255 2 lilac (min mid (mid + b * u)) (y - 11) (abs (b * u)) 11, seg 2 cream (mid + a * u) (y - 14) (mid + a * u) (y + 3)]
             | (i, (nm, a', b')) <- ixs (zip3 ["step", "speed", "bounce", "lean", "arms"] (drop 1 livelyW) (drop 1 fit)), let { y = y3 + 26 + i2f i * 25; u = rw * 0.13; mid = x0 + rw * 0.52; a = d2f a'; b = d2f b' } ]
  , note "bar = recovered, white line = planted" x0 (y3 + 156) dimc 14 L
  , note "An impression of viewers, not the" x0 (y3 + 184) amberc 14 L, note "feeling of the walker" x0 (y3 + 202) amberc 14 L
  , note "A foot on the ground stays at one place of the road (no slip). Far leg and arm: sky blue" 44 (envH env - 62) dimc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    wd = envW env * 0.62
    cl = (40, 104, 40 + wd, envH env - 90)
    gy' = envH env - 170
    s = min ((envH env - 330) / 1.95) (wd * 0.3)
    cx = 40 + wd * 0.48
    gap = 1.6
    pts = pose (cur w) (ph w)
    scr i = let { (x, y) = at' pts i (0, 0); (a, b) = if mixUp w then at' offsets i (0, 0) else (0, 0) } in (cx + d2f (x + a) * s, gy' - d2f (y + b) * s * (if mixUp w then 0.86 else 1))
    x0 = wd + 80
    rw = envW env - x0 - 40
    y3 = 508
    q = cur w
    numbers = [("step length / leg length", strideOf (halfStep q) / 2, 0.55), ("steps per second", 2 * cadence q, 3.4), ("bounce", bounce q, 1), ("lean [degrees]", lean q * 180 / pi, 28), ("swing of the arms", armSwing q, 1)]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "body_motion" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  Ch c | c >= '1' && c <= '4' -> pure (use (fromEnum c - 49))
  ArrL -> pure (mv g { halfStep = clampv (halfStep g - 0.02) 0.06 0.31 })
  ArrR -> pure (mv g { halfStep = clampv (halfStep g + 0.02) 0.06 0.31 })
  ArrU -> pure (mv g { cadence = clampv (cadence g + 0.1) 0.3 1.7 })
  ArrD -> pure (mv g { cadence = clampv (cadence g - 0.1) 0.3 1.7 })
  Ch 'z' -> pure (mv g { lean = clampv (lean g - 0.04) (-0.15) 0.5 })
  Ch 'x' -> pure (mv g { lean = clampv (lean g + 0.04) (-0.15) 0.5 })
  Ch 'b' -> pure (mv g { bounce = clampv (bounce g - 0.1) 0 1 })
  Ch 'm' -> pure (mv g { bounce = clampv (bounce g + 0.1) 0 1 })
  Ch 'v' -> pure w { bones = not (bones w) }
  Ch 'c' -> pure w { mixUp = not (mixUp w), autoOn = False }
  _ | Just _ <- clickOf env ev -> pure (use ((preset w + 1) `mod` 4))
  _ -> pure w
  where g = aim w
        mv q = w { aim = q, autoOn = False }
        use k = w { preset = k, aim = gaitAt k, autoOn = False }

-- ---------- やってみよう ----------
-- 1. V で線を消して、13 個の点だけにしよう。止まっているときと、動いているときで、見え方はどうちがう？
-- 2. 「futsuu ni（ふつうに）」から、前かがみ（X）だけをかえよう。歩幅も速さも同じなのに、印象はどう動く？
-- 3. C で点の場所をまぜると、1 つ 1 つの動きは同じなのに、人に見える？
-- 4. つかれている人、荷物が重い人、足もとを見ている人。「しょんぼり」以外に、同じ歩き方になる理由は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 周期たつと、13 個の点はすべて元の場所（体から見て）にもどる", length (pose q 0.13) == 13 && and [ near a c 1e-9 && near b d 1e-9 | ((a, b), (c, d)) <- zip (pose q 0.13) (pose q 1.13) ])
  , ("動きはどこでもつながっている（1/2000 周期で 0.01 より大きく飛ばない）", jump < 0.01 && jump > 1e-4)
  , ("足が地面についている間、足は世界の中で動かない（すべらない）", slip 0.25 < 1e-12 && slip 0.14 < 1e-12)
  , ("前かがみだけをかえても、1 歩の長さは同じ。頭の場所は変わる", near (stepLen bent) (stepLen q) 1e-9 && near (stepLen q) (strideOf (halfStep q) / 2) 1e-9 && abs (headX bent - headX q) > 0.2 && stepLen q { halfStep = 0.3 } > stepLen q + 0.05)
  , ("太もも・すね・うでの長さは、いつも変わらない", and [ all (\(u, v, l) -> near (dist (at' p u (9, 9)) (at' p v (0, 0))) l 2e-3) [(4, 5, 0.5), (5, 6, 0.5), (1, 2, 0.32), (2, 3, 0.3), (11, 12, 0.5)] && snd (at' p 6 (0, -9)) >= -1e-9 && fst (at' p 5 (-9, 0)) >= -0.6
      | (_, g) <- presets, i <- [0 .. 99 :: Int], let p = pose g (i2d i / 100) ])
  , ("模型では「はずむように」が「とぼとぼと」より元気に見える", look livelyW (gaitAt 1) > look livelyW (gaitAt 2) + 2)
  , ("合成の評価 40 人 × 120 の歩き方から、植えた重みがもどる", length fit == 6 && and (drop 1 (zipWith (\a b -> abs (a - b) < 0.25) fit livelyW)) && abs (at' livelyW 4 0) > 1) ]
  where
    q = gaitAt 0
    dist (a, b) (c, d) = sqrt ((a - c) ^ (2 :: Int) + (b - d) ^ (2 :: Int))
    frames = [ pose q (i2d i / 2000) | i <- [0 .. 2000 :: Int] ]
    jump = maxOf (concat (zipWith (zipWith dist) frames (drop 1 frames)))
    slip h = let xs = [ fst (foot h p) + p * strideOf h | i <- [1 .. 59 :: Int], let p = i2d i / 60 * duty ] in maxOf (map (\x -> abs (x - at' xs 0 9)) xs)
    stepLen g = abs (land 0 - land 1)
      where land k = let p = 1 - 0.5 * i2d k in fst (at' (pose g p) (6 + 6 * k) (0, 0)) + p * strideOf (halfStep g)
    bent = q { lean = 0.4 }
    headX g = fst (at' (pose g 0.1) 0 (0, 0))

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
-- ---- 長方形 (x0, y0, x1, y1) からはみ出した部分を切る（へこみのない多角形だけ）
type Clip = (Float, Float, Float, Float)

clipP :: Clip -> [(Float, Float)] -> [(Float, Float)]
clipP (x0, y0, x1, y1) = cut fst x0 1 . cut fst x1 (-1) . cut snd y0 1 . cut snd y1 (-1)
  where
    cut f v s ps = case ps of
      [] -> []
      _ -> concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
      where
        inside p = s * (f p - v) >= (0 :: Float)
        edge p q | inside p && inside q = [p]
                 | inside p = [p, meet p q]
                 | inside q = [meet p q]
                 | otherwise = []
        meet p@(a, b) q@(c, d) = let t = (v - f p) / (f q - f p) in (a + (c - a) * t, b + (d - b) * t)

polyC :: Clip -> Float -> RGB -> [(Float, Float)] -> Picture
polyC cl a c = polyA a c . clipP cl

boxC :: Clip -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
boxC cl a c x y w h = polyC cl a c [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]

glowC :: Clip -> Float -> Float -> Float -> RGB -> Double -> Picture    -- 切りとった光
glowC cl@(x0, y0, x1, y1) x y r c a
  | x - r >= x0 && x + r <= x1 && y - r >= y0 && y + r <= y1 = glowAt x y r c a
  | not (r > 0.5) || not (a > 0) = Blank
  | otherwise = Pictures [ polyC cl (255 * b) c (ellPts x y (2 * q) (2 * q)) | (q, b) <- glowRings r a ]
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

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- ---- 連立一次方程式（部分ピボットつきの消去法）と最小二乗法
solveLin :: [[Double]] -> [Double] -> [Double]
solveLin a b = go 0 (V.fromList [ U.fromList (r ++ [v]) | (r, v) <- zip a b ])
  where
    n = length b
    go c m
      | c >= n = [ (m V.! i) U.! n / (m V.! i) U.! i | i <- [0 .. n - 1] ]
      | abs (row U.! c) < 1e-12 = replicate n 0
      | otherwise = go (c + 1) (V.imap (\r u -> if r == c then u else let f = u U.! c / row U.! c in U.zipWith (\x y -> x - f * y) u row) m1)
      where p = foldl' (\q r -> if abs ((m V.! r) U.! c) > abs ((m V.! q) U.! c) then r else q) c [c + 1 .. n - 1]
            m1 = m V.// [(c, m V.! p), (p, m V.! c)]
            row = m1 V.! c

lsFit :: [[Double]] -> [Double] -> [Double]   -- X·w ≒ y の w（正規方程式）
lsFit x y = solveLin [ [ sumOf (zipWith (*) a b) | b <- cs ] | a <- cs ] [ sumOf (zipWith (*) a y) | a <- cs ]
  where cs = transpose x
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
