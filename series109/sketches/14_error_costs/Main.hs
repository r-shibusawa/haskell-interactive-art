-- ============================================
-- 14 95 % 正しくても ─ 町の 2000 の灯りの中から、めったにない「まれな状態」をさがす装置。知らせが鳴った灯りのうち、本当に当たりなのは何割？
--   当たりの割合 = 割合 × 見つける力 ÷（割合 × 見つける力 + (1 − 割合) × まちがって鳴る割合）
-- ↑↓ 本当の割合　← → しきい値　G グループの見方　N（クリック） 別の町　W 並べかえ　A 自動　R 最初から　S 画像を保存
-- （合成のデータ。「95 % 正しい」= 状態のある灯りの 95 % で鳴り、ない灯りの 95 % で鳴らない、という意味で使う）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nPop :: Int                                   -- 灯りの数
nPop = 2000

sep, shiftB :: Double
sep = 3.2897                                  -- 2 つの点数の山のはなれ方（しきい値 1.645 で、ちょうど 95 % と 95 %）
shiftB = 0.5                                  -- ★ グループ B は、状態がなくても点数が少し高めに出る（装置のくせ）

prevs :: [Double]                             -- ★ 本当の割合のえらび方
prevs = [0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5]

data Lamp = Lamp { lSt :: !Bool, lG :: !Int, lR, lSc :: !Double }    -- 本当に状態があるか、グループ、並べる順、装置の点数

data Cnt = Cnt { tp, fp, fn, tn :: !Int }     -- 当たり、まちがい、見のがし、静かで正しい

data World = World { autoOn :: !Bool, pI :: !Int, th :: !Double, seed :: !Int, town :: [Lamp], grp, sorted :: !Bool, tm :: !Double }

main :: IO ()
main = runSketch (sketch "109-14 95 percent right, but" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = build (World True 1 1.645 1 [] False False 0)

prevOf :: World -> Double
prevOf w = at' prevs (pI w) 0.01

build :: World -> World
build w = w { town = makeTown nPop (prevOf w) (seed w) (if grp w then shiftB else 0) }

-- 状態のある灯りをちょうど n × prev 個えらび、点数をつける
makeTown :: Int -> Double -> Int -> Double -> [Lamp]
makeTown n prev sd sh = orderBy lR (withSeed (sd * 61 + 14) (mapM one [0 .. n - 1]))
  where
    m = jsRound (i2d n * prev)
    one i = do { z <- randn; r <- rnd; pure (Lamp (i < m) (i `mod` 2) r (z + (if i < m then sep else 0) + (if odd i then sh else 0))) }

normCdf :: Double -> Double                   -- 標準正規分布の累積確率（誤差 1.5e-7 以下の近似式）
normCdf z = if z >= 0 then 1 - p else p
  where t = 1 / (1 + 0.2316419 * abs z)
        p = 0.3989422804 * exp (-z * z / 2) * t * (0.31938153 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429))))

tpr, fpr :: Double -> Double -> Double        -- 見つける力：状態のある灯りで鳴る割合／まちがって鳴る割合（しきい値、くせ）
tpr q sh = 1 - normCdf (q - sep - sh)
fpr q sh = 1 - normCdf (q - sh)

ppv :: Double -> Double -> Double -> Double   -- 鳴ったうちの、本当の当たり
ppv p t f = p * t / max 1e-300 (p * t + (1 - p) * f)

count :: Double -> [Lamp] -> Cnt
count q = foldl' one (Cnt 0 0 0 0)
  where one c e | lSc e > q = if lSt e then c { tp = tp c + 1 } else c { fp = fp c + 1 }
                | lSt e = c { fn = fn c + 1 }
                | otherwise = c { tn = tn c + 1 }

ratio :: Int -> Int -> Double                 -- a ÷ (a + b)
ratio a b = i2d a / i2d (max 1 (a + b))

step :: Double -> World -> World
step dt w | not (autoOn w) = w
          | tm w + dt <= 7 = w { tm = tm w + dt }
          | grp w = build w { tm = 0, grp = False, pI = 1 }
          | pI w == 1 = build w { tm = 0, pI = 4 }
          | pI w == 4 = build w { tm = 0, pI = 6 }
          | otherwise = build w { tm = 0, pI = 3, grp = True }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "95 % right, but... : searching for a rare state"
      ("UP DOWN true share " ++ fmtN (100 * p) 1 ++ " %   LEFT RIGHT threshold " ++ fmtN q 2 ++ "   G groups" ++ (if grp w then " (A and B)" else "") ++ "   N other town   W sort   A auto   R restart   S save")
  -- ---- 町の灯り
  , panelBox x0 y0 wd h, Pictures (zipWith lamp [0 ..] list)
  , if grp w then Pictures (seg 1.5 dimc x0 (y0 + h / 2) (x0 + wd) (y0 + h / 2) : [ Pictures [boxR 225 6 night (x0 + 6) (y - 15) 84 22, note s (x0 + 14) (y + 1) cream 14 L] | (s, y) <- [("group A", y0 + 20), ("group B", y0 + h / 2 + 20)] ]) else Blank
  , Pictures (keys x0 [(coral, "rang: true " ++ show (tp c)), (amberc, "rang: false " ++ show (fp c)), (skyc, "missed " ++ show (fn c)), ((150, 138, 184), "quiet, right " ++ show (tn c))])
  , note ("Of " ++ show hits ++ " alarms, really true are") x0 (ly + 44) cream 18 L, note (show (jsRound (100 * pv)) ++ " %") (x0 + 390) (ly + 48) (if pv < 0.5 then amberc else okc) 36 L
  , noteFit ("Right in all: " ++ fmtN (100 * i2d (tp c + tn c) / i2d nPop) 1 ++ " %.  A device that never rings would be right in " ++ fmtN (100 * (1 - p)) 1 ++ " %") x0 (ly + 74) dimc 14 L (wd + 20)
  -- ---- 右上：点数の 2 つの山としきい値
  , plotAxes g "points of the device" "spread of the points (hills drawn with equal height)" [-2, 0, 2, 4, 6] []
  , Pictures [ boxA 90 amberc (gX g x) (gY g v) (gwd / 120 + 0.6) (gy g + gh g - gY g v) | (x, v) <- take 120 (hill 0), x > q ]
  , drawCurve g (hill 0) (180, 168, 214) 2.5, drawCurve g (hill sep) coral 2.5, if grp w then drawCurve g (hill shiftB) lilac 2 else Blank
  , seg 2 cream (gX g q) (gy g) (gX g q) (gy g + gh g), note "rings ->" (gX g q + 6) (gy g + 16) cream 14 L, note "state: no" (gX g (-3.3)) (gy g + 40) (200, 190, 226) 14 L, note "state: yes" (gX g 4.6) (gy g + 40) coral 14 L
  , note ("finds " ++ fmtN (100 * t) 1 ++ " % of true ones,  rings falsely for " ++ fmtN (100 * f) 1 ++ " %") gx' yy cream 14 L
  , if grp w then groups else shares
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (p, q) = (prevOf w, th w)
    c = count q (town w)
    hits = tp c + fp c
    pv = ratio (tp c) (fp c)
    (t, f) = (tpr q 0, fpr q 0)
    (x0, y0, wd, h) = (40, 104, envW env * 0.52, envH env - 250)
    (cw, ch) = (wd / 50, h / 40)
    big = min cw ch
    rank e = (if lSc e > q then (if lSt e then 0 else 1) else if lSt e then 2 else 3) + (if grp w then 4 * lG e else 0) :: Int
    list | sorted w = orderBy rank (town w)
         | grp w = orderBy lG (town w)
         | otherwise = town w
    many = tp c > 150
    lamp i e
      | lSc e > q = if lSt e then Pictures [if many then Pictures [dotA 40 coral x y (big * 2.4), dotA 60 coral x y (big * 1.6)] else glowAt x y (big * 1.5) coral 0.9, dot coral x y (big * 0.95)] else dot amberc x y (big * 0.72)
      | lSt e = dot skyc x y (big * 0.85)
      | otherwise = box (104, 92, 140) (x - big * 0.16) (y - big * 0.16) (big * 0.32) (big * 0.32)       -- 静かな灯りは、軽く描くために小さな四角
      where x = x0 + (i2f (i `mod` 50) + 0.5) * cw
            y = y0 + (i2f (i `div` 50) + 0.5) * ch
    ly = y0 + h + 28
    keys _ [] = []
    keys x ((k, s) : r) = Pictures [dot k (x + 6) (ly - 5) 11, note s (x + 17) ly cream 14 L] : keys (x + 17 + textW s 14 + 18) r
    gx' = x0 + wd + 70
    gwd = envW env - gx' - 40
    g = G gx' 126 gwd (envH env * 0.2) (-3.5) 7 0 0.46
    hill m = [ (v, 0.3989 * exp (-(v - m) ^ (2 :: Int) / 2)) | i <- [0 .. 120 :: Int], let v = -3.5 + 10.5 * i2d i / 120 ]
    yy = gy g + gh g + 62
    -- 割合と、当たりの割合の曲線
    k2 = G (gx' + 30) (yy + 42) (gwd - 30) (envH env - yy - 166) (-3) 0 0 1
    fm = ppv p t f
    (px, py) = (gX k2 (logBase 10 p), gY k2 fm)
    shares = Pictures
      [ plotAxes k2 "true share (log)" "true ones among the alarms" [] [0, 0.5, 1], drawCurve k2 [ (l, ppv (10 ** l) t f) | i <- [0 .. 90 :: Int], let l = -3 + i2d i / 30 ] amberc 3
      , Pictures [ note s (gX k2 l) (gy k2 + gh k2 + 18) dimc 14 C | (l, s) <- [(-3, "0.1 %"), (-2, "1 %"), (-1, "10 %"), (0, "100 %")] ], seg 1 dimc (gx k2) (gY k2 0.5) (gx k2 + gw k2) (gY k2 0.5)
      , glowAt px py 26 cream 0.8, dot cream px py 12, note ("formula " ++ fmtN (100 * fm) 1 ++ " %,  counted in this town " ++ fmtN (100 * pv) 1 ++ " %") gx' (envH env - 52) amberc 15 L ]
    (ca, cb) = (count q (filter ((== 0) . lG) (town w)), count q (filter ((== 1) . lG) (town w)))
    groups = Pictures
      [ note "same device, same threshold: errors differ by group" gx' (yy + 38) cream 14 L
      , Pictures [ Pictures (note nm gx' y dimc 14 L : [ Pictures [note ab gx' (z + 13) cream 14 L, boxR 255 5 linec (gx' + 22) z (gwd - 100) 15, boxR 255 5 k (gx' + 22) z (max 2 ((gwd - 100) * d2f (clampv (v / top) 0 1))) 15, note (fmtN (100 * v) 1 ++ " %") (gx' + gwd) (z + 13) cream 14 R] | (i, (ab, k, v)) <- ixs [("A", amberc, fr ca), ("B", lilac, fr cb)], let z = y + 10 + i2f i * 22 ])
                 | (j, (nm, fr, top)) <- ixs [("rings falsely", \k -> ratio (fp k) (tn k), 0.3), ("misses", \k -> ratio (fn k) (tp k), 0.3), ("true ones among the alarms", \k -> ratio (tp k) (fp k), 1)], let y = yy + 74 + i2f j * 74 ]
      , note "'Right in all: ... %' alone hides this difference" gx' (envH env - 52) amberc 14 L ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "error_costs" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrU -> pure (build w { pI = min (length prevs - 1) (pI w + 1), autoOn = False })
  ArrD -> pure (build w { pI = max 0 (pI w - 1), autoOn = False })
  ArrL -> pure w { th = max (-1) (th w - 0.2), autoOn = False }
  ArrR -> pure w { th = min 5 (th w + 0.2), autoOn = False }
  Ch 'g' -> pure (build w { grp = not (grp w), autoOn = False })
  Ch 'n' -> pure (build w { seed = seed w + 1 })
  Ch 'w' -> pure w { sorted = not (sorted w) }
  _ | Just _ <- clickOf env ev -> pure (build w { seed = seed w + 1, autoOn = False })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 本当の割合が 1 % のとき、鳴った灯りの何割が当たり？　50 % なら？　装置は同じなのに、なぜ変わる？
-- 2. しきい値を右へ動かすと、まちがいはへる。かわりに何がふえる？
-- 3. 鳴らされた 1 人 1 人は、そのあと何をされるだろう。まちがいの害は、見のがしの害とどちらが大きい？
-- 4. ★ G のグループの見方で shiftB を変えよう。誤りを同じにするには、しきい値を分ける？　装置を直す？　使わない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("しきい値 1.645 で、見つける力 95 %・まちがって鳴る割合 5 %", near t 0.95 5e-4 && near f 0.05 5e-4)
  , ("手計算：割合 1 % なら 0.0095 ÷ (0.0095 + 0.0495) = 16.1 %。半分より小さい", near (ppv 0.01 0.95 0.05) (0.0095 / 0.059) 1e-12 && ppv 0.01 t f < 0.2)
  , ("割合 50 % なら 95 %", near (ppv 0.5 0.95 0.05) 0.95 1e-12)
  , ("2000 の町を 40 回数えた割合も、式と合う（3 ポイント以内）", tp c + fp c + fn c + tn c == 80000 && abs (ratio (tp c) (fp c) - ppv 0.01 t f) < 0.03 && tp c + fn c == 800)
  , ("本当の割合が高いほど、鳴ったうちの当たりはふえる", and (zipWith (\a b -> ppv b t f > ppv a t f) prevs (drop 1 prevs)))
  , ("しきい値を上げると、まちがいはへるが、見つける力も下がる", fpr 2.5 0 < f && tpr 2.5 0 < t)
  , ("装置のくせがあるグループ B では、まちがって鳴る割合が約 2.5 倍（式 12.6 % と 5 %）", rb > 2 * ra && abs (rb - fpr 1.645 shiftB) < 0.02 && abs (ra - f) < 0.02) ]
  where
    (t, f) = (tpr 1.645 0, fpr 1.645 0)
    c = add [ count 1.645 (makeTown nPop 0.01 s 0) | s <- [1 .. 40] ]
    add = foldl' (\(Cnt a b d e) (Cnt k l m n) -> Cnt (a + k) (b + l) (d + m) (e + n)) (Cnt 0 0 0 0)
    rate g = let k = add [ count 1.645 (filter ((== g) . lG) (makeTown nPop 0.05 s shiftB)) | s <- [1 .. 10] ] in ratio (fp k) (tn k)
    (ra, rb) = (rate 0, rate 1)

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

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ boxA 225 panelc (gx g) (gy g) (gw g) (gh g), frameBox 1 linec (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) cream 14 R, noteFit yl (gx g) (gy g - 9) cream 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legend :: Float -> Float -> [(RGB, String)] -> Picture                 -- 色と名前をたてに並べる
legend x y its = Pictures [ Pictures [seg 3 c x (yy - 5) (x + 18) (yy - 5), note s (x + 26) yy cream 14 L] | (i, (c, s)) <- ixs its, let yy = y + i2f i * 20 ]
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
