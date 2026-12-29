-- ============================================
-- 06 思い出の点数 ─ その瞬間ごとの気分（−1〜1）の「平均」と、あとで思い出したときの「点数」は同じ？
--   思い出の模型：点数 = w × いちばん強い所（ピーク） + (1 − w) × 終わり　　（長さは入っていない！）
-- ← → 2 つの 1 日の組　マウスでなぞる 気分の線をかく　↑↓ ピークの重み w　E 終わりをよくする　A 自動　R 最初から　S 画像を保存
-- （「ピークと終わりが効く」という報告は多いが、強さは場面によって変わる。ここでは、この教材で決めた模型として動かす）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', sortBy, transpose)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Duo = Duo { dNames :: (String, String), dA, dB :: [Double] }

duos :: [Duo]                                 -- ★ 2 つの 1 日（1 つの数 = 30 分）
duos =
  [ Duo ("cut it short", "end it gently") [-0.2, -0.4, -0.6, -0.8, -0.9, -0.85] [-0.2, -0.4, -0.6, -0.8, -0.9, -0.85, -0.6, -0.4, -0.25, -0.15]
  , Duo ("always fairly good", "a high point and a good end") (replicate 10 0.5) [0, -0.1, 0.1, 0.2, 0.9, 0.3, 0, 0.1, 0.4, 0.7]
  , Duo ("going down", "going up") [0.8, 0.7, 0.6, 0.4, 0.3, 0.1, 0, -0.1, -0.2, -0.3] [-0.3, -0.2, -0.1, 0, 0.1, 0.3, 0.4, 0.6, 0.7, 0.8]
  , Duo ("3 hours of fun", "6 hours of fun") [0.2, 0.5, 0.8, 0.6, 0.4, 0.5] [0.2, 0.2, 0.5, 0.5, 0.8, 0.8, 0.6, 0.6, 0.4, 0.4, 0.5, 0.5] ]

data World = World { autoOn :: !Bool, duo :: !Int, wPeak :: !Double, tm :: !Double, dayA, dayB :: [Double] }

main :: IO ()
main = runSketch (sketch "109-06 Peak and end" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = takeDuo (World True 0 0.5 0 [] [])

takeDuo :: World -> World
takeDuo w = w { dayA = dA d, dayB = dB d }
  where d = duoAt (duo w)

duoAt :: Int -> Duo
duoAt k = at' duos k (Duo ("", "") [0] [0])

peakOf, endOf :: [Double] -> Double
peakOf = foldl' (\b v -> if abs v > abs b then v else b) 0      -- いちばん強い瞬間（よくても、いやでも）
endOf = foldl' (\_ v -> v) 0

memory :: Double -> [Double] -> Double        -- 思い出の点数
memory w x = w * peakOf x + (1 - w) * endOf x

recall :: Double -> Int -> Int -> [Double]    -- 合成の回答 n 日分：模型 + ばらつき → [平均, ピーク, 終わり] の重みを回帰で取りもどす
recall w n s = lsFit (map fst o) (map snd o)
  where
    o = withSeed s (replicateR n one)
    one = do
      v0 <- rndRange (-0.6) 0.6
      x <- walk (10 :: Int) v0
      z <- randn
      pure ([meanOf x, peakOf x, endOf x], memory w x + 0.1 * z)
    walk k v = if k <= 0 then pure [] else do { z <- randn; let { v' = clampv (v + 0.35 * z) (-1) 1 }; rest <- walk (k - 1) v'; pure (v' : rest) }

fit :: [Double]
fit = recall 0.5 300 5

step :: Double -> World -> World
step dt w | not (autoOn w) = w
          | tm w + dt > 10 = takeDuo w { tm = 0, duo = (duo w + 1) `mod` length duos }
          | otherwise = w { tm = tm w + dt }

boxOf :: Env -> Int -> G                      -- 1 日のわく（0 が A、1 が B）
boxOf env i = G 70 (124 + i2f i * (h + 46)) (envW env * 0.56) h 0 12 (-1.3) 1.3
  where h = (envH env - 300) / 2

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "The score of a memory: the mean, or the peak and the end?"
      ("LEFT RIGHT pair of days   draw with the mouse   UP DOWN weight of the peak w = " ++ fmtN (wPeak w) 1 ++ "   E better end   A auto   R restart   S save")
  , oneDay 0 (fst (dNames d)) (dayA w), oneDay 1 (snd (dNames d)) (dayB w)
  , let g = boxOf env 1 in note "time of the day ->" (gx g + gw g) (gy g + gh g + 20) dimc 14 R
  -- ---- 右：3 つの数え方
  , Pictures [ Pictures
      [ note nm x0 y cream 16 L
      , Pictures [ Pictures [ boxR 255 4 (colOf i) (min mid (mid + l)) yy (max 2 (abs l)) 18, note (abOf i) x0 (yy + 14) (colOf i) 14 L, if v >= 0 then note (fmtN v 2) (mid + l + 6) (yy + 15) cream 14 L else note (fmtN v 2) (mid + l - 6) (yy + 15) cream 14 R ]
                 | (i, v) <- [(0, a), (1, b)], let { yy = y + 14 + i2f i * 26; l = d2f (clampv (v / top) (-1) 1) * (wd / 2 - 56) } ]
      , seg 1 dimc mid (y + 10) mid (y + 62)
      , note (if abs (a - b) < 0.005 then "-> the same" else "-> " ++ (if a > b then "A" else "B") ++ " is better") x0 (y + 82) (if a > b + 0.005 then skyc else if b > a + 0.005 then amberc else dimc) 14 L ]
      | (k, (nm, top, a, b)) <- ixs rows, let y = 128 + i2f k * 112 ]
  , if flipped then note "Another count, another order!" x0 y1 coral 17 L else note "This pair keeps its order in every count" x0 y1 dimc 14 L
  , note "weights recovered from 300 synthetic answers" x0 (y1 + 40) cream 14 L
  , Pictures [ Pictures [note nm x0 yy dimc 14 L, hbar (x0 + 60) (yy - 11) (wd - 230) 12 f lilac, note (fmtN f 2 ++ " (planted " ++ p ++ ")") (x0 + wd) yy cream 14 R] | (i, (nm, p, f)) <- ixs (zip3 ["mean", "peak", "end"] ["0", "0.5", "0.5"] fit), let yy = y1 + 66 + i2f i * 26 ]
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    d = duoAt (duo w)
    t = secs env
    play = if autoOn w then clampv (tm w / 6) 0 1 else 1
    colOf i = if i == (0 :: Int) then skyc else amberc
    abOf i = if i == (0 :: Int) then "A" else "B"
    x0 = envW env * 0.56 + 110
    wd = envW env - x0 - 40
    mid = x0 + wd / 2
    rows = [ ("sum of moods (over the hours)", 3.5, sumOf (dayA w) / 2, sumOf (dayB w) / 2), ("mean of moods", 1, meanOf (dayA w), meanOf (dayB w)), ("score of the memory (model)", 1, memory (wPeak w) (dayA w), memory (wPeak w) (dayB w)) ]
    sg = [ signum (jsRound ((a - b) * 200)) | (_, _, a, b) <- rows ]
    flipped = case sg of { [p, q, r] -> p * r < 0 || q * r < 0; _ -> False }
    y1 = 128 + 3 * 112 + 14
    oneDay i nm x = Pictures (
      [ panelBox (gx g) (gy g) (gw g) (gh g), note (abOf i ++ "  " ++ nm ++ " (" ++ fmtN (i2d n / 2) (if odd n then 1 else 0) ++ " hours)") (gx g) (gy g - 8) (colOf i) 16 L, seg 1 linec (gx g) (gY g 0) (gx g + gw g) (gY g 0) ]
      ++ [ Pictures [glowAt cx y (cw * 0.8) (moodCol v) 0.45, boxR 90 5 (moodCol v) (cx - cw * 0.36) (min y (gY g 0)) (cw * 0.72) (max 2 (abs (y - gY g 0))), lampCritter cx y (cw * 0.5) v (abs v - 0.4) (t + i2d k)]
         | (k, v) <- ixs x, i2d k / 12 <= play, let { cx = cxOf k; y = gY g v } ]
      ++ (if play <= 0.98 then [] else if pk == n - 1 then [mark pk coral "peak at the end"] else [mark pk coral "peak", mark (n - 1) lilac "end"]))
      where
        g = boxOf env i
        n = length x
        cw = gw g / 12
        cxOf k = gx g + (i2f k + 0.5) * cw
        pk = fromMaybe 0 (elemIndex (peakOf x) x)
        mark k c s = let { v = at' x k 0; y = gY g v } in Pictures [ringAt 3 c (cxOf k) y (cw * 0.86), note s (cxOf k) (max (gy g + 18) (min (gy g + gh g - 8) (y + (if v > 0 then cw * 0.75 else -cw * 0.56)))) c 14 C]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "peak_end" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure (takeDuo w { duo = (duo w + length duos - 1) `mod` length duos, autoOn = False })
  ArrR -> pure (takeDuo w { duo = (duo w + 1) `mod` length duos, autoOn = False })
  ArrU -> pure w { wPeak = min 1 (wPeak w + 0.1) }
  ArrD -> pure w { wPeak = max 0 (wPeak w - 0.1) }
  Ch 'e' -> let up x = modifyAt (length x - 1) (\v -> min 1 (v + 0.2)) x in pure w { dayA = up (dayA w), dayB = up (dayB w), autoOn = False }
  _ | Just p <- dragOf env ev -> pure (edit 1 p (edit 0 p w))
  _ -> pure w
  where
    edit i (mx, my) u
      | my > gy g && my < gy g + gh g && k >= 0 && k < length x = if i == 0 then u { dayA = x', autoOn = False } else u { dayB = x', autoOn = False }
      | otherwise = u
      where g = boxOf env i
            x = if i == 0 then dayA u else dayB u
            k = floor ((mx - gx g) / gw g * 12) :: Int
            x' = modifyAt k (const (clampv (1.3 - 2.6 * realToFrac ((my - gy g) / gh g)) (-1) 1)) x

-- ---------- やってみよう ----------
-- 1. 1 組目：B は、いやな時間が長いのに、思い出の点数は B のほうがよい。あなたなら、どちらの 1 日を選ぶ？
-- 2. 4 組目：長さが 2 倍でも、平均も思い出の点数も同じ。合計だけがちがう。どの数え方が大事？
-- 3. マウスで線をかいて「平均はよいのに、思い出は悪い」1 日を作ろう
-- 4. ★ 終わりを「最後の 1 時間の平均」にすると、結果は変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1 組目：B はいやな時間を足しただけなので、合計は B のほうが悪い", take (length pa) pb == pa && all (< 0) (drop (length pa) pb) && length pb > length pa && sumOf pb < sumOf pa - 1)
  , ("それなのに、思い出の点数は B のほうがよい（順番が逆）", memory 0.5 pb > memory 0.5 pa + 0.2)
  , ("2 組目：平均は A が上、思い出の点数は B が上", meanOf qa > meanOf qb + 0.1 && memory 0.5 qb > memory 0.5 qa + 0.1)
  , ("3 組目：同じ気分を逆の順にならべただけ。平均は同じで、思い出だけがちがう", near (meanOf ua) (meanOf ub) 1e-12 && memory 0.5 ub > memory 0.5 ua + 0.3)
  , ("4 組目：長さが 2 倍でも、平均と思い出の点数は同じ。合計は 2 倍", near (meanOf va) (meanOf vb) 1e-12 && near (memory 0.5 va) (memory 0.5 vb) 1e-12 && near (sumOf vb) (2 * sumOf va) 1e-12 && sumOf va > 1)
  , ("手計算：[0.2, −0.9, 0.4] で w = 0.5 → 0.5·(−0.9) + 0.5·0.4 = −0.25", near (memory 0.5 [0.2, -0.9, 0.4]) (-0.25) 1e-12)
  , ("合成の回答から、平均 0・ピーク 0.5・終わり 0.5 の重みがもどる", length fit == 3 && and (zipWith (\a b -> abs (a - b) < 0.08) fit [0, 0.5, 0.5]))
  , ("植える重みをかえると、もどる重みも変わる", let f = recall 0.8 300 6 in at' f 1 0 > at' f 2 0 + 0.4) ]
  where
    [(pa, pb), (qa, qb), (ua, ub), (va, vb)] = [ (dA p, dB p) | p <- take 4 duos ]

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
-- ---- 灯りの生きもの（ちょうちんのような体。顔の表情ではなく、灯りの色・明るさ・体ののびで気分を表す：この教材の決めごと）
lampCritter :: Float -> Float -> Float -> Double -> Double -> Double -> Picture    -- s 大きさ、v 快・不快、a 覚醒（−1〜1）、t 時刻
lampCritter x y s v a t = lampCol x y s a t (moodCol (clampv v (-1) 1))

lampCol :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture           -- 色を決めて描く
lampCol x y s a t c = Pictures
  [ glowAt x yy (s * d2f (1.1 + 0.7 * k)) c (0.25 + 0.35 * k)
  , ell 90 (16, 12, 34) x (y + s * 0.56) (s * (0.8 - 0.2 * hop / s)) (s * 0.12)
  , ell 255 (mixCol c (255, 255, 255) 0.15) x yy w (s * st)
  , lineP lw edge (closed (ellPts x yy (w * 0.5) (s * st * 0.98))), lineP lw edge [(x, yy - s * st * 0.49), (x, yy + s * st * 0.49)]
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.17) (yy - s * st * 0.55) (s * 0.34) (s * 0.09)
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.15) (yy + s * st * 0.46) (s * 0.3) (s * 0.08)
  , dot (40, 28, 56) (x - s * 0.14) (yy - s * 0.02) (s * 0.075), dot (40, 28, 56) (x + s * 0.14) (yy - s * 0.02) (s * 0.075) ]
  where
    k = 0.5 + 0.5 * clampv a (-1) 1
    hop = d2f (abs (sin (t * (1.5 + 2 * k))) * 0.16 * k) * s
    st = d2f (1 + 0.12 * (k - 0.5) + 0.03 * sin (t * (1.5 + 3 * k)))
    yy = y - hop
    w = s * 0.86 / st
    lw = max 1 (s * 0.012)
    edge = mixCol c night 0.35
    closed ps = ps ++ take 1 ps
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
