-- ============================================
-- 02 うれしいのに、さびしい ─ 卒業式の日、引っこしの日。快と不快が、いっしょにある気持ち
-- 「快 ─ 不快」の 1 本のものさしは、差（快 − 不快）しか残さない。快と不快を別々の 2 本の灯りにする模型と比べる
-- ← → 時間を動かす　↑↓ ちがう 1 日　マウスを押す（右の平面） 気持ちを置く　F 止める　A 自動　R 最初から　S 画像を保存
-- （入り混じった気持ちが「同時」なのか「すばやく入れかわる」のかは、研究でも議論がある）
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

type P2 = (Double, Double)                    -- (快, 不快)

days :: [(String, [(Double, String, Double, Double)])]    -- ★ 1 日の出来事 (時刻 0〜1, できごと, 快を足す, 不快を足す)
days =
  [ ("graduation day", [(0.08, "getting ready", 0.2, 0.05), (0.25, "photos with friends", 0.6, 0.1), (0.45, "the last song", 0.45, 0.6), (0.66, "waving at the gate", 0.3, 0.7), (0.86, "a call at night", 0.4, 0.15)])
  , ("moving day", [(0.1, "the empty room", 0.05, 0.6), (0.32, "loading the boxes", 0.15, 0.2), (0.52, "a new key", 0.75, 0.25), (0.74, "sunset in the window", 0.5, 0.5), (0.9, "a silent night", 0.1, 0.35)])
  , ("ordinary day", [(0.15, "morning toast", 0.15, 0), (0.4, "a small thing forgotten", 0, 0.15), (0.65, "the way home", 0.1, 0.05), (0.85, "a cup of tea", 0.15, 0)]) ]

fade :: Double                                -- ★ 1 つの出来事の余韻の長さ（1 日 = 1）
fade = 0.13

data World = World { autoOn :: !Bool, day :: !Int, now :: !Double, held :: !(Maybe P2), frozen :: !Bool }

main :: IO ()
main = runSketch (sketch "109-02 Mixed feelings" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True 0 0 Nothing False

dayAt :: Int -> (String, [(Double, String, Double, Double)])
dayAt d = at' days d ("", [])

-- 時刻 t の (快, 不快)（どちらも 0〜1）。出来事のあと、余韻が e^(−時間/fade) で消える
feel :: Int -> Double -> P2
feel d t = (clampv (sumOf [ p * k s | (e, _, p, _) <- evs, let s = t - e, s >= 0 ]) 0 1, clampv (sumOf [ q * k s | (e, _, _, q) <- evs, let s = t - e, s >= 0 ]) 0 1)
  where evs = snd (dayAt d)
        k s = min 1 (s / 0.03) * exp (-s / fade)

oneScale, mixedOf :: P2 -> Double
oneScale (p, q) = p - q                       -- 1 本のものさし：差だけが残る
mixedOf (p, q) = min p q                      -- 入り混じりの大きさ：小さいほうの灯り

-- 合成の評価者：「入り混じり」と「なんとも思わない」の 2 種類の状態を、1 本と 2 本のものさしで答える
pairPanel :: Int -> Int -> [(Bool, P2)]
pairPanel s n = withSeed s (mapM one [0 .. n - 1])
  where one i = do
          b <- fmap (\u -> 0.3 * (u - 0.5)) rnd
          let base = if odd i then 0.6 else 0.12
          z1 <- randn
          z2 <- randn
          pure (odd i, (base + b / 2 + 0.07 * z1, base - b / 2 + 0.07 * z2))

auc :: [(Bool, P2)] -> (P2 -> Double) -> Double    -- でたらめに選んだ 1 組を、正しく見分ける割合
auc o f = sumOf [ if u > v then 1 else if u == v then 0.5 else 0 | u <- a, v <- b ] / i2d (length a * length b)
  where a = [ f p | (k, p) <- o, k ]
        b = [ f p | (k, p) <- o, not k ]

aucOne, aucTwo :: Double                      -- 400 人分での、1 本と 2 本のものさしの成績
aucOne = auc (pairPanel 77 400) oneScale
aucTwo = auc (pairPanel 77 400) mixedOf

step :: Double -> World -> World
step dt w
  | not (autoOn w) || frozen w = w
  | t > 1.02 = w { held = Nothing, now = 0, day = (day w + 1) `mod` length days }
  | otherwise = w { held = Nothing, now = t }
  where t = now w + dt / 16

-- 灯り：v が明るさ
flame :: Float -> Float -> Float -> Double -> RGB -> String -> Double -> Picture
flame x y s v c nm t = Pictures
  [ glowAt x y (s * (0.6 + 1.6 * d2f v)) c (0.15 + 0.6 * v), boxR 255 6 (mixCol night c 0.25) (x - s * 0.24) (y + s * 0.2) (s * 0.48) (s * 0.75)
  , Pictures [ polyA 255 (mixCol c (255, 255, 255) 0.25) [side 1 a, side 1 b, side (-1) b, side (-1) a] | (a, b) <- zip angs (drop 1 angs) ]
  , note (nm ++ "  " ++ fmtN v 2) x (y + s * 1.18) c 17 C ]
  where
    angs = [ i2f i / 15 * pi | i <- [0 .. 15 :: Int] ] :: [Float]
    (h, wd) = (s * d2f (0.15 + 0.75 * v), s * d2f (0.1 + 0.3 * v))
    sw = d2f (sin (t * 2.1 + realToFrac x)) * wd * 0.12
    side m a = let u = (1 - cos a) / 2 in (x + m * sin a * wd * 0.5 * (0.3 + 0.7 * u) + sw * (1 - u), y + s * 0.2 - h * (1 - u))

planeOf :: Env -> G
planeOf env = G (envW env - 60 - sz) 124 sz sz 0 1 0 1
  where sz = min (envW env * 0.36) (envH env - 340)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Happy, and yet sad: one ruler, or two lamps"
      ("LEFT RIGHT move the time   UP DOWN another day (" ++ fst (dayAt (day w)) ++ ")   press the mouse (right plane): put a feeling   F " ++ (if frozen w then "go on" else "stop") ++ "   A auto   R restart   S save")
  , flame (40 + wd * 0.3) y0 s (fst m) amberc "pleasant" t, flame (40 + wd * 0.7) y0 s (snd m) skyc "unpleasant" t
  , note (case (held w, reverse [ nm | (e, nm, _, _) <- snd (dayAt (day w)), now w >= e ]) of { (Just _, _) -> "a feeling put with the mouse"; (_, nm : _) -> "\"" ++ nm ++ "\""; _ -> "(the day begins)" }) (40 + wd / 2) 122 cream 20 C
  -- ---- 1 本のものさし
  , boxR 255 3 linec 70 (yb - 3) (wd - 60) 6, box dimc (40 + wd / 2 - 1) (yb - 12) 2 24
  , note "unpleasant" 70 (yb - 16) skyc 14 L, note "pleasant" (40 + wd - 30) (yb - 16) amberc 14 R, glowAt pX yb 26 cream 0.6, dot cream pX yb 17
  , note ("one ruler: pleasant - unpleasant = " ++ fmtN one 2) (40 + wd / 2) (yb + 32) cream 16 C
  -- ---- 1 日の流れ
  , plotAxes g "time of the day" "two lamps (amber pleasant, sky unpleasant)" [] [0, 0.5, 1]
  , drawCurve g [ (x, a) | (x, (a, _)) <- flow ] amberc 3, drawCurve g [ (x, b) | (x, (_, b)) <- flow ] skyc 3
  , if held w == Nothing then seg 1.5 cream (gX g (now w)) (gy g) (gX g (now w)) (gy g + gh g) else Blank
  -- ---- 右：快 × 不快 の平面。同じ「差」の線
  , plotAxes h "strength of pleasant" "strength of unpleasant" [0, 0.5, 1] [0, 0.5, 1]
  , glowAt (gX h 0.85) (gY h 0.85) (gw h * 0.3) lilac 0.25, note "mixed feelings" (gX h 0.97) (gY h 0.93) lilac 14 R, note "neither" (gX h 0.03) (gY h 0.035) dimc 14 L
  , note "only unpleasant" (gX h 0.03) (gY h 0.93) skyc 14 L, note "only pleasant" (gX h 0.98) (gY h 0.035) amberc 14 R
  , linePA 150 1.5 lilac [ (gX h a, gY h b) | (_, (a, b)) <- flow ]
  , let { lo = max 0 one; hi = min 1 (1 + one) } in dashSeg 2 cream (gX h lo) (gY h (lo - one)) (gX h hi) (gY h (hi - one))
  , glowAt (gX h (fst m)) (gY h (snd m)) 40 cream 0.7, dot cream (gX h (fst m)) (gY h (snd m)) 15
  , note ("On the dashed line, the ruler always says " ++ fmtN one 2) xx yy cream 14 L
  , note "-> the ruler cannot tell where on the line you are" xx (yy + 22) dimc 14 L
  , note ("amount of mixing (the smaller lamp) " ++ fmtN (mixedOf m) 2) xx (yy + 48) lilac 14 L
  , note "400 synthetic ratings: 'mixed' or 'neither'?" xx (yy + 78) dimc 14 L
  , note ("one ruler " ++ pc aucOne ++ " % (guessing 50 %)   two lamps " ++ pc aucTwo ++ " %") xx (yy + 100) amberc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    t = secs env
    m = fromMaybe (feel (day w) (now w)) (held w)
    one = oneScale m
    wd = envW env * 0.46
    s = min 130 (envH env * 0.17)
    y0 = envH env * 0.36
    yb = y0 + s * 1.18 + 70
    pX = 40 + wd / 2 + d2f one * (wd - 60) / 2
    g = G 70 (yb + 78) (wd - 40) (envH env - yb - 78 - 74) 0 1 0 1
    flow = [ (x, feel (day w) x) | i <- [0 .. 240 :: Int], let x = i2d i / 240 ]
    h = planeOf env
    (xx, yy) = (gx h - 60, gy h + gh h + 64)
    pc v = show (jsRound (100 * v))

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "mixed_feelings" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure w { now = max 0 (now w - 0.02), held = Nothing, autoOn = False }
  ArrR -> pure w { now = min 1 (now w + 0.02), held = Nothing, autoOn = False }
  ArrU -> pure w { day = (day w + length days - 1) `mod` length days, now = 0, held = Nothing }
  ArrD -> pure w { day = (day w + 1) `mod` length days, now = 0, held = Nothing }
  Ch 'f' -> pure w { frozen = not (frozen w) }
  _ | Just (mx, my) <- dragOf env ev
    , let { h = planeOf env; x = realToFrac ((mx - gx h) / gw h); y = 1 - realToFrac ((my - gy h) / gh h) }
    , x >= 0 && x <= 1 && y >= 0 && y <= 1 -> pure w { held = Just (x, y), autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「the last song（最後の歌）」で F を押して止めよう。1 本のものさしは何と言っている？　2 本の灯りは？
-- 2. 右の平面で、同じ点線の上の 2 か所をくらべよう。ことばにすると、どうちがう？
-- 3. アンケートの「どちらでもない」に丸をつけた人には、どんな 2 種類の人がいそう？
-- 4. ★ days に「旅の最後の日」を作ろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ちがう 2 つの状態が、1 本のものさしでは同じ点になる", near (oneScale p) (oneScale q) 1e-12 && sqrt ((fst p - fst q) ^ (2 :: Int) + (snd p - snd q) ^ (2 :: Int)) > 0.8)
  , ("同じ 2 つの状態は、2 本の灯りなら見分けられる", mixedOf p - mixedOf q > 0.5)
  , ("1 日のどの時刻でも、灯りの明るさは 0〜1", and [ a >= 0 && a <= 1 && b >= 0 && b <= 1 | d <- [0 .. 2], (a, b) <- line d ])
  , ("卒業の日・引っこしの日には、両方が明るい時刻がある", maxOf (map mx [0 .. 2]) > 0.4)
  , ("ふつうの日は、入り混じりがずっと小さい", mx 2 < 0.1 && mx 0 > 4 * mx 2)
  , ("合成の評価 400 人分：1 本のものさしでは、当てずっぽう（50 %）と変わらない", length (pairPanel 77 400) == 400 && abs (aucOne - 0.5) < 0.09)
  , ("2 本なら、95 % より多く見分けられる", aucTwo > 0.95)
  , ("余韻は e^(−時間/" ++ show fade ++ ") で消える", near (snd (feel 0 0.99) / snd (feel 0 0.93)) (exp (-0.06 / fade)) 1e-9 && lastEv < 0.93) ]
  where
    p = (0.8, 0.7)
    q = (0.15, 0.05)
    line d = [ feel d (i2d i / 200) | i <- [0 .. 200 :: Int] ]
    mx d = maxOf (map mixedOf (line d))
    lastEv = maxOf [ e | (e, _, _, _) <- snd (dayAt 0) ]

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
