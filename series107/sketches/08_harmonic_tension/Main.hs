-- ============================================
-- 08 緊張と解決 ─ 和音の並びを、山の稜線のような「緊張の曲線」にする。V（ソシレ）から I（ドミソ）へ帰ると、ふっと下がる。
-- 緊張 = 0.5·（中心からの遠さ）+ 0.25·（和音の濁り）+ 0.25·（導音シがあれば 1）。この教材で決めた模型で、公式の測定値ではない。
-- 遠さ = 1 − 構成音の「落ち着き」の平均（ド 1、ソ 0.8、ミ 0.7、レ・ファ・ラ 0.3、シ 0.1、ほか 0）。濁りは 03 と同じぶつかりの合計。
-- 1〜4 並び　N 並びを作る　← → 調を半音ずらす　↑↓ 速さ　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

calm :: [Double]                              -- ★ 中心から数えた 12 の音の「落ち着き」
calm = [1, 0, 0.3, 0, 0.7, 0.3, 0, 0.8, 0, 0.3, 0, 0.1]

wFar, wMud, wLead :: Double                   -- ★ 遠さ・濁り・導音の重み
wFar = 0.5
wMud = 0.25
wLead = 0.25

chords :: [(String, [Int])]                   -- 和音：根音からの、鍵盤の番号
chords = [("I", [0, 4, 7]), ("ii", [2, 5, 9]), ("iii", [4, 7, 11]), ("IV", [5, 9, 12]), ("V", [7, 11, 14]), ("V7", [7, 11, 14, 17]), ("vi", [9, 12, 16]), ("vii dim", [11, 14, 17])]

progs :: [(String, [String])]                 -- 帰ってくる、まわりつづける、肩すかし、終わらない
progs =
  [ ("coming home", ["I", "IV", "V", "I", "I", "ii", "V7", "I"]), ("going round", ["I", "vi", "ii", "V7", "I", "vi", "ii", "V7"])
  , ("deceptive", ["I", "IV", "V", "vi", "I", "ii", "V7", "vi"]), ("never ending", ["I", "ii", "IV", "V", "I", "iii", "IV", "V7"]) ]

pcN :: [String]
pcN = ["C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B"]

notesOf :: String -> [Int]
notesOf n = fromMaybe [] (lookup n chords)

mudOf :: [Int] -> Double                      -- 和音の濁り 0〜1：根音を 261.6 Hz に置いて（転回や音域の影響をよける）、倍音 6 本ずつのぶつかりを足す
mudOf ch = clampv (roughSum (concat [ partialsOf (261.6 * 2 ** (i2d (m - r) / 12)) 6 2 0.88 | m <- ch ]) / 10) 0 1
  where r = at' ch 0 0

data Tn = Tn { far, mud, lead, allT :: !Double }

tension :: [Int] -> Int -> Tn                 -- ch は鍵盤の番号の列、tonic は中心の音
tension ch tonic = Tn f m l (wFar * f + wMud * m + wLead * l)
  where
    pc = [ (m' - tonic) `mod` 12 | m' <- ch ]
    f = 1 - meanOf [ at' calm p 0 | p <- pc ]
    m = mudOf ch
    l = if 11 `elem` pc then 1 else 0

table :: [(String, Tn)]                       -- 8 つの和音の緊張（1 回だけ計算）
table = [ (n, tension ch 0) | (n, ch) <- chords ]

tnOf :: String -> Tn
tnOf n = fromMaybe (Tn 0 0 0 0) (lookup n table)

makeProg :: Int -> [String]                   -- 種から並びを作る。最後はいつも V7 → I
makeProg sd = withSeed (8000 + sd) (go (5 :: Int) "I") ++ ["V7", "I"]
  where
    go n c = if n <= 0 then pure [c] else do { let { r = fromMaybe ["I"] (lookup c nx) }; j <- rndInt (length r); fmap (c :) (go (n - 1) (at' r j "I")) }
    nx = [("I", ["ii", "IV", "vi", "V"]), ("ii", ["V", "V7", "vii dim"]), ("iii", ["vi", "IV"]), ("IV", ["V", "V7", "ii", "I"]), ("V", ["I", "I", "vi"]), ("V7", ["I", "I", "vi"]), ("vi", ["ii", "IV", "iii"]), ("vii dim", ["I"])]

ridge :: [String] -> Double -> Double         -- 和音のあいだを、なめらかにつなぐ
ridge cs = \q -> let { i = floorI q; f = q - i2d i; s = f * f * f * (f * (f * 6 - 15) + 10) } in v i + (v (i + 1) - v i) * s
  where { ts = U.fromList (map (allT . tnOf) cs); v i = if U.null ts then 0 else ts U.! clampI i 0 (U.length ts - 1) }

data World = World { com :: !Com, prog :: !Int, made :: [String], keyS :: !Int, beat, pos :: !Double, lastK, seed :: !Int, glide :: !Double }

stars :: [(Double, Double, Double, Double)]
stars = withSeed 88 (replicateR 90 (do { a <- rnd; b <- rnd; c <- rnd; d <- rnd; pure (a, b, 0.5 + 1.6 * c, d * 6.28) }))

main :: IO ()
main = runSketch (sketch "107-08 Tension and release" (startW com0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> pure (startW com0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "harmonic_tension" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

startW :: Com -> World
startW c = World c { cAuto = True } 0 [] 0 1.25 0 (-1) 0 (allT (tnOf "I"))

chordsOf :: World -> [String]
chordsOf w = if prog w == 4 && not (null (made w)) then made w else snd (at' progs (prog w `mod` 4) ("", []))

step :: Env -> Double -> World -> (World, [Snd])
step _ dt w0 = (w1 { lastK = k, glide = glide w1 + (allT (tnOf nm) - glide w1) * ease dt 0.18 }, if k /= lastK w1 then notes else [])
  where
    p = pos w0 + min 0.1 dt / beat w0
    w1 = if p >= 8.6 then w0 { pos = 0, lastK = -1, prog = if cAuto (com w0) then (prog w0 + 1) `mod` 4 else prog w0 } else w0 { pos = p }
    k = min 7 (floorI (pos w1))
    nm = at' (chordsOf w1) k "I"
    ch = [ 48 + m + keyS w1 | m <- notesOf nm ]
    hz m = 440 * 2 ** (i2d (m - 69) / 12)
    notes = [ Tone (partialsOf (hz m) 5 2 0.45) (i2d i * 0.018) (beat w1 * 1.05) 0.03 0.26 | (i, m) <- ixs ch ] ++ [ Tone [(hz (at' ch 0 48 - 12), 1)] 0 (beat w1) 0.03 0.25 ]

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Tension and release" "1-4 choose a progression   N make one   LEFT RIGHT shift the key   UP DOWN tempo   A auto   R restart   Q sound   S save" ]
  -- ---- 上：稜線（高さ = 緊張）。歩いている灯り
  ++ [ dotA (60 + 60 * d2f (sin (now / 1.4 + ph))) ink (d2f a * envW env) (y0 + d2f b * h * 0.5) (d2f c) | (a, b, c, ph) <- stars ]
  ++ [ gradFill 14 (\t -> let (ca, a1, cb, a2) = layer l in colA (255 * (a1 + (a2 - a1) * d2f t)) (mixCol ca cb t)) y0 (y0 + h)
         [ (x, yAt (rg (clampv (q - i2d l * 0.35) 0 7) + i2d l * 0.05 + i2d l * 0.03 * sin (f2d x / 70 + i2d l * 2))) | x <- takeWhile (<= envW env) (iterate (+ 8) 0), let q = clampv (f2d ((x - 70) / (envW env - 160)) * 7.4) 0 7 ]
     | l <- [2, 1, 0 :: Int] ]
  ++ [ linePA 200 2 ink [ (xAt q, yAt (rg q)) | q <- range' 0 7 0.05 ] ]
  ++ [ Pictures [seg 160 1 linec px py px (y0 + h), say nm px (y0 + h - 14) (if i == k then ink else dimc) (if i == k then 28 else 19) C, if i <= k then glowDot px py 4 brass 30 else Blank] | (i, nm) <- ixs cs, let { px = xAt (i2d i); py = yAt (allT (tnOf nm)) } ]
  ++ [ glowDot (xAt wq) (yAt (rg wq) - 10) 9 brass 110, say "tension (up)" 24 (y0 + 18) dimc 14 L
     , say (if prog w == 4 then "a made progression" else fst (at' progs (prog w) ("", []))) (envW env - 40) (y0 + 22) rose 20 R ]
  -- ---- 左下：5 度でならべた 12 の音の円（となり = 5 度）。いまの和音を多角形で
  ++ [ ringAt 255 1 linec cx cy (2 * r), Color (colA 90 rose) (Polygon shape), lineP 2 rose (shape ++ take 1 shape) ]
  ++ [ Pictures [if p `elem` pc then glowDot x y 13 (if p == 11 then rose else brass) 40 else dotA 255 panelc x y 24, say (at' pcN ((p + keyS w) `mod` 12) "") x (y + 5) (if p `elem` pc then hall else dimc) 14 C] | p <- [0 .. 11], let (x, y) = onCircle p ]
  -- ---- 中下：いまの緊張の内わけ
  ++ [ say cur bx (by + 20) ink 40 L, say ("tension " ++ fmtN (glide w) 2) (bx + 180) (by + 16) rose 24 L ]
  ++ [ Pictures [say nm bx y dimc 14 L, hbar (bx + 136) (y - 11) (bw - 246) 13 (v * wt / 0.5) c, say (fmtN v 2 ++ " x " ++ fmtN wt 2) (bx + bw) y ink 14 R]
     | (i, (nm, v, wt, c)) <- ixs [("distance from I", far t, wFar, brass), ("muddiness", mud t, wMud, mist), ("leading note", lead t, wLead, rose)], let y = by + 58 + i2f i * 32 ]
  -- ---- 右下：和音の表（緊張の順）
  ++ [ say ("in order of tension (tonic = " ++ at' pcN (keyS w `mod` 12) "" ++ ")") tx (by - 4) ink 14 L ]
  ++ [ Pictures [say n tx y c 14 L, hbar (tx + 58) (y - 9) (tw - 104) 9 (v / 0.85) (if n == cur then rose else plum), say (fmtN v 2) (tx + tw) y dimc 14 R] | (i, (n, v)) <- ixs (sortBy (comparing snd) [ (n, allT q) | (n, q) <- table ]), let { y = by + 24 + i2f i * 20; c = if n == cur then rose else dimc } ]
  ++ [ soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    now = nowS env
    cs = chordsOf w
    rg = ridge cs
    k = min 7 (floorI (pos w))
    cur = at' cs k "I"
    t = tnOf cur
    (y0, h) = (96, envH env * 0.5)
    xAt q = 70 + (envW env - 160) * d2f (q / 7.4)
    yAt v = y0 + h - 40 - d2f v * (h - 60)
    layer l = if l == 0 then (rose, 0.9, (60, 34, 70), 0.85) else let c = if l == 1 then (92, 52, 96) else (54, 32, 64) in (c, 0.5, c, 0.15)
    wq = i2d k + (if k < 7 then clampv (clampv (pos w) 0 7 - i2d k) 0 1 ^ (3 :: Int) else 0)
    cy = y0 + h + (envH env - y0 - h - 20) * 0.5
    r = min 105 ((envH env - y0 - h - 90) * 0.5)
    cx = 90 + r
    onCircle p = let a = i2f ((p * 7) `mod` 12) / 12 * 2 * pi - pi / 2 in (cx + r * cos a, cy + r * sin a)
    pc = map (`mod` 12) (notesOf cur)
    shape = map onCircle (sortBy (comparing (\p -> (p * 7) `mod` 12)) pc)
    (bx, bw, by) = (cx + r + 70, envW env * 0.32, y0 + h + 44)
    tx = bx + bw + 60
    tw = envW env - tx - 40

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'q' -> w { com = toggleSound c }
  Ch 'a' -> w { com = c { cAuto = not (cAuto c) } }
  Ch 'r' -> startW c
  Ch 'n' -> let s = seed w + 1 in top manual { seed = s, made = makeProg s, prog = 4 }
  ArrL -> manual { keyS = max (-6) (keyS w - 1) }
  ArrR -> manual { keyS = min 6 (keyS w + 1) }
  ArrU -> manual { beat = max 0.5 (beat w * 0.85) }
  ArrD -> manual { beat = min 2.5 (beat w / 0.85) }
  _ | d >= 1 && d <= 4 -> top manual { prog = d - 1 }
  _ -> case clickOf env ev of { Just _ -> w { com = firstClick c }; Nothing -> w }
  where
    c = com w
    d = digitOf k
    manual = w { com = c { cAuto = False } }
    top q = q { pos = 0, lastK = -1 }

-- ---------- やってみよう ----------
-- 1. 1（帰ってくる）と 4（終わらない）の最後をくらべよう。曲線の終わりの高さは、聞いた感じと合う？
-- 2. 3（肩すかし）では V7 のあとに vi へ行く。I へ行くときと、どれだけちがう？
-- 3. ← → で調をずらすと、音は全部変わるのに、曲線が変わらないのはなぜ？
-- 4. ★ wFar, wMud, wLead を 0, 1, 0 にすると「濁りだけ」の曲線になる。それで V → I の「帰ってきた感じ」は説明できる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("緊張は V > IV > I、V7 は V より高い（" ++ joinWith " > " [ fmtN (t n) 2 | n <- ["V7", "V", "IV", "I"] ] ++ "）", t "V7" > t "V" + 0.03 && t "V" > t "IV" + 0.1 && t "IV" > t "I" + 0.1)
  , ("8 つの和音の中で、いちばん低いのは I", and [ n == "I" || t n > t "I" + 0.05 | (n, _) <- chords ])
  , ("終わりの形（V か V7 → I）では、いつも 0.3 より大きく下がる（" ++ show (length falls) ++ " か所）", and falls && length falls >= 3)
  , ("肩すかし（V7 → vi）でも下がるが、I ほどではない", t "vi" < t "V7" && t "vi" > t "I" + 0.05)
  , ("調をずらしても（中心もいっしょに）、緊張は同じ", and [ near (allT (tension (map (+ k) ch) k)) (t n) 1e-9 | k <- [-6 .. 6], (n, ch) <- chords ])
  , ("濁り：4 つの音の V7 は、3 つの音の V より大きい。V と I は同じ形（長三和音）なので同じ", m "V7" > m "V" + 0.1 && near (m "V") (m "I") 1e-9 && m "I" > 0.1)
  , ("稜線は、和音の所でその緊張の値を通る", and [ near (ridge c1 (i2d i)) (t n) 1e-9 | (i, n) <- ixs c1 ])
  , ("作った並びは種で決まり、いつも V7 → I で終わる", makeProg 3 == makeProg 3 && and [ drop 6 p == ["V7", "I"] && length p == 8 | s <- [1 .. 4], let p = makeProg s ]) ]
  where
    t = allT . tnOf
    m = mudOf . notesOf
    falls = [ t b < t a - 0.3 | (_, p) <- progs, (a, b) <- zip p (drop 1 p), a `elem` ["V", "V7"], b == "I" ]
    c1 = snd (at' progs 0 ("", []))

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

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

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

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

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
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

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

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

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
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
-- ---- 2 つの純音のぶつかり（プロンプとレヴェルトのデータを、式で近似したもの）
type Part = (Double, Double)                  -- 成分：(周波数 [Hz], 強さ)

pairRough :: Double -> Double -> Double -> Double -> Double
pairRough f1 f2 a1 a2 = min a1 a2 * 5 * (exp (-3.51 * x) - exp (-5.75 * x))
  where x = 0.24 * abs (f2 - f1) / (0.0207 * min f1 f2 + 18.96)

partialsOf :: Double -> Int -> Double -> Double -> [Part]
partialsOf f0 n oct roll =                    -- 倍音 k = 1..n。oct = 2 なら k·f0（ふつうの倍音）、2.1 なら引きのばした倍音。強さは roll^(k−1)
  [ (f0 * oct ** logBase 2 (i2d k), roll ^ (k - 1)) | k <- [1 .. n] ]

roughSum :: [Part] -> Double                  -- 全部の成分の組のぶつかりを足す
roughSum ps = go 0 0 1
  where
    v = U.fromList ps
    n = U.length v
    go !s !i !j
      | i >= n - 1 = s
      | j >= n = go s (i + 1) (i + 2)
      | otherwise = let { (f1, a1) = U.unsafeIndex v i; (f2, a2) = U.unsafeIndex v j } in go (s + pairRough f1 f2 a1 a2) i (j + 1)

roughCurve :: Int -> Double -> Double -> Int -> Int -> Sig    -- 音程 0〜hi セントの、ぶつかりの合計（stepC セントごと）
roughCurve n oct roll hi stepC = U.generate (hi `div` stepC + 1) (\i -> roughSum (a ++ partialsOf (261.6 * 2 ** (i2d (i * stepC) / 1200)) n oct roll))
  where a = partialsOf 261.6 n oct roll

valleysOf :: Sig -> [Int]                     -- 谷（両どなりより低い所）の番号
valleysOf c = [ i | i <- [1 .. U.length c - 2], c U.! i < c U.! (i - 1), c U.! i <= c U.! (i + 1) ]

deepest :: Sig -> [Int] -> Int                -- 谷の番号のうち、いちばん深いもの（なければ −1）
deepest c vs = case vs of { [] -> -1; (v : r) -> foldl' (\a b -> if c U.! b < c U.! a then b else a) v r }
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
