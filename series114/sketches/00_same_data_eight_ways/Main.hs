-- ============================================
-- 00 同じ数を 8 通りに ─ 5 つの棚の本の数を、位置・長さ・角度・面積・体積・濃さで見せる。どれも数を正しく図に直しているのに、読み取りやすさはちがう。
-- 合成の読み手 が「小さいほうは大きいほうの何 % か」を答える。まちがいの大きさ（ばらつき）は、この教材で決めた模型。
-- 並べる順だけは、位置 → 長さ・角度 → 面積 …という研究の順に合わせた（位置・長さ・角度より細かい差は、この教材で決めた）。
-- 1〜8 えらぶ（クリックでも）　N 新しい数　右のものさしをクリック：自分でも答える　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways, shelves :: [String]
ways = ["dot position", "aligned bars", "shifted frames", "shifted bars", "angle", "circle area", "box volume", "shade"]
shelves = ["A", "B", "C", "D", "E"]           -- 物語、図鑑、詩、地図、料理

noises :: [Double]
noises = [0.06, 0.06, 0.10, 0.15, 0.17, 0.25, 0.34, 0.42]   -- ★ 合成の読み手のばらつき（この教材で決めた模型）

groups :: [Int]
groups = [0, 0, 1, 2, 2, 3, 4, 5]             -- 研究の順の「段」。同じ数は、同じ段

tints :: [RGB]
tints = [enji, leafc, aizome, brass, fuji]

-- ---- 数 → しるし → 数（tot = 5 つの合計。角度だけが使う）
encode, decode :: Int -> Double -> Double -> Double
encode k v tot = case k of
  4 -> v / tot * 2 * pi
  5 -> sqrt (v / 100)                         -- 面積は半径 = √
  6 -> (v / 100) ** (1 / 3)                   -- 体積は 1 辺 = 3 乗根
  _ -> v / 100
decode k m tot = case k of
  4 -> m / (2 * pi) * tot
  5 -> m * m * 100
  6 -> m * m * m * 100
  _ -> m * 100

-- ---- 合成の読み手：割合を、ばらつき sd でかけ算のまちがいをしながら答える
truth :: Double -> Double -> Double
truth a b = 100 * min a b / max a b

answer :: Double -> Double -> Double -> Rand Double
answer sd a b = fmap (\z -> clampv (truth a b * exp (sd * z)) 0 100) randn

miss :: Double -> Rand Double                 -- でたらめな 2 つの数での、答えのずれ（% ポイント）
miss sd = do
  a <- fmap (\u -> 15 + u * 80) rnd
  b <- fmap (\u -> 15 + u * 80) rnd
  r <- answer sd a b
  pure $! abs (r - truth a b)

trials :: Int -> Double -> Rand Double        -- n 回のずれの平均
trials n sd = fmap meanOf (replicateR n (miss sd))

data Tally = Tally { cnt, tot1, tot2 :: !Double }        -- 回数、ずれの合計、2 乗の合計

data World = World { auto :: !Bool, sel, seed :: !Int, clock :: !Double, vals :: ![Double], pair :: !(Int, Int), stat :: ![Tally], mine :: !(Maybe Double), rng :: !Rng }

start00 :: World
start00 = newData World { auto = True, sel = 0, seed = 1, clock = 0, vals = [], pair = (0, 1), stat = [], mine = Nothing, rng = rngOf 1 }

newData :: World -> World                     -- 新しい 5 つの数と、くらべる 2 つ
newData w = w { vals = vs, pair = (i, j), stat = map (const (Tally 0 0 0)) noises, mine = Nothing, rng = g }
  where
    ((vs, i, j), g) = runRand (do
      a <- replicateR 5 (fmap (\k -> 15 + i2d k) (rndInt 81))
      p <- rndInt 5
      q <- rndInt 4
      pure (a, p, (p + 1 + q) `mod` 5)) (rngOf (100 + seed w))

main :: IO ()
main = runSketch (sketch "114-00 Same data, eight ways" start00)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start00
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "eight_ways" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World              -- 合成の読み手が、1 コマに 3 回ずつ答える
step dt w = w { clock = c, sel = if auto w then floorI (c / 2.2) `mod` 8 else sel w, stat = st, rng = g }
  where
    c = if auto w then clock w + dt else clock w
    (st, g) = runRand (mapM more (zip noises (stat w))) (rng w)
    more (sd, q) | cnt q >= 600 = pure q
                 | otherwise = foldl' (\(Tally n s r) e -> Tally (n + 1) (s + e) (r + e * e)) q <$> replicateR 3 (miss sd)

wayBox :: Env -> Int -> Box
wayBox env k = (30 + i2f (k `mod` 4) * w, 84 + i2f (k `div` 4) * h, w - 12, h - 12)
  where { w = (envW env * 0.66 - 30) / 4; h = (envH env - 130) / 2 }

sideBox, ruler :: Env -> Box                  -- 右の紙と、答えのものさし
sideBox env = (envW env * 0.66 + 12, 84, envW env * 0.34 - 42, envH env - 130)
ruler env = let (x, y, w, h) = sideBox env in (x + 24, y + h - 92, w - 48, 34)

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "The same data, eight ways" "1-8 choose   N new numbers   click the ruler on the right: your own answer   A auto   R restart   S save" ]
  ++ concat [ [ sheet x y bw bh (show (k + 1) ++ " " ++ nm), if k == sel w then frameR 4 brass 8 x y bw bh else Blank, way k (vals w) (pair w) (x + 14) (y + 40) (bw - 28) (bh - 74) ] | (k, nm) <- ixs ways, let (x, y, bw, bh) = wayBox env k ]
  ++ [ side env w, note env dimy "triangles: compare these two   A stories  B atlases  C poems  D maps  E cooking   (synthetic)", autoBadge env (auto w), drawSelfTest env ])

downMark :: RGB -> Float -> Float -> Picture  -- 下向きの三角（くらべる 2 つの印）
downMark c x y = polyA 255 c [(x - 6, y - 10), (x + 6, y - 10), (x, y)]

way :: Int -> [Double] -> (Int, Int) -> Float -> Float -> Float -> Float -> Picture   -- 1 つの見せ方の絵
way k vs (p1, p2) x y w h = Pictures (grid ++ zipWith3 one [0 ..] vs tints ++ [ downMark (if k == 4 then hoshi else ink) mx my | i <- [p1, p2], let (mx, my) = if k == 4 then pieMid i else (cxOf i, base + 15) ]
  ++ [ say s (cxOf i) (y + h + 29) (if k == 4 then c else dimc) 14 C | (i, (s, c)) <- ixs (zip shelves tints) ])
  where
    tot = sumOf vs
    sw = w / 5
    base = y + h
    hh = h - 14
    cxOf i = x + sw * (i2f i + 0.5)
    grid = if k < 2 then [ seg 255 1 linec x (base - hh * i2f q / 4) (x + w) (base - hh * i2f q / 4) | q <- [0 .. 4 :: Int] ] else []
    (px, py, pr) = (x + w / 2, y + h / 2, min w (h - 10) * 0.46)
    angs = scanl (\a v -> a + encode 4 v tot) (-pi / 2) vs
    pieMid i = let a = at' angs i 0 + encode 4 (at' vs i 0) tot / 2 in (px + d2f (cos a) * pr * 0.66, py + d2f (sin a) * pr * 0.66 + 5)
    one :: Int -> Double -> RGB -> Picture
    one i v c =
      let { m = d2f (encode k v tot); cx = cxOf i; bar b fh = roundA 255 c 2 (cx - sw * 0.33) (b - m * fh) (sw * 0.66) (m * fh) }
      in case k of
        0 -> dotA 255 c cx (base - m * hh) 14
        1 -> bar base hh
        2 -> let { fh = hh * 0.62; fy = base - i2f ((i * 2) `mod` 5) * hh * 0.09 } in Pictures [ roundA 255 panelc 2 (cx - sw * 0.4) (fy - fh) (sw * 0.8) fh, frameR 1 linec 2 (cx - sw * 0.4) (fy - fh) (sw * 0.8) fh, dotA 255 c cx (fy - m * fh) 13 ]
        3 -> bar (base - i2f ((i * 3) `mod` 5) * hh * 0.07) (hh * 0.7)
        4 -> let a = at' angs i 0 in pieA 255 c px py pr a (a + encode 4 v tot)
        5 -> dotA 255 c cx (y + h * (if odd i then 0.27 else 0.72)) (2 * m * sw * 0.98)
        6 -> let { a = m * sw * 1.1; b = y + h * (if odd i then 0.44 else 0.9); o = a * 0.35; l = cx - a * 0.6; r = cx + a * 0.4 }
             in Pictures [ boxA 255 c l (b - a) a a, polyA 255 (mixCol c (255, 250, 230) 0.4) [(l, b - a), (l + o, b - a - o), (r + o, b - a - o), (r, b - a)], polyA 255 (mixCol c ink 0.35) [(r, b - a), (r + o, b - a - o), (r + o, b - o), (r, b)] ]
        _ -> Pictures [ roundA 255 (mixCol kami (44, 70, 60) (f2d m)) 3 (cx - sw * 0.44) (y + h * 0.2) (sw * 0.88) (h * 0.62), frameR 1 linec 3 (cx - sw * 0.44) (y + h * 0.2) (sw * 0.88) (h * 0.62) ]

side :: Env -> World -> Picture               -- 右：合成の読み手の成績と、自分の答え
side env w = Pictures (
  [ sheet x y bw bh "Synthetic readers: mean error (% points)" ]
  ++ concat [ [ say nm (bx - 8) (yy + 14) (if on then enji else ink) 14 R, hbar bx (yy + 3) gwid 12 (m / full) (if on then brass else aizome), seg 255 2 ink (at (m - 1.96 * se)) (yy + 9) (at (m + 1.96 * se)) (yy + 9), say (fmtN m 1) (x + bw - 12) (yy + 14) ink 14 R ]
     | (k, (nm, q)) <- ixs (zip ways (stat w)), let { on = k == sel w; m = if cnt q > 0 then tot1 q / cnt q else 0; se = if cnt q > 2 then sqrt (max 0 (tot2 q / cnt q - m * m) / cnt q) else 0; yy = y + 44 + i2f k * rh; at v = bx + gwid * d2f (clampv v 0 full / full) } ]
  ++ [ sayBox "Smaller is better. The sizes of the errors are a model made for this lesson; only the order (position first, then length and angle) follows published studies." (x + 16) (y + 76 + 8 * rh) (bw - 32) dimc
     , seg 255 1 linec (x + 16) (by - 58) (x + bw - 16) (by - 58)
     , sayFit ("\"" ++ at' ways (sel w) "" ++ "\": compare shelves " ++ at' shelves i "" ++ " and " ++ at' shelves j "") (x + 16) (by - 34) ink 14 L (bw - 32), say "The smaller is what % of the larger?" (x + 16) (by - 12) ink 14 L
     , seg 255 2 dimc (x + 24) (by + 18) (x + bw - 24) (by + 18) ]
  ++ concat [ [ seg 255 1 dimc (pos (i2d q * 10)) (by + 11) (pos (i2d q * 10)) (by + 25), if even q then say (show (q * 10)) (pos (i2d q * 10)) (by + 43) dimc 14 C else Blank ] | q <- [0 .. 10] ]
  ++ [ let (mx, _) = mouseP env in if inBox (mouseP env) (ruler env) then seg 255 3 brass mx (by + 4) mx (by + 32) else Blank ]
  ++ case mine w of
      Just a -> [ dotA 255 enji (pos a) (by + 18) 13, dotA 255 leafc (pos p) (by + 18) 13, sayFit ("Your record " ++ fmtN a 0 ++ " %   truth " ++ fmtN p 0 ++ " %   (N: next)") (x + 16) (by + 72) ink 14 L (bw - 32) ]
      Nothing -> [ say "Click to answer. Nothing is stored." (x + 16) (by + 72) dimc 14 L ])
  where
    (x, y, bw, bh) = sideBox env
    rh = min 40 ((bh - 260) / 8)
    full = 26
    bx = x + 150
    gwid = bw - 200
    by = y + bh - 92
    (i, j) = pair w
    p = truth (at' (vals w) i 1) (at' (vals w) j 1)
    pos v = x + 24 + (bw - 48) * d2f v / 100

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start00
  Ch 'n' -> newData w { seed = seed w + 1 }
  _ | d >= 1 && d <= 8 -> w { sel = d - 1, mine = Nothing, auto = False }
  _ -> case clickOf env ev of
    Just p@(mx, _)
      | (i : _) <- [ q | q <- [0 .. 7], inBox p (wayBox env q) ] -> w { sel = i, mine = if i /= sel w then Nothing else mine w, auto = False }
      | inBox p (ruler env) -> let (rx, _, rw, _) = ruler env in w { mine = Just (clampv (f2d ((mx - rx) / rw) * 100) 0 100), auto = False }
    _ -> w
  where d = digitOf k

-- ---------- やってみよう ----------
-- 1. 1 と 8 で、同じ 2 つをくらべよう。自分のずれは、どちらが大きい？
-- 2. ★ noises を全部 0.1 にすると、右の棒はどうなる？
-- 3. 6 の円で、半径を数に比例させると（encode の sqrt をはずすと）、図は何倍に見える？ → 03 へ
-- 4. 自分の身近な数を newData の vs のかわりに入れて、いちばん伝わる見せ方を選ぼう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの見せ方も、数 → しるし → 数 で元にもどる", and [ near (decode k (encode k v tot) tot) v 1e-9 | k <- [0 .. 7], v <- vs ])
  , ("円：数が 4 倍なら半径は 2 倍（√）、箱：数が 8 倍なら 1 辺は 2 倍", near (encode 5 80 1 / encode 5 20 1) 2 1e-9 && near (encode 6 80 1 / encode 6 10 1) 2 1e-9)
  , ("角度の合計は 1 まわり", near (sumOf [ encode 4 v tot | v <- vs ]) (2 * pi) 1e-9)
  , ("合成の読み手のずれの順は、植えつけた段の順にもどる", and [ a < b | (g, a) <- zip groups es, (h, b) <- zip groups es, g < h ])
  , ("同じばらつきの 2 つ（1 と 2）は、ほぼ同じ成績", abs (e0 - e1) < 0.08 * e0 + 0.05)
  , ("ばらつきを 0 にすると、ずれは 0", near (withSeed 7 (trials 200 0)) 0 1e-9)
  , ("同じ種なら、同じ答え", one == one' && one >= 0 && one <= 100) ]
  where
    vs = [3, 17, 42.5, 66, 100]
    tot = sumOf vs
    es = withSeed 7 (mapM (trials 4000) noises)
    (e0, e1) = (at' es 0 0, at' es 1 0)
    one = withSeed 3 (answer (at' noises 3 0) 40 80)
    one' = withSeed 3 (answer (at' noises 3 0) 40 80)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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
panelBox x y w h = panelR 14 x y w h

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

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- 円の一部（中心、半径、角度 a → b）。半分より大きいときは 2 つに分けて塗る
pieA :: Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
pieA al c x y r a b
  | b - a > pi = Pictures [pieA al c x y r a m, pieA al c x y r m b]
  | otherwise = Color (colA al c) (Polygon ((x, y) : arcPts x y (2 * r) (2 * r) a b))
  where m = (a + b) / 2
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
