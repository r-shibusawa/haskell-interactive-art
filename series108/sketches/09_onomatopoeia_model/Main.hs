-- ============================================
-- 09 オノマトペの印象 ─ 「さらさら」と「ざらざら」。濁点を 1 つつけただけで、手ざわりが変わる。
--   印象の点数 = 1 文字目（子音 + 濁音 + 母音）+ 0.6 × 2 文字目（子音 + 濁音 + 母音）+ 形（くり返し・っ…り・ん…り）
-- ただの足し算（線形の模型）。点数の表は、この教材で決めたもので、日本語の辞書でも、調査の結果でもない。
-- 合成の評価者に 200 のことばを評価してもらい、回帰で点数を取りもどせるかも見る。
-- ← → なおす場所　↑↓ 音をかえる　D 濁点　1〜3 形　スペース 次の見本　A 自動　R はじめから　S 画面を保存（SVG）
-- （ことばの並びのつづきは series65）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Word3 = Word3 { w1st, w2nd, wForm :: !Int } deriving Eq   -- 1 文字目、2 文字目、形（0 くり返し、1 っ…り、2 ん…り）

samples :: [(Word3, String)]                  -- ★ 見本のことばと、英語の短い意味
samples =
  [ s 'さ' 'ら' 0 "smooth, dry", s 'ざ' 'ら' 0 "rough", s 'つ' 'る' 0 "slick", s 'ぬ' 'る' 0 "slimy", s 'ふ' 'わ' 0 "fluffy", s 'ご' 'つ' 0 "rugged", s 'か' 'さ' 0 "rustling dry", s 'が' 'さ' 0 "coarse, dry"
  , s 'ぷ' 'る' 0 "jiggly", s 'ど' 'ろ' 0 "muddy", s 'こ' 'ち' 0 "hard, stiff", s 'ふ' 'わ' 2 "softly light", s 'ざ' 'く' 1 "coarse, loose", s 'し' 'と' 1 "moist", s 'ひ' 'や' 2 "cool", s 'べ' 'た' 0 "sticky" ]
  where s a b f g = (Word3 (mo a) (mo b) f, g)

sampleOf :: Int -> Word3
sampleOf i = maybe (Word3 0 0 0) fst (V.fromList samples V.!? i)

textOf :: Word3 -> String
textOf (Word3 a b f) = wordText a b f

scoreOf :: Word3 -> S5
scoreOf (Word3 a b f) = wordScore a b f

data World = World { wCom :: !Com, wWord :: !Word3, wPos, wLi :: !Int, wClock :: !Double, wShow :: [Double] }

start09 :: World
start09 = World com0 (sampleOf 0) 0 0 0 [0, 0, 0, 0, 0]

chips :: V.Vector Picture                     -- 見本 16 枚の絵（1 度だけ作って使い回す）
chips = V.fromList [ swatchPic (lookOf (scoreOf q)) (3 + i) 60 39 | (i, (q, _)) <- zip [0 ..] samples ]

partsOf :: Word3 -> [(PartK, S5, Int)]        -- 点数の部品（何文字目のものか、も）
partsOf (Word3 a b f) = [ (k, s, 0) | (k, s) <- moraParts a ] ++ [ (k, map (* second) s, 1) | (k, s) <- moraParts b ] ++ [(PForm, formS f, 2)]

partCol :: PartK -> Int -> RGB
partCol p k = if k == 1 then mixCol c panelC 0.42 else c
  where c = case p of { PVoice -> terraC; PVow -> glazeC; PForm -> ochreC; PCons -> slateC }

-- ことば → 0 と 1 の列（基準は「あああ…」：子音なし・母音 a・くり返し）
rowOf :: Word3 -> Vec
rowOf (Word3 a b f) = U.fromList (1 : one a ++ one b ++ [bit (f == 1), bit (f == 2)])
  where
    bit t = if t then 1 else 0
    one i = [ bit (x == base) | x <- "kstnhmyrw" ] ++ [bit (base /= c && c /= 'p'), bit (c == 'p')] ++ [ bit (x == v) | x <- "iueo" ]
      where { Mora _ c v = moraAt i; base = fst (baseOf c) }

truthOf :: Int -> [Double]                    -- 基準との差にそろえた、植えた点数
truthOf ax = one 1 ++ one second ++ [g (formS 1) - g (formS 0), g (formS 2) - g (formS 0)]
  where
    g s = at' s ax 0
    one c = map (* c) ([ g (consS x) - g (consS ' ') | x <- "kstnhmyrw" ] ++ [g voicedS, g halfVS] ++ [ g (vowS x) - g (vowS 'a') | x <- "iueo" ])

data Back = Back { bT, bG :: !Vec, bR, bWorst :: !Double }   -- 植えた点数、もどした点数、相関、いちばん大きいずれ

-- 合成の評価：植えた点数 + ばらつき（1 人ずつ標準偏差 0.6）を平均 → 最小二乗法
recover :: Int -> Int -> Int -> Back
recover nw raters seed = Back t g (corrOf t g) (U.maximum (U.zipWith (\p q -> abs (p - q)) t g))
  where
    rows = withSeed seed (mapR (const one) [1 .. nw])
    one = do
      a <- rndInt nMora
      b <- rndInt nMora
      f <- rndInt 3
      let q = Word3 a b f
      ys <- mapR (\s -> fmap (\e -> s + e / i2d raters) noise) (scoreOf q)
      pure (rowOf q, ys)
    noise = R (\s -> (U.foldl' (\e k -> e + 0.6 * gaussAt s k) 0 (U.enumFromN 0 raters), s + 2 * fromIntegral raters * rngStep))
    xs = map fst rows
    t = U.fromList (concatMap truthOf [0 .. 4])
    g = U.concat [ U.drop 1 (lsFit xs (U.fromList [ at' ys k 0 | (_, ys) <- rows ])) | k <- [0 .. 4] ]

fitShown :: Back
fitShown = recover 200 20 11

main :: IO ()
main = runSketch (sketch "108-09 Onomatopoeia model" start09)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> (bR fitShown `seq` V.foldr seq () chips `seq` pure start09)
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w1 { wShow = forceList (zipWith (\v s -> mixv v s (1 - exp (negate dt * 7))) (wShow w1) (scoreOf (wWord w1))) }
  where
    c = wClock w0 + dt
    w1 | not (cAuto (wCom w0)) = w0
       | c > 3.4 = nextWord w0 { wClock = 0 }
       | otherwise = w0 { wClock = c }

nextWord :: World -> World
nextWord w = let i = (wLi w + 1) `mod` length samples in w { wLi = i, wWord = sampleOf i }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Impressions of onomatopoeia: adding up sound scores"
      ("left/right: which mora   up/down: change it   D: voicing marks   1-3: form (" ++ formN (wForm q) ++ ")   space: next sample   A: auto   R: restart   S: save")
    -- 左上：ことばと、質感の見本
  , imgSwatch
  , bigWord True fs (255, 252, 244) (30 + lw / 2) (y0 + sh / 2 + fs * 0.3) name
  , if cAuto (wCom w) then Blank else Color (col (255, 252, 244)) (lineW 3 (x1 + 3, y0 + sh / 2 + fs * 0.62) (x1 + textW (at' bits (2 * wPos w) "") fs - 3, y0 + sh / 2 + fs * 0.62))
  , txt 14 dimC 30 (y0 + sh + 22) ((case lookup q samples of { Just g -> "= " ++ g ++ ".  "; Nothing -> "" }) ++ "Background: drawn from the scores (our model)")
    -- 右上：5 つの印象と、その内訳
  , Pictures (map axis [0 .. 4])
  , Pictures [ Pictures [Color (col c) (rectTL x (ly - 10) 13 13), txt 14 dimC (x + 18) (ly + 1) s] | (x, s, c) <- [(gxx, "consonant", slateC), (gxx + 128, "voicing", terraC), (gxx + 238, "vowel", glazeC), (gxx + 328, "form", ochreC)] ]
  , txt 14 dimC gxx (ly + 23) "pale = 2nd mora (x 0.6)   triangle = total"
    -- 左下：見本のことば
  , Pictures (zipWith chip [0 ..] samples)
  , para 30 (y2 + 2 * (th + 32) + 20) (envW env * 0.64 - 30) dimC "Words the sum gets wrong: shittori (moist) comes out dry, and hin'yari (cool) comes out warm. The meaning of a whole word is not decided by adding sounds."
    -- 右下：回帰で取りもどした点数
  , plotAxes g "synthetic ratings -> fitted" "planted (vs the base)" [-1, 0, 1] [-1, 0, 1]
  , Color (col lineC) (lineW 2 (gX g (-1.1), gY g (-1.1)) (gX g 1.1, gY g 1.1))
  , Pictures [ dotAt g (colA 150 deepC) 7 a b | (a, b) <- zip (U.toList (bT fitShown)) (U.toList (bG fitShown)) ]
  , txt 14 inkC (gx g + 10) (gy g + 20) ("correlation " ++ fmtN (bR fitShown) 3)
  , txt 14 dimC (gx g + 10) (gy g + 40) "200 words x 20 raters"
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    q = wWord w
    sc = scoreOf q
    name = textOf q
    bits = wordBits (w1st q) (w2nd q) (wForm q)
    y0 = 98
    lw = envW env * 0.42
    sh = envH env * 0.33
    fs = min 84 (lw * 0.9 / (0.72 * i2f (length name)))
    x1 = 30 + lw / 2 - textW name fs / 2 + textW (concat (take (2 * wPos w) bits)) fs
    look = lookOf (wShow w)
    imgSwatch = placeImg 30 y0 lw sh (shadeSwatch look (swatchNorms look 5 160 80) (-2.2) 160 80)
    gxx = 30 + lw + 40
    gwd = envW env - gxx - 36
    mid = gxx + gwd / 2
    u = (gwd / 2 - 70) / 2
    rh = min 58 ((sh + 20) / 5.3)
    axis k = Pictures
      [ txt 14 dimC gxx (y + 5) (at' axLo k ""), txtR 14 dimC (gxx + gwd) (y + 5) (at' axHi k "")
      , Color (col lineC) (rectTL (mid - 2 * u) (y - 1) (4 * u) 2)
      , Pictures (stack 0 0 (partsOf q))
      , Color (col dimC) (Line [(mid, y - 17), (mid, y + 17)])
      , Color (col inkC) (triDown 7 px (y - 10))
      , txtC 14 inkC px (y + 27) (fmtN (at' sc k 0) 2) ]
      where
        y = y0 + 30 + i2f k * rh
        px = mid + d2f (clampv (at' (wShow w) k 0) (-2) 2) * u
        stack _ _ [] = []
        stack pl mi ((p, s, j) : rest)
          | v == 0 = stack pl mi rest
          | v > 0 = Color (col (partCol p j)) (rectTL (mid + pl) (y - 11) v 22) : stack (pl + v) mi rest
          | otherwise = Color (col (partCol p j)) (rectTL (mid + mi + v) (y - 11) (negate v) 22) : stack pl (mi + v) rest
          where v = d2f (at' s k 0) * u
    ly = y0 + 30 + 5 * rh + 8
    y2 = ly + 38
    tw = (envW env * 0.64 - 100) / 8
    th = min (tw * 0.65) ((envH env - y2 - 130) / 2 - 32)
    chip i (s, _) = Pictures
      [ placeImg x y tw th (fromMaybe Blank (chips V.!? i))
      , if s == q then Color (col deepC) (frameTL 4 (x - 2) (y - 2) (tw + 4) (th + 4)) else Blank
      , txtC 14 (if s == q then inkC else dimC) (x + tw / 2) (y + th + 17) (textOf s) ]
      where { x = 30 + i2f (i `mod` 8) * (tw + 10); y = y2 + i2f (i `div` 8) * (th + 32) }
    g = G (envW env * 0.72) (ly + 62) (envW env * 0.28 - 36) (envH env - ly - 62 - 92) (-1.1) 1.1 (-1.1) 1.1

turnMora :: Int -> Int -> Int                 -- 表の、となりの文字へ
turnMora d i = (i + d) `mod` nMora

dakuten :: Int -> Int                         -- 濁点をつける・外す（は → ば → ぱ → は）
dakuten i = case lookup c [('k', 'g'), ('g', 'k'), ('s', 'z'), ('z', 's'), ('t', 'd'), ('d', 't'), ('h', 'b'), ('b', 'p'), ('p', 'h')] of
  Nothing -> i
  Just to -> fromMaybe i (V.findIndex (\m -> moC m == to && moV m == v) moras)
  where Mora _ c v = moraAt i

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand (nextWord w))
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "onomatopoeia_model" env k wCom (\c q -> q { wCom = c }) (\q -> start09 { wShow = wShow q }) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    q0 = wWord w
    edit f = hand w { wWord = if wPos w == 0 then q0 { w1st = f (w1st q0) } else q0 { w2nd = f (w2nd q0) } }
    key k = case k of
      KL -> hand w { wPos = 0 }
      KR -> hand w { wPos = 1 }
      KU -> edit (turnMora 1)
      KD -> edit (turnMora (-1))
      KC 'd' -> edit dakuten
      KC c | c >= '1' && c <= '3' -> hand w { wWord = q0 { wForm = fromEnum c - fromEnum '1' } }
      KC ' ' -> hand (nextWord w)
      _ -> w

-- ---------- やってみよう ----------
-- 1. D で濁点をつけたり消したりしよう。5 つのうち、大きく動くのはどれ？
-- 2. 聞いたことのない「もぬもぬ」「げつげつ」を作って、点数を見る前に手ざわりを想像してみよう
-- 3. あなたの感じ方と合わないことばは？　どの文字の点数を変えれば合う？（★ 下の consS と vowS）
-- 4. ほかの言語を知っている人は、その言語で「ざらざら」に当たることばを思い出そう。音は似ている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("点数は足し算：濁音のちがいは、どのことばでも同じ", and [ same (zipWith (-) (wd 'ざ' b) (wd 'さ' b)) voicedS && same (zipWith (-) (wd 'が' b) (wd 'か' b)) voicedS | b <- "らくつも" ])
  , ("粗さの順：ざらざら > さらさら > つるつる（植えたとおり）", rough (wd 'ざ' 'ら') > rough (wd 'さ' 'ら') + 0.5 && rough (wd 'さ' 'ら') > rough (wd 'つ' 'る') + 0.3)
  , ("ふわふわは、ごつごつより、やわらかく、軽く、なめらか", and [ at' (wd 'ふ' 'わ') k 9 < at' (wd 'ご' 'つ') k 0 - 0.3 | k <- [0, 1, 3] ])
  , ("画面の内訳を全部足すと、合計の点数になる（16 語）", length samples == 16 && and [ same (foldl' (\t (_, p, _) -> add5 1 t p) [0, 0, 0, 0, 0] (partsOf s)) (scoreOf s) | (s, _) <- samples ])
  , ("合成の評価から、植えた点数を回帰で取りもどせる（相関 0.97 以上、ずれ 0.3 以内）", U.length (bT f) == 160 && bR f > 0.97 && bWorst f < 0.3)
  , ("評価者をふやすほど、ずれが小さい", bWorst (recover 200 200 5) < bWorst f)
  , ("かなの表：67 文字、濁点を 2 回つけるともとにもどる（か行）", nMora == 67 && dakuten (dakuten (mo 'か')) == mo 'か' && dakuten (mo 'さ') == mo 'ざ' && wordText (mo 'ふ') (mo 'わ') 2 == "funwari") ]
  where
    wd a b = wordScore (mo a) (mo b) 0
    rough s = headOr 0 s
    same a b = length a == 5 && length b == 5 && and (zipWith (\p q -> near p q 1e-9) a b)
    f = recover 200 20 5

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

mixL :: L3 -> L3 -> Double -> L3
mixL (a, b, c) (x, y, z) t0 = (mixv a x t, mixv b y t, mixv c z t)
  where t = clampv t0 0 1

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

rndRange :: Double -> Double -> R Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

-- ---- 統計の小さな道具
corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    ma = meanV a
    mb = meanV b
    sab = U.sum (U.zipWith (\u v -> (u - ma) * (v - mb)) a b)
    saa = U.sum (U.map (\u -> sq (u - ma)) a)
    sbb = U.sum (U.map (\v -> sq (v - mb)) b)

-- 連立一次方程式（部分ピボットつきの消去法）。解けないときは、すべて 0
solveLin :: [Vec] -> Vec -> Vec
solveLin a b = go 0 (V.fromList (zipWith U.snoc a (U.toList b)))
  where
    n = U.length b
    el m r c = maybe 0 (`ix` c) (m V.!? r)
    go c m
      | c >= n = U.generate n (\i -> el m i n / el m i i)
      | abs (el m p c) < 1e-12 = U.replicate n 0
      | otherwise = go (c + 1) (V.imap (\r row -> if r == c then row else let f = ix row c / ix top c in U.imap (\k v -> if k < c then v else v - f * U.unsafeIndex top k) row) m')
      where
        p = foldl' (\k r -> if abs (el m r c) > abs (el m k c) then r else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c

lsFit :: [Vec] -> Vec -> Vec                  -- 最小二乗法：X·w ≒ y の w（正規方程式）
lsFit xs y = solveLin [ U.fromList [ dotV p q | q <- cs ] | p <- cs ] (U.fromList [ dotV p y | p <- cs ])
  where
    cs = case xs of
      [] -> []
      (r : _) -> [ U.fromList (map (`ix` j) xs) | j <- [0 .. U.length r - 1] ]

dotV :: Vec -> Vec -> Double
dotV a b = U.sum (U.zipWith (*) a b)

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
data Wave4 = Wave4 { wvX, wvY :: !Int, wvPh, wvH :: !Double }   -- 横の回数、たての回数、ずれ、高さ

bumpWaves :: Int -> Int -> Double -> Double -> Double -> [Wave4]
bumpWaves seed n kLo kHi asp = withSeed seed (go n [])
  where
    go k acc
      | k <= (0 :: Int) = pure (reverse acc)
      | otherwise = do
          a <- fmap (2 * pi *) rnd
          q <- rndRange kLo kHi
          ph <- fmap (2 * pi *) rnd
          let kx = jsRound (q * cos a * asp)
              ky = jsRound (q * sin a)
          if kx /= 0 || ky /= 0 then go (k - 1) (Wave4 kx ky ph (1 / hypot (i2d kx / asp) (i2d ky)) : acc) else go k acc

type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

-- 面の傾き → 上向きの法線。amp = 傾きの大きさ
bumpNormals :: [Wave4] -> Int -> Int -> Double -> Double -> Norms
bumpNormals ws w h amp asp = U.generate (w * h) one
  where
    n = length ws
    sc = amp * sqrt 2 / sqrt (i2d n)
    xs = U.concat [ U.generate w (\i -> cos (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ys = U.concat [ U.generate w (\i -> sin (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ph q j = 2 * pi * i2d (wvY q) * i2d j / i2d h + wvPh q
    cs = U.concat [ U.generate h (cos . ph q) | q <- ws ]
    ss = U.concat [ U.generate h (sin . ph q) | q <- ws ]
    ax = U.fromList [ wvH q * i2d (wvX q) / asp | q <- ws ]
    ay = U.fromList [ wvH q * i2d (wvY q) | q <- ws ]
    one o = go 0 0 0
      where
        (j, i) = o `quotRem` w
        go !k !gx' !gy'
          | k >= n = let { a = negate gx' * sc; b = negate gy' * sc; q = 1 / sqrt (a * a + b * b + 1) } in (a * q, b * q, q)
          | otherwise =
              let v = U.unsafeIndex xs (k * w + i) * U.unsafeIndex cs (k * h + j) - U.unsafeIndex ys (k * w + i) * U.unsafeIndex ss (k * h + j)
              in go (k + 1) (gx' + U.unsafeIndex ax k * v) (gy' + U.unsafeIndex ay k * v)

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

-- ---- 印象の数 → 質感の見本（この教材で決めた模型）。粗さ・つや・硬さ・冷たさは、どれも 0〜1
data Look = Look { lkRough, lkGloss, lkHard, lkCold :: !Double }

swatchNorms :: Look -> Int -> Int -> Int -> Norms       -- 粗さと硬さ → 面のでこぼこ
swatchNorms f seed w h = bumpNormals (bumpWaves seed 16 (k * 0.6) (k * 1.2) asp) w h (mixv 0.16 0.85 (lkRough f) * mixv 0.75 1.1 (lkHard f)) asp
  where { asp = i2d w / i2d h; k = mixv 2.5 13 (lkRough f) }

shadeSwatch :: Look -> Norms -> Double -> Int -> Int -> Picture   -- でこぼこに、色・つや・やわらかい影をつける
shadeSwatch f ns az w h = unitImg w h (\i j -> px (U.unsafeIndex ns (j * w + i)))
  where
    l@(lx, ly, lz) = lightAt az 0.85
    hv = halfVec l
    (r0, g0, b0) = if lkCold f < 0.5 then mixL (0.68, 0.3, 0.15) (0.66, 0.57, 0.42) (lkCold f * 2) else mixL (0.66, 0.57, 0.42) (0.2, 0.46, 0.56) (lkCold f * 2 - 1)
    wrap = mixv 0.45 0.02 (lkHard f)
    ks = 0.95 * lkGloss f * lkGloss f
    p = mixv 6 90 (lkGloss f)
    cut = specCut p
    px n@(a, b, c) = let { d = max 0 ((a * lx + b * ly + c * lz + wrap) / (1 + wrap)); s = ks * specFast cut n hv p; e = 0.07 + 0.85 * d } in lightPix (r0 * e + s) (g0 * e + s) (b0 * e + s)

swatchPic :: Look -> Int -> Int -> Int -> Picture       -- 動かない見本（1 度だけ作って使い回す）
swatchPic f seed w h = shadeSwatch f (swatchNorms f seed w h) (-2.2) w h

-- ---- オノマトペの点数表（この教材で決めた模型）。5 つの印象：粗さ・重さ・しめり・かたさ・つめたさ
axN, axLo, axHi :: [String]
axN = ["roughness", "weight", "wetness", "hardness", "coldness"]
axLo = ["smooth", "light", "dry", "soft", "warm"]
axHi = ["rough", "heavy", "wet", "hard", "cold"]

type S5 = [Double]                            -- 5 つの点数

consS :: Char -> S5                           -- ★ 子音の点数
consS c = case c of
  'k' -> [0.2, -0.1, -0.5, 0.6, 0.1]
  's' -> [-0.2, -0.5, -0.5, -0.1, 0.2]
  't' -> [-0.4, 0.1, 0.1, 0.2, 0.2]
  'n' -> [-0.3, 0.2, 0.7, -0.4, 0]
  'h' -> [-0.1, -0.5, -0.2, -0.6, -0.2]
  'm' -> [-0.2, 0.1, 0.3, -0.5, -0.3]
  'y' -> [-0.3, -0.2, 0.1, -0.5, -0.1]
  'r' -> [-0.4, -0.2, 0.1, -0.1, 0.1]
  'w' -> [-0.1, 0, 0, -0.4, -0.3]
  _ -> [-0.2, -0.1, 0, -0.2, 0]               -- 子音なし

voicedS, halfVS :: S5                         -- ★ 濁音「゛」と半濁音「゜」で足す点数
voicedS = [0.9, 0.6, 0.1, 0.1, -0.1]
halfVS = [-0.1, 0.1, 0.4, 0.3, 0.2]

vowS :: Char -> S5                            -- ★ 母音の点数
vowS v = case v of
  'i' -> [-0.1, -0.3, 0, 0.3, 0.3]
  'u' -> [-0.2, 0, 0.2, -0.1, 0.1]
  'e' -> [0.1, 0.1, 0.3, 0, 0]
  'o' -> [0.1, 0.4, 0, 0, -0.2]
  _ -> [0.1, 0, -0.2, 0, -0.1]

formS :: Int -> S5                            -- ★ 形の点数：くり返し、っ…り、ん…り
formS f = case f of
  1 -> [0, 0.1, 0.1, 0.2, 0]
  2 -> [-0.1, 0.3, 0.2, -0.2, -0.2]
  _ -> [0.1, 0, 0, 0, 0]

formN :: Int -> String
formN f = at' ["repeated", "small tsu + ri", "n + ri"] f ""

second :: Double                              -- ★ 2 文字目の重み
second = 0.6

data Mora = Mora { moKana, moC, moV :: !Char } deriving Eq   -- かな、子音（なければ ' '）、母音

moras :: V.Vector Mora                        -- 67 文字
moras = V.fromList [ Mora k c v | (c, s) <- rows, (k, v) <- zip s "aiueo", k /= '・' ]
  where rows = [ (' ', "あいうえお"), ('k', "かきくけこ"), ('s', "さしすせそ"), ('t', "たちつてと"), ('n', "なにぬねの"), ('h', "はひふへほ"), ('m', "まみむめも"), ('y', "や・ゆ・よ")
               , ('r', "らりるれろ"), ('w', "わ・・・・"), ('g', "がぎぐげご"), ('z', "ざじずぜぞ"), ('d', "だ・・でど"), ('b', "ばびぶべぼ"), ('p', "ぱぴぷぺぽ") ]

nMora :: Int
nMora = V.length moras

moraAt :: Int -> Mora
moraAt i = fromMaybe (Mora 'あ' ' ' 'a') (moras V.!? i)

mo :: Char -> Int                             -- かな → 番号
mo k = fromMaybe 0 (V.findIndex ((== k) . moKana) moras)

baseOf :: Char -> (Char, S5)                  -- 濁音・半濁音 → もとの子音と、足す点数
baseOf c = case c of
  'g' -> ('k', voicedS)
  'z' -> ('s', voicedS)
  'd' -> ('t', voicedS)
  'b' -> ('h', voicedS)
  'p' -> ('h', halfVS)
  _ -> (c, [])

data PartK = PCons | PVoice | PVow | PForm deriving Eq

moraParts :: Int -> [(PartK, S5)]             -- 1 文字 → [(部品の種類, 点数), …]
moraParts i = (PCons, consS b) : [ (PVoice, x) | not (null x) ] ++ [(PVow, vowS v)]
  where { Mora _ c v = moraAt i; (b, x) = baseOf c }

add5 :: Double -> S5 -> S5 -> S5              -- a + w × b
add5 w = zipWith (\p q -> p + q * w)

moraScore :: Int -> S5
moraScore i = foldl' (\s (_, p) -> add5 1 s p) [0, 0, 0, 0, 0] (moraParts i)

wordScore :: Int -> Int -> Int -> S5          -- 全部の部品の足し算
wordScore a b f = add5 1 (add5 second (moraScore a) (moraScore b)) (formS f)

roma :: Int -> String                         -- 1 文字のローマ字
roma i = case moKana (moraAt i) of
  'し' -> "shi"
  'ち' -> "chi"
  'つ' -> "tsu"
  'ふ' -> "fu"
  'じ' -> "ji"
  _ -> filter (/= ' ') [c, v]
  where Mora _ c v = moraAt i

wordBits :: Int -> Int -> Int -> [String]     -- ことばのローマ字を [1 文字目, 間, 2 文字目, 残り] に分けて
wordBits a b f = case f of
  1 -> [roma a, dbl (roma b), roma b, "ri"]
  2 -> [roma a, if take 1 (roma b) `elem` ["a", "i", "u", "e", "o", "y"] then "n'" else "n", roma b, "ri"]
  _ -> [roma a, "", roma b, roma a ++ roma b]
  where dbl s = case s of
          ('c' : _) -> "t"
          (c : _) | c `elem` "aiueo" -> "'"
                  | otherwise -> [c]
          _ -> ""

wordText :: Int -> Int -> Int -> String
wordText a b f = concat (wordBits a b f)

lookOf :: S5 -> Look                          -- 印象の点数 → 見本のつまみ
lookOf s = Look (clampv (0.46 + g 0 / 2.2) 0 1) (clampv (0.42 + 0.35 * g 2 - 0.32 * g 0 + 0.12 * g 4) 0 1) (q (g 3)) (q (g 4 * 1.4))
  where
    g i = at' s i 0
    q v = clampv (0.5 + v / 2.6) 0 1

-- 太く見える大きな文字（まん中が x）。sh なら、うしろに暗い影
bigWord :: Bool -> Float -> RGB -> Float -> Float -> String -> Picture
bigWord sh sz c x y s = Pictures ([ txtCA 60 sz (20, 24, 30) (x + u) (y + v) s | sh, (u, v) <- [(3, 4), (-3, 3), (4, -2), (0, 6), (-4, -1), (6, 5)] ] ++ [ txtC sz c (x + u) (y + v) s | u <- [-1.5, 0, 1.5], v <- [-1.5, 0, 1.5] ])
  where txtCA a z k px py t = Translate (px - textW t z / 2) py (Scale 1 (-1) (label 0 0 z (colA a k) (asciiText t)))

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ panelBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture -- うすい枠のついたカード
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

triDown, triUp :: Float -> Float -> Float -> Picture    -- 先が (x, y) の小さな三角
triDown s x y = Polygon [(x - s, y - 1.5 * s), (x + s, y - 1.5 * s), (x, y)]
triUp s x y = Polygon [(x - s, y + 1.5 * s), (x + s, y + 1.5 * s), (x, y)]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
