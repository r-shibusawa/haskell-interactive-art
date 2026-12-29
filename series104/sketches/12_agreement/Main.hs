-- ============================================
-- 12 評価者はそろっているか ─ 点数のばらつきを「ものの差」「人の差（全体に高め・低め）」「残り」の 3 つに分ける。
-- 点数の表 = 全体の平均 + 行（もの）の差 + 列（人）の差 + 残り　→　平方和もぴったり分かれる
-- 級内相関 ICC = 点数のばらつきのうち「ものの差」の割合。人の差をまちがいに数えるか（絶対の一致）、数えないか（相対の一致）で値が変わる
--   絶対の一致 = σ²もの ÷ (σ²もの + σ²人 + σ²残り)　　相対の一致 = σ²もの ÷ (σ²もの + σ²残り)
-- ↑↓ 人の差　← → 残り　Z X 評価者の人数　N 別の評価者　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sortBy, transpose, zipWith4)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

scaleS :: Double                              -- ★ にぎやかさ → 点数の倍率（ものの差の大きさ）
scaleS = 0.7

data World = World { sdR, sdE :: !Double, crowd, seed :: !Int, dat :: [[Double]], an :: TwoWay }

-- 2 元配置の結果：全体の平均、行と列の差、残りの表、全体の平方和、3 つの平方和、分散の推定、ICC（絶対・相対・平均点の相対）
data TwoWay = TwoWay { gm :: !Double, rowD, colD :: [Double], rest :: [[Double]], total :: !Double, ss, vars :: [Double], iccA, iccR, iccK :: !Double }

main :: IO ()
main = runSketch (sketch "104-12 Agreement" startW)
  { skBack = col washi
  , skStart = \_ -> warmMons (V.toList mons) >> printSelfTest selfTest >> pure startW
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = rebuild (World 0.8 0.6 6 12 [] (twoWay []))

rebuild :: World -> World
rebuild w = w { dat = d, an = twoWay d }
  where d = withSeed (seed w * 121) (table12 things (crowd w) (sdR w) (sdE w))

things :: [Double]
things = centred (map ((scaleS *) . livelyOf) monFeats)

-- [もの][人] の連続の点数（丸めも範囲もない）
table12 :: [Double] -> Int -> Double -> Double -> Rand [[Double]]
table12 ob k sr se = do
  rt <- replicateR k (fmap (sr *) randn)
  mapM (\o -> mapM (\r -> fmap (\e -> 4 + o + r + se * e) randn) rt) ob

twoWay :: [[Double]] -> TwoWay                -- 2 元配置（くり返しなし）の分散分析と、ICC
twoWay x = TwoWay g row cl rs tot [sR, sC, sE] [(mR - mE) / k, (mC - mE) / n, mE]
    ((mR - mE) / (mR + (k - 1) * mE + k * (mC - mE) / n)) ((mR - mE) / (mR + (k - 1) * mE)) ((mR - mE) / mR)
  where
    n = i2d (length x)
    k = i2d (maybe 0 length (listToMaybe x))
    g = meanOf (map meanOf x)
    row = [ meanOf r - g | r <- x ]
    cl = [ meanOf c - g | c <- transpose x ]
    rs = [ [ v - g - a - b | (v, b) <- zip r cl ] | (r, a) <- zip x row ]
    sq = sumOf . map (\v -> v * v)
    tot = sumOf [ (v - g) * (v - g) | r <- x, v <- r ]
    (sR, sC, sE) = (k * sq row, n * sq cl, sumOf (map sq rs))
    (mR, mC, mE) = (sR / (n - 1), sC / (k - 1), sE / ((n - 1) * (k - 1)))

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Do the raters agree? Splitting scores into things, people and rest (intraclass correlation)"
      ("UP DOWN sd of people (" ++ fmtN (sdR w) 1 ++ ")  LEFT RIGHT sd of rest (" ++ fmtN (sdE w) 1 ++ ")  Z X raters (" ++ show m ++ ")  N other raters  R restart  S save")
  , Pictures [ Pictures (note nm x (y0 - 32) c 15 L
        : [ note ("= mean " ++ fmtN (gm a) 1 ++ " +") x (y0 - 10) ink 14 L | t == 1 ] ++ [ note "+" (x - 34) (y0 + 4 * ch + 8) ink 24 L | t > 1 ]
        ++ [ note (show j) (x + (i2f j - 0.5) * cw) (y0 - 9) dimc 14 C | t /= 1, j <- [1 .. m] ]
        ++ [ monAt i (x - 26) (y0 + (i2f r + 0.5) * ch) (ch * 0.92) | t == 0, (r, i) <- ixs ord ]
        ++ [ Pictures [cell washi (mixCol panelc (if u > 0 then shu else aic) (clampv (abs u / 2.6) 0 1)) xx yy cw ch, if cw > 25 then noteFit (fmtN v 1) (xx + cw / 2) (yy + ch / 2 + 5) (if abs u > 1.3 then panelc else ink) 14 C (cw - 5) else Blank]
           | (r, i) <- ixs ord, (j, v) <- ixs (at' tab i []), let { u = if t == 0 then v - 4 else v; xx = x + i2f j * cw; yy = y0 + i2f r * ch } ])
      | (t, (nm, c, tab)) <- ixs [ ("Scores", ink, dat w), ("Things (row means)", shu, [ replicate m v | v <- rowD a ]), ("People (column means)", aic, map (const (colD a)) things), ("Rest", kin, rest a) ], let x = x0 + i2f t * (tw + 46) ]
  , note ("Down: 8 patterns (more lively below). Across: raters 1-" ++ show m ++ ". Red = high, blue = low") x0 (y0 + 8 * ch + 24) dimc 14 L
  -- ---- 下：平方和と分散
  , noteFit ("Sum of squares: " ++ joinWith " + " [ s ++ " " ++ fmtN q 1 | (s, q) <- zip names (ss a) ] ++ " = " ++ fmtN (total a) 1) x0 by ink 14 L bw
  , Pictures [ box c x (by + 12) wd 28 | (c, x, wd) <- zip3 tints (scanl (+) x0 widths) widths ]
  , noteFit "Variance of one score: estimate (bar) and planted value (black)" x0 vb ink 14 L bw
  , Pictures [ Pictures [note s x0 (y + 14) c 14 L, boxA 170 c (x0 + 60) y (ll * d2f (max 0 v / mxv)) 18, let xt = x0 + 60 + ll * d2f (t / mxv) in seg 3 ink xt (y - 3) xt (y + 21), note (fmtN (max 0 v) 2) (x0 + bw) (y + 14) ink 14 R]
             | (i, (s, c, v, t)) <- ixs (zipWith4 (,,,) names tints (vars a) planted), let y = vb + 14 + i2f i * 27 ]
  -- ---- 右下：ICC
  , Pictures [ Pictures [note s x1 y ink 15 L, hbar x1 (y + 9) (w1 - 80) 14 v c, note (fmtN v 2) (x1 + w1 - 68) (y + 23) c 19 L, noteFit ex x1 (y + 41) dimc 14 L w1]
             | (i, (s, v, c, ex)) <- ixs
                 [ ("Absolute agreement", iccA a, shu, "same score? (people's level counts as error)")
                 , ("Relative agreement", iccR a, matsu, "same order and spacing? (level not counted)")
                 , ("Relative, mean of " ++ show m ++ " raters", iccK a, fuji, "rest shrinks to 1/" ++ show m ++ ". Same value as alpha in 11") ], let y = by + i2f i * 64 ]
  , drawSelfTest env ]
  where
    a = an w
    m = crowd w
    names = ["things", "people", "rest"]
    tints = [shu, aic, kin]
    x0 = 84
    tw = (envW env - x0 - 36 - 3 * 46) / 4
    ch = min 42 ((envH env - 460) / 8)
    cw = tw / i2f m
    y0 = 162
    ord = orderBy (\i -> at' things i 0) [0 .. 7]
    by = y0 + 8 * ch + 62
    bw = envW env * 0.5 - x0
    widths = [ bw * d2f (q / max 1e-9 (total a)) | q <- ss a ]
    vb = by + 72
    planted = [varOf things * 8 / 7, sdR w * sdR w, sdE w * sdE w]
    mxv = maximum (0.01 : planted ++ vars a) * 1.05
    ll = bw - 116
    x1 = envW env * 0.5 + 60
    w1 = envW env - x1 - 30

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  ArrU -> pure (rebuild w { sdR = min 2 (i2d (jsRound (sdR w * 5 + 1)) / 5) })
  ArrD -> pure (rebuild w { sdR = max 0 (i2d (jsRound (sdR w * 5 - 1)) / 5) })
  ArrR -> pure (rebuild w { sdE = min 2 (i2d (jsRound (sdE w * 5 + 1)) / 5) })
  ArrL -> pure (rebuild w { sdE = max 0 (i2d (jsRound (sdE w * 5 - 1)) / 5) })
  Ch 'x' -> pure (rebuild w { crowd = min 12 (crowd w + 1) })
  Ch 'z' -> pure (rebuild w { crowd = max 2 (crowd w - 1) })
  Ch 'n' -> pure (rebuild w { seed = seed w + 1 })
  Ch 'r' -> pure startW
  Ch 's' -> saveSvg "agreement" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑ で人の差を大きくすると、絶対の一致と相対の一致は、それぞれどうなる？
-- 2. 作品の合否を「5 点以上」で決めるなら、どちらの一致が大事？ 順位を決めるだけなら？
-- 3. → で残りを大きくしてから X で人数を増やすと、平均点の一致はどう変わる？
-- 4. Z で 2 人にして N を何度か押そう。「人の差」の推定は安定する？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1212 $ do
  x <- table12 things 6 0.8 0.6
  ob <- replicateR 300 randn
  big <- fmap twoWay (table12 ob 400 0.8 0.6)
  let a = twoWay x
      c = twoWay [ zipWith (+) r [3, -2, 1, 0, 4, -1] | r <- x ]
      sb = 6 * iccR a / (1 + 5 * iccR a)
      cs = transpose x
      cv p q = sumOf (zipWith (\u v -> (u - meanOf p) * (v - meanOf q)) p q) / 7
      whole = sumOf [ cv p q | p <- cs, q <- cs ]
  pure
    [ ("平方和は、もの + 人 + 残り = 全体。表も 3 つの表と平均の和にもどる", near (sumOf (ss a)) (total a) 1e-9 && all (> 0) (ss a) && and [ near v (gm a + p + q + e) 1e-9 | (r, p, es) <- zip3 x (rowD a) (rest a), (v, q, e) <- zip3 r (colD a) es ])
    , ("残りの表は、どの行もどの列も合計 0", all (\r -> near (sumOf r) 0 1e-9) (rest a ++ transpose (rest a)) && length (rest a) == 8)
    , ("300 個 × 400 人：分散の推定は、仕込んだ 1.00・0.64・0.36 と ±20 %（" ++ joinWith "・" (map (`fmtN` 2) (vars big)) ++ "）", and (zipWith (\q t -> near (q / t) 1 0.2) (vars big) [1, 0.64, 0.36]))
    , ("ICC も仕込んだ比に近い：絶対 0.50、相対 0.74（±0.06）", near (iccA big) 0.5 0.06 && near (iccR big) (1 / 1.36) 0.06)
    , ("人ごとに点を上げ下げしても相対の一致は変わらず、絶対の一致だけが下がる", near (iccR c) (iccR a) 1e-9 && iccA c < iccA a - 0.1)
    , ("6 人の平均点の相対の一致 = スピアマン–ブラウンの式 = 人を「質問」とみたクロンバックの α", near (iccK a) sb 1e-9 && near (iccK a) (6 / 5 * (1 - sumOf [ cv p p | p <- cs ] / whole)) 1e-9) ]

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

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

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
      | otherwise = cur : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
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

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

rankAvg :: [Double] -> [Double]               -- 小さい順の順位 1〜n（同じ値は、順位の平均）
rankAvg a = [ i2d (count (< v)) + (i2d (count (== v)) + 1) / 2 | v <- a ]
  where count p = length (filter p a)

spearman :: [Double] -> [Double] -> Double    -- 順位の相関
spearman a b = corrOf (rankAvg a) (rankAvg b)

centred :: [Double] -> [Double]               -- 平均を 0 にそろえる
centred a = let m = meanOf a in map (subtract m) a

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- 8 つの模様：1 つの家族。特徴は「まるみ」「こまかさ」「あたたかさ」の 3 つだけ（どれも 0〜1）
monFeats :: [[Double]]                        -- ★ A〜H の [まるみ, こまかさ, あたたかさ]
monFeats = [[0.90, 0.05, 0.65], [0.10, 0.85, 0.25], [0.70, 0.40, 0.20], [0.20, 0.25, 0.85], [1.00, 0.90, 0.55], [0.35, 0.10, 0.10], [0.55, 0.95, 0.90], [0.00, 0.58, 0.45]]

monN :: Int -> String                         -- 模様の名前 A〜L
monN k = take 1 (drop k "ABCDEFGHIJKL")

-- 模様 1 つ：特徴、多角形で描いた絵（直径 1）、大きさごとの画素の絵（はじめて使うときに 1 回だけ作る）
data Mon = Mon { mFeat :: [Double], mVec :: Picture, mPix :: V.Vector Picture }

mons :: V.Vector Mon
mons = V.fromList (map monNew monFeats)

monNew :: [Double] -> Mon
monNew f = Mon f (monVector f) (let m = monMaster f in V.generate 161 (monSprite m))

monAt :: Int -> Float -> Float -> Float -> Picture    -- k 番目の模様を中心 (x, y)、直径 s で
monAt k = monPut (mons V.! (k `mod` 8))

monPut :: Mon -> Float -> Float -> Float -> Picture
monPut m x y s
  | s > 160 = Translate x y (Scale s s (mVec m))
  | otherwise = let { d = max 8 (round s); h = if even d then 0 else 0.5; sn v = i2f (floor v) + h } in Translate (sn x) (sn y) (Scale 1 (-1) (mPix m V.! d))

warmMons :: [Mon] -> IO ()                    -- 起動のときに、もとの絵を作っておく
warmMons = mapM_ (\m -> case mPix m V.! 32 of { Bitmap b -> b `seq` pure (); _ -> pure () })

-- 模様の形：輪の数、花びらの数のもと、角ばり p（|x|^p + |y|^p = 1）、輪の間隔 un、5 つの色（地・色 0〜2）。半径は 1
data MonShape = MonShape { msRings, msBase :: !Int, msP, msUn :: !Double, msGround :: RGB, msCols :: [RGB] }

monShape :: [Double] -> MonShape
monShape f = MonShape nr (6 + jsRound (6 * de)) (0.72 + 1.4 * ro) (0.93 / (i2d nr + 0.45))
    (mixCol (221, 232, 231) (250, 227, 202) wa)
    [mixCol (38, 74, 122) (200, 62, 38) wa, mixCol (112, 166, 178) (230, 166, 62) wa, mixCol (54, 104, 96) (140, 44, 66) wa]
  where (ro, de, wa) = (at' f 0 0.5, at' f 1 0.5, at' f 2 0.5)
        nr = 2 + jsRound (3 * de)

-- r 番目の輪：(中心の半径, 花びらの数, 花びらの長さの半分, 太さの半分)
monRing :: MonShape -> Int -> (Double, Int, Double, Double)
monRing ms r =
  let un = msUn ms
      rc = un * (i2d r + 0.95)
      n = msBase ms + r * max 2 (jsRound (i2d (msBase ms) / 2))
  in (rc, n, un * 0.56, min (pi * rc / i2d n * 0.96) (un * 0.62))

monVector :: [Double] -> Picture              -- 多角形で描く（へこんだ花びらは、へこみのない細い 4 角形に分ける）
monVector f = Scale 0.5 0.5 (Pictures (
    Color (col (msGround ms)) (disc 1) : Color (col (c 0)) (ring 0.965 0.024)
    : [ Color (col (c r)) (Pictures (petals r)) | r <- [msRings ms - 1, msRings ms - 2 .. 0] ] ++ [Color (col (c 1)) (disc (d2f (msUn ms * 0.3)))]))
  where
    ms = monShape f
    p = msP ms
    c r = at' (msCols ms) (r `mod` 3) ink
    half = [ (spow (cos t), spow (sin t)) | k <- [0 .. 14 :: Int], let t = 2 * pi * i2d k / 28 ]
    spow u = signum u * abs u ** (2 / p)
    petals r =
      let (rc, n, a, b) = monRing ms r
          place an (u, v) = let { x = rc + a * u; y = b * v } in (d2f (x * cos an - y * sin an), d2f (x * sin an + y * cos an))
          neg (u, v) = (u, negate v)
          one an | p >= 1 = [Polygon (map (place an) (half ++ map neg (reverse (take 13 (drop 1 half)))))]
                 | otherwise = [ Polygon (map (place an) [q0, q1, neg q1, neg q0]) | (q0, q1) <- zip half (drop 1 half) ]
      in concat [ one (2 * pi * (i2d i + i2d (r `mod` 2) / 2) / i2d n) | i <- [0 .. n - 1] ]

-- 点 (x, y) の色の番号：−1 外、0 地、1〜3 色 0〜2（いちばん上に描かれるものから調べる）
monPick :: MonShape -> U.Vector (Double, Int, Double, Double) -> Double -> Double -> Int
monPick ms rs x y
  | q > 1 = -1
  | q < msUn ms * 0.3 = 2
  | abs (q - 0.965) <= 0.012 = 1
  | otherwise = go 0
  where
    !q = sqrt (x * x + y * y)
    !an = atan2 y x
    p = msP ms
    go r | r >= U.length rs = 0
         | q >= rc - a && q <= rc + a * 1.2 && any (inPetal r) [k0 - 1, k0, k0 + 1] = 1 + r `mod` 3
         | otherwise = go (r + 1)
      where (rc, n, a, b) = U.unsafeIndex rs r
            st = 2 * pi / i2d n
            off = i2d (r `mod` 2) / 2
            k0 = jsRound (an / st - off)
            inPetal _ k = let { d = an - (i2d k + off) * st; u = abs ((q * cos d - rc) / a); v = abs (q * sin d / b) } in cos d > 0 && u < 1 && v < 1 && u ** p + v ** p <= 1

-- もとの絵（256 × 256、1 画素を 2 × 2 点で調べる）：（透明度をかけた赤・緑・青, 透明度）
monMaster :: [Double] -> U.Vector (Float, Float, Float, Float)
monMaster f = U.generate (256 * 256) px
  where
    ms = monShape f
    rs = U.fromList [ monRing ms r | r <- [0 .. msRings ms - 1] ]
    tone = V.fromList (msGround ms : msCols ms)
    px i = let (yy, xx) = i `divMod` 256
           in foldl' (\(!r, !g, !b, !a) (dx, dy) ->
                case monPick ms rs ((i2d xx + dx) / 128 - 1) ((i2d yy + dy) / 128 - 1) of
                  -1 -> (r, g, b, a)
                  k -> let (cr, cg, cb) = tone V.! k in (r + cr / 4, g + cg / 4, b + cb / 4, a + 0.25)) (0, 0, 0, 0)
                [(0.25, 0.25), (0.75, 0.25), (0.25, 0.75), (0.75, 0.75)]

-- もとの絵を d × d 画素に縮める（ますの中の平均）
monSprite :: U.Vector (Float, Float, Float, Float) -> Int -> Picture
monSprite m d0 = bs `seq` Bitmap (rememberBitmap (bitmapDataOfByteString d d (BitmapFormat TopToBottom PxRGBA) bs False) bs)
  where
    d = max 8 d0
    k = 256 / i2f d :: Float
    wt v j = min (v + k) (i2f j + 1) - max v (i2f j)          -- ます [v, v + k) と、もとの画素 j の重なり
    bs = BI.unsafeCreate (d * d * 4) (\ptr -> forM_ [0 .. d - 1] (\y -> forM_ [0 .. d - 1] (\x -> do
      let !x0 = i2f x * k
          !y0 = i2f y * k
          !i1 = min 255 (ceiling (x0 + k) - 1) :: Int
          !j1 = min 255 (ceiling (y0 + k) - 1) :: Int
          go !j !i !r !g !b !a
            | j > j1 = (r, g, b, a)
            | i > i1 = go (j + 1) (floor x0) r g b a
            | otherwise = let { (cr, cg, cb, ca) = U.unsafeIndex m (j * 256 + i); !w = wt x0 i * wt y0 j }
                          in go j (i + 1) (r + cr * w) (g + cg * w) (b + cb * w) (a + ca * w)
          (r1, g1, b1, a1) = go (floor y0) (floor x0) 0 0 0 (0 :: Float)
          o = (y * d + x) * 4
          q v = fromIntegral (max 0 (min 255 (round v :: Int))) :: Word8
          un v = if a1 > 0 then q (v / a1) else 0
      pokeByteOff ptr o (un r1) >> pokeByteOff ptr (o + 1) (un g1) >> pokeByteOff ptr (o + 2) (un b1) >> pokeByteOff ptr (o + 3) (q (255 * a1 / (k * k))))))
-- ---- 特徴 → 印象の対応（この教材で決めた模型。人についての事実ではない）。x = 2·特徴 − 1 を −1〜1 として、印象 = 重みつきの和（0 がまん中）
-- ことばは、ローマ字（英語の意味）で画面に出す
impr :: [(String, String, [Double])]          -- (左のことば, 右のことば, まるみ・こまかさ・あたたかさの重み) ★
impr =
  [ ("katai (hard)", "yawarakai (soft)", [1.9, -0.2, 0.5]), ("tsumetai (cold)", "atatakai (warm)", [0.3, 0, 1.9])
  , ("shizuka (quiet)", "nigiyaka (lively)", [0, 1.7, 0.8]), ("tanjun (simple)", "fukuzatsu (complex)", [-0.3, 2.0, 0])
  , ("jimi (plain)", "hade (showy)", [-0.3, 0.8, 1.5]), ("ochitsukanai (restless)", "ochitsuku (calm)", [1.0, -1.1, -0.6])
  , ("konomashikunai (bad)", "konomashii (good)", [0.8, 0.5, 0.2]) ]

imprOf :: Int -> [Double] -> Double
imprOf q f = case (drop q impr, f) of
  ((_, _, [a, b, c]) : _, [x, y, z]) -> a * (2 * x - 1) + b * (2 * y - 1) + c * (2 * z - 1)
  _ -> 0

livelyOf :: [Double] -> Double                -- 「にぎやかさ」の本当の値（仕込んだ値）
livelyOf = imprOf 2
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
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
