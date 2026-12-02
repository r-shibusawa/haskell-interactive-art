-- ============================================
-- 77-02 画像をパッチに ─ 16 × 16 の机の画像を正方形のパッチに切り、1 枚ずつ「数の並び → 掛け算でベクトル」にして 1 つのトークンにする。
-- ただのベクトルの集まりでは「どこにあったか」がわからないので、位置の情報（サイン・コサイン）を足す。
-- 右の表 = トークンどうしの似ている度合い（コサイン類似度）。何もない机のパッチは、位置の情報がないと全部同じになってしまう
-- （小さな窓をずらして同じ計算をする畳み込みはシリーズ 68 の 10。パッチに切って掛けるのは「窓の幅 = ずらす幅」の畳み込みと同じ計算）
-- 操作：↑↓ パッチの大きさ（2・4・8）/ P 位置の情報 あり ⇔ なし / ← → 画像をパッチ 1 枚ぶんずらす / クリック パッチを選ぶ / R 別の場面
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pdim :: Int
pdim = 8                                      -- ★ トークン 1 つのベクトルの長さ

posGain :: Double
posGain = 1.0                                 -- ★ 位置の情報の強さ（大きいほど位置が効く）

data World = World
  { wPsz    :: !Int
  , wUsePos :: !Bool
  , wShift  :: !Int
  , wScene  :: [Item]                         -- 手先を除いた物
  , wSel    :: !Int
  , wSeed   :: !Int
  , wImg    :: !Vec
  , wTok    :: [Vec]
  , wSim    :: [[Double]]
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-02 Image patches" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = newScene2 (World 4 True 0 [] 5 72 U.empty [] [] []) 72

newScene2 :: World -> Int -> World
newScene2 w sd = rebuild w { wSeed = sd, wScene = [ it | it <- sceneItems (withSeed sd (worldRand 3 2)), itKind it /= 2 ] }

-- パッチ → ベクトルの重み（大きさごとに種で決まる乱数。今の乱数の列は進めない）
projW :: Int -> Vec
projW ps = withSeed (100 + ps) (randArr (ps * ps * 3 * pdim) (1 / sqrt (i2d (ps * ps * 3))))

-- 画像を右へ k 画素ずらす（はみ出した分は左から出てくる）
rollImg :: Vec -> Int -> Vec
rollImg img k = U.generate (U.length img) (\o ->
  let (p, c) = o `divMod` 3
      (y, x') = p `divMod` imgN
      x = (x' - k) `mod` imgN
  in vecAt img ((y * imgN + x) * 3 + c))

-- 2 次元の位置：前半に行、後半に列のサイン・コサイン
pos2 :: Int -> Int -> Vec
pos2 r c = let h = pdim `div` 2
               a = posEnc r h
               b = posEnc c h
           in U.generate pdim (\t -> if t < h then vecAt a t * posGain else vecAt b (t - h) * posGain)

-- 各パッチ：(画素 − 机の色) を 1 列に → W を掛ける → (位置を足す)
embedPatches :: Vec -> Int -> Vec -> Bool -> [Vec]
embedPatches img ps w withPos =
  let n = imgN `div` ps
      l = ps * ps * 3
      (tr, tg, tb) = rgbD tableRgb
      tbl q = case q `mod` 3 of { 0 -> tr; 1 -> tg; _ -> tb } / 255
      one k v = let o = U.generate pdim (\t -> foldl' (\z q -> z + (vecAt v q - tbl q) * vecAt w (q * pdim + t)) 0 [0 .. l - 1])
                in if withPos then U.zipWith (+) o (pos2 (k `div` n) (k `mod` n)) else o
  in zipWith one [0 ..] (cutPatches img ps)

cosSim :: Vec -> Vec -> Double
cosSim a b =
  let (s, na, nb) = foldl' (\(s0, a0, b0) i -> let x = vecAt a i; y = vecAt b i in (s0 + x * y, a0 + x * x, b0 + y * y)) (0, 0, 0) [0 .. U.length a - 1]
  in if na > 1e-20 && nb > 1e-20 then s / sqrt (na * nb) else (if na <= 1e-20 && nb <= 1e-20 then 1 else 0)

rebuild :: World -> World
rebuild w =
  let img = rollImg (renderScene (wScene w)) (wShift w * wPsz w)
      tok = embedPatches img (wPsz w) (projW (wPsz w)) (wUsePos w)
  in w { wImg = img, wTok = tok, wSim = [ [ cosSim a b | b <- tok ] | a <- tok ], wSel = max 0 (min (length tok - 1) (wSel w)) }

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Image to patches: cut, turn into vectors, add position info"
      "Up/Down patch size (2, 4, 8)   P position info on/off   Left/Right shift the image by one patch   click choose a patch   R new scene"
  , drawPix (wImg w) ix iy (i2f imgN * cell)
  , Color (colA 200 (255, 255, 255)) (Pictures (concat [ [ Line [(ix + i2f k * i2f ps * cell, iy), (ix + i2f k * i2f ps * cell, iy + i2f imgN * cell)]
                                                         , Line [(ix, iy + i2f k * i2f ps * cell), (ix + i2f imgN * cell, iy + i2f k * i2f ps * cell)] ] | k <- [1 .. n - 1] ]))
  , Color (col mred) (frameTL 3 (ix + i2f sc * i2f ps * cell) (iy + i2f sr * i2f ps * cell) (i2f ps * cell) (i2f ps * cell))
  , note ("Patch " ++ show ps ++ "x" ++ show ps ++ " px -> " ++ show n ++ "x" ++ show n ++ " = " ++ show nt ++ " tokens") ix (iy + i2f imgN * cell + 28) ink 15
  , note ("(each: " ++ show (ps * ps * 3) ++ " numbers -> a vector of length " ++ show pdim ++ ")") ix (iy + i2f imgN * cell + 48) ink 14
  , note ("Position info: " ++ (if wUsePos w then "ON (P removes)" else "OFF (P adds)") ++ "   shift: " ++ show (wShift w) ++ " patches") ix (iy + i2f imgN * cell + 74) (if wUsePos w then mblue else mred) 15
  , note "4x more tokens -> attention (all pairs) costs 16x" ix (iy + i2f imgN * cell + 98) dimc 14
  -- ---- まん中：選んだトークン
  , note ("Patch " ++ show (wSel w) ++ " (row " ++ show sr ++ ", col " ++ show sc ++ ")") mx my ink 15 ]
  ++ concat [ [ Color (col (divCol (x / 2))) (rectTL mx (my + 14 + i2f t * 30) 120 26)
              , sayM (fmtN x 3) (mx + 60) (my + 27 + i2f t * 30) 14 (col ink) ] | (t, x) <- zip [0 :: Int ..] (U.toList v) ]
  ++ (if wUsePos w then note "pos" (mx + 136) (my + 10) mblue 14 : [ note (fmtN x 2) (mx + 136) (my + 32 + i2f t * 30) mblue 14 | (t, x) <- zip [0 :: Int ..] (U.toList (pos2 sr sc)) ] else [])
  ++ [ note ("Same as this: " ++ show same) mx (my + 270) (if same > 0 then mred else mgreen) 15 ]
  ++ [ note s mx (my + 292 + i2f k * 18) dimc 14 | (k, s) <- zip [0 :: Int ..] (if same > 0 then ["same content (empty", "table...) and no position", "-> cannot tell apart"] else ["all can be told apart:", "position info", "is working"]) ]
  -- ---- 右：似ている度合いの表
  ++ [ note ("Cosine similarity (" ++ show nt ++ " x " ++ show nt ++ "): blue = alike, red = opposite") gx0 (gy0 - 14) ink 14 ]
  ++ [ Color (col (divCol s)) (rectTL (gx0 + i2f j * c) (gy0 + i2f i * c) cs cs) | (i, row) <- zip [0 :: Int ..] (wSim w), (j, s) <- zip [0 :: Int ..] row ]
  ++ [ Color (col mred) (frameTL 2 gx0 (gy0 + i2f (wSel w) * c) (i2f nt * c) c)
     , note ("Selected row (red frame): " ++ (if wUsePos w then "nearby patches are more alike (position)" else "patches with the same content are all 1.00")) gx0 (gy0 + gs + 24) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    ps = wPsz w
    n = imgN `div` ps
    cell = 22
    ix = 30
    iy = 110
    sr = wSel w `div` n
    sc = wSel w `mod` n
    mx = 410
    my = 120
    v = at' (wTok w) (wSel w) U.empty
    same = length [ () | (j, s) <- zip [0 :: Int ..] (at' (wSim w) (wSel w) []), j /= wSel w, s > 0.9999 ]
    nt = length (wTok w)
    gx0 = 640
    gy0 = 120
    gs = min (envW env - gx0 - 30) (envH env - gy0 - 100)
    c = gs / i2f (max 1 nt)
    cs = max 1 (c - (if c > 4 then 0.5 else 0))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        ps = i2f (wPsz w) * 22
        n = imgN `div` wPsz w
    in pure (if mx >= 30 && mx < 30 + 16 * 22 && my >= 110 && my < 110 + 16 * 22 then rebuild w { wSel = floor ((my - 110) / ps) * n + floor ((mx - 30) / ps) } else w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (rebuild w { wPsz = if wPsz w == 2 then 4 else 8 })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (rebuild w { wPsz = if wPsz w == 8 then 4 else 2 })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (rebuild w { wShift = (wShift w + 1) `mod` (imgN `div` wPsz w) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> let m = imgN `div` wPsz w in pure (rebuild w { wShift = (wShift w + m - 1) `mod` m })
  EventKey (Char c) Down _ _
    | c == 'p' || c == 'P' -> pure (rebuild w { wUsePos = not (wUsePos w) })
    | c == 'r' || c == 'R' -> pure (newScene2 w (wSeed w + 1))
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. P で位置の情報を消すと、右の表はどうなる？ 何もない机のパッチどうしは？
-- 2. 位置なしで ← → ずらすと、選んだトークンの中身はどうなる？（表の行と列が並び替わるだけ）
-- 3. パッチを 2 にすると、ブロック（3 × 3 画素）は何枚のパッチにまたがる？ 8 にすると？
-- 4. posGain を 0.2 や 3 にして、表の模様をくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let img = renderScene (sceneItems (withSeed 11 (worldRand 3 2)))
      okCut = and [ length pp == n * n && and [ vecAt v q == vecAt img ((y * imgN + x) * 3 + q `mod` 3)
                                              | (k, v) <- zip [0 ..] pp, q <- [0 .. U.length v - 1]
                                              , let p = q `div` 3, let y = (k `div` n) * ps + p `div` ps, let x = (k `mod` n) * ps + p `mod` ps ]
                  | ps <- [2, 4, 8], let pp = cutPatches img ps, let n = imgN `div` ps ]
      w = projW 4
      a = embedPatches img 4 w False
      b = embedPatches img 4 w True
      (tr, tg, tb) = rgbD tableRgb
      tbl q = case q `mod` 3 of { 0 -> tr; 1 -> tg; _ -> tb } / 255
      empty = [ k | (k, v) <- zip [0 ..] (cutPatches img 4), and [ x == tbl q | (q, x) <- zip [0 ..] (U.toList v) ] ]
      e0 = at' a (headOr 0 empty) U.empty
      distinct = and [ cosSim (at' b i U.empty) (at' b j U.empty) <= 0.9999 | i <- [0 .. 15], j <- [i + 1 .. 15] ]
      sh = embedPatches (rollImg img 4) 4 w False
      perm = and [ and (zipWith (\x y -> near x y 1e-12) (U.toList (at' sh (r * 4 + (c + 1) `mod` 4) U.empty)) (U.toList (at' a k U.empty)))
                 | k <- [0 .. 15], let r = k `div` 4, let c = k `mod` 4 ]
      conv = and [ near z (vecAt (at' a (r * 4 + c) U.empty) t) 1e-12
                 | r <- [0 .. 3], c <- [0 .. 3], t <- [0 .. pdim - 1]
                 , let z = foldl' (\zz (y, x, ch) -> zz + (vecAt img (((r * 4 + y) * imgN + c * 4 + x) * 3 + ch) - tbl ch) * vecAt w (((y * 4 + x) * 3 + ch) * pdim + t)) 0
                             [ (y, x, ch) | y <- [0 .. 3], x <- [0 .. 3], ch <- [0 .. 2] ] ]
      pes = [ pos2 r c | r <- [0 .. 7], c <- [0 .. 7] ]
      pd = and [ U.all (\x -> abs x <= posGain + 1e-12) p && and [ j == i || or (zipWith (\x y -> abs (x - y) > 1e-6) (U.toList p) (U.toList q)) | (j, q) <- zip [0 :: Int ..] pes ]
               | (i, p) <- zip [0 ..] pes ]
  in [ ("パッチの大きさ 2・4・8：枚数 (16/大きさ)²、並べ直すと元の画像", okCut)
     , ("位置なし：何もない机のパッチ（2 枚以上）は全部同じベクトル", length empty >= 2 && all (\k -> at' a k U.empty == e0) empty)
     , ("位置あり：16 個のトークンが全部ちがう", distinct)
     , ("位置なしで 1 枚ずらすと、トークンは並び替わるだけ", perm)
     , ("パッチの埋め込み = 窓 4・ずらし幅 4 の畳み込み", conv)
     , ("位置の情報：8 × 8 の場所が全部ちがい、大きさは POS_GAIN 以下", pd) ]

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

-- ---- 小さな語彙（この教材のために作った 32 語）。番号 = 並びの位置
vocab :: [String]
vocab = [ "<始>", "<?>", "<終>"
        , "赤い", "緑の", "黄色い", "青い", "紫の"                 -- 色（ブロックは赤・緑・黄、箱は青・紫）
        , "ブロック", "箱", "もの", "机", "全部"                    -- もの
        , "左", "右", "まん中"                                       -- 場所
        , "を", "に", "へ", "の", "と", "、", "。"                  -- つなぎ
        , "つかんで", "入れて", "置いて", "押して", "運んで", "片づけて"   -- 動き
        , "まず", "次に", "それから" ]                               -- 順番

-- 画面に出すときの書き方（gloss は日本語を出せないので、英語・つなぎの語はローマ字）
vocabEn :: [String]
vocabEn = [ "<BOS>", "<?>", "<EOS>"
          , "red", "green", "yellow", "blue", "purple"
          , "block", "box", "thing", "table", "all"
          , "left", "right", "middle"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "grab", "put-in", "place", "push", "carry", "clear-up"
          , "first", "next", "then" ]

-- ローマ字（日本語の単語そのものを見せたいとき：01 の単語分けなど）
vocabRo :: [String]
vocabRo = [ "<BOS>", "<?>", "<EOS>"
          , "akai", "midori-no", "kiiroi", "aoi", "murasaki-no"
          , "burokku", "hako", "mono", "tsukue", "zenbu"
          , "hidari", "migi", "mannaka"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "tsukande", "irete", "oite", "oshite", "hakonde", "katazukete"
          , "mazu", "tsugini", "sorekara" ]

romaTok :: Int -> String
romaTok k = at' vocabRo k "<?>"

vocabN, unkId :: Int
vocabN = 32
unkId = 1

vocabAt :: Int -> String                      -- 番号の語（なければ "<?>"）
vocabAt k = at' vocab k "<?>"

glossTok :: Int -> String                     -- 番号の語を画面用に
glossTok k = at' vocabEn k "<?>"

wordId :: String -> Int                       -- 語の番号（なければ <?> = 1）
wordId w = headOr unkId [ i | (i, v) <- zip [0 ..] vocab, v == w ]

-- 文 → 番号の列（いちばん長く一致する語から取る「最長一致」）。知らない文字は <?> 1 つにまとめる
toIds :: String -> [Int]
toIds = go False
  where
    go _ [] = []
    go unk s@(c : rest)
      | c == ' ' = go unk rest
      | otherwise = case longest s of
          Nothing -> if unk then go True rest else unkId : go True rest
          Just (k, n) -> k : go False (drop n s)
    longest s = foldl' (\b (k, w) -> let n = length w in if n > maybe 0 snd b && w `isPrefixOf` s then Just (k, n) else b) Nothing (drop 3 (zip [0 ..] vocab))

fromIds :: [Int] -> String                    -- 番号の列 → 文
fromIds = concatMap vocabAt

-- 文を画面用に：語は glossTok、知らない語は unkWords の書き方（なければ <?>）、語のあいだは空白
glossIds :: [Int] -> String
glossIds = unwords . map glossTok

glossText :: String -> String
glossText = unwords . go
  where
    go [] = []
    go s@(c : rest)
      | c == ' ' = go rest
      | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
          [] -> let (u, r) = spanUnk s in (headOr "<?>" [ e | (j, e) <- unkWords, j == u ]) : go r
          ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in glossTok k : go (drop n s)
    spanUnk s = case s of
      [] -> ([], [])
      (c : r) | c == ' ' || any (`isPrefixOf` s) (drop 3 vocab) -> ([], s)
              | otherwise -> let (a, b) = spanUnk r in (c : a, b)

unkWords :: [(String, String)]                -- 語彙にない語の画面での書き方
unkWords = [("ボール", "booru(ball)"), ("棚", "tana(shelf)")]

colName, colEn :: [String]
colName = ["赤い", "緑の", "黄色い", "青い", "紫の"]   -- 色の番号 0〜4（0〜2 = ブロック、3・4 = 箱）
colEn = ["red", "green", "yellow", "blue", "purple"]

colRgb :: Int -> RGB
colRgb k = at' [(214, 52, 44), (52, 164, 80), (236, 196, 36), (40, 92, 214), (140, 70, 184)] k ink

tableRgb :: RGB                               -- 机の色
tableRgb = (226, 210, 180)

-- 画像に描く物：Item { 種類 0 ブロック / 1 箱 / 2 手先, 色, x, y }
data Item = Item { itKind, itCol :: !Int, itX, itY :: !Double }

-- ---- 16 × 16 の机の画像を作る。物 = Item { 種類 0 ブロック（3 × 3 の四角）/ 1 箱（5 × 5 の枠）/ 2 手先, 色, x, y }。x, y は 0〜1（y は奥が 1）
imgN :: Int
imgN = 16

pxOf, pyOf :: Double -> Int
pxOf x = max 0 (min (imgN - 1) (jsRound (x * i2d (imgN - 1))))
pyOf y = if isNaN y then 0 else max 0 (min (imgN - 1) (jsRound ((1 - y) * i2d (imgN - 1))))

rgbD :: RGB -> (Double, Double, Double)
rgbD (r, g, b) = (realToFrac r, realToFrac g, realToFrac b)

-- 画像：長さ 16 × 16 × 3、値は 0〜1。番号 = (行 × 16 + 列) × 3 + 色
renderScene :: [Item] -> Vec
renderScene items = runST $ do
  img <- UM.new (imgN * imgN * 3)
  let (tr, tg, tb) = rgbD tableRgb
  forM_ [0 .. imgN * imgN - 1] $ \p -> do
    UM.write img (p * 3) (tr / 255); UM.write img (p * 3 + 1) (tg / 255); UM.write img (p * 3 + 2) (tb / 255)
  let put px py c = when (px >= 0 && py >= 0 && px < imgN && py < imgN) $ do
        let (r, g, b) = rgbD c
            o = (py * imgN + px) * 3
        UM.write img o (r / 255); UM.write img (o + 1) (g / 255); UM.write img (o + 2) (b / 255)
  forM_ [1, 0, 2] $ \kind -> forM_ [ it | it <- items, itKind it == kind ] $ \it -> do   -- 箱 → ブロック → 手先 の順に上書き
    let cx = pxOf (itX it)
        cy = pyOf (itY it)
    case kind of
      1 -> forM_ [-2 .. 2] $ \dx -> forM_ [-2 .. 2] $ \dy -> when (abs dx == 2 || abs dy == 2) (put (cx + dx) (cy + dy) (colRgb (itCol it)))
      0 -> forM_ [-1 .. 1] $ \dx -> forM_ [-1 .. 1] $ \dy -> put (cx + dx) (cy + dy) (colRgb (itCol it))
      _ -> mapM_ (\(dx, dy) -> put (cx + dx) (cy + dy) ink) [(-1, -1), (1, -1), (-1, 1), (1, 1)]
  U.freeze img

-- 画像（0〜1、n × n）を左上 (x, y)、1 辺 w ピクセルで描く（1 画素 = 1 つの四角）
drawPixN :: Int -> Vec -> Float -> Float -> Float -> Picture
drawPixN n img x y w =
  let c = w / i2f n
      px p = let v k = f2 (clampv (vecAt img (p * 3 + k)) 0 1) * 255 in (v 0, v 1, v 2)
  in Pictures ([ Color (col (px (r * n + q))) (rectTL (x + i2f q * c) (y + i2f r * c) (c + 0.6) (c + 0.6)) | r <- [0 .. n - 1], q <- [0 .. n - 1] ]
               ++ [Color (col linec) (frameTL 1 x y w w)])

drawPix :: Vec -> Float -> Float -> Float -> Picture
drawPix = drawPixN imgN

-- 画像を ps × ps のパッチに切る。パッチ k = (行 r, 列 c) の中身を 1 列に並べたベクトル（長さ ps·ps·3）
cutPatches :: Vec -> Int -> [Vec]
cutPatches img ps =
  let n = imgN `div` ps
  in [ U.fromList [ vecAt img (((r * ps + y) * imgN + c * ps + x) * 3 + ch) | y <- [0 .. ps - 1], x <- [0 .. ps - 1], ch <- [0 .. 2] ]
     | r <- [0 .. n - 1], c <- [0 .. n - 1] ]

-- サイン・コサインの位置の情報（Transformer と同じ形の式）。長さ d
posEnc :: Int -> Int -> Vec
posEnc pos d = U.generate d (\i -> let i0 = i - i `mod` 2
                                       f = 100 ** (negate (i2d i0) / i2d d)
                                   in if even i then sin (i2d pos * f) else cos (i2d pos * f))

-- ---- 2D の「つかんで運ぶ」シミュレータ。机は 0〜1 の正方形（y は奥が 1）。ロボットの手先（ex, ey）が動き、ブロックをつかんで箱へ
-- ブロック Block { 色（0 赤・1 緑・2 黄）, x, y, 入った箱の番号（なければ −1）}、箱 BoxT { 色（3 青・4 紫）, x, y }
data Block = Block { bCol :: !Int, bX, bY :: !Double, bIn :: !Int }

data BoxT = BoxT { xCol :: !Int, xX, xY :: !Double }

data SimW = SimW { swBlocks :: [Block], swBoxes :: [BoxT], swEx, swEy :: !Double, swHeld :: !Int, swT :: !Int }

type Act = (Double, Double, Double)           -- 行動 [vx, vy, g]

vmax, grabR, boxR :: Double
vmax = 0.035                                  -- ★ 1 歩で動ける距離
grabR = 0.07                                  -- ★ つかめる距離
boxR = 0.1                                    -- ★ 箱に入ったとみなす距離

worldNew :: [(Int, Double, Double)] -> [(Int, Double, Double)] -> SimW
worldNew bls bxs = SimW [ Block c x y (-1) | (c, x, y) <- bls ] [ BoxT c x y | (c, x, y) <- bxs ] 0.5 0.08 (-1) 0

-- ランダムな場面（ブロック nb 個、箱 nx 個。箱は左右に 1 つずつ、重ならないように置く）
worldRand :: Int -> Int -> R SimW
worldRand nb nx = do
  u <- rnd
  let side = if u < 0.5 then 0 else 1 :: Int
      free pts x y r = all (\(px, py, pr) -> hypot (px - x) (py - y) > r + pr) pts
      place pts tries mk r lim = do
        (x, y) <- mk
        let t' = tries + 1
        if not (free pts x y r) && t' < lim then place pts t' mk r lim else pure (x, y, t')
      boxLoop (pts, bxs, tries) i = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure ((if i `mod` 2 == side then 0.1 else 0.62) + a * 0.28, 0.55 + b * 0.35) }) 0.1 500
        pure (pts ++ [(x, y, 0.1)], bxs ++ [(3 + i `mod` 2, x, y)], t')
  (pts1, bxs, tries1) <- foldlR boxLoop ([], [], 0 :: Int) [0 .. nx - 1]
  cols <- fmap (take nb) (shuffleArr [0, 1, 2])
  let blockLoop (pts, bls, tries) c = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure (0.08 + a * 0.84, 0.12 + b * 0.4) }) 0.06 900
        pure (pts ++ [(x, y, 0.06)], bls ++ [(c, x, y)], t')
  (_, bls, _) <- foldlR blockLoop (pts1, [], tries1) cols
  pure (worldNew (sortBy (\(a, _, _) (b, _, _) -> compare a b) bls) bxs)

blockOf :: SimW -> Int -> Int                 -- 色 c のブロックの番号（なければ −1）
blockOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBlocks w), bCol b == c ]

boxOf :: SimW -> Int -> Int
boxOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBoxes w), xCol b == c ]

blockAt :: SimW -> Int -> Block
blockAt w i = at' (swBlocks w) i (Block 0 0 0 (-1))

boxAt :: SimW -> Int -> BoxT
boxAt w i = at' (swBoxes w) i (BoxT 3 0 0)

-- 行動 a = [vx, vy, g]：手先を動かす（速さに上限）、g > 0.5 なら閉じる（つかむ）、≤ 0.5 なら開く（はなす）
worldStep :: SimW -> Act -> SimW
worldStep w (a0, a1, a2) =
  let vx0 = clampv a0 (-1) 1 * vmax
      vy0 = clampv a1 (-1) 1 * vmax
      l = hypot vx0 vy0
      (vx, vy) = if l > vmax then (vx0 * (vmax / l), vy0 * (vmax / l)) else (vx0, vy0)
      ex = clampv (swEx w + vx) 0 1
      ey = clampv (swEy w + vy) 0 1
      bl0 = if swHeld w >= 0 then modifyAt (swHeld w) (\b -> b { bX = ex, bY = ey }) (swBlocks w) else swBlocks w
      w1 = w { swEx = ex, swEy = ey, swT = swT w + 1, swBlocks = bl0 }
  in if a2 > 0.5 && swHeld w1 < 0
       then let (best, _) = foldl' (\(bi, bd) (i, b) -> let d = hypot (bX b - ex) (bY b - ey) in if bIn b < 0 && d < bd then (i, d) else (bi, bd)) (-1, grabR) (zip [0 ..] bl0)
            in if best >= 0 then w1 { swHeld = best, swBlocks = modifyAt best (\b -> b { bX = ex, bY = ey }) bl0 } else w1
     else if a2 <= 0.5 && swHeld w1 >= 0
       then let b = blockAt w1 (swHeld w1)
                k = foldl' (\kk (i, x) -> if hypot (xX x - bX b) (xY x - bY b) < boxR then i else kk) (bIn b) (zip [0 ..] (swBoxes w1))
            in w1 { swHeld = -1, swBlocks = modifyAt (swHeld w1) (\bb -> bb { bIn = k }) bl0 }
     else w1

-- 目標の点へ向かう速度（−1〜1 に正規化）
moveToward :: SimW -> Double -> Double -> (Double, Double)
moveToward w tx ty =
  let dx = tx - swEx w
      dy = ty - swEy w
      l = hypot dx dy / vmax
  in if l > 1 then (dx / vmax / l, dy / vmax / l) else (dx / vmax, dy / vmax)

-- お手本（スクリプトの専門家）：ブロック bi を箱 xi へ。戻り値 [vx, vy, g]
expertAct :: SimW -> Int -> Int -> Act
expertAct w bi xi
  | bIn b == xi = (0, 0, 0)
  | swHeld w >= 0 && swHeld w /= bi = (0, 0, 0)            -- ちがう物を持っていたら、はなす
  | swHeld w /= bi = let (v0, v1) = moveToward w (bX b) (bY b) in (v0, v1, if hypot (bX b - swEx w) (bY b - swEy w) < 0.05 then 1 else 0)
  | otherwise = let (v0, v1) = moveToward w (xX x) (xY x) in (v0, v1, if hypot (xX x - swEx w) (xY x - swEy w) < 0.05 then 0 else 1)
  where
    b = blockAt w bi
    x = boxAt w xi

-- 画像を作るための物の一覧（image の Item）
sceneItems :: SimW -> [Item]
sceneItems w = [ Item 1 (xCol b) (xX b) (xY b) | b <- swBoxes w ] ++ [ Item 0 (bCol b) (bX b) (bY b) | b <- swBlocks w ] ++ [Item 2 0 (swEx w) (swEy w)]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
