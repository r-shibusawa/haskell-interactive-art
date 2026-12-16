-- ============================================
-- 02 ランク 1 の部品に分ける 【古典】
-- 「列ベクトル × 行ベクトル」の形の行列は、どの行もたがいに定数倍なのでランク 1。これが行列の「部品」。
-- 消去法の 1 段は「軸（0 でない成分）を通る列 × 行 ÷ 軸」という部品を 1 つ引くこと。引くたびにランクが 1 ずつ下がり、
-- ランクと同じ回数で残りが 0 になる。つまり、ランク = 必要な部品の最小の個数。
-- 3 方向のテンソルの部品は a ⊗ b ⊗ c（成分は a[i]·b[j]·c[k]）。部品の個数の最小を、テンソルのランクと呼ぶ。
-- 操作：1〜4 行列のランクを選ぶ　← → 部品を 1 つずつ引く / 戻す　N 数を入れかえる　T テンソルの部品の数（1〜3）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy, transpose)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator)
import Data.Ratio (numerator, denominator)
entry02 :: Int
entry02 = 2                                   -- ★ もとになる乱数の大きさ

-- 部品 1 つ：列 × 行 ÷ 軸。軸は残りの (r, c) 成分
data Piece = Piece { pcCol :: [Fr], pcRow :: [Fr], pcPiv :: Fr, pcR :: Int, pcC :: Int }

data World = World
  { wRank, wSeed, wShown, wTerms :: !Int
  , wMat   :: Mat
  , wPieces :: [Piece]                        -- 引いていく部品
  , wRest  :: [[[Fr]]]                        -- rest !! s = 部品を s 個引いた残り
  , wTen   :: [[[Integer]]] }                 -- テンソルの部品 3 個（足の大きさ 2）

main :: IO ()
main = runSketch (sketch "89-02 Rank-one pieces" world0)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = remake (World 3 5 1 2 [] [] [] [])

remake :: World -> World
remake w =
  let m = withSeed (wSeed w * 8 + wRank w) (matOfRank 4 5 (wRank w) entry02)
      (ps, rs) = peelPieces m
      ten = withSeed (wSeed w * 8 + 7) (replicateR 3 (replicateR 3 (do
              a <- rndSmall 2
              b <- rndSmall 2
              pure (if a == 0 && b == 0 then [1, b] else [a, b]))))
  in w { wMat = m, wPieces = ps, wRest = rs, wShown = min (wShown w) (length ps), wTen = ten }

-- 部品を 1 つずつ引いていく。戻り値：(部品のリスト, 残りのリスト（0 個引いたものから）)
peelPieces :: Mat -> ([Piece], [[[Fr]]])
peelPieces m = go (map (map fromInteger) m) [] []
  where
    go r ps rs =
      let ncol = length (headOr [] r)
          found = [ (pr, pc) | pc <- [0 .. ncol - 1], (pr, row) <- zip [0 ..] r, at' row pc 0 /= 0 ]
      in case found of
           [] -> (reverse ps, reverse (r : rs))
           ((pr, pc) : _) ->
             let colv = map (\row -> at' row pc 0) r
                 rowv = at' r pr []
                 piv = at' rowv pc 1
                 r' = [ [ v - a * b / piv | (v, b) <- zip rw rowv ] | (rw, a) <- zip r colv ]
             in go r' (Piece colv rowv piv pr pc : ps) (r : rs)

pieceMat :: Piece -> [[Fr]]
pieceMat p = [ [ a * b / pcPiv p | b <- pcRow p ] | a <- pcCol p ]

-- 分数の行列を描く（hi i j = 光らせるか）
drawFrMat :: [[Fr]] -> Float -> Float -> Float -> Float -> RGB -> (Int -> Int -> Bool) -> Picture
drawFrMat m x y cw ch c hi = Pictures
  [ Pictures [ Color (if hi i j then col hiC else if z then col panelc else colA 70 c) (rectTL x0 y0 cw ch)
             , Color (col linec) (frameTL 1 x0 y0 cw ch)
             , noteC (frStr v) (x0 + cw / 2) (y0 + ch / 2 + 1) (if z then dimc else ink) 14 ]
  | (i, row) <- zip [0 ..] m, (j, v) <- zip [0 ..] row
  , let z = v == 0; x0 = x + i2f j * cw; y0 = y + i2f i * ch ]

pieceC :: [RGB]
pieceC = [verm, teal, gold, plum]

-- JavaScript の配列の書き方（1,-2）
arrStr :: [Integer] -> String
arrStr = joinWith "," . map show

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Split into rank-one pieces: fewest pieces = rank" "1-4 choose the rank of the matrix   Left/Right subtract pieces one by one / undo   N new numbers   T number of tensor pieces (1-3)" "[classical]"
    , note ("Matrix A (4 x 5, rank " ++ show (rankExact (wMat w)) ++ ")") 40 126 ink 15
    , drawFrMat (headOr [] (wRest w)) 40 136 cw ch ink (\_ _ -> False)
    , note "=" 266 200 ink 22 ]
  ++ concat [ (if s > 0 then [note "+" (x - 21) 200 (if on then ink else linec) 22] else [])
              ++ (if not on
                    then [ Color (col linec) (frameTL 1 x 136 (cw * 5) (ch * 4)), noteC ("piece " ++ show (s + 1)) (x + cw * 2.5) (136 + ch * 2) linec 14 ]
                    else [ note ("piece " ++ show (s + 1) ++ " (rank 1)") x 126 (pieceC !! s) 14
                         , drawFrMat (pieceMat p) x 136 cw ch (pieceC !! s) (\_ _ -> False) ])
            | (s, p) <- zip [0 ..] (wPieces w), let x = 290 + i2f s * 248; on = s < wShown w ]
  ++ [ note "0 (no pieces needed)" 290 200 dimc 16 | np == 0 ]
  -- 今の段の説明
  ++ [ note ("Rest after " ++ show (wShown w) ++ " piece(s)") 40 (y0 + 20) ink 15
     , note ("rank of rest " ++ show (rankExact (frMatToInt rest))) 40 (y0 + 176) verm 16
     , drawFrMat rest 40 (y0 + 32) cw ch ink (\i j -> case nxt of { Just p -> i == pcR p || j == pcC p; Nothing -> False }) ]
  ++ (case nxt of
        Just p -> [ note "Next piece = lit column x lit row / pivot" 290 (y0 + 20) ink 15
                  , note ("pivot = entry (" ++ show (pcR p) ++ ", " ++ show (pcC p) ++ ") of the rest = " ++ frStr (pcPiv p) ++ " (top of leftmost nonzero column)") 290 (y0 + 46) dimc 14
                  , note ("column = (" ++ joinWith ", " (map frStr (pcCol p)) ++ ")") 290 (y0 + 72) verm 14
                  , note ("row = (" ++ joinWith ", " (map frStr (pcRow p)) ++ ")") 290 (y0 + 96) teal 14
                  , note "Subtracting zeroes the lit row and column; the rank drops by 1 (Right key)" 290 (y0 + 122) dimc 14 ]
        Nothing -> [ note ("Rest is all 0. " ++ show np ++ " pieces build A -> rank " ++ show np ++ ".") 290 (y0 + 46) okc 15
                   , note "Fewer pieces cannot build it." 290 (y0 + 70) okc 15 ])
  -- 下：3 方向のテンソル
  ++ [ panelBox 30 ty (envW env - 60) 250
     , note "Pieces of a 3-way tensor: a (x) b (x) c   (entry T[i][j][k] = a[i]*b[j]*c[k])" 50 (ty + 30) ink 15 ]
  ++ [ note ((if t > 0 then "+ " else "") ++ "(" ++ arrStr a ++ ") (x) (" ++ arrStr b ++ ") (x) (" ++ arrStr c ++ ")") (50 + i2f t * 230) (ty + 62) ([verm, teal, gold] !! t) 14
     | (t, [a, b, c]) <- zip [0 ..] use ]
  ++ [ note "= T (2 x 2 x 2)" (50 + i2f (wTerms w) * 230) (ty + 62) ink 14 ]
  ++ concat [ [ note ("slice i = " ++ show i) (50 + i2f i * 150) (ty + 96) dimc 14
              , drawMat [[d V.! (i * 4), d V.! (i * 4 + 1)], [d V.! (i * 4 + 2), d V.! (i * 4 + 3)]] (50 + i2f i * 150) (ty + 106) 44 plum ]
            | i <- [0, 1] ]
  ++ [ note ("Ranks of the 3 cuts: " ++ joinWith ", " (map show fl) ++ "   <= number of pieces " ++ show (wTerms w)) 380 (ty + 120) verm 16
     , note "One piece: every cut has rank 1. With t pieces, every cut has rank <= t." 380 (ty + 150) dimc 14
     , note "So large cut ranks need many pieces (-> 09). But for tensors there is no" 380 (ty + 172) dimc 14
     , note "elimination that finds the fewest pieces, as for matrices: that is what" 380 (ty + 194) dimc 14
     , note "makes tensor rank hard." 380 (ty + 216) dimc 14
     , drawSelfTest env selfTest ] )
  where
    cw = 44
    ch = 30
    np = length (wPieces w)
    y0 = 300
    rest = at' (wRest w) (wShown w) []
    nxt = if wShown w < np then Just (wPieces w !! wShown w) else Nothing
    ty = 500
    use = take (wTerms w) (wTen w)
    tt = tFromTerms [2, 2, 2] use
    d = tD tt
    fl = flatRanks tt

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure (remake w { wRank = fromEnum c - fromEnum '0', wShown = 1 })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed = wSeed w + 1, wShown = 1 })
    | c == 't' || c == 'T' -> pure w { wTerms = wTerms w `mod` 3 + 1 }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wShown = min (length (wPieces w)) (wShown w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wShown = max 0 (wShown w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. → を押して部品を 1 つずつ引こう。残りのランクが 1 ずつ下がり、ランクと同じ回数で 0 になる
-- 2. 1〜4 でランクを変えると、必要な部品の数も変わる。ランク 1 の行列はそれ自身が部品
-- 3. 部品の行列を見よう。どの行も、ある 1 つの行の定数倍になっている？
-- 4. T でテンソルの部品を 1 → 2 → 3 個に。切り口のランクは 2 より大きくならない（足が 2 までだから）。では部品 3 個は本当に必要？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let (mats, tens) = withSeed 202 $ do
        ms <- mapM (\t -> matOfRank 4 5 (min (t `mod` 5) 4) 3) [0 .. 39 :: Int]
        ts <- mapM (\t -> let k = 1 + t `mod` 3 in fmap (\terms -> (k, terms)) (replicateR k (do
                a <- headOr [] <$> rndMat 1 3 2
                b <- headOr [] <$> rndMat 1 3 2
                c <- headOr [] <$> rndMat 1 3 2
                pure [a, b, c]))) [0 .. 19 :: Int]
        pure (ms, ts)
      res = [ (length ps == rk, sm == map (map fromInteger) m, all (\p -> rankExact (frMatToInt (pieceMat p)) == 1) ps
              , and [ rankExact (frMatToInt (at' rs s [])) == rk - s | s <- [0 .. rk] ])
            | m <- mats, let (ps, rs) = peelPieces m; rk = rankExact m
            , let sm = foldl' (zipWith (zipWith (+))) (map (map (const 0)) m) (map pieceMat ps) ]
      n = length res
      okT = and [ all (<= k) (flatRanks (tFromTerms [3, 3, 3] terms)) | (k, terms) <- tens ]
  in [ ("部品の個数 = 消去法で数えたランク（" ++ show n ++ " 個の行列、ランク 0〜4）", all (\(a, _, _, _) -> a) res && n == 40)
     , ("部品を全部足すと、もとの行列に分数の計算でぴったり戻る", all (\(_, b, _, _) -> b) res)
     , ("どの部品もランクがちょうど 1", all (\(_, _, c, _) -> c) res)
     , ("部品を 1 つ引くたびに、残りのランクがちょうど 1 下がる", all (\(_, _, _, d) -> d) res)
     , ("テンソル：部品 t 個の和の切り口のランクは、どれも t 以下（20 例）", okT)
     , ("分数の計算：1/2 + 1/3 = 5/6、(2/4) は 1/2 に約分、(−3)/(−6) = 1/2", frStr (mkFr 1 2 + mkFr 1 3) == "5/6" && frStr (mkFr 2 4) == "1/2" && frStr (mkFr (-3) (-6)) == "1/2") ]

-- ==================================================
-- ここから下は「テンソルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 行列とテンソルの成分は Integer（いくらでも大きな整数。p5.js 版の BigInt）で、ランクと行列式は誤差なしで計算する
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙：紺のインク、朱色と青緑のしるし）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

paperC, ink, verm, teal, okc, badc, dimc, panelc, linec, gold, plum, hiC :: RGB
paperC = (246, 244, 236)                      -- 背景（方眼紙）
ink = (24, 40, 72)                            -- 文字（紺）
verm = (214, 69, 40)                          -- 朱色
teal = (22, 130, 132)                         -- 青緑
okc = (30, 126, 88)
badc = (196, 52, 40)
dimc = (104, 114, 132)
panelc = (255, 254, 250)
linec = (203, 212, 222)
gold = (198, 148, 30)
plum = (126, 74, 150)
hiC = (255, 226, 150)                         -- 光らせるマスの色

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 方眼紙の背景（20 px ごとの細い線、100 px ごとに少し濃く。p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paperC) (rectTL 0 0 (envW env) (envH env))
  : [ Color (colA (if x `mod` 100 == 0 then 150 else 70) linec) (Line [(i2f x, 0), (i2f x, envH env)]) | x <- [0, 20 .. floor (envW env) - 1 :: Int] ]
  ++ [ Color (colA (if y `mod` 100 == 0 then 150 else 70) linec) (Line [(0, i2f y), (envW env, i2f y)]) | y <- [0, 20 .. floor (envH env) - 1 :: Int] ] )

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 整数の行列の正確な計算（Integer。分数を出さない消去法）
type Mat = [[Integer]]                        -- 整数の行列（行のリスト）

-- 行列の i 行 j 列（なければ 0）
mAt :: Num a => [[a]] -> Int -> Int -> a
mAt m i j = at' (at' m i []) j 0

-- ランク = 消去法で残る段の数。割り算は必ず割り切れるので、誤差はゼロ（p5.js 版の rankExact）
rankExact :: Mat -> Int
rankExact m0 = go m0 0 1 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c prev rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) prev rk
          (pre, p : post) ->
            let piv = at' p c 0
                rest = drop 1 pre ++ take 1 pre ++ post      -- JavaScript と同じ行の入れかえ
                upd r = let f = at' r c 0
                        in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
            in go (map upd rest) (c + 1) piv (rk + 1)

-- 正方行列の行列式（p5.js 版の detBig）
detBig :: Mat -> Integer
detBig m0 = if null m0 then 1 else go m0 0 1 1
  where
    go rows c prev sgn = case rows of
      [] -> sgn * prev
      _ -> case break (\r -> at' r c 0 /= 0) rows of
        (_, []) -> 0
        (pre, p : post) ->
          let piv = at' p c 0
              rest = drop 1 pre ++ take 1 pre ++ post
              sgn' = if null pre then sgn else negate sgn
              upd r = let f = at' r c 0
                      in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
          in go (map upd rest) (c + 1) piv sgn'

-- p で割った余りの世界（有限体 F_p）でのランク。p は小さい素数
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) 0 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) rk
          (pre, q : post) ->
            let inv = powMod (at' q c 0) (p - 2) p           -- フェルマーの小定理で逆数
                rest = drop 1 pre ++ take 1 pre ++ post
                upd r = let f = (at' r c 0 * inv) `mod` p
                        in if f == 0 then r else zipWith (\v qv -> (v - f * qv) `mod` p) r q
            in go (map upd rest) (c + 1) (rk + 1)

powMod :: Integer -> Integer -> Integer -> Integer
powMod b0 e0 p = go (b0 `mod` p) e0 1
  where go b e acc = if e <= 0 then acc else go (b * b `mod` p) (e `div` 2) (if odd e then acc * b `mod` p else acc)

matMul :: Num a => [[a]] -> [[a]] -> [[a]]
matMul a b = let bt = transposeL b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

transposeL :: [[a]] -> [[a]]
transposeL = transpose

matEq :: Eq a => [[a]] -> [[a]] -> Bool
matEq = (==)

identMat :: Num a => Int -> [[a]]
identMat n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- 直和 A ⊕ B：ななめに並べる
dirSumMat :: Num a => [[a]] -> [[a]] -> [[a]]
dirSumMat a b =
  let ca = length (headOr [] a)
      cb = length (headOr [] b)
  in [ r ++ replicate cb 0 | r <- a ] ++ [ replicate ca 0 ++ r | r <- b ]

-- クロネッカー積 A ⊗ B：A の各成分を「その数 × B」のブロックに置きかえる
kronMat :: Num a => [[a]] -> [[a]] -> [[a]]
kronMat a b = [ [ x * y | x <- ra, y <- rb ] | ra <- a, rb <- b ]

rndSmall :: Int -> R Integer                  -- −a 〜 a の整数
rndSmall a = fmap (\k -> toInteger (k - a)) (rndInt (2 * a + 1))

rndMat :: Int -> Int -> Int -> R Mat          -- 成分が −a 〜 a の R × C 行列（行の順に引く）
rndMat r c a = replicateR r (replicateR c (rndSmall a))

-- ランクがちょうど r の R × C 整数行列（乱数で作り、ランクを確かめて、ちがえば作り直す）
matOfRank :: Int -> Int -> Int -> Int -> R Mat
matOfRank rr cc r a = go (0 :: Int)
  where
    go tries
      | tries >= 200 = do
          m <- rndMat rr cc 0
          pure [ [ if i == j && i < r then 1 else v | (j, v) <- zip [0 ..] row ] | (i, row) <- zip [0 ..] m ]
      | otherwise = do
          m <- if r == 0 then rndMat rr cc 0 else matMul <$> rndMat rr r a <*> rndMat r cc a
          if rankExact m == r then pure m else go (tries + 1)

-- 行列式が 0 でない n × n 整数行列
invertibleMat :: Int -> Int -> R Mat
invertibleMat n a = go (0 :: Int)
  where go tries = if tries >= 200 then pure (identMat n) else do
          m <- rndMat n n a
          if detBig m /= 0 then pure m else go (tries + 1)

-- ---- テンソル = 形（各足の大きさ）と、数を 1 列に並べたもの。Ten { tSh = [d0, d1, …], tD = [...] }
data Ten a = Ten { tSh :: [Int], tD :: !(V.Vector a) } deriving (Eq)

-- tNew sh f：f(添字のリスト) → 成分
tNew :: [Int] -> ([Int] -> a) -> Ten a
tNew sh f = Ten sh (V.generate (product sh) (f . tIdx sh))

-- 乱数を使って成分を順に作る（通し番号 0, 1, 2, … の順に引く）
tNewR :: [Int] -> ([Int] -> R a) -> R (Ten a)
tNewR sh f = Ten sh <$> V.generateM (product sh) (f . tIdx sh)

tZero :: Num a => [Int] -> Ten a
tZero sh = tNew sh (const 0)

-- 通し番号 → 添字
tIdx :: [Int] -> Int -> [Int]
tIdx sh k0 = snd (foldr (\s (k, acc) -> (k `div` s, k `mod` s : acc)) (k0, []) sh)

-- 添字 → 通し番号
tPos :: [Int] -> [Int] -> Int
tPos sh ix = foldl' (\k (s, i) -> k * s + i) 0 (zip sh ix)

-- 成分（添字で）
tGet :: Ten a -> [Int] -> a
tGet t ix = tD t V.! tPos (tSh t) ix

tEq :: Eq a => Ten a -> Ten a -> Bool
tEq = (==)

-- 平坦化：rowLegs の足を行の番号に、残りの足を列の番号にまとめて、行列とみなす
tFlatten :: Num a => Ten a -> [Int] -> [[a]]
tFlatten t rowLegs =
  let sh = tSh t
      n = length sh
      colLegs = [ a | a <- [0 .. n - 1], a `notElem` rowLegs ]
      rr = product [ sh !! a | a <- rowLegs ]
      cc = product [ sh !! a | a <- colLegs ]
      pos ix = let r = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 rowLegs
                   c = foldl' (\acc a -> acc * (sh !! a) + ix !! a) 0 colLegs
               in r * cc + c
      flat = V.replicate (rr * cc) 0 V.// [ (pos (tIdx sh k), v) | (k, v) <- zip [0 ..] (V.toList (tD t)) ]
  in [ V.toList (V.slice (r * cc) cc flat) | r <- [0 .. rr - 1] ]

-- 足を 1 本だけ切りはなす切り口のランク
flatRanks :: Ten Integer -> [Int]
flatRanks t = [ rankExact (tFlatten t [a]) | a <- [0 .. length (tSh t) - 1] ]

-- 足 a に行列 M（新しい大きさ × 古い大きさ）をかける
tApplyLeg :: Num a => Ten a -> Int -> [[a]] -> Ten a
tApplyLeg t a m =
  let sh = setAt a (length m) (tSh t)
      old = tSh t !! a
  in tNew sh (\ix -> foldl' (+) 0 [ mAt m (ix !! a) j * tGet t (setAt a j ix) | j <- [0 .. old - 1] ])

-- テンソル積：足ごとに添字を組にする（足 a の大きさは掛け算）
tKron :: Num a => Ten a -> Ten a -> Ten a
tKron ta tb =
  let sh = zipWith (*) (tSh ta) (tSh tb)
  in tNew sh (\ix -> tGet ta (zipWith div ix (tSh tb)) * tGet tb (zipWith mod ix (tSh tb)))

-- 直和：足ごとに添字の範囲を並べる（足 a の大きさは足し算）
tSum :: Num a => Ten a -> Ten a -> Ten a
tSum ta tb =
  let sh = zipWith (+) (tSh ta) (tSh tb)
  in tNew sh (\ix -> if and (zipWith (<) ix (tSh ta)) then tGet ta ix
                     else if and (zipWith (>=) ix (tSh ta)) then tGet tb (zipWith (-) ix (tSh ta)) else 0)

-- ランク 1 の部品 a ⊗ b ⊗ c の和。terms = [[a, b, c], …]
tFromTerms :: Num a => [Int] -> [[[a]]] -> Ten a
tFromTerms sh terms = tNew sh (\ix -> foldl' (+) 0 [ foldl' (*) 1 [ at' v i 0 | (v, i) <- zip t ix ] | t <- terms ])

-- D(N)：3 本の足が同じ添字を共有
tShared :: Int -> Ten Integer
tShared n = tNew [n, n, n] (\ix -> case ix of { [i, j, k] | i == j && j == k -> 1; _ -> 0 })

-- ワイヤー：足 0 と足 1 が添字を共有（足 2 は何も持たない）
tWire :: Int -> Ten Integer
tWire n = tNew [n, n, 1] (\ix -> case ix of { (i : j : _) | i == j -> 1; _ -> 0 })

-- 足 a と足 b をつなぐワイヤー（残りの足は大きさ 1）
tWireOn :: Int -> Int -> Int -> Ten Integer
tWireOn n a b = tNew [ if l == a || l == b then n else 1 | l <- [0, 1, 2] ] (\ix -> if ix !! a == ix !! b then 1 else 0)

-- W テンソル
tWTensor :: Ten Integer
tWTensor = tNew [2, 2, 2] (\ix -> if sum ix == 1 then 1 else 0)

-- 行列の掛け算のテンソル ⟨n,n,n⟩：成分 (a_ij, b_jk, c_ki) だけが 1
tMatMul :: Int -> Ten Integer
tMatMul n = tNew [n * n, n * n, n * n] f
  where f ix = case ix of
          [x, y, z] -> let (i, j) = x `divMod` n
                           (j2, k) = y `divMod` n
                           (k2, i2) = z `divMod` n
                       in if i == i2 && j == j2 && k == k2 then 1 else 0
          _ -> 0

-- ---- 分数（Haskell の Rational：分子と分母は Integer。いつも約分して、分母は正）
type Fr = Rational

mkFr :: Integer -> Integer -> Fr
mkFr n d = fromInteger n / fromInteger d

-- 分数を文字（整数なら分子だけ、マイナスは −）
frStr :: Fr -> String
frStr a = map (\c -> if c == '-' then '−' else c) (if denominator a == 1 then show (numerator a) else show (numerator a) ++ "/" ++ show (denominator a))

-- 分数の行列に、分母を全部かけて整数の行列にする（ランクは変わらない）
frMatToInt :: [[Fr]] -> Mat
frMatToInt m =
  let l = foldl' lcm 1 [ denominator v | r <- m, v <- r ]
  in map (map (\v -> numerator v * (l `div` denominator v))) m

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          '⊗' -> "(x)"; '⊕' -> "(+)"; '⟨' -> "<"; '⟩' -> ">"; 'ᵀ' -> "^T"; '⁴' -> "^4"; '‖' -> "||"; '₂' -> "_2"; '⁻' -> "^-"; '¹' -> "1"
          '≅' -> "~="; '∈' -> " in "; '∑' -> "sum "; '∏' -> "prod "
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
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出し・確かさの札（[classical] など）・操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  ( say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col teal)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 行列を方眼に描く（p5.js 版の drawMat）。マスの中身は (大きさ, 書く文字)。
-- mcol = 色、hi i j = 光らせる色（Nothing なら光らせない）、nums = 数字を書くか
drawMatS :: [[(Double, String)]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Bool -> Picture
drawMatS m x y cell (cr, cg, cb) hi nums = Pictures (cells ++ txt)
  where
    big = foldl' max 1 [ abs v | r <- m, (v, _) <- r ]
    cells = [ Pictures [ Color (fillOf i j v) (rectTL (x + i2f j * cell) (y + i2f i * cell) cell cell)
                       , Color (col linec) (frameTL 1 (x + i2f j * cell) (y + i2f i * cell) cell cell) ]
            | (i, r) <- zip [0 ..] m, (j, (v, _)) <- zip [0 ..] r ]
    fillOf i j v = case hi i j of
      Just h -> col h
      Nothing -> if v /= 0 then colA (40 + 150 * realToFrac (min 1 (abs v / big))) (cr, cg, cb) else col panelc
    txt = if nums && cell >= 18
            then [ sayM s (x + i2f j * cell + cell / 2) (y + i2f i * cell + cell / 2 + 1) (max 14 (min 15 (cell * 0.5))) (col ink)
                 | (i, r) <- zip [0 ..] m, (j, (_, s)) <- zip [0 ..] r ]
            else []

-- 整数の行列を描く（光らせるマスなし）
drawMat :: [[Integer]] -> Float -> Float -> Float -> RGB -> Picture
drawMat m x y cell c = drawMatS (intCells m) x y cell c (\_ _ -> Nothing) True

-- 整数の行列を描く（光らせるマスあり）
drawMatH :: [[Integer]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Picture
drawMatH m x y cell c hi = drawMatS (intCells m) x y cell c hi True

intCells :: [[Integer]] -> [[(Double, String)]]
intCells = map (map (\v -> (fromInteger v, show v)))

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
