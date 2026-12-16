-- ============================================
-- 09 共通の型 ─ 数える場所 v（素数や曲線の点）ごとの重み w_v、主要項 M、重複度 m、定数 c があり、補助の対象 T について
--   (PF) Σ σ_v ≤ h + E　　(Div) σ_v ≥ m·κ·w_v　　(Ht) h ≤ κ·(m·M + c)
-- が成り立てば、κ·(m·ε − c) ≤ E（ε = Σ w_v − M）。3 つをつなぐだけの初等的な不等式（σ = 場所ごとの節約、h = 大きさ、κ = 負荷、E = 誤差の項）。
-- メルテンスの評価（シリーズ 91 の 13）とボンビエリの議論（シリーズ 92 の 05）に実際の数を入れて確かめる。
-- 【古典】メルテンス・ボンビエリの数。【読み】この型にまとめるのは Eto の解説の命題。2 つの新しい証明は「型が似ている」だけで、ここでは数を入れない。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：1 メルテンスの場合　2 ボンビエリの場合　← → M（または素数 r）を動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

rList9 :: [Int]
rList9 = [5, 7, 11, 13]                       -- ★ ボンビエリの場合の r（素数。Q = r²、曲線は y² = x³ − x、種数 g = 1）

data World = World
  { wMode :: !Int                             -- 0 = メルテンス、1 = ボンビエリ
  , wM    :: !Int
  , wRi   :: !Int
  , wTest :: [(String, Bool)] }

world0 :: World
world0 = World 0 12 1 []

main :: IO ()
main = runSketch (sketch "95-09 Common scheme" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      _ <- evaluate (sum curve9)
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- ---- メルテンスの場合：n = 0, 1, …, M のヴァンデルモンド行列式 = Π_{j ≤ M} j!
superFactorial :: Int -> Integer
superFactorial m = product [ factorialB j | j <- [1 .. m] ]

floorSum9 :: Int -> Int -> Int                -- Σ_{j ≤ M} ⌊j/p⌋
floorSum9 m p = sum [ j `div` p | j <- [1 .. m] ]

fullVal9 :: Int -> Int -> Int                 -- v_p(Π j!) = Σ_j v_p(j!)
fullVal9 m p = sum [ legendreV j p | j <- [1 .. m] ]

data MRow = MRow { mrP, mrFl, mrFull :: !Int }
data MData = MData { mdD :: !Int, mdRows :: [MRow], mdSumW, mdSumS, mdH, mdMain :: !Double }

mertensData :: Int -> MData
mertensData m =
  let d = m * (m + 1) `div` 2
      ps = primeListUpTo m
      (_, logN) = foldl' (\(f, s) j -> let f' = f + log (i2d j) in (f', s + f')) (0, 0) [1 .. m]
      rows = [ MRow p (floorSum9 m p) (fullVal9 m p) | p <- ps ]
      sumW = foldl' (\s r -> s + i2d (mrFl r) * log (i2d (mrP r)) / i2d d) 0 rows
      sumS = foldl' (\s r -> s + i2d (mrFull r) * log (i2d (mrP r)) / i2d d) 0 rows
  in MData d rows sumW sumS (logN / i2d d) (log (i2d m))

-- ---- ボンビエリの場合：F_(p²) = F_p[t]/(t² − nr) の上で y² = x³ − x の点を総当たりで数える
countOverSquareField :: Int -> Int
countOverSquareField p =
  let isSq v = any (\y -> (y * y) `mod` p == v) [0 .. p - 1]
      nr = headOr 2 [ v | v <- [2 ..], not (isSq v) ]
      mul (a0, a1) (b0, b1) = ((a0 * b0 + nr * a1 * b1) `mod` p, (a0 * b1 + a1 * b0) `mod` p)
      sqCount = U.accum (+) (U.replicate (p * p) (0 :: Int)) [ (s0 * p + s1, 1) | a <- [0 .. p - 1], b <- [0 .. p - 1], let (s0, s1) = mul (a, b) (a, b) ]
  in 1 + sum [ sqCount U.! (((x0 - a + p) `mod` p) * p + (x1 - b + p) `mod` p) | a <- [0 .. p - 1], b <- [0 .. p - 1], let (x0, x1) = mul (mul (a, b) (a, b)) (a, b) ]

countOverPrimeField9 :: Int -> Int
countOverPrimeField9 p =
  let sq = U.accum (+) (U.replicate p (0 :: Int)) [ ((y * y) `mod` p, 1) | y <- [0 .. p - 1] ]
  in 1 + sum [ sq U.! ((((x * x) `mod` p * x - x) `mod` p + p) `mod` p) | x <- [0 .. p - 1] ]

curve9 :: [Int]                               -- rList9 の順に、F_(r²) の上の点の数（起動時に 1 回だけ）
curve9 = map countOverSquareField rList9

curveOf :: Int -> Int
curveOf r = headOr 0 [ n | (r', n) <- zip rList9 curve9, r' == r ]

data BData = BData { bdR, bdG, bdQ, bdN, bdC, bdSumW, bdEps, bdLhs, bdRhs, bdBound :: !Int }

bombieriData :: Int -> BData
bombieriData r =
  let g = 1
      q = r * r
      n = curveOf r
      c = (2 * g + 1) * q - r
  in BData r g q n c (n - 1) (n - 1 - q) (r * (n - 1)) (r * q + c) ((2 * g + 1) * r - 1)

-- 結論 κ(mε − c) ≤ E
schemeHolds :: Double -> Double -> Double -> Double -> Double -> Double -> Bool
schemeHolds kappa m sumW mainT c e = kappa * (m * (sumW - mainT) - c) <= e

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Common scheme: (PF), (Div), (Ht) give kappa (m eps - c) <= E" "1: Mertens case    2: Bombieri case    <- ->: change M (or the prime r)    S: save (SVG)"
    , tierLine env "[classical] Mertens & Bombieri numbers   [reading] the scheme is a proposition of Eto; no numbers from the new proofs"
    , panelBox lx ly lw (envH env - ly - 44)
    , note "The scheme (same 3 lines in every case)" (lx + 16) (ly + 28) ink 16 ]
  ++ schemeLines
  ++ [ Color (col linec) (Line [(lx + 16, yA - 6), (lx + lw - 16, yA - 6)])
     , note "Then" (lx + 16) (yA + 22) dimc 14, note "kappa(m eps - c) <= E, eps = sum w - M" (lx + 64) (yA + 22) ink 14
     , pB, pC, pD
     , panelBox rx ly rw (envH env - ly - 44) ]
  ++ (if wMode w == 0 then drawMertens9 env (wM w) rx ly rw else drawBombieri9 env (at' rList9 (wRi w) 7) rx ly rw)
  ++ [ drawSelfTest env (wTest w) ] )
  where
    lx = 30
    lw = 470
    ly = 104
    rx = lx + lw + 20
    rw = envW env - rx - 30
    lns = [ ("(PF)", "sum sigma_v <= h + E", "The total saving over all places is at most size + error term (product formula)")
          , ("(Div)", "sigma_v >= m kappa w_v", "At every place we save at least m times the weight w_v (divisibility x multiplicity)")
          , ("(Ht)", "h <= kappa (m M + c)", "The size is bounded by m times the main term M plus a fixed cost c") ]
    (schemeLines, yA) = foldl' (\(ps, yy) (nm, f, ex) ->
                                  let (pp, y') = para ex (lx + 70) (yy + 22) (lw - 90) dimc 14 18
                                  in (ps ++ [note nm (lx + 16) yy dimc 14, note f (lx + 70) yy ink 17, pp], y' + 14)) ([], ly + 60) lns
    (pB, yB) = para "How they connect: m kappa sum w <= sum sigma <= h + E <= kappa (m M + c) + E. Subtract m kappa M on both sides." (lx + 16) (yA + 50) (lw - 32) dimc 14 18
    (pC, yC) = para "If kappa = 1 and E = 0 then eps <= c / m: the multiplicity m divides the fixed cost c." (lx + 16) (yB + 8) (lw - 32) dimc 14 18
    pD = paraP "Fitting the two new proofs into this scheme is Eto's reading; he also writes that for the theta-tower proof kappa, h and c are not pinned down explicitly." (lx + 16) (yC + 8) (lw - 32) dimc 14 18

bar9 :: Float -> Float -> Float -> Double -> Double -> RGB -> String -> Picture
bar9 x y w v vmax c lab = Pictures [ Color (col linec) (rectTL x y w 14), Color (col c) (rectTL x y (w * f2 (clampv (v / vmax) 0 1)) 14), note lab x (y - 6) c 14 ]

drawMertens9 :: Env -> Int -> Float -> Float -> Float -> [Picture]
drawMertens9 env m rx ly rw =
  let dd = mertensData m
      x = rx + 18
      w = rw - 36
      vmax = mdMain dd * 1.05
      y0 = ly + 96
      y4 = y0 + 46 + 46 + 40 + 40
      nShow = max 1 (floor ((envH env - y4 - 80) / 20))
      shown = take nShow (mdRows dd)
      ok = mdSumW dd <= mdMain dd
  in [ note ("Mertens case: M = " ++ show m ++ ", degree d = 1 + 2 + ... + M = " ++ show (mdD dd)) x (ly + 30) ink 16
     , paraP "Object: Vandermonde det of n = 0..M = 1! 2! ... M!   m = 1, kappa = 1, c = 0, E = 0, all divided by d" x (ly + 54) w dimc 14 18
     , bar9 x y0 w (mdSumW dd) vmax madder ("sum w_p = (1/d) sum floor(j/p) log p = " ++ fmtN (mdSumW dd) 4)
     , bar9 x (y0 + 46) w (mdSumS dd) vmax ink ("sum sigma_p = (1/d) sum v_p(n) log p = " ++ fmtN (mdSumS dd) 4 ++ " (= h = " ++ fmtN (mdH dd) 4 ++ ")")
     , bar9 x (y0 + 92) w (mdMain dd) vmax cobalt ("role of M = log M = " ++ fmtN (mdMain dd) 4 ++ "  (every |j - i| <= M)")
     , note ("Conclusion: eps = sum w_p - log M = " ++ fmtN (mdSumW dd - mdMain dd) 4 ++ " <= 0 " ++ (if ok then "OK" else "x")) x (y0 + 132 + 8) okc 17
     -- 素数ごとの表
     , note "p" x y4 dimc 14, note "sum floor(j/p)" (x + 50) y4 dimc 14, note "v_p(n)" (x + 190) y4 dimc 14, note "(1/d) sum" (x + 280) y4 dimc 14, note "1/p" (x + 400) y4 dimc 14 ]
     ++ concat [ let yy = y4 + 20 * i2f k in
                 [ note (show (mrP r)) x yy ink 14, note (show (mrFl r)) (x + 50) yy madder 14, note (show (mrFull r)) (x + 190) yy ink 14
                 , note (fmtN (i2d (mrFl r) / i2d (mdD dd)) 4) (x + 280) yy ink 14, note (fmtN (1 / i2d (mrP r)) 4) (x + 400) yy dimc 14 ]
               | (k, r) <- zip [1 :: Int ..] shown ]
     ++ [ note ("... (" ++ show (length (mdRows dd)) ++ " primes in all)") x (y4 + 20 * i2f (length shown) + 20) dimc 14 | length shown < length (mdRows dd) ]

drawBombieri9 :: Env -> Int -> Float -> Float -> Float -> [Picture]
drawBombieri9 _ r rx ly rw =
  let b = bombieriData r
      x = rx + 18
      w = rw - 36
      vmax = i2d (bdRhs b) * 1.05
      y0 = ly + 96
      y1 = y0 + 34
      y2 = y1 + 46
      y3 = y2 + 44
      y4 = y3 + 30
      y5 = y4 + 44
      (p1, y6) = para "We do not build the vanishing function itself here (how to build it: series 92, sketch 05 \"no more zeros than poles\"). We only check that the numbers of the scheme and the brute-force count N satisfy the conclusion." x y5 w dimc 14 18
      (p2, y7) = para "The fixed cost c has the size of Q = r^2. Dividing by the multiplicity m = r gives c / m ~ (2g + 1) r = (2g + 1) sqrt(Q). This is where the square root comes from (see 11)." x (y6 + 8) w dimc 14 18
      p3 = paraP ("Weil's bound (1948): |N - (Q + 1)| <= 2g sqrt(Q) = " ++ show (2 * bdG b * bdR b) ++ ". Here N - (Q + 1) = " ++ show (bdN b - bdQ b - 1) ++ ".") x (y7 + 8) w dimc 14 18
  in [ note ("Bombieri: r = " ++ show r ++ ", Q = r^2 = " ++ show (bdQ b) ++ ", y^2 = x^3 - x (genus g = 1)") x (ly + 30) ink 16
     , paraP ("Places = points over F_Q (without the point at infinity), w = 1, m = r, kappa = 1, E = 0, role of M = Q, c = (2g + 1) Q - r = " ++ show (bdC b)) x (ly + 54) w dimc 14 18
     , note ("Brute-force point count N = " ++ show (bdN b) ++ " (with the point at infinity)") x (y0 + 6) ink 15
     , bar9 x y1 w (i2d (bdLhs b)) vmax madder ("m sum w = r (N - 1) = " ++ show (bdLhs b) ++ "  (zeros: order r at each point)")
     , bar9 x y2 w (i2d (bdRhs b)) vmax cobalt ("m M + c = r Q + (2g + 1) Q - r = " ++ show (bdRhs b) ++ "  (pole bound (r-1)r + (r+2g)Q)")
     , note "Conclusion: r eps - c <= 0, i.e. (N - 1) - Q <= (2g + 1) r - 1" x (y3 + 8) ink 16
     , note ("Actual numbers: (N - 1) - Q = " ++ show (bdEps b) ++ " <= " ++ show (bdBound b) ++ " " ++ (if bdEps b <= bdBound b then "OK" else "x")) x (y4 + 8) okc 17
     , p1, p2, p3 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char '1') Down _ _ -> pure w { wMode = 0 }
  EventKey (Char '2') Down _ _ -> pure w { wMode = 1 }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (if wMode w == 0 then w { wM = min 60 (wM w + 1) } else w { wRi = min (length rList9 - 1) (wRi w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (if wMode w == 0 then w { wM = max 3 (wM w - 1) } else w { wRi = max 0 (wRi w - 1) })
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "common_scheme" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. メルテンスの場合で M = 12 にして、表の Σ_j ⌊j/p⌋（36, 22, 11, 6, 2）を紙で確かめよう
-- 2. M を大きくすると、(1/d)·Σ⌊j/p⌋ は 1/p に近づく。p = 2 で見てみよう
-- 3. ボンビエリの場合で r = 7 にしよう。(N − 1) − Q と上界 (2g + 1)·r − 1 はいくつ？ ヴェイユの評価とくらべると？
-- 4. もし (Ht) が成り立たなかったら（大きさが思ったより大きかったら）、結論はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let one (good, okA, broke) _ = do               -- 3 つの仮定をみたす整数の例を 1000 個作る
        nS <- rndIntIn 1 8
        m <- rndIntIn 1 12
        kappa <- rndIntIn 0 4
        mainT <- rndIntIn 0 30
        c <- rndIntIn 0 40
        ws <- replicateR nS (do { wv <- rndIntIn 1 9; e <- rndIntIn 0 5; pure (wv, m * kappa * wv + e) })     -- (Div)
        hd <- rndIntIn 0 6
        let h = kappa * (m * mainT + c) - hd                                                                   -- (Ht)
            sumS = sum (map snd ws)
            sumW = sum (map fst ws)
        ed <- rndIntIn 0 3
        let e = max 0 (sumS - h) + ed                                                                          -- (PF)
            hypo = all (\(wv, s) -> s >= m * kappa * wv) ws && h <= kappa * (m * mainT + c) && sumS <= h + e
            dd = i2d
            hBig = kappa * (m * mainT + c) + 50                                                                -- (Ht) をこわした例
            e2 = max 0 (sumS - hBig)
            good' = if hypo then good + 1 else good
            okA' = okA && not (hypo && not (schemeHolds (dd kappa) (dd m) (dd sumW) (dd mainT) (dd c) (dd e)))
            broke' = if kappa > 0 && not (schemeHolds (dd kappa) (dd m) (dd (sumW + 20)) (dd mainT) (dd c) (dd e2)) then broke + 1 else broke
        pure (good', okA', broke')
      (good, okA, broke) = withSeed 9509 (foldlR one (0 :: Int, True, 0 :: Int) [1 .. 1000 :: Int])
      d12 = mertensData 12
      okM = and [ okRow && fromIntegral' prod == n && near (mdSumS e) (mdH e) 1e-9 && mdSumW e <= mdSumS e + 1e-12 && mdH e <= mdMain e + 1e-12
                | mm <- [3 .. 40]
                , let n = superFactorial mm
                , let e = mertensData mm
                , let prod = product [ fromIntegral (mrP r) ^ mrFull r | r <- mdRows e ] :: Integer
                , let okRow = and [ vpBig n (fromIntegral (mrP r)) == mrFull r && mrFl r <= mrFull r
                                    && i2d (mrFl r) / i2d (mdD e) <= 1 / i2d (mrP r) + 1e-12
                                    && i2d (mrFl r) / i2d (mdD e) >= 1 / i2d (mrP r) - 2 / i2d (mm + 1) - 1e-12 | r <- mdRows e ] ]
      vand = detB [ [ fromIntegral i ^ j | j <- [0 .. 5 :: Int] ] | i <- [0 .. 5 :: Int] ]
      okB = and [ bdN b == r * r + 1 - (ap * ap - 2 * r) && bdEps b <= bdBound b && (r - 1) * r + (r + 2 * bdG b) * bdQ b == bdRhs b
                  && bdC b == r * bdBound b && abs (bdN b - bdQ b - 1) <= 2 * bdG b * r
                | r <- rList9, let b = bombieriData r, let ap = r + 1 - countOverPrimeField9 r ]
  in [ ("3 つの仮定をみたす種つきの " ++ show good ++ " 例全部で、結論 κ(mε − c) ≤ E が成り立つ", good == 1000 && okA)
     , ("仮定をこわした例では、結論が成り立たないことがある（" ++ show broke ++ " 例）", broke > 100)
     , ("メルテンス M = 12：Σ_j ⌊j/p⌋ = 36, 22, 11, 6, 2（p = 2, 3, 5, 7, 11）、d = 78", mdD d12 == 78 && map mrFl (mdRows d12) == [36, 22, 11, 6, 2])
     , ("M = 3〜40：n = Π j! は素因数分解と一致（BigInt）、⌊ ⌋ の和 ≤ v_p(n)、(PF)・(Div)・(Ht) と結論 Σ w_p ≤ log M", okM)
     , ("ヴァンデルモンド行列式（M = 5）を行列式として計算すると 1!·2!·3!·4!·5! = 34560", vand == superFactorial 5 && superFactorial 5 == 34560)
     , ("ボンビエリ r = 5, 7, 11, 13：F_(r²) の総当たりの点の数 = r² + 1 − (a_r² − 2r)、極の位数の式、(N − 1) − Q ≤ (2g + 1)r − 1", okB && curveOf 7 == 64)
     , ("はじめの状態はそのまま（メルテンス、M = 12）", wMode world0 == 0 && wM world0 == 12 && wRi world0 == 1) ]
  where fromIntegral' = id

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

-- ---- 整数の道具（ふつうの数で足りる範囲）
isPrimeN :: Int -> Bool
isPrimeN n = n >= 2 && all (\q -> n `mod` q /= 0) (takeWhile (\q -> q * q <= n) [2 ..])

primeListUpTo :: Int -> [Int]
primeListUpTo n = filter isPrimeN [2 .. n]

-- 付値：n が p で何回割れるか（n = 0 は「いくらでも割れる」ので大きな数）
vpInt :: Int -> Int -> Int
vpInt n0 p = let n = abs n0 in if n == 0 then maxBound `div` 2 else go n 0
  where go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

-- v_p(a!) = Σ_e ⌊a / p^e⌋（ルジャンドルの公式）
legendreV :: Int -> Int -> Int
legendreV a p = sum [ a `div` q | q <- takeWhile (<= a) (iterate (* p) p) ]

-- e が奇数の項だけ
legendreOdd :: Int -> Int -> Int
legendreOdd a p = sum [ a `div` q | (e, q) <- zip [1 :: Int ..] (takeWhile (<= a) (iterate (* p) p)), odd e ]

intSqrt :: Int -> Int
intSqrt n = let r0 = floor (sqrt (fromIntegral (max 0 n) :: Double)) :: Int
                down r = if r * r > n then down (r - 1) else r
                up r = if (r + 1) * (r + 1) <= n then up (r + 1) else r
            in up (down r0)

-- ---- 正確な計算の道具（Integer と、Integer の分数 Rational。分母はいつも正で、約分してある）
-- p5.js 版の BigInt と [分子, 分母] のかわりに、Haskell の Integer（大きさに上限のない整数）と Rational を使う
fr :: Integer -> Integer -> Rational
fr n d = n % d

frStr :: Rational -> String                   -- 3/4 や 5 のように書く
frStr a = if denominator a == 1 then show (numerator a) else show (numerator a) ++ "/" ++ show (denominator a)

frNum :: Rational -> Double
frNum = fromRational

-- 付値（Integer）。0 は「いくらでも割れる」ので大きな数
vpBig :: Integer -> Integer -> Int
vpBig n0 p = let n = abs n0 in if n == 0 then maxBound `div` 2 else go n 0
  where go m v = if m `mod` p == 0 then go (m `div` p) (v + 1) else v

-- 分数の付値（分母が p で割れると負）
vpFr :: Rational -> Integer -> Int
vpFr a p = vpBig (numerator a) p - vpBig (denominator a) p

factorialB :: Int -> Integer
factorialB n = product [1 .. fromIntegral n]

-- b^e mod m（くり返し 2 乗）
modPowB :: Integer -> Integer -> Integer -> Integer
modPowB b0 e0 m = go (b0 `mod` m) e0 1
  where go b e r = if e <= 0 then r `mod` m else go (b * b `mod` m) (e `div` 2) (if odd e then r * b `mod` m else r)

-- Integer の行列式（分数を使わないバレイスの消去法）
detB :: [[Integer]] -> Integer
detB m0 = go m0 1 1
  where
    go [] _ sgn = sgn
    go [[x]] _ sgn = sgn * x
    go rows prev sgn =
      case break (\r -> headOr 0 r /= 0) rows of
        (_, []) -> 0
        (before, piv : after) ->
          let sgn' = if even (length before) then sgn else negate sgn
              others = before ++ after
              pk = headOr 0 piv
              red r = let rk = headOr 0 r in zipWith (\a b -> (a * pk - rk * b) `div` prev) (drop 1 r) (drop 1 piv)
          in if null others then sgn' * pk else go (map red others) pk sgn'

-- グラム行列（内積の表）
gramB :: [[Integer]] -> [[Integer]]
gramB rows = [ [ sum (zipWith (*) a b) | b <- rows ] | a <- rows ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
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

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
