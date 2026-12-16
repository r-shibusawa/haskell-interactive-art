-- ============================================
-- 15 自分の手で確かめる 🎨 ─ このブロック（シリーズ 89〜95）に出てきた「小さな恒等式」を 6 つ集めた。数を自分で入れて、両辺を計算させる。
--   ① 積公式 |n| × Π|n|_p = 1　② W = 凸包の周の半分 = (π/2) × 平均の幅　③ [[1, 1], [1, 1 + p]] → diag(1, p)
--   ④ r₂(n) = 4·(d₁(n) − d₃(n))　⑤ b^m ≡ b (mod q)（m は q のべき）　⑥ Z·X = ω·X·Z
-- 両辺が合った数を Enter で記録すると、その数から決まる小さな模様が下に 1 つ増える。
-- 【古典】6 つとも古典的な恒等式。これらは 2 つの証明の部品の「いちばん小さい例」で、証明そのものではない。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：↑ ↓ 恒等式を選ぶ（クリックでも）　← → 数を ±1　数字キー 数を打つ　Backspace 1 文字消す　Enter 記録する　C 模様を消す　S 画面を保存（SVG）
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

names15 :: [String]
names15 = ["① 積公式", "② W = 周の半分", "③ 成分には見えない p", "④ 2 つの平方の和", "⑤ b^m ≡ b (mod q)", "⑥ ZX = ωXZ"]   -- 自己テストの名前（p5.js 版と同じ）

namesEn15 :: [String]
namesEn15 = ["1 Product formula", "2 W = half the perimeter", "3 The p you cannot see", "4 Sums of two squares", "5 b^m = b (mod q)", "6 ZX = omega XZ"]

home15 :: [String]
home15 = ["series 91 / 01", "series 90 / 02-03", "series 91 / 05", "series 93 / 02", "series 92 / 09", "series 94 / 01"]

nMin15, nMax15 :: [Int]
nMin15 = [1, 1, 2, 1, 0, 0]                   -- ★ 入れられる数の範囲
nMax15 = [999999, 9999, 9999, 5000, 999999, 99]

oddP15 :: [Int]
oddP15 = [3, 5, 7, 11, 13]

vals0 :: [Int]
vals0 = [360, 7, 5, 65, 10, 0]

-- 1 枚のカードの結果：両辺が合ったか、表示する行、（② なら）点
data Res = Res { rOk :: !Bool, rLines :: [String], rPts :: [(Int, Int)] }

data World = World
  { wCard :: !Int, wVals :: [Int], wTyping :: String, wDone :: [(Int, Int)]
  , wRes :: [Res]                             -- いまの数での 6 枚の結果（数が変わったときだけ計算し直す）
  , wTest :: [(String, Bool)] }

world0 :: World
world0 = World 0 vals0 "" [] [ evalCard15 c v | (c, v) <- zip [0 ..] vals0 ] []

main :: IO ()
main = runSketch (sketch "95-15 Check it yourself" world0)
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (length (concatMap rLines (wRes world0)))
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

-- ---- ① 積公式：n を素因数分解し、n × Π p^(−v) がちょうど 1 になることを分数で確かめる
factorize15 :: Int -> [(Int, Int)]
factorize15 n0 = go n0 2
  where
    go n p
      | p * p > n = [ (n, 1) | n > 1 ]
      | n `mod` p == 0 = let (n', v) = strip n p 0 in (p, v) : go n' (p + 1)
      | otherwise = go n (p + 1)
    strip n p v = if n `mod` p == 0 then strip (n `div` p) p (v + 1) else (n, v)

evalProduct15 :: Int -> Res
evalProduct15 n =
  let fs = factorize15 n
      acc = foldl' (\a (p, v) -> a * fr 1 (fromIntegral p ^ v)) (fromIntegral n) fs :: Rational
  in Res (acc == 1)
       [ show n ++ " = " ++ (if null fs then "1" else joinWith " . " [ show p ++ (if v > 1 then "^" ++ show v else "") | (p, v) <- fs ])
       , "|n| x prod |n|_p = " ++ show n ++ " x " ++ (if null fs then "1" else joinWith " x " [ "1/" ++ show (p ^ v) | (p, v) <- fs ])
       , "= " ++ frStr acc ] []

-- ---- ② W：種 n から作った点の凸包の周の半分と、(π/2) × 方向ごとの幅の平均
pointsFromSeed15 :: Int -> [(Int, Int)]
pointsFromSeed15 n = withSeed (1500 + n) $ do
  k <- fmap (3 +) (rndInt 4)
  replicateR k (do { x <- rndIntIn (-5) 5; y <- rndIntIn (-5) 5; pure (x, y) })

-- 凸包（アンドリューの方法）
hullOf15 :: [(Int, Int)] -> [(Int, Int)]
hullOf15 pts =
  let ps = dedup (sortBy (comparing id) pts)
      dedup xs = case xs of
        (a : b : r) -> if a == b then dedup (b : r) else a : dedup (b : r)
        _ -> xs
      cr (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)
      chain = foldl' (\st p -> push st p) []
      push st p = case st of
        (b : a : rest) | cr a b p <= 0 -> push (a : rest) p
        _ -> p : st
      lo = reverse (chain ps)
      up = reverse (chain (reverse ps))
  in if length ps < 3 then ps else take (length lo - 1) lo ++ take (length up - 1) up

halfPerimeter15 :: [(Int, Int)] -> Double
halfPerimeter15 pts =
  let h = hullOf15 pts
      d (ax, ay) (bx, by) = hypot (fromIntegral (bx - ax)) (fromIntegral (by - ay))
  in if length h < 2 then 0 else foldl' (+) 0 (zipWith d h (drop 1 h ++ take 1 h)) / 2

-- (π/2) × 幅の平均（方向を 8192 通り）。凸包は使わない
meanWidthSide15 :: [(Int, Int)] -> Double
meanWidthSide15 pts =
  let kk = 8192 :: Int
      ws k = let a = pi * fromIntegral k / fromIntegral kk
                 c = cos a
                 s = sin a
                 ts = [ fromIntegral x * c + fromIntegral y * s | (x, y) <- pts ]
             in foldl' max (-1 / 0) ts - foldl' min (1 / 0) ts
  in (pi / 2) * foldl' (\acc k -> acc + ws k) 0 [0 .. kk - 1] / fromIntegral kk

evalWidth15 :: Int -> Res
evalWidth15 n =
  let pts = pointsFromSeed15 n
      a = halfPerimeter15 pts
      b = meanWidthSide15 pts
  in Res (abs (a - b) < 1e-6)
       [ "seed " ++ show n ++ ": " ++ unwords [ "(" ++ show x ++ "," ++ show y ++ ")" | (x, y) <- pts ]
       , "half perimeter = " ++ fmtN a 7
       , "pi/2 x mean width = " ++ fmtN b 7 ] pts

-- ---- ③ U = [[1, 1], [1, 1 + p]] に「2 行目 − 1 行目」「2 列目 − 1 列目」をすると diag(1, p)
evalHidden15 :: Int -> Res
evalHidden15 p0 =
  let p = fromIntegral p0 :: Integer
      u = [[1, 1], [1, 1 + p]]
      [r0, r1] = u
      a = [r0, zipWith (-) r1 r0]
      b = [ [x, y - x] | [x, y] <- a ]
      unitEntries = all (all (\x -> gcd x p == 1 || x == 1)) u
      ok = b == [[1, 0], [0, p]] && detB u == p
      showRow r = joinWith "," (map show r)
  in Res ok
       [ "U = [[1, 1], [1, " ++ show (1 + p) ++ "]]   det = " ++ show (detB u)
       , "subtract rows and columns -> [[" ++ showRow (at' b 0 []) ++ "], [" ++ showRow (at' b 1 []) ++ "]]"
       , if unitEntries then "every entry is coprime to p (p is invisible)" else "(1 + p and p are always coprime)" ] []

-- ---- ④ r₂(n)：x² + y² = n の整数の組の数 = 4 ×（4 で割って 1 余る約数の数 − 3 余る約数の数）
countTwoSquares15 :: Int -> Int
countTwoSquares15 n =
  let r = intSqrt n
  in sum [ if y * y == y2 then (if y == 0 then 1 else 2) else 0 | x <- [-r .. r], let y2 = n - x * x, let y = intSqrt y2 ]

divisorDiff15 :: Int -> (Int, Int)
divisorDiff15 n = foldl' (\(d1, d3) d -> if n `mod` d == 0 then (if d `mod` 4 == 1 then (d1 + 1, d3) else if d `mod` 4 == 3 then (d1, d3 + 1) else (d1, d3)) else (d1, d3)) (0, 0) [1 .. n]

evalSquares15 :: Int -> Res
evalSquares15 n =
  let r = countTwoSquares15 n
      (d1, d3) = divisorDiff15 n
  in Res (r == 4 * (d1 - d3)) [ "count: r2(" ++ show n ++ ") = " ++ show r, "divisors: d1 = " ++ show d1 ++ ", d3 = " ++ show d3, "4 (d1 - d3) = " ++ show (4 * (d1 - d3)) ] []

-- ---- ⑤ フェルマーの小定理：m が q のべきなら b^m ≡ b (mod q)
evalFrobenius15 :: Int -> Res
evalFrobenius15 b =
  let q = at' [3, 5, 7, 11] (b `mod` 4) 3 :: Integer
      k = 1 + (b `mod` 3)
      m = q ^ k
      lhs = modPowB (fromIntegral b) m q
      rhs = fromIntegral b `mod` q
  in Res (lhs == rhs) [ "b = " ++ show b ++ ", q = " ++ show q ++ ", m = q^" ++ show k ++ " = " ++ show m, "b^m mod q = " ++ show lhs, "b mod q = " ++ show rhs ] []

-- ---- ⑥ p 次元の「ずらす」X と「波をかける」Z：Z·X = ω·X·Z（ω = e^(2πi/p)）。(行列の成分を全部くらべる)
-- X e_j = e_(j+1)、Z e_j = ω^j e_j。成分 (i, j)：(ZX) = ω^i·[i = j + 1]、(ωXZ) = ω^(j+1)·[i = j + 1]
evalShift15 :: Int -> Res
evalShift15 n =
  let p = at' oddP15 (n `mod` 5) 3
      pf = fromIntegral p :: Double
      entry i j =
        let on = if i == (j + 1) `mod` p then 1 else 0 :: Double
            a1 = 2 * pi * fromIntegral i / pf
            zx = (on * cos a1, on * sin a1)
            xz = (on * cos (2 * pi * fromIntegral j / pf), on * sin (2 * pi * fromIntegral j / pf))
            wv = (cos (2 * pi / pf), sin (2 * pi / pf))
            wxz = (fst wv * fst xz - snd wv * snd xz, fst wv * snd xz + snd wv * fst xz)
        in (hypot (fst zx - fst wxz) (snd zx - snd wxz), on)
      es = [ entry i j | i <- [0 .. p - 1], j <- [0 .. p - 1] ]
      worst = foldl' (\m (d, _) -> max m d) 0 es
      cnt = sum (map snd es)
  in Res (worst < 1e-12 && cnt == pf) [ "p = " ++ show p ++ " (from the number " ++ show n ++ " mod 5)", "max entry difference of Z.X and omega.X.Z = " ++ toExpN 1 worst, "X^p = Z^p = identity, omega^p = 1" ] []

evalCard15 :: Int -> Int -> Res
evalCard15 c n = case c of
  0 -> evalProduct15 n
  1 -> evalWidth15 n
  2 -> evalHidden15 n
  3 -> evalSquares15 n
  4 -> evalFrobenius15 n
  _ -> evalShift15 n

curRes :: World -> Int -> Res
curRes w c = at' (wRes w) c (Res False [] [])

-- 記録する（合っていて、まだ記録していなければ。96 個まで）
recordCard15 :: World -> World
recordCard15 w =
  let k = (wCard w, at' (wVals w) (wCard w) 0)
  in if rOk (curRes w (wCard w)) && k `notElem` wDone w then w { wDone = pushCap 96 k (wDone w) } else w

-- 記録した（恒等式, 数）から決まる小さな模様
drawMotif15 :: (Int, Int) -> Float -> Float -> Float -> Picture
drawMotif15 (c, n) x y r =
  let (petals, inner, twist) = withSeed (15000 + c * 100003 + n) $ do
        pe <- fmap (3 +) (rndInt 7)
        inn <- rndRange 0.25 0.6
        tw <- rndRange 0 pi
        pure (pe, inn, tw)
      cc = at' [cobalt, ink, madder] (c `mod` 3) ink
      pts = [ (x + f2 rr * cos (f2 a), y + f2 rr * sin (f2 a)) | k <- [0 .. 2 * petals], let a = twist + pi * fromIntegral k / fromIntegral petals, let rr = realToFrac r * (if odd k then inner else 1) ]
  in Color (col cc) (Pictures [thickPath 1.3 pts, circleAt x y (3 + (if c < 3 then 2 else 0))])

cardRect :: Env -> Int -> (Float, Float, Float, Float)
cardRect env c = let cw = (envW env - 60 - 32) / 3
                     ch = 196
                 in (30 + i2f (c `mod` 3) * (cw + 16), 100 + i2f (c `div` 3) * (ch + 12), cw, ch)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Check it yourself: enter a number and let both sides be computed" "Up/Down or click: identity   <- ->: +-1   0-9: type   Backspace   Enter: record   C: clear   S: save"
    , tierLine env "[classical] all six are classical identities: the smallest examples of parts of the two proofs, not the proofs themselves" ]
  ++ concatMap card [0 .. 5]
  ++ [ note ("Recorded motifs: " ++ show (length (wDone w)) ++ " (Enter records the chosen identity and number)") 30 (gy + 6) ink 14 ]
  ++ [ drawMotif15 k (30 + slot / 2 + i2f (i `mod` cols) * slot) (gy + 20 + slot / 2 + i2f (i `div` cols) * slot) (slot * 0.42)
     | (i, k) <- zip [0 ..] (drop first (wDone w)) ]
  ++ [ drawSelfTest env (wTest w) ] )
  where
    ch = 196
    gy = 100 + 2 * (ch + 12) + 8
    slot = 44
    cols = max 1 (floor ((envW env - 60) / slot)) :: Int
    rowsMax = max 1 (floor ((envH env - gy - 40) / slot)) :: Int
    first = max 0 (length (wDone w) - cols * rowsMax)
    card c =
      let (x, y, cw, chh) = cardRect env c
          on = c == wCard w
          r = curRes w c
          v = at' (wVals w) c 0
          shown = if on && not (null (wTyping w)) then wTyping w ++ "|" else show v
          hm = at' home15 c ""
          goL _ [] = []
          goL yy (s : rest) = let (pic, y2) = para s (x + 14) yy (if c == 1 then cw - 96 else cw - 28) ink 14 18 in pic : goL (y2 + 2) rest
          hullPic = if c == 1 then
                      let h = hullOf15 (rPts r)
                          ox = x + cw - 66
                          oy = y + chh - 66
                          sc = 5
                          tp (px, py) = (ox + i2f px * sc, oy - i2f py * sc)
                      in [ Color (col cobalt) (if length h >= 2 then thickPath 1.5 (map tp (h ++ take 1 h)) else Blank) ]
                         ++ [ Color (col ink) (uncurry circleAt (tp p) 5) | p <- rPts r ]
                    else []
      in [ panelBoxC x y cw chh (if on then Just ink else Nothing)
         , note (at' namesEn15 c "") (x + 14) (y + 28) ink 17
         , note hm (x + cw - textW hm 14 - 14) (y + 56) dimc 14
         , note ("n = " ++ shown) (x + 14) (y + 58) (if on then at' [cobalt, ink, madder] (c `mod` 3) ink else dimc) 18 ]
         ++ goL (y + 84) (rLines r)
         ++ [ note (if rOk r then "both sides agree OK" else "they differ x") (x + 14) (y + chh - 12) (if rOk r then okc else badc) 15 ]
         ++ [ note "recorded" (x + cw - 150) (y + chh - 12) dimc 14 | (c, v) `elem` wDone w ]
         ++ hullPic

-- 数を変える（範囲にはさむ）。結果を計算し直す
setVal15 :: Double -> World -> World
setVal15 v w =
  let c = wCard w
      nv = floorI (clampv (fromIntegral (jsRound v)) (fromIntegral (at' nMin15 c 0)) (fromIntegral (at' nMax15 c 0)))
  in w { wVals = setAt c nv (wVals w), wRes = setAt c (evalCard15 c nv) (wRes w) }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos
        hits = [ c | c <- [0 .. 5], let (x, y, cw, ch) = cardRect env c, hitBox m x y cw ch ]
    in pure (case hits of { [] -> w; _ -> w { wCard = last hits, wTyping = "" } })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wCard = (wCard w + 5) `mod` 6, wTyping = "" }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wCard = (wCard w + 1) `mod` 6, wTyping = "" }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (setVal15 (fromIntegral (cur + 1)) w { wTyping = "" })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (setVal15 (fromIntegral (cur - 1)) w { wTyping = "" })
  EventKey (SpecialKey KeyBackspace) Down _ _ -> backspace
  EventKey (SpecialKey KeyDelete) Down _ _ -> backspace
  EventKey (SpecialKey KeyEnter) Down _ _ -> pure (recordCard15 w { wTyping = "" })
  EventKey (Char c) Down _ _
    | c >= '0' && c <= '9' ->
        let t = if length (wTyping w) < 6 then wTyping w ++ [c] else wTyping w
        in pure (setVal15 (fromIntegral (read t :: Int)) w { wTyping = t })
    | c == '\b' || c == '\DEL' -> backspace
    | c == '\r' || c == '\n' -> pure (recordCard15 w { wTyping = "" })
    | c == 'c' || c == 'C' -> pure w { wDone = [] }
    | c == 's' || c == 'S' -> saveSvg "check_it_yourself" env (draw env w) >> pure w
  _ -> pure w
  where
    cur = at' (wVals w) (wCard w) 0
    backspace = let t = take (length (wTyping w) - 1) (wTyping w)
                in pure (if null t then w { wTyping = t } else setVal15 (fromIntegral (read t :: Int)) w { wTyping = t })

-- ---------- やってみよう ----------
-- 1. ① に自分の誕生日（たとえば 1225）を入れよう。素因数分解と、積がちょうど 1 になることを確かめよう
-- 2. ④ で r₂(n) = 0 になる n を 3 つさがそう。それらの素因数に共通することは？（シリーズ 93 の 03）
-- 3. ⑤ で b を 1 ずつ増やそう。q と m が変わっても、いつも余りが合う。なぜ？（フェルマーの小定理）
-- 4. 30 個の模様を集めて、S で保存しよう。どの恒等式の模様がいちばん多い？ 自分の「確かめた記録」として題をつけよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ins = withSeed 9515 (mapM (\c -> replicateR 100 (rndIntIn (at' nMin15 c 0) (if c == 0 || c == 4 then 99999 else if c == 1 then 300 else at' nMax15 c 0))) [0 .. 5])
      cardTests = [ (at' names15 c "" ++ "：種つきの 100 個の数で両辺が合う", all (rOk . evalCard15 c) xs && length xs == 100) | (c, xs) <- zip [0 ..] ins ]
      (dd1, dd3) = divisorDiff15 5
      w1 = recordCard15 (recordCard15 world0)
  in cardTests ++
     [ ("① 360 = 2³·3²·5、④ r₂(65) = 16、r₂(3) = 0、r₂(25) = 12", factorize15 360 == [(2, 3), (3, 2), (5, 1)] && countTwoSquares15 65 == 16 && countTwoSquares15 3 == 0 && countTwoSquares15 25 == 12)
     , ("② 手計算の例：3-4-5 の直角三角形 → 周の半分 6、正方形（1 辺 2）→ 4、線分（長さ 5）→ 5", near (halfPerimeter15 [(0, 0), (3, 0), (0, 4)]) 6 1e-12 && near (halfPerimeter15 [(0, 0), (2, 0), (2, 2), (0, 2), (1, 1)]) 4 1e-12 && near (halfPerimeter15 [(0, 0), (3, 4)]) 5 1e-12 && near (meanWidthSide15 [(0, 0), (3, 4)]) 5 1e-6)
     , ("こわれた式は「合わない」と出る：r₂(n) = 8·(d₁ − d₃) は n = 5 で合わない、b^(q+1) ≡ b は b = 2、q = 5 で合わない", countTwoSquares15 5 /= 8 * (dd1 - dd3) && modPowB 2 6 5 /= 2)
     , ("模様は（恒等式, 数）で決まり、記録は重ならない", length (wDone w1) == length (wDone world0) + 1)
     , ("はじめの状態はそのまま", wCard world0 == 0 && wVals world0 == [360, 7, 5, 65, 10, 0] && null (wDone world0)) ]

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
