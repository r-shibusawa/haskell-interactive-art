-- ============================================
-- 09 どのくらい上か ─ 2 つを順に見せ、「先に見たほうが、どのくらいにぎやか？」に −2〜+2 の点をつけてもらう（シェッフェの一対比較）。
-- 使う形は、原法：順番つきの組（先 i、後 j）ごとに別々の r 人が 1 回だけ答える（個人差は「残り」に入る）。
--   点数 = (αi − αj) + γij + δij + 残り　　α 主効果（合計 0）、γ 組合せ効果（γij = −γji）、δ 順序効果（δij = δji：先に見たほうが有利なら +）
-- 平方和は、主効果 + 組合せ効果 + 順序効果 + 残り = 全体　とぴったり分かれる
-- O 順序効果を仕込む　K 組合せ効果を仕込む　↑↓ 人数 r　N 別の評価者　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM, forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sortBy, zipWith4)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

picks :: [Int]                                -- 使う 6 つの模様（静か → にぎやか）
picks = [5, 2, 3, 7, 1, 6]

nT :: Int                                     -- 模様の数
nT = 6

spread, unitS :: Double                       -- ★ ばらつき、★ にぎやかさ → 点数の倍率
spread = 0.8
unitS = 0.42

data World = World { crowd :: !Int, ordOn, cmbOn :: !Bool, seed :: !Int, clk :: !Double, dat :: [[[Double]]], an :: Anova }

-- 分散分析の結果：平均点の表、主効果、組合せ効果、順序効果、平方和（主効果・組合せ・順序・残り）、自由度、全体、F
data Anova = Anova { cellM :: Wins, mainE :: [Double], combE, ordE :: Wins, ss :: [Double], df :: [Int], total :: !Double, fs :: [Double] }

main :: IO ()
main = runSketch (sketch "104-09 Scheffe" startW)
  { skBack = col washi
  , skStart = \_ -> warmMons (V.toList mons) >> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure w { clk = clk w + frameDt dt }
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = rebuild (World 10 True False 9 0 [] (anova []))

rebuild :: World -> World
rebuild w = w { dat = d, an = anova d }
  where d = withSeed (seed w * 97) (simPairs truth (crowd w) spread (if ordOn w then 0.35 else 0) (cmbOn w) False)

gammaOf :: Int -> Int -> Double               -- となりにだけ特別に強い（6 と 1 もとなり）：主効果では説明できない、ぐるりと回る形
gammaOf i j = case (j - i) `mod` nT of { 1 -> 0.5; d | d == nT - 1 -> -0.5; _ -> 0 }

truth :: [Double]
truth = centred [ unitS * livelyOf (at' monFeats k []) | k <- picks ]

-- [先 i][後 j][k 人め] の点数。raw なら丸めも範囲もなし
simPairs :: [Double] -> Int -> Double -> Double -> Bool -> Bool -> Rand [[[Double]]]
simPairs a r sd od cb raw = forM [0 .. nT - 1] (\i -> forM [0 .. nT - 1] (\j -> if i == j then pure [] else replicateR r (do
  e <- if sd > 0 then randn else pure 0
  let v = at' a i 0 - at' a j 0 + (if cb then gammaOf i j else 0) + od + sd * e
  pure (if raw then v else clampv (i2d (jsRound v)) (-2) 2))))

anova :: [[[Double]]] -> Anova                -- シェッフェの分散分析（原法）
anova x = Anova m al ga de [sA, sG, sD, err] dfs tot [ s / i2d d / ve | (s, d) <- zip [sA, sG, sD] dfs ]
  where
    t = max 2 (length x)
    td = i2d t
    vals i j = at' (at' x i []) j []
    r = length (vals 0 1)
    table f = V.generate t (\i -> U.generate t (\j -> if i == j then 0 else f i j)) :: Wins
    m = table (\i j -> meanOf (vals i j))
    tot = sumOf [ v * v | (i, j) <- cells t, v <- vals i j ]            -- 全体と残りは、点数から別々に計算
    err = sumOf [ (v - m !. (i, j)) ^ (2 :: Int) | (i, j) <- cells t, v <- vals i j ]
    half = table (\i j -> (m !. (i, j) - m !. (j, i)) / 2)
    de = table (\i j -> (m !. (i, j) + m !. (j, i)) / 2)
    al = map (/ td) (winSum half)
    ga = table (\i j -> half !. (i, j) - (at' al i 0 - at' al j 0))
    rr = i2d r
    sA = 2 * rr * td * sumOf (map (^ (2 :: Int)) al)
    sG = sumOf [ 2 * rr * ga !. q ^ (2 :: Int) | q <- pairsOf t ]
    sD = sumOf [ 2 * rr * de !. q ^ (2 :: Int) | q <- pairsOf t ]
    dfs = [t - 1, (t - 1) * (t - 2) `div` 2, t * (t - 1) `div` 2, t * (t - 1) * (r - 1)]
    ve = err / i2d (max 1 (at' dfs 3 1))

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "By how much? Scored pairs, split by analysis of variance (Scheffe's method)"
      ("O order effect (" ++ (if ordOn w then "first one +0.35" else "none") ++ ")  K pair effect (" ++ (if cmbOn w then "on" else "off") ++ ")  UP DOWN people per pair r (" ++ show (crowd w) ++ ")  N other raters  R restart  S save")
  -- ---- 左上：いまの問い（先 → 後 → 点数）
  , monAt (pk ci) lx 192 s, noteFit ("1st: " ++ monN (pk ci)) lx (192 + s / 2 + 24) ink 15 C s
  , if ph > 0.25 then monAt (pk cj) (lx + s + 40) 192 s else Blank, noteFit ("2nd: " ++ monN (pk cj)) (lx + s + 40) (192 + s / 2 + 24) ink 15 C s
  , note "Is the 1st more lively?" sx 162 ink 14 L, seg 1.5 ink sx 204 (sx + sw) 204
  , Pictures [ Pictures [dot ink x 204 (if on then 33 else 21), dot (if on then shu else panelc) x 204 (if on then 30 else 18), note ((if q > 0 then "+" else "") ++ fmtN q 0) x 242 (if on then shu else dimc) 15 C] | q <- [-2 .. 2], let { x = sx + (d2f q + 2) / 4 * sw; on = ph > 0.5 && q == ans } ]
  , note "no" sx 266 dimc 14 C, note "yes" (sx + sw) 266 dimc 14 C
  -- ---- 左下：平均点の表
  , note "Mean scores (row = first, column = second)" 34 342 ink 14 L
  , Pictures [ Pictures [monAt k (x0 + (i2f i + 0.5) * cw) (y0 - 17) 30, monAt k (x0 - 24) (y0 + (i2f i + 0.5) * ch) 34] | (i, k) <- ixs picks ]
  , Pictures [ Pictures [cell washi (if i == j then linec else mixCol panelc (if v > 0 then shu else aic) (clampv (abs v / 2) 0 1)) x y cw ch, if i == j then Blank else note (fmtN v 1) (x + cw / 2) (y + ch / 2 + 5) (if abs v > 1 then panelc else ink) 14 C]
             | i <- [0 .. nT - 1], j <- [0 .. nT - 1], let { v = cellM a !. (i, j); x = x0 + i2f j * cw; y = y0 + i2f i * ch } ]
  , frameBox 3 kin (x0 + i2f cj * cw + 1) (y0 + i2f ci * ch + 1) (cw - 2) (ch - 2)
  , noteFit ("Two cells across the diagonal: " ++ fmtN (cellM a !. (0, 5)) 1 ++ " and " ++ fmtN (cellM a !. (5, 0)) 1 ++ ". Sum near 0 = no order effect") 34 (y0 + 6 * ch + 26) dimc 14 L (x1 - 54)
  -- ---- 右上：主効果の物差し
  , note "Main effect alpha (scale of 6 patterns, sum 0)" x1 118 ink 15 L, seg 2 ink x1 ly (x1 + w1) ly
  , Pictures [ Pictures [seg 1.5 ink (xOf q) ly (xOf q) (ly + 8), note (fmtN q 0) (xOf q) (ly + 25) dimc 14 C] | q <- [-1, 0, 1] ]
  , Pictures [ Pictures [triDown ink (xOf t) (ly - 2) 5 9, monAt k (xOf e) (ly - 36) 44] | (k, t, e) <- zip3 picks truth (mainE a) ]
  -- ---- 右中：平方和の分かれ方
  , note ("Total sum of squares " ++ fmtN (total a) 1 ++ " splits into") x1 262 ink 15 L
  , Pictures [ Pictures [box c x 272 wd 38, if wd > 48 then note (fmtN (100 * q / total a) 0 ++ " %") (x + wd / 2) 297 (if k == 3 then ink else panelc) 14 C else Blank]
             | (k, (c, x, wd)) <- ixs (zip3 tints (scanl (+) x1 widths) widths), let q = at' (ss a) k 0 ]
  , Pictures [ note h (cols k) 348 dimc 14 L | (k, h) <- ixs ["part", "sum sq", "df", "mean sq", "F"] ]
  , Pictures [ Pictures ([box c (cols 0) (y - 12) 14 14, note nm (cols 0 + 22) y ink 14 L, note (fmtN q 1) (cols 1) y ink 14 L, note (show d) (cols 2) y ink 14 L, note (fmtN (q / i2d (max 1 d)) 2) (cols 3) y ink 14 L] ++ [ note (fmtN f 1) (cols 4) y (if f > 3 then shu else ink) 15 L | f <- take 1 (drop k (fs a)) ])
             | (k, (c, nm, q, d)) <- ixs (zipWith4 (,,,) tints ["main effect", "pair effect", "order effect", "rest (noise)"] (ss a) (df a)), let y = 378 + i2f k * 28 ]
  , noteFit "F = mean sq / mean sq of the rest. About 1 when there is no effect." x1 494 dimc 14 L w1
  , noteFit ("Mean order effect " ++ fmtN (meanOf [ ordE a !. q | q <- cells nT ]) 2 ++ (if ordOn w then " (planted 0.35)" else " (planted 0)") ++ ": bonus for the one seen first") x1 532 ink 14 L w1
  , noteFit "Pair effect: chemistry of one pair, beyond the scale difference" x1 556 ink 14 L w1
  , para ["Black triangles: planted values. Scores are rounded to 5 steps and cut at +-2, so alpha can shrink a little.", "Other variants ask every pair to the same raters and also split off personal differences."] x1 590 w1 dimc 14 19
  , drawSelfTest env ]
  where
    a = an w
    nn = nT * (nT - 1)
    (ci, cj0) = (floorI (clk w / 1.3) `mod` nn) `divMod` (nT - 1)
    cj = if cj0 >= ci then cj0 + 1 else cj0
    pk i = at' picks i 0
    ans = at' (at' (at' (dat w) ci []) cj []) (floorI (clk w / (1.3 * i2d nn)) `mod` crowd w) 0
    ph = clk w / 1.3 - i2d (floorI (clk w / 1.3))
    s = min 134 (envW env * 0.105)
    lx = 40 + s / 2
    sx = lx + s * 1.5 + 72
    sw = max 170 (envW env * 0.47 - sx)
    (x0, y0) = (104, 380)
    cw = min 66 ((envW env * 0.44 - x0) / 6)
    ch = min 50 ((envH env - y0 - 88) / 6)
    x1 = envW env * 0.5 + 30
    w1 = envW env - x1 - 40
    ly = 200
    xOf q = x1 + d2f ((clampv q (-1.4) 1.4 + 1.4) / 2.8) * w1
    tints = [shu, kin, aic, linec]
    widths = [ w1 * d2f (q / max 1e-9 (total a)) | q <- ss a ]
    cols k = x1 + at' [0, 0.34, 0.54, 0.68, 0.87] k 0 * w1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 'o' -> pure (rebuild w { ordOn = not (ordOn w) })
  Ch 'k' -> pure (rebuild w { cmbOn = not (cmbOn w) })
  ArrU -> pure (rebuild w { crowd = min 60 (crowd w + 5) })
  ArrD -> pure (rebuild w { crowd = max 5 (crowd w - 5) })
  Ch 'n' -> pure (rebuild w { seed = seed w + 1 })
  Ch 'r' -> pure startW { clk = clk w }
  Ch 's' -> saveSvg "scheffe" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. O で順序効果を切ると、F はどのくらい変わる？ 主効果の物差しは変わる？
-- 2. K で組合せ効果を入れると、表のどこが変わる？ 物差しだけを見て気づける？
-- 3. 順序効果があっても主効果が正しく出るのは、どの組も両方の順番で聞いているから。片方だけなら？
-- 4. 07 の「どちらが上か」だけの答えとくらべて、点数をつけると何が得で、何が手間？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 909 $ do
  a <- fmap anova (simPairs truth 8 0.8 0.3 True False)
  y <- fmap anova (simPairs truth 2 0 0.3 False True)
  c <- fmap anova (simPairs (map (const 0) truth) 2 0 0 True True)
  fF <- replicateR 60 (do { p <- simPairs truth 10 0.8 0 False True; q <- simPairs truth 10 0.8 0.35 False True; pure (at' (fs (anova p)) 2 0, at' (fs (anova q)) 2 0) })
  b <- fmap anova (simPairs truth 200 0.8 0.35 True False)
  let f0 = meanOf (map fst fF)
      f1 = meanOf (map snd fF)
      idx = [0 .. nT - 1]
      allNear p q tol = length p == length q && and (zipWith (\u v -> near u v tol) p q)
  pure
    [ ("主効果 + 組合せ + 順序 + 残り = 全体の平方和（残りは点数から別に計算）、自由度の和 = 点数の数", near (sumOf (ss a)) (total a) 1e-8 && sum (df a) == nT * (nT - 1) * 8 && all (> 0) (ss a) && length (ss a) == 4)
    , ("主効果の合計は 0、組合せ効果は行ごとの合計も 0 で γij = −γji、順序効果は δij = δji", near (sumOf (mainE a)) 0 1e-12 && all (\v -> near v 0 1e-12) (winSum (combE a)) && and [ near (combE a !. (i, j)) (negate (combE a !. (j, i))) 1e-12 && near (ordE a !. (i, j)) (ordE a !. (j, i)) 1e-12 | i <- idx, j <- idx ])
    , ("ばらつきも丸めもなければ、主効果と順序効果がそのままもどり、組合せと残りは 0", allNear (mainE y) truth 1e-9 && near (ordE y !. (0, 1)) 0.3 1e-9 && near (at' (ss y) 1 9) 0 1e-12 && near (at' (ss y) 3 9) 0 1e-12)
    , ("組合せ効果だけを仕込むと、主効果 0・組合せ ±0.5 になる（回る形は物差しに表せない）", all (\v -> near v 0 1e-12) (mainE c) && near (combE c !. (0, 1)) 0.5 1e-9 && near (combE c !. (5, 0)) 0.5 1e-9 && near (combE c !. (0, 3)) 0 1e-9)
    , ("順序効果の F は、仕込まなければ平均ほぼ 1（" ++ fmtN f0 2 ++ "）、仕込むと大きい（" ++ fmtN f1 1 ++ "）", near f0 1 0.25 && f1 > 3)
    , ("200 人ずつ：点数を丸めても、主効果の順番は仕込みどおり", spearman (mainE b) truth > 0.999) ]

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
-- ---- 一対比較の道具：wn の i 行 j 列 = i が j に勝った回数
type Wins = V.Vector (U.Vector Double)

winZero :: Int -> Wins
winZero n = V.replicate n (U.replicate n 0)

(!.) :: Wins -> (Int, Int) -> Double
w !. (i, j) = (w V.! i) U.! j

winAdd :: Int -> Int -> Double -> Wins -> Wins    -- i 行 j 列に v を足す
winAdd i j v w = w V.// [(i, (w V.! i) U.// [(j, w !. (i, j) + v)])]

winSum :: Wins -> [Double]                    -- 行ごとの合計
winSum = map U.sum . V.toList

cells :: Int -> [(Int, Int)]                  -- 対角線をのぞいた全部のます
cells n = [ (i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1], i /= j ]

pairsOf :: Int -> [(Int, Int)]                -- i < j の全部の組
pairsOf n = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]

winSim :: [Double] -> Int -> (Double -> Double) -> Rand Wins    -- どの組も m 回ずつ
winSim v m pf = fmap fill' (mapM one (pairsOf n))
  where
    n = length v
    one (i, j) = do { let { p = pf (at' v i 0 - at' v j 0) }; c <- count p m 0; pure ((i, j), c) }
    count p k !c = if k <= 0 then pure c else do { u <- rnd; count p (k - 1) (if u < p then c + 1 else c :: Int) }
    fill' cs = V.generate n (\i -> U.generate n (\j -> i2d (sum [ if (a, b) == (i, j) then c else m - c | ((a, b), c) <- cs, (a, b) == (i, j) || (a, b) == (j, i) ])))

logistic :: Double -> Double
logistic x = 1 / (1 + exp (-x))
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
