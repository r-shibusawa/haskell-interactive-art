-- ============================================
-- 14 作る前に比べる ─ 注文の画面を 3 案。合成の利用者 200 人に、同じ注文を 1 回 12 件ずつしてもらい、時間と誤りの分布を比べる。
-- 1 案「全部を 1 枚」小さいボタン 12 個　2 案「種類 → 品」大きいボタンで 2 段　3 案「よく出る 4 つ」+「ほか」
-- 1 件の時間 = 考える + さがす（場所を知らなければ順に見る）+ 指す（フィッツの式）。押しまちがえたら、もどってやり直す。
-- 利用者ごとに、見る速さ・指す速さ・場所を知っている割合・急ぎ方がちがう。品の人気のかたより、すべての数は、この教材で決めた模型。
-- 模型の利用者は、模型に入れたことしか教えてくれない。最後は本物の人に使ってもらう。
-- ← → 人気のかたより　↑↓ 場所を知っている人の多さ　Z 同じ案どうし（確かめ）　N 別の 200 人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

folkN, orderN :: Int
folkN = 200                                   -- 合成の利用者
orderN = 12                                   -- 1 人の注文の数

foods :: [(String, String)]                   -- 品（ローマ字）と、その説明
foods = [("soba", "buckwheat noodles"), ("udon", "thick noodles"), ("curry", "curry and rice"), ("ramen", "noodles in soup"), ("oyakodon", "chicken and egg on rice"), ("tendon", "tempura on rice"), ("salad", "vegetables"), ("misoshiru", "miso soup"), ("hiyayakko", "cold tofu"), ("ocha", "tea"), ("coffee", "a hot drink"), ("juice", "a cold drink")]

plans :: [(String, Double)]
plans = [("all on one page", 40), ("kind, then dish", 92), ("4 favourites + more", 92)]     -- ★ [案の名前, ボタンの幅]

popular :: Double -> [Double]                 -- 人気：i 番目の品は (i + 1)^(−s) に比例
popular s = map (/ sumOf w) w where w = [ i2d i ** (-s) | i <- [1 .. 12] ]

pickFood :: [Double] -> Double -> Int         -- 一様乱数 u → 品の番号
pickFood ps u0 = go 0 u0 ps
  where go i u (p : r) | i < 11 && u >= p = go (i + 1) (u - p) r
        go i _ _ = i :: Int

-- 合成の利用者：考える時間、1 個を見る時間、指す速さ、急ぎ方、場所を知っている割合、押しそこなう割合
data Person = Person { thinkT, lookT, bT, hurry, knowP, missP :: !Double }

folk :: Int -> Int -> Double -> [Person]
folk sd n know = withSeed (1214 + sd * 23) (replicateR n (do
  a <- randn
  b <- randn
  c <- randn
  d <- randn
  e <- randn
  let !h = exp (0.2 * d)
  pure (Person (0.45 * exp (0.25 * a)) (0.3 * exp (0.35 * b)) (0.17 * exp (0.2 * c)) h (clampv (know + 0.25 * e) 0 1) (2 * (1 - phiCdf (4.1327 / 2 / h))))))

press :: Person -> Double -> Int -> Double -> Double -> Bool -> Double     -- 幅 w のボタンの中から spot 番目をさがして押す時間
press p w spot dist z1 second = thinkT p * (if second then 0.4 else 1) + lookT p * (if z1 < knowP p then 1 else i2d (spot + 1)) + bT p * logBase 2 (dist / (hurry p * w) + 1)

data Res = Res !Double !Double                -- 時間と、誤りの数

order :: Int -> Person -> Int -> (Double, Double, Double, Double) -> Res      -- 1 件の注文。z = 一様乱数 4 個（3 つの案で同じものを使う）
order pl p item (z1, z2, z3, z4) = case pl of
  0 -> one item 260 z1 z2 False
  1 -> one (item `div` 4) 220 z1 z2 False `plus` one (item `mod` 4) 200 z3 z4 True
  _ | item < 4 -> one item 220 z1 z2 False
    | otherwise -> one 4 220 z1 z2 False `plus` one (item - 4) 220 z3 z4 True
  where
    w = snd (at' plans pl ("", 92))
    plus (Res a b) (Res c d) = Res (a + c + 0.2) (b + d)
    one s dist a b second = let t = press p w s dist a second in if b < missP p then Res (t + 1.2 + press p w s dist 0 False) 1 else Res t 0

type Out = (U.Vector Double, U.Vector Double) -- 人ごとの平均の時間と、誤りの割合

trial :: Int -> Int -> Double -> Double -> [Int] -> [Out]     -- 全員に全部の案を使ってもらう
trial sd n skew' know pls = [ U.unzip (U.fromListN n [ one pl p os | (p, os) <- crew ]) | pl <- pls ]
  where
    ps = popular skew'
    rs = withSeed (5200 + sd * 29) (rndVec (n * orderN * 5))
    crew = [ (p, [ (pickFood ps (rs U.! k), (rs U.! (k + 1), rs U.! (k + 2), rs U.! (k + 3), rs U.! (k + 4))) | j <- [0 .. orderN - 1], let k = (i * orderN + j) * 5 ]) | (i, p) <- ixs (folk sd n know) ]
    one pl p os = let Res t e = foldl' (\(Res a b) (it, z) -> let Res c d = order pl p it z in Res (a + c / i2d orderN) (b + d / i2d orderN)) (Res 0 0) os in (t, e)

data Diff = Diff { midD, lo, hi :: !Double }  -- 同じ人どうしの差の平均と、95 % の区間

paired :: U.Vector Double -> U.Vector Double -> Diff
paired a b = Diff m (m - 1.97 * se) (m + 1.97 * se)
  where { d = U.toList (U.zipWith (-) a b); m = meanOf d; se = sdOf d / sqrt (i2d (length d)) }

meanU :: U.Vector Double -> Double
meanU = meanOf . U.toList

wins :: [Out] -> [Int]                        -- その人にとって、いちばん速い案ごとの人数
wins outs = U.toList (U.accum (+) (U.replicate 3 0) [ (argMin [ t U.! i | (t, _) <- outs ], 1) | i <- [0 .. maybe 0 (U.length . fst) (listToMaybe outs) - 1] ])

data World = World { skew, know' :: !Double, same :: !Bool, seed, demo :: !Int, outs' :: [Out], range :: (Double, Double), clock :: !Double, auto :: !Bool }

start14 :: World
start14 = renew (World 1.5 0.4 False 1 0 [] (0, 1) 0 True)

plansNow :: World -> [Int]
plansNow w = if same w then [0, 0, 0] else [0, 1, 2]

renew :: World -> World
renew w = w { outs' = o, range = (i2d (floorI (minOf ts * 2)) / 2, i2d (ceiling (quantOf ts 0.995 * 2) :: Int) / 2), clock = 0 }
  where { o = trial (seed w) folkN (skew w) (know' w) (plansNow w); ts = concatMap (U.toList . fst) o }

main :: IO ()
main = runSketch (sketch "112-14 Comparing before building" start14)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "compare_designs" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 13 = let { d = demo w + 1; q = d `mod` 4 } in renew w { demo = d, skew = at' [1.5, 2.5, 0, 0.5] q 1.5, know' = at' [0.4, 0.2, 0.1, 0.9] q 0.4, seed = seed w + 1 }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  Ch 'z' -> hand w { same = not (same w) }
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { skew = max 0 (toFixed 1 (skew w - 0.5)) }
  ArrR -> hand w { skew = min 3 (toFixed 1 (skew w + 0.5)) }
  ArrU -> hand w { know' = min 1 (toFixed 1 (know' w + 0.1)) }
  ArrD -> hand w { know' = max 0 (toFixed 1 (know' w - 0.1)) }
  _ -> w
  where hand v = renew v { auto = False }

colours :: [RGB]
colours = [aoi, kin, shu]

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "Comparing before building" "LEFT RIGHT popularity skew   UP DOWN people who know the places   Z same plan   N new 200 people   A auto   R restart   S save" ]
  ++ [ phone w i d (40 + i2f i * (wd + 20)) 90 wd h1 | (i, d) <- ixs (plansNow w) ]
  ++ [ spread w 40 y2 w2 (envH env - y2 - 40), verdict w (40 + w2 + 24) y2 (envW env - w2 - 104) (envH env - y2 - 40), autoBadge env (auto w), drawSelfTest env ])
  where { wd = (envW env - 80 - 40) / 3; h1 = envH env * 0.42; y2 = 90 + h1 + 20; w2 = envW env * 0.6 }

phone :: World -> Int -> Int -> Float -> Float -> Float -> Float -> Picture     -- 1 つの案の画面と、いま使っている人
phone w i d x y wd h = Pictures (
  [ frameBox x y wd h ("plan " ++ show (i + 1) ++ ": " ++ fst (at' plans d ("", 0))), sayFit ("wants: " ++ fst (at' foods it ("", "")) ++ " (" ++ snd (at' foods it ("", "")) ++ ")") (x + 16) (y + 48) shu 15 L (wd - 32) ]
  ++ [ btn a b c e nm aoi (k == s && hit) 14 | (k, (nm, (a, b, c, e))) <- ixs cells ]
  ++ [ cursorIcon (cx + (a + c / 2 - cx) * m) (cy + (b + e * 0.62 - cy) * m) 22 ink hit | (_, (a, b, c, e)) : _ <- [drop s cells] ])
  where
    turn = floorI (clock w / 2.6)
    u = clock w / 2.6 - i2d turn
    it = pickFood (popular (skew w)) (withSeed (900 + turn) rnd)
    two = d == 1 || d == 2 && it >= 4
    second = two && u > 0.5
    v | two = (if second then u - 0.5 else u) / 0.5
      | otherwise = u
    hit = v > 0.8
    m = d2f (minJerk ((v - 0.25) / 0.5))
    (gx', gy', gw', gh') = (x + 14, y + 60, wd - 28, h - 74)
    (cx, cy) = (x + wd * 0.5, y + h - 12)
    grid nc nr shrink qs = [ (fst (at' foods q ("", "")), cellR nc nr shrink k) | (k, q) <- ixs qs ]
    cellR nc nr z k = let { cw = gw' / i2f nc; ch = gh' / nr } in (gx' + i2f (k `mod` nc) * cw + cw * (1 - z) / 2 + 3, gy' + i2f (k `div` nc) * ch + ch * (1 - z) / 2 + 3, cw * z - 6, ch * z - 6)
    (cells, s)
      | d == 0 = (grid 3 4 0.68 [0 .. 11], it)
      | d == 1 && not second = ([ (nm, cellR 1 3 1 k) | (k, nm) <- ixs ["noodles, curry", "rice bowls, salad, soup", "small dishes, drinks"] ], it `div` 4)
      | d == 1 = (grid 2 2 1 [ it `div` 4 * 4 + k | k <- [0 .. 3] ], it `mod` 4)
      | not second = (grid 2 2.6 1 [0 .. 3] ++ [("more ->", (gx', gy' + gh' * 2 / 2.6, gw', gh' * 0.6 / 2.6 - 4))], min 4 it)
      | otherwise = (grid 2 4 1 [4 .. 11], it - 4)

spread :: World -> Float -> Float -> Float -> Float -> Picture     -- 1 人 = 1 つの点。人ごとの平均の時間
spread w x y wd h = Pictures (
  [ panelBox x y wd h, say "time for one order [s] (one dot = mean of one synthetic person)" (x + 18) (y + 24) ink 14 L ]
  ++ [ Pictures [seg 255 1 linec (gX g v) (gy g) (gX g v) (gy g + gh g), say (fmtN v 1) (gX g v) (gy g + gh g + 17) dimc 14 C] | v <- takeWhile (<= gx1 g + 1e-9) (iterate (+ 0.5) (gx0 g)) ]
  ++ [ Pictures (stack c y0 (U.toList (U.take n t)) ++
         [ seg 255 3 ink (gX g m) (y0 - lh * 0.5) (gX g m) (y0 + 3), say ("plan " ++ show (i + 1) ++ "   mean " ++ fmtN m 2 ++ " s   errors " ++ fmtN (meanU (U.take n e) * 100) 1 ++ " %") (x + wd - 20) (y0 - lh * 0.62) c 14 R ])
     | (i, (c, (t, e))) <- ixs (zip colours (outs' w)), let { y0 = gy g + (i2f i + 0.9) * lh; m = meanU (U.take n t) } ])
  where
    g = G { gx = x + 34, gy = y + 34, gw = wd - 60, gh = h - 76, gx0 = fst (range w), gx1 = snd (range w), gy0 = 0, gy1 = 1 }
    lh = gh g / 3
    n = min folkN (floorI (8 + clock w * 45))
    stack c y0 = go IM.empty where
      go _ [] = []
      go m (t : r) = let { b = jsRound (f2d (gX g t / 7)); k = IM.findWithDefault (0 :: Int) b m } in dotA 150 c (i2f b * 7) (y0 - 4 - i2f k * min 6.2 (lh / 26)) 6 : go (IM.insert b (k + 1) m) r

verdict :: World -> Float -> Float -> Float -> Float -> Picture
verdict w x y wd h = Pictures (
  [ panelBox x y wd h, sayFit ("popularity skew " ++ fmtN (skew w) 1 ++ "   know the places " ++ fmtN (know' w * 100) 0 ++ " %") bx (y + 26) ink 14 L bw
  , sayFit (if same w then "same plan: no difference expected" else if tie then "plans " ++ show (min b b2 + 1) ++ " and " ++ show (max b b2 + 1) ++ ": no visible difference" else "shortest on average: plan " ++ show (b + 1)) bx (y + 54) shu 17 L bw ]
  ++ [ sayFit ("plan " ++ show (i + 1) ++ " - plan " ++ show (j + 1) ++ ":  " ++ fmtN (midD d) 2 ++ " s  (" ++ fmtN (lo d) 2 ++ " to " ++ fmtN (hi d) 2 ++ ")") bx (y + 82 + i2f r * 24) (if lo d > 0 || hi d < 0 then ink else namari) 14 L bw
     | (r, (i, j)) <- ixs [(0, 1), (0, 2), (1, 2)], let d = paired (tOf i) (tOf j) ]
  ++ [ sayFit "( ) = 95 % interval of the mean difference" bx (y + 152) dimc 14 L bw ]
  ++ (if same w then [] else say "fastest plan for each person" bx (y + 180) ink 14 L :
     [ Pictures [boxA 255 c a (y + 190) d 24, if d > 54 then say (show (i + 1) ++ ": " ++ show v) (a + d / 2) (y + 207) shiro 14 C else Blank] | (i, (c, v, a)) <- ixs (zip3 colours ws (scanl (+) bx (map wOf ws))), let d = wOf v, v > 0 ])
  ++ [ sayBox (if same w then "Same random numbers, same dishes: the difference is exactly 0. First check that the comparison itself is fair." else "The best plan on average is not the best for everyone. A model narrows the choices; it cannot replace trying with real people.") bx (y + 240) bw dimc ])
  where
    (bx, bw) = (x + 18, wd - 36)
    tOf i = maybe U.empty fst (listToMaybe (drop i (outs' w)))
    ms = [ meanU t | (t, _) <- outs' w ]
    b = argMin ms
    b2 = argMin [ if i == b then 1 / 0 else v | (i, v) <- ixs ms ]
    tie = lo (paired (tOf b2) (tOf b)) <= 0
    ws = wins (outs' w)
    wOf v = i2f v / i2f folkN * bw

-- ---------- やってみよう ----------
-- 1. 人気のかたよりを 0 と 3 にすると、勝つ案は変わる？
-- 2. 場所を知っている人を 100 % にすると、案 1 は？ 毎日使う画面と、一度きりの画面のちがいを考えよう。
-- 3. 「平均で 0.2 秒速い」と「いちばん遅い人が 1 秒速い」、どちらをとる？
-- 4. ★ plans の案 1 の幅を 92 にすると？ 画面の広さが足りるかも考えよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("人気の割合は合計 1 で、かたより 0 ならどれも同じ", near (sumOf (popular 1)) 1 1e-12 && all (\v -> near v (1 / 12) 1e-12) (popular 0))
  , ("同じ案どうしなら、200 人とも差は 0", case trial 50 200 1 0.5 [0, 0] of { [(p, _), (q, _)] -> U.length p == 200 && U.and (U.zipWith (\u v -> near u v 1e-12) p q); _ -> False })
  , ("別の人たちで同じ案をくらべると、「差がある」と出るのは、たまに（60 回中 10 回以下）", length [ () | k <- [0 .. 59], let d = paired (t1 (100 + k) 60 1 0.5 0) (t1 (300 + k) 60 1 0.5 0), lo d > 0 || hi d < 0 ] <= 10)
  , ("案をためす順番を入れかえても、結果は同じ", let r = trial 50 200 1 0.5 [2, 0, 1] in near (m r 0) (m a 2) 1e-12 && near (m r 1) (m a 0) 1e-12)
  , ("人気がかたよるほど、「よく出る 4 つ」の案は速くなる", let c s = meanU (t1 51 200 s 0.3 2) in c 0 > c 1 + 0.1 && c 1 > c 3 + 0.1)
  , ("場所を知っている人が多いほど、「全部を 1 枚」は速くなる", meanU (t1 52 200 1 0 0) > meanU (t1 52 200 1 1 0) + 0.2)
  , ("平均でいちばんの案が、200 人全員にいちばんとはかぎらない", let ws = wins a in maximum ws < 200 && sum ws == 200)
  , ("同じ種なら、同じ結果", hashOf a == hashOf (trial 50 200 1 0.5 [0, 1, 2])) ]
  where
    a = trial 50 200 1 0.5 [0, 1, 2]
    t1 sd n s kn pl = maybe U.empty fst (listToMaybe (trial sd n s kn [pl]))
    m r i = maybe 0 (meanU . fst) (listToMaybe (drop i r))
    hashOf r = intHash (concatMap (U.toList . fst) (take 1 (drop 1 r)))

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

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

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndVec :: Int -> Rand (U.Vector Double)  -- rnd を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let m = meanOf a in if length a > 1 then sqrt (foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (length a - 1)) else 0

quantOf :: [Double] -> Double -> Double       -- 小さい順にならべて、割合 q の所の値
quantOf a q = if null a then 0 else at' b k 0 + (i - i2d k) * (at' b (min (n - 1) (k + 1)) 0 - at' b k 0)
  where { b = sort a; n = length a; i = clampv q 0 1 * i2d (n - 1); k = floorI i }

phiCdf :: Double -> Double                    -- 正規分布の下側の確率 Φ(z)（誤差関数の級数と連分数）
phiCdf z = if z < 0 then (1 - e) / 2 else (1 + e) / 2
  where
    x = abs z / sqrt 2
    e | x < 2.5 = 2 / sqrt pi * snd (foldl' (\(!t, !s) n -> let t' = t * (-(x * x)) / n in (t', s + t' / (2 * n + 1))) (x, x) [1 .. 79])
      | otherwise = 1 - exp (-(x * x)) / sqrt pi / (x + foldl' (\f k -> (k / 2) / (x + f)) 0 [60, 59 .. 1])

intHash :: [Double] -> Word32                 -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

cursorIcon :: Float -> Float -> Float -> RGB -> Bool -> Picture    -- 矢印のカーソル。(x, y) = 先。down = 押している
cursorIcon x y s c down = Pictures (
  [ ringAt 255 2.5 shu x y (s * 1.5) | down ]
  ++ [ Color (col c) (Pictures [ Polygon (map pt [i, j, k]) | (i, j, k) <- [((0, 0), (0, 1), n1), ((0, 0), n1, n2), ((0, 0), n2, (0.72, 0.7)), (n1, (0.42, 1.16), (0.58, 1.08)), (n1, (0.58, 1.08), n2)] ])
     , lineP 1.6 shiro (map pt [(0, 0), (0, 1), n1, (0.42, 1.16), (0.58, 1.08), n2, (0.72, 0.7), (0, 0)]) ])
  where { pt (a, b) = (x + a * s, y + b * s); n1 = (0.24, 0.78); n2 = (0.41, 0.71) }

frameBox :: Float -> Float -> Float -> Float -> String -> Picture  -- 画面の窓（上に題名の帯）
frameBox x y w h title = Pictures (
  [ roundA 22 ink 10 (x + 3) (y + 5) w h, rectSF 1.6 ink panelc 10 x y w h
  , Color (col mizu) (Polygon ([ p | p@(_, py) <- roundPts 9 (x + 1) (y + 1) (w - 2) 50, py < y + 20 ] ++ [(x + w - 1, y + 26), (x + 1, y + 26)])) ]
  ++ [ dotA 210 shiro (x + 15 + 14 * k) (y + 13.5) 8 | k <- [0 .. 2] ] ++ [ sayFit title (x + 62) (y + 19) ink 14 L (w - 76) ])

btn :: Float -> Float -> Float -> Float -> String -> RGB -> Bool -> Float -> Picture   -- ボタン。on = 朱でぬる
btn x y w h s c on sz = Pictures [ rectSF (if on then 2.4 else 1.6) (if on then shu else c) (if on then (253, 226, 216) else panelc) (min 8 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + sz * 0.42) (if on then shu else ink) sz C (max 10 (w - 8)) ]

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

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
