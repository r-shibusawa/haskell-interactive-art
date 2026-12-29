-- ============================================
-- 14 後押しとわな ─ 「毎月のお茶だより」を、つづける・少なめ・やめる。画面の作り方だけで、選ばれる割合が変わる。
-- 合成の 240 人には、本人の本来の望みが植えつけてある。画面で実際に選んだものと、望みとのずれ（ちがうものを選んだ人の割合）をはかる。
-- 選び方の模型：望みの強さ + はじめからの印 + ボタンの大きさ − やめるまでの手間 + 迷い、がいちばん大きいものを選ぶ。いそがしい人は、印のついたものをそのまま選ぶ。
-- この教材の線引き：ずれが「中立の画面」より増えたら、わなの側。減ったら、後押しの側。
-- 1 中立　2 後押し　3 わな　← → はじめの印　↑↓「つづける」の大きさ　X 手間　B いそがしい人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

opts :: [(String, RGB)]
opts = [("Continue", tatami), ("Less often", (206, 156, 58)), ("Stop", aiiro)]

optCol :: Int -> RGB
optCol k = maybe ink snd (listToMaybe (drop k opts))

type Pull = (Double, Double, Double)

pull0 :: Pull                                 -- ★ 効き方：はじめの印、大きさ（自然対数にかける）、手間 1 つ
pull0 = (0.8, 1.0, 0.7)

wish0 :: [Double]                             -- ★ 望みの強さの平均（ばらつきは 1）
wish0 = [0, 0.1, 0.7]

blur0 :: Double                               -- ★ 迷いの大きさ
blur0 = 0.5

data Ui = Ui { def :: !Int, size :: !Double, steps :: !Int }     -- はじめの印（−1 = なし）、「つづける」の大きさ、やめるまでの手間

pre :: Int -> Ui
pre k = case k of { 1 -> Ui 2 1 0; 2 -> Ui 0 2.4 4; _ -> Ui (-1) 1 0 }

preNames :: [String]
preNames = ["Neutral screen", "Nudge", "Trick", "Your own screen"]

-- u 本来の望みの強さ、e 迷い、b いそがしさ、r 印がないとき、いそがしい人が何となく選ぶもの
data Person = Person { pU, pE :: ![Double], pB :: !Double, pR :: !Int } deriving (Eq, Show)

people :: Int -> Int -> [Person]
people n seed = withSeed (1400 + seed) (replicateR n (Person <$> mapM (\m -> fmap (m +) randn) wish0 <*> replicateR 3 randn <*> rnd <*> rndInt 3))

-- 選んだもの、望み、選ばれた割合、望みの割合、望みとちがう人の割合、望みの強さの損の平均
data Choice = Choice { picks, wishes :: ![Int], share, want :: ![Double], gap, loss :: !Double }

choose :: [Person] -> Ui -> Double -> Double -> Pull -> Choice
choose ps ui busy blur (p0, p1, p2) = Choice pk ws (part pk) (part ws) (i2d (length (filter id (zipWith (/=) pk ws))) / n) (sumOf (zipWith3 (\p a k -> at' (pU p) a 0 - at' (pU p) k 0) ps ws pk) / n)
  where
    n = i2d (length ps)
    ws = map (argMax . pU) ps
    pk = map one ps
    one p | pB p < busy = if def ui >= 0 then def ui else pR p
          | otherwise = argMax [ v + blur * e + (if j == def ui then p0 else 0) + (if j == 0 then p1 * log (size ui) else 0) - (if j == 2 then p2 * i2d (steps ui) else 0) | (j, (v, e)) <- ixs (zip (pU p) (pE p)) ]
    part a = [ i2d (length (filter (== j) a)) / n | j <- [0, 1, 2] ]

crowd :: [Person]                             -- 合成の 240 人
crowd = people 240 1

data World = World { ui :: !Ui, busy :: !Double, kind :: !Int, res, base :: !Choice, clock :: !Double, pos :: ![Double], auto :: !Bool }

start14 :: World
start14 = let c = choose crowd (pre 0) 0.3 blur0 pull0 in World (pre 0) 0.3 0 c c 0 (map i2d (picks c)) True

renew :: World -> World
renew w = w { base = choose crowd (pre 0) (busy w) blur0 pull0, res = choose crowd (ui w) (busy w) blur0 pull0 }

main :: IO ()
main = runSketch (sketch "111-14 Nudge or trick?" start14)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "nudge_or_trick" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0 = w { pos = forceD (zipWith (\a k -> a + (i2d k - a) * ease dt 0.35) (pos w) (picks (res w))) }
  where
    c = clock w0 + dt
    k = floorI (c / 6) `mod` 3
    w | not (auto w0) = w0
      | k /= kind w0 = renew w0 { clock = c, kind = k, ui = pre k }
      | otherwise = w0 { clock = c }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  ArrL -> own u { def = (def u + 4) `mod` 4 - 1 }
  ArrR -> own u { def = (def u + 2) `mod` 4 - 1 }
  ArrU -> own u { size = min 3 (tenth (size u + 0.2)) }
  ArrD -> own u { size = max 1 (tenth (size u - 0.2)) }
  Ch 'x' -> own u { steps = (steps u + 1) `mod` 5 }
  Ch 'b' -> renew w { auto = False, busy = if busy w >= 0.6 then 0 else tenth (busy w + 0.3) }
  _ | d >= 1 && d <= 3 -> renew w { auto = False, kind = d - 1, ui = pre (d - 1) }
  _ -> w
  where { u = ui w; d = digitOf k; tenth v = i2d (jsRound (v * 10)) / 10; own q = renew w { auto = False, ui = q, kind = 3 } }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env, hudTitle env "Nudge or trick?" "1 neutral   2 nudge   3 trick   LEFT RIGHT pre-marked choice   UP DOWN size of Continue   X steps   B busy people   A auto   R restart   S save"
  -- ---- 左：選ぶ画面（合成のお知らせ）
  , panelR 18 x y wd h, clipTo (x + 18, y + 6, x + wd - 18, y + 92) ([(x + wd, y + 92), (x, y + 92)] ++ take 12 (drop 12 (roundPts 18 x y wd h))) [boxA 255 (mixCol tatami panelc 0.55) x y wd 92, hills x y wd 92 1]
  , say "Monthly tea letter" (x + 20) (y + 124) ink 20 L, say "What about next month?" (x + 20) (y + 150) dimc 14 L ]
  ++ [ Pictures [ roundA 255 (mixCol c panelc (if faint then 0.78 else if on || big > 1.2 then 0 else 0.45)) 10 (x + 20) by bw bh, ringAt 255 2 (if faint then dimc else (255, 255, 255)) (x + 42) (by + bh / 2) 17
                , if on then dotA 255 (255, 255, 255) (x + 42) (by + bh / 2) 9 else Blank, say nm (x + 62) (by + bh / 2 + 6) (if faint then dimc else if on || big > 1.2 then (255, 255, 255) else ink) (min 26 (15 + 5 * (big - 1))) L ]
     | (j, ((nm, c), bh, by)) <- ixs (zip3 opts hs (scanl (\a b -> a + b + 14) (y + 176) hs)), let { on = def u == j; big = if j == 0 then d2f (size u) else 1; faint = j == 2 && steps u > 0; bw = wd - 40 - (if j == 0 then 0 else 26 * (d2f (size u) - 1)) } ]
  ++ [ say "steps before you can stop" (x + 20) (y + h - 58) ink 14 L, if steps u == 0 then say "none: stop at once" (x + 20) (y + h - 28) okc 14 L else Blank ]
  ++ [ Pictures [roundA 255 (mixCol kigi ink (0.15 + 0.1 * i2d i)) 6 sx (y + h - 48) 30 34, dotA 255 (255, 236, 190) (sx + 23) (y + h - 30) 5, say ">" (sx + 34) (y + h - 26) dimc 15 L] | i <- [0 .. steps u - 1], let sx = x + 20 + i2f i * min 48 ((wd - 40) / 5) ]
  -- ---- 中：240 人の望み → 選んだもの
  ++ [ sayFit "240 synthetic people: wishes (top), choices (bottom)" mx (y + 6) ink 14 L mw ]
  ++ [ ribbon (if a == b then 60 else 130) (optCol a) (max 1.5 (i2f n * 0.55)) (bez 24 (xa, y1) (xa, (y1 + y2) / 2) (xb, (y1 + y2) / 2) (xb, y2))
     | a <- [0, 1, 2], b <- [0, 1, 2], let n = length (filter (== (a, b)) pairs), n > 0, let { xa = mx + cw * (i2f a + 0.5) + i2f (b - 1) * cw * 0.18; xb = mx + cw * (i2f b + 0.5) + i2f (a - 1) * cw * 0.18; y1 = top + h * 0.22; y2 = bot - h * 0.3 } ]
  ++ [ dotA 255 (optCol a) (mx + cw * i2f a + 12 + i2f (q `mod` wide) * dr) (top + 26 + i2f (q `div` wide) * dr) (dr * 0.82) | (a, q) <- countUp ws ]
  ++ [ Pictures [dotA 255 (optCol a) px py (dr * 0.86), if a /= k then ringAt 255 1.4 badc px py (dr * 0.9) else Blank]
     | (a, (k, c), p) <- zip3 ws (countUp ks) (pos w), let { px = mx + cw * d2f p + 12 + i2f (c `mod` wide) * dr; py = bot - 12 - i2f (c `div` wide) * dr - 90 * abs (d2f p - i2f k) } ]
  ++ concat [ [ say (nm ++ " " ++ fmtN (v * 100) 0 ++ " %") (bx + cw / 2) (top + 14) (mixCol c (0, 0, 0) 0.2) 15 C, linePA 255 3 c [(bx + 6, bot - 26), (bx + 6, bot), (bx + cw - 6, bot), (bx + cw - 6, bot - 26)], say nm (bx + cw / 2) (bot + 24) ink 15 C
              , say (fmtN (s * 100) 0 ++ " % (" ++ (if d >= 0 then "+" else "") ++ fmtN (d * 100) 0 ++ ")") (bx + cw / 2) (bot + 48) (if abs d > 0.05 then kaki else dimc) 15 C ]
            | (j, ((nm, c), v, s)) <- ixs (zip3 opts (want r) (share r)), let { bx = mx + cw * i2f j; d = s - v } ]
  ++ [ sayFit "colour of a dot = real wish;  red ring = chose something else" mx (bot + 72) dimc 14 L mw
  -- ---- 右：ずれ
     , say (at' preNames (kind w) "") rx (y + 8) kaki 19 L, sayFit "gap from the wish" rx q ink 15 L (rw - 84), say (fmtN (gap r * 100) 0 ++ " %") (rx + rw) (q + 4) (side badc okc ink) 28 R
     , hbar rx (q + 16) rw 13 (gap r) (side badc tatami kigi), seg 255 2 ink (rx + rw * d2f (gap (base w))) (q + 11) (rx + rw * d2f (gap (base w))) (q + 34), say ("neutral screen " ++ fmtN (gap (base w) * 100) 0 ++ " %") rx (q + 52) dimc 14 L
     , roundA 46 (side badc tatami kigi) 10 rx (q + 68) rw 50, sayFit (side "Trick: away from wishes" "Nudge: closer to wishes" "Same as neutral") (rx + rw / 2) (q + 99) (side badc okc ink) 16 C (rw - 16)
     , sayFit "what the maker gains (Continue)" rx (q + 150) ink 14 L rw, hbar rx (q + 160) rw 11 (at' (share r) 0 0) tatami, say (fmtN (at' (share r) 0 0 * 100) 0 ++ " %") (rx + rw) (q + 192) ink 15 R
     , sayFit ("mean loss of wish " ++ fmtN (loss r) 2) rx (q + 192) dimc 14 L (rw - 54), say ("busy people " ++ fmtN (busy w * 100) 0 ++ " % (B)") rx (q + 220) ink 14 L ]
  ++ [ sayBox "The same pre-marked choice is a nudge when it follows people's wishes, and a trick when it only follows the maker's gain. Someone always wishes otherwise, so changing it must be easy and explained." rx (q + 252) rw dimc | q + 330 < envH env - 30 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 104, envW env * 0.27, envH env - 156)
    u = ui w
    r = res w
    hs0 = [44 + 26 * (d2f (size u) - 1), 44, 44]
    hs = map (* min 1 ((h - 176 - 84 - 28) / foldl' (+) 0 hs0)) hs0
    mx = x + wd + 40
    mw = envW env * 0.36
    top = y + 34
    bot = y + h - 74
    cw = mw / 3
    dr = min 9.5 (cw / 13)
    wide = max 1 (floorI (f2d ((cw - 16) / dr)))
    (ks, ws) = (picks r, wishes r)
    pairs = zip ws ks
    rx = mx + mw + 34
    rw = envW env - rx - 36
    q = y + 48
    diff = gap r - gap (base w)
    side :: a -> a -> a -> a
    side a b c = if diff > 0.02 then a else if diff < -0.02 then b else c

countUp :: [Int] -> [(Int, Int)]              -- それぞれが、同じ種類の中で何番目か
countUp = go (0, 0, 0)
  where
    go _ [] = []
    go (a, b, c) (k : ks) = case k of { 0 -> (0, a) : go (a + 1, b, c) ks; 1 -> (1, b) : go (a, b + 1, c) ks; _ -> (k, c) : go (a, b, c + 1) ks }

ribbon :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 太い帯（重なりのないように、となりどうしの角を共有する）
ribbon a c wt ps = Color (colA a c) (Pictures (zipWith (\(l1, r1) (l2, r2) -> Polygon [l1, l2, r2, r1]) es (drop 1 es)))
  where
    es = [ flat p | p <- take 1 ps ] ++ zipWith3 edge ps (drop 1 ps) (drop 2 ps) ++ [ flat p | p <- take 1 (reverse ps) ]
    flat (x, y) = ((x - wt / 2, y), (x + wt / 2, y))         -- 両はしは水平に切る
    edge (x0, y0) (x1, y1) (x2, y2) = let { (dx, dy) = (x2 - x0, y2 - y0); l = max 1e-4 (sqrt (dx * dx + dy * dy)); (nx, ny) = (-dy / l * wt / 2, dx / l * wt / 2) } in ((x1 + nx, y1 + ny), (x1 - nx, y1 - ny))

-- ---------- やってみよう ----------
-- 1. 中立の画面から、1 つだけ変えて、ずれをいちばん大きくするのは、印・大きさ・手間のどれ？
-- 2. B でいそがしい人を 0 % にすると、2 の「後押し」はまだ役に立つ？
-- 3. ★ wish0 を [0.7, 0.1, 0] にすると、3 の画面の「ずれ」はどうなる？ それなら、手間が 4 つあってもよい？
-- 4. ふだん使う画面で「やめにくい」と思ったものを思い出そう。どこを直せば、後押しの側になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("選ばれた割合も、望みの割合も、足すと 1", all (\r -> near (sumOf (share r)) 1 1e-9 && near (sumOf (want r)) 1 1e-9) [n0, nudge, trick])
  , ("迷いも、いそがしい人も、印もなければ、ずれは 0（全員が望みどおり）", let c = choose ps (pre 0) 0 0 pull0 in gap c == 0 && loss c == 0)
  , ("印の効き方を 0 にすると、印は何も変えない（考えて選ぶ人）", picks (choose ps (Ui 0 1 0) 0 blur0 (0, 1, 0.7)) == picks (choose ps (pre 0) 0 blur0 pull0))
  , ("印をつけると、そのものを選ぶ割合が 15 % 以上増える（3 つとも）", and [ at' (share (std (Ui j 1 0))) j 0 - at' (share n0) j 0 > 0.15 | j <- [0, 1, 2] ])
  , ("わな：ずれは中立より 15 % 以上増える。後押し：中立より減る（この模型）", gap trick > gap n0 + 0.15 && gap nudge < gap n0 - 0.02)
  , ("手間が増えるほど、やめる人は減り、ずれは増える", and (zipWith (\a b -> at' (share b) 2 1 < at' (share a) 2 0 && gap b > gap a) g (drop 1 g)))
  , ("損の平均は 0 以上。同じ種なら同じ 240 人", all ((> 0) . loss) [n0, nudge, trick] && people 9 3 == people 9 3 && people 9 3 /= people 9 4) ]
  where
    ps = people 4000 7
    std u = choose ps u 0.3 blur0 pull0
    (n0, nudge, trick) = (std (pre 0), std (pre 1), std (pre 2))
    g = [ std (Ui (-1) 1 s) | s <- [0 .. 4] ]

-- ==================================================
-- ここから下は「心地よさの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（縁側の午後：日に焼けた木、畳のみどり、藍の日かげ、柿の実）
type RGB = (Float, Float, Float)

yuka, ink, tatami, kigi, aiiro, kaki, kuwa, okc, badc, dimc, panelc, linec :: RGB
yuka = (241, 231, 211)                        -- 背景（日に焼けた木）
ink = (40, 46, 70)                            -- 文字（濃い藍）
tatami = (116, 142, 78)
kigi = (188, 146, 96)
aiiro = (62, 86, 138)
kaki = (214, 102, 46)
kuwa = (146, 98, 120)
okc = (52, 116, 74)
badc = (190, 38, 38)
dimc = (110, 100, 92)
panelc = (252, 247, 236)
linec = (214, 199, 170)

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

-- 縁側の床板と、斜めに入る日ざし（ふつうの大きさのときは 1 回だけ作って使いまわす）
yukaBg :: Env -> Picture
yukaBg env = if envW env == 1280 && envH env == 800 then bg1280 else floorBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = floorBg 1280 800

floorBg :: Float -> Float -> Picture
floorBg w h = Pictures (gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ Color (colA 33 (170, 134, 88)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 62) 46) ])
  where over t c = mixCol yuka c t
        c0 = over 0.95 (255, 248, 226)
        c1 = over 0.3 (244, 230, 200)
        c2 = over 0.55 (206, 182, 142)
        tone t = if t < 0.55 then mixCol c0 c1 (t / 0.55) else mixCol c1 c2 ((t - 0.55) / 0.45)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kaki 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then kaki else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1 linec 16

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
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：生きもの・庭
-- まるい生きもの。(x, y) = 足もと、s = 体の高さ。look 目の向き、blink まばたき 0〜1、sq つぶれ、open 口、arm 左右の手の上がり
data Pose = Pose { look :: (Double, Double), blink, sq, open :: Double, arm :: (Double, Double) }

calm :: Pose
calm = Pose (0, 0) 0 0 0 (0, 0)

critter :: Float -> Float -> Float -> RGB -> Pose -> Picture
critter x y s c o = Pictures (
  [ ell 36 (60, 50, 60) x (y + s * 0.02) (w * 1.15) (s * 0.13)
  , ell 255 dk (x - w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1), ell 255 dk (x + w * 0.24) (y - s * 0.02) (w * 0.26) (s * 0.1) ]
  ++ [ capSeg 255 (s * 0.1) (mixCol c ink 0.18) (x + d * w * 0.42) (y - h * 0.42) (x + d * w * (0.6 - 0.05 * u)) (y - h * (0.3 + 0.42 * u)) | (d, a) <- [(-1, fst (arm o)), (1, snd (arm o))], let u = d2f (clampv a (-1) 1.2) ]
  ++ [ Color (col (mixCol lt c t)) (Polygon [ (x + px * w, y + py * h) | (px, py) <- ps ]) | (t, ps) <- bodyBands ]
  ++ [ ell 120 (255, 250, 238) x (y - h * 0.24) (w * 0.56) (h * 0.36), eye (-0.16), eye 0.16 ]
  ++ (if b > 0.5 then [ ell 255 (255, 255, 255) (ex + q * w) (ey - s * 0.02) (s * 0.024) (s * 0.024) | q <- [-0.15, 0.17] ] else [])
  ++ [ if m > 0.05 then ell 255 (mixCol kaki ink 0.35) ex (ey + s * 0.13) (s * (0.06 + 0.04 * m)) (s * 0.09 * m)
       else seg 255 (max 1.3 (s * 0.014)) ink (ex - s * 0.022) (ey + s * 0.125) (ex + s * 0.022) (ey + s * 0.125) ])
  where
    q0 = d2f (sq o)
    w = s * 0.86 * (1 + q0 * 0.5)
    h = s * (1 - q0)
    dk = mixCol c ink 0.45
    lt = mixCol c (255, 250, 236) 0.45
    lx = d2f (clampv (fst (look o)) (-1) 1)
    ly = d2f (clampv (snd (look o)) (-1) 1)
    ex = x + lx * w * 0.09
    ey = y - h * (0.66 - ly * 0.05)
    b = 1 - d2f (clampv (blink o) 0 0.92)
    m = d2f (clampv (open o) 0 1)
    eye q = ell 255 ink (ex + q * w) ey (s * 0.075) (s * 0.095 * b)

bodyBands :: [(Double, [(Float, Float)])]     -- 体の形（幅 1、高さ 1）を、ななめの色の帯に切ったもの（1 回だけ作る）
bodyBands = [ (clampv (f2d (t + 0.5 / n)) 0 1, q) | k <- [-2 .. 14 :: Int], let { t = i2f k / n; q = cutBy (\p -> t + 1.1 / n - tOf p) (cutBy (\p -> tOf p - t) body) }, length q > 2 ]
  where
    n = 12 :: Float
    tOf (x, y) = ((0.86 * x + 0.258) * 0.516 + y + 1) / 1.266
    body = init (bez 10 (-0.5, -0.28) (-0.52, -0.82) (-0.3, -1) (0, -1)) ++ init (bez 10 (0, -1) (0.3, -1) (0.52, -0.82) (0.5, -0.28)) ++ init (bez 10 (0.5, -0.28) (0.46, 0.03) (-0.46, 0.03) (-0.5, -0.28))

blinkAt :: Double -> Double -> Double         -- 周期 p 秒で、一瞬だけまばたき
blinkAt t p = if fmod t p < 0.12 then 1 else 0

hills :: Float -> Float -> Float -> Float -> Double -> Picture     -- 庭のむこうの山と木（lit = 明るさ 0〜1）
hills x y w h lit = Pictures (gradBox x y w h (k (188, 214, 220)) (k (246, 232, 200)) :
  [ under (k c) (y + h) [ (x + w * u, y + h * d2f (0.52 + q * 0.15 - 0.1 * sin (v * (5 + 3 * q) + q * 2.1) - 0.04 * sin (v * 17 + q))) | i <- [0 .. 40 :: Int], let { u = i2f i / 40; v = f2d u } ]
  | (q, c) <- [(0, (150, 178, 168)), (1, (126, 156, 112)), (2, (98, 128, 74))] ])
  where k c = mixCol (44, 52, 86) c lit
-- ---- 直線や曲線のあてはめ（最小二乗法）
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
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
