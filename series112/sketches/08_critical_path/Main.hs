-- ============================================
-- 08 重なる動作 ─ 見る・わかる・手を動かす・機械の返事は、並んで進む。紙の番号を 3 つ読んで、打ちこむ仕事を図にする。
-- 全体の時間は、矢印をたどるいちばん長い道（最長経路）の長さ。その道の上にない動作を短くしても、全体は 1 秒も縮まない。
-- 道の外の動作には「ゆとり」がある。ゆとりより長くのびた時だけ、全体が遅れる。
-- 手順と秒数は、この教材で決めた模型（15 個の動作、合成の利用者）。
-- ← → 動作を選ぶ（クリックでも）　↑↓ 長さ　1〜3 例　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Act = Act { nameA :: String, laneA :: !Int, secA :: !Double, after :: [Int] }

acts :: V.Vector Act                          -- ★ 名前、担当（目・頭・手・機械）、秒、先に終わっているべき動作
acts = V.fromList
  [ Act "reach" 2 0.42 [], Act "see 1" 0 0.3 [], Act "grasp 1" 1 0.18 [1], Act "type 1" 2 0.55 [0, 2], Act "show 1" 3 0.25 [3]
  , Act "see 2" 0 0.3 [1, 2], Act "grasp 2" 1 0.18 [5], Act "type 2" 2 0.55 [3, 6], Act "show 2" 3 0.25 [4, 7]
  , Act "see 3" 0 0.3 [6], Act "grasp 3" 1 0.18 [9], Act "type 3" 2 0.55 [7, 10], Act "show 3" 3 0.25 [8, 11]
  , Act "check" 0 0.35 [9, 12], Act "OK" 2 0.25 [11, 13] ]

numA :: Int
numA = V.length acts

type Secs = U.Vector Double                   -- 動作ごとの秒数

caseSecs :: Int -> Secs                       -- 例：もとの手順、読むのを半分に、打つのを 1/4 に
caseSecs k = first U.// at' [[], [(1, 0.15), (5, 0.15), (9, 0.15)], [(3, 0.12), (7, 0.12), (11, 0.12)]] k []

first :: Secs
first = U.generate numA (secA . (acts V.!))

data Plan = Plan { sP, eP, slack :: !Secs, tP :: !Double }    -- 早い開始、早い終わり、ゆとり、全体の時間

solve :: Secs -> Plan                         -- 早い開始と終わりを前から、遅くてよい終わりを後ろから求める
solve d = Plan (U.zipWith (-) e d) e (U.zipWith (-) late e) t
  where
    e = foldl' (\v i -> U.snoc v (foldl' max 0 [ v U.! p | p <- after (acts V.! i) ] + d U.! i)) U.empty [0 .. numA - 1]
    t = U.maximum e
    late = foldl' (\v i -> U.accum min v [ (p, v U.! i - d U.! i) | p <- after (acts V.! i) ]) (U.replicate numA t) [numA - 1, numA - 2 .. 0]

crit :: Plan -> Int -> Bool                   -- いちばん長い道の上にあるか
crit p i = slack p U.! i < 1e-9

longest :: Secs -> (Double, Int)              -- 総当たり：全部の道をたどる → (いちばん長い道の長さ, 道の数)
longest d = foldl' (\(!b, !c) v -> (max b v, c + 1)) (0, 0) [ t | (i, a) <- ixs (V.toList acts), null (after a), t <- go i 0 ]
  where
    go i t0 = let t = t0 + d U.! i in case next i of { [] -> [t]; js -> concatMap (`go` t) js }
    next i = [ j | (j, a) <- ixs (V.toList acts), i `elem` after a ]

data World = World { dur :: !Secs, sel, caseN :: !Int, clock :: !Double, pln :: !Plan, auto :: !Bool }

start08 :: World
start08 = useCase 0 (World first 5 0 0 (solve first) True)

baseT :: Double
baseT = tP (solve first)

useCase :: Int -> World -> World
useCase k w = w { caseN = k, dur = d, pln = solve d, clock = 0 } where d = caseSecs k

main :: IO ()
main = runSketch (sketch "112-08 Overlapping actions" start08)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "critical_path" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | clock w <= tP (pln w) + 0.5 = w
  | auto w = let k = (caseN w + 1) `mod` 3 in useCase k w { sel = if k == 2 then 3 else 5 }
  | otherwise = w { clock = 0 }
  where w = w0 { clock = clock w0 + dt / 2 }

-- 図の置き場所：左上、幅、高さ、時間 → 横の位置、段の高さ、時間めもりの端
data Chart = Chart { bX, bY, bW, bH, laneH, x0C, wC :: !Float, topT :: !Double }

chartOf :: Env -> World -> Chart
chartOf env w = Chart 40 y (envW env - 80) h ((h - 34) / 4) 124 (envW env - 80 - 104) (max 2.6 (max baseT (tP (pln w))) * 1.06)
  where { y = 92 + envH env * 0.36 + 20; h = envH env - y - 40 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { b = chartOf env w; ln = floorI (f2d ((my - bY b - 8) / laneH b)); t = f2d ((mx - x0C b) / wC b) * topT b }
      in case [ i | (i, a) <- ixs (V.toList acts), laneA a == ln, t >= sP (pln w) U.! i, t <= eP (pln w) U.! i ] of { [] -> w; is -> w { sel = foldl' (\_ i -> i) 0 is, auto = False } }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start08
      ArrL -> hand w { sel = (sel w + numA - 1) `mod` numA }
      ArrR -> hand w { sel = (sel w + 1) `mod` numA }
      ArrU -> hand (stretch 0.05)
      ArrD -> hand (stretch (-0.05))
      _ | n >= 1 && n <= 3 -> hand (useCase (n - 1) w)
      _ -> w
  where
    hand v = v { auto = False }
    n = digitOf k
    stretch q = let d = dur w U.// [(sel w, clampv (toFixed 2 (dur w U.! sel w + q)) 0.05 1.5)] in w { dur = d, pln = solve d }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Overlapping actions" "LEFT RIGHT or click choose an action   UP DOWN its length   1-3 examples   A auto   R restart   S save"
  , desk w 40 92 sw (envH env * 0.36), side w (40 + sw + 24) 92 (envW env - sw - 104) (envH env * 0.36), chart env w, autoBadge env (auto w), drawSelfTest env ]
  where sw = envW env * 0.62

chart :: Env -> World -> Picture
chart env w = Pictures (
  [ panelBox (bX b) (bY b) (bW b) (bH b) ]
  ++ [ Pictures [say s (bX b + 14) (bY b + 12 + (i2f k + 0.6) * laneH b) ink 15 L, if k > 0 then seg 255 1 linec (bX b + 10) (bY b + 8 + i2f k * laneH b) (bX b + bW b - 10) (bY b + 8 + i2f k * laneH b) else Blank] | (k, s) <- ixs ["eyes", "mind", "hand", "machine"] ]
  ++ [ Pictures [seg 255 1 linec (px t) (bY b + 8) (px t) (bY b + 8 + 4 * laneH b), say (fmtN t 1) (px t) (bY b + bH b - 8) dimc 14 C] | t <- takeWhile (<= topT b) (iterate (+ 0.5) 0) ]
  ++ [ arrowTo (px (eP p U.! q) - 3) (mid q) (px (sP p U.! i) + 2) (mid i + (if mid q < mid i then -laneH b * 0.26 else if mid q > mid i then laneH b * 0.26 else 0)) (if on then shu else (178, 190, 196)) (if on then 3 else 1.4) 9
     | (i, a) <- ixs (V.toList acts), q <- after a, let on = crit p i && crit p q && near (eP p U.! q) (sP p U.! i) 1e-9, on || laneA (acts V.! q) /= laneA a ]
  ++ [ Pictures [ if on then Blank else roundA 90 mizu 3 (xa + wa) (ya + ha * 0.3) (d2f (slack p U.! i / topT b) * wC b) (ha * 0.4)
                , roundA (if run then 255 else 190) (if on then shu else aoi) 5 xa ya (max 3 wa) ha, frameR (if i == sel w then 3 else 1) (if i == sel w then ink else shiro) 5 xa ya (max 3 wa) ha
                , if wa > 42 then sayFit (nameA a) (xa + wa / 2) (ya + ha * 0.5 + 5) shiro 14 C (wa - 8) else if wa > 15 then say (drop (length (nameA a) - 1) (nameA a)) (xa + wa / 2) (ya + ha * 0.5 + 5) shiro 14 C else Blank ]
     | (i, a) <- ixs (V.toList acts), let { xa = px (sP p U.! i); wa = px (eP p U.! i) - xa; on = crit p i; ya = bY b + 8 + (i2f (laneA a) + 0.24) * laneH b; ha = laneH b * 0.52; run = clock w >= sP p U.! i && clock w < eP p U.! i } ]
  ++ [ let t = px (min (clock w) (tP p)) in seg 255 2 ink t (bY b + 4) t (bY b + 8 + 4 * laneH b) ])
  where
    b = chartOf env w
    p = pln w
    px t = x0C b + d2f (t / topT b) * wC b
    mid i = bY b + 8 + (i2f (laneA (acts V.! i)) + 0.5) * laneH b

desk :: World -> Float -> Float -> Float -> Float -> Picture     -- 上：いま何が起きているかの絵
desk w x y wd h = Pictures (
  [ panelBox x y wd h, rectSF 1.5 ink (255, 252, 240) 4 slipX (y + h * 0.18) (wd * 0.2) (h * 0.7), say "slip" (slipX + 12) (y + h * 0.18 + 20) dimc 14 L ]
  ++ [ Pictures [ if a then roundA 255 (253, 226, 216) 5 (slipX + 8) (yy - 20) (wd * 0.2 - 16) 28 else Blank, say s (slipX + wd * 0.1) yy (if a then shu else ink) 20 C, if a then dashPath 5 5 2 shu [(ex - 24, ey), (slipX + wd * 0.19, yy - 6)] else Blank ]
     | (i, (s, k)) <- ixs (zip nums [1, 5, 9]), let { a = on k; yy = y + h * 0.42 + i2f i * h * 0.17 } ]
  ++ [ ell 255 ink ex (ey + 6) 78 84, ell 255 panelc ex (ey + 6) 74.5 80.5, ell 255 ink (ex - 13 + look) ey 9 11, ell 255 ink (ex + 13 + look) ey 9 11 ]
  ++ [ Pictures [roundA 225 ink 13 (ex - 34) (y + 6) 68 27, say s ex (y + 25) shiro 14 C] | (s, k) <- take 1 [ q | q@(_, k') <- zip nums [2, 6, 10], on k' ], k >= 0 ]
  ++ [ rectSF 1.8 ink (236, 246, 248) 8 scrX (y + h * 0.14) (wd * 0.27) (h * 0.5) ]
  ++ [ say s (scrX + wd * 0.135) (y + h * 0.29 + i2f k * h * 0.13) (if on i then shu else ink) 18 C | (k, (s, i)) <- ixs (zip nums [4, 8, 12]), on i || past i ]
  ++ [ dashPath 5 5 2 shu [(ex + 24, ey), (scrX, y + h * 0.35)] | on 13 ] ++ [ say "done" (scrX + wd * 0.135) (y + h * 0.72) okc 15 C | past 14 ]
  ++ [ btn (kx + i2f (i `mod` 3) * kw) (ky + i2f (i `div` 3) * h * 0.115) (kw - 4) (h * 0.1) (show (i + 1)) linec (key == Just (i + 1)) 14 | i <- [0 .. 8] ]
  ++ [ btn (kx + 3 * kw + 6) ky (kw * 1.3) (h * 0.33) "OK" aoi (on 14) 14, ell 170 kin hx (y + h * 0.93) 54 24, say "hand" hx (y + h * 0.93 + 5) ink 14 C, say "2 times slower" (x + wd - 14) (y + h - 10) dimc 14 R ])
  where
    t = clock w
    p = pln w
    on i = t >= sP p U.! i && t < eP p U.! i
    past i = t >= eP p U.! i
    nums = ["4 1 7", "9 6 2", "3 8 5"]
    (ex, ey, slipX, scrX) = (x + wd * 0.47, y + h * 0.24, x + wd * 0.07, x + wd * 0.66)
    look = if on 13 then 4 else -4
    (kx, ky, kw) = (x + wd * 0.38, y + h * 0.6, wd * 0.055)
    key = listToMaybe [ at' (map read (words s)) (min 2 (floorI ((t - sP p U.! i) / max 1e-6 (dur w U.! i) * 3))) 0 | (s, i) <- zip nums [3, 7, 11], on i ] :: Maybe Int
    reach = d2f (minJerk (t / max 1e-6 (dur w U.! 0)))
    hx = x + wd * 0.6 + (kx + 1.5 * kw - x - wd * 0.6) * reach + (if on 14 || past 14 then 2.2 * kw else 0) + (if any on [3, 7, 11] then 12 * d2f (sin (t * 40)) else 0)

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say ("total " ++ fmtN (tP p) 2 ++ " s") bx (y + 32) shu 20 L, say ("(at first " ++ fmtN baseT 2 ++ ")") (x + wd - 18) (y + 32) dimc 14 R
  , sayFit ("one after another: " ++ fmtN total 2 ++ " s; overlap saves " ++ fmtN (total - tP p) 2) bx (y + 56) dimc 14 L (wd - 36)
  , say ("chosen: " ++ nameA (acts V.! i) ++ "   " ++ fmtN (dur w U.! i) 2 ++ " s") bx (y + 92) ink 16 L
  , say (if crit p i then "on the longest path (slack 0)" else "slack " ++ fmtN (slack p U.! i) 2 ++ " s") bx (y + 116) (if crit p i then shu else aoi) 15 L
  , sayFit (if gain < 0.005 then "halve it: the total does not change" else "halve it: the total shrinks by " ++ fmtN gain 2 ++ " s") bx (y + 142) ink 15 L (wd - 36) ]
  ++ [ Pictures [roundA a c 3 (bx + q) (y + 160) 14 14, say s (bx + q + 20) (y + 173) ink 14 L] | (q, c, a, s) <- [(0, shu, 255, "longest path"), (150, aoi, 255, "others"), (240, mizu, 150, "slack")] ]
  ++ [ sayBox (at' ["Reading and grasping fit inside the typing. Only the red path is worth speeding up.", "All three readings were halved, but only the first one shortened the total.", "With fast typing the red path moved to seeing and grasping. Fix those next."] (caseN w) "") bx (y + 206) (wd - 36) dimc ])
  where { bx = x + 18; i = sel w; p = pln w; total = U.sum (dur w); gain = tP p - tP (solve (dur w U.// [(i, dur w U.! i / 2)])); _ = h }

-- ---------- やってみよう ----------
-- 1. 青い動作を選んで ↓ を押そう。全体は変わる？
-- 2. 同じ動作を ↑ でのばしていくと、どこで赤くなる？ ゆとりの数字とくらべよう。
-- 3. 「打つ」（type）だけを速くしつづけると、どこから効かなくなる？
-- 4. ★ acts の "see 2" を「type 1 が終わってから」（[3]）に変えると、全体は何秒のびる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全体の時間 = 総当たりで見つけた最長経路（でたらめな秒数 40 通り）", and [ near (tP (solve q)) (fst (longest q)) 1e-9 | q <- randoms ] && snd (longest first) > 5)
  , ("全体は、いちばん長い動作より長く、全部の合計より短い", and [ tP (solve q) <= U.sum q + 1e-9 && tP (solve q) >= U.maximum q | q <- randoms ])
  , ("道の外の動作は、どれだけ短くしても全体は変わらない", length off >= 5 && and [ near (with i 0) (tP p) 1e-9 | i <- off ])
  , ("道の外の動作は、ゆとりまでのばしても変わらず、こえたぶんだけ全体がのびる", and [ near (with i (first U.! i + slack p U.! i)) (tP p) 1e-9 && near (with i (first U.! i + slack p U.! i + 0.2)) (tP p + 0.2) 1e-9 | i <- off ])
  , ("道の上の動作を短くした得は、短くした量まで。別の道が長くなると、そこで止まる", and [ g > 0 && g <= first U.! i / 2 + 1e-9 | i <- on, let g = tP p - with i (first U.! i / 2) ] && tP p - with 3 0 < first U.! 3 - 0.01)
  , ("同じ目・頭・手が、同時に 2 つのことをしていない", and [ sP p U.! i >= eP p U.! j - 1e-9 || sP p U.! j >= eP p U.! i - 1e-9 | i <- [0 .. numA - 1], j <- [0 .. i - 1], laneA (acts V.! i) == laneA (acts V.! j) ])
  , ("打つのを速くすると、「見る ②」が新しく道の上に乗る", not (crit p 5) && crit (solve (caseSecs 2)) 5) ]
  where
    randoms = withSeed 1208 (replicateR 40 (fmap (U.fromList . map (+ 0.05)) (replicateR numA rnd)))
    p = solve first
    off = [ i | i <- [0 .. numA - 1], not (crit p i) ]
    on = [ i | i <- [0 .. numA - 1], crit p i ]
    with i v = tP (solve (first U.// [(i, v)]))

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

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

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

-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

dashPath :: Float -> Float -> Float -> RGB -> [(Float, Float)] -> Picture    -- 点線の折れ線（on だけ描いて off だけあける）
dashPath on off wt c = Pictures . go True on
  where
    go pen left ((x1, y1) : (x2, y2) : r)
      | l <= left = [ s | pen, l > 0, let s = seg 255 wt c x1 y1 x2 y2 ] ++ go pen (left - l) ((x2, y2) : r)
      | otherwise = let { t = left / l; p@(mx, my) = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t) } in [ seg 255 wt c x1 y1 mx my | pen ] ++ go (not pen) (if pen then off else on) (p : (x2, y2) : r)
      where l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
    go _ _ _ = []

btn :: Float -> Float -> Float -> Float -> String -> RGB -> Bool -> Float -> Picture   -- ボタン。on = 朱でぬる
btn x y w h s c on sz = Pictures [ rectSF (if on then 2.4 else 1.6) (if on then shu else c) (if on then (253, 226, 216) else panelc) (min 8 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + sz * 0.42) (if on then shu else ink) sz C (max 10 (w - 8)) ]

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture        -- 矢印（太さ sw、頭の大きさ s）
arrowTo x1 y1 x2 y2 c sw s
  | d < 1e-6 = Blank
  | otherwise = Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), Color (col c) (Polygon [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)]) ]
  where { d = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / d; uy = (y2 - y1) / d }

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
