-- ============================================
-- 05 順番の偏りを消す ─ いくつかの案を、同じ人に順番にためしてもらう。疲れや慣れ（何番目か）と、持ち越し（1 つ前に何を使ったか）が結果にまざる。
-- ラテン方格：どの案も、どの順番の位置にも 1 回ずつ。これで「何番目か」の影響は消える。つり合い型（ウィリアムズ型）は、どの案の直後に来る回数も等しい。
-- でも、案は自分自身の次には来ないので、持ち越しは少しだけ残る（差に (自分の持ち越し − 相手の持ち越し) ÷ n）。最後の案をもう一度やると、ぴったり消える。
-- 1〜4 順番の作り方　← → 案の数　↑↓ 持ち越しの大きさ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

plans :: [String]
plans = ["same order for all", "shift by one", "balanced", "balanced + repeat the last"]

cols :: [RGB]
cols = [aoi, aka, yuka, kara, sumi, (60, 146, 170)]

colOf :: Int -> RGB
colOf i = at' cols i ink

name :: Int -> String
name i = take 1 (drop i "ABCDEF")

-- ---- 順番の表（行 = 参加者、列 = 何番目、中身 = 案の番号）
planOf :: Int -> Int -> [[Int]]
planOf kind n = case kind of
  0 -> replicate n [0 .. n - 1]
  1 -> [ [ (r + c) `mod` n | c <- [0 .. n - 1] ] | r <- [0 .. n - 1] ]
  2 -> sq
  _ -> [ r ++ take 1 (reverse r) | r <- sq ]
  where
    first = [ if i == 0 then 0 else if odd i then (i + 1) `div` 2 else n - i `div` 2 | i <- [0 .. n - 1] ]   -- 1 行目は 0, 1, n − 1, 2, n − 2, …
    sq0 = [ [ (v + r) `mod` n | v <- first ] | r <- [0 .. n - 1] ]
    sq = if odd n then sq0 ++ map reverse sq0 else sq0          -- 奇数なら、逆向きの表も合わせる

truth, carry0 :: Int -> [Double]
truth n = take n [40, 43, 38, 41, 44, 39]     -- 本当の秒数（合成）
carry0 n = [ if i == n - 1 then 1 else if i == 0 then -0.25 else 0 | i <- [0 .. n - 1] ]

carry :: Int -> Double -> [Double]            -- 次に残すもの：最後の案は重くて疲れ、案 A は少し慣れる（★ この数）
carry n h = map (* h) (carry0 n)

period :: Int -> Double                       -- 何番目かの影響（慣れて、あとで疲れる）
period c = let v = i2d c in -1.5 * v + 0.2 * v * v

-- 1 回の秒数（ゆれなしの模型）の表：（案, 直前の案, 何番目, 秒）
cells :: [[Int]] -> [Double] -> [Double] -> [[(Int, Maybe Int, Int, Double)]]
cells tab tau lam = [ [ (t, p, c, at' tau t 0 + period c + maybe 0 (\q -> at' lam q 0) p) | (c, (t, p)) <- ixs (zip r (Nothing : map Just r)) ] | r <- tab ]

meansOf :: [[Int]] -> [Double] -> [Double] -> [Double]
meansOf tab tau lam = [ meanOf [ v | r <- cells tab tau lam, (t, _, _, v) <- r, t == i ] | i <- [0 .. length tau - 1] ]

centered :: [Double] -> [Double]              -- 案どうしの差だけを見る
centered a = let m = meanOf a in map (subtract m) a

pairsOf :: [[Int]] -> Int -> [[Int]]          -- [前][次] = 続いた回数
pairsOf tab n = [ [ length [ () | r <- tab, (p, q) <- zip r (drop 1 r), p == a, q == b ] | b <- [0 .. n - 1] ] | a <- [0 .. n - 1] ]

-- 持ち越しも未知数に入れて、最小 2 乗で案の差を求める（つり合い型なら、答えがただ 1 つに決まる）
untangle :: [[Int]] -> [Double] -> [Double] -> [Double]
untangle tab tau lam = centered (0 : take (n - 1) (drop 1 (solveLin a b)))
  where
    n = length tau
    p = maximum (1 : map length tab)
    k = 1 + (n - 1) + (p - 1) + (n - 1)
    rows = [ ([ if j == 0 || (t > 0 && j == t) || (c > 0 && j == n - 1 + c) || maybe False (\q -> q > 0 && j == n + p - 2 + q) pr then 1 else 0 | j <- [0 .. k - 1] ], y) | r <- cells tab tau lam, (t, pr, c, y) <- r ]
    a = [ [ sumOf [ at' x i 0 * at' x j 0 | (x, _) <- rows ] | j <- [0 .. k - 1] ] | i <- [0 .. k - 1] ]
    b = [ sumOf [ at' x i 0 * y | (x, y) <- rows ] | i <- [0 .. k - 1] ]

data World = World { plan, many :: !Int, heavy, clock, sweep :: !Double, auto :: !Bool }

start05 :: World
start05 = World 0 4 8 0 0 True

main :: IO ()
main = runSketch (sketch "116-05 Removing the bias of order" start05)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "latin-square" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w1 { sweep = fmod (sweep w1 + dt * 1.1) (i2d (cols' w1) + 1.5) }
  where
    w1 | auto w0 = let { c = clock w0 + dt; r = floorI (c / 4.2) } in w0 { clock = c, plan = r `mod` 4, many = 4 + (r `div` 4) `mod` 2 }
       | otherwise = w0
    cols' w = many w + (if plan w == 3 then 1 else 0)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> m { plan = c }) (chipHit plans 32 80 p)
  | digitOf k >= 1 && digitOf k <= 4 = m { plan = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start05
      ArrR -> m { many = clampI (many w + 1) 3 6 }
      ArrL -> m { many = clampI (many w - 1) 3 6 }
      ArrU -> m { heavy = clampv (heavy w + 2) 0 12 }
      ArrD -> m { heavy = clampv (heavy w - 2) 0 12 }
      _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Removing the bias of order" "1-4 how to make the order   LEFT RIGHT number of designs   UP DOWN size of carry-over   A auto   R restart   S save"
  , drawChips plans (plan w) 32 80
  , sheet 32 y bw h "Table of orders (1 row = 1 person, tried from left to right)" ]
  ++ [ sayFit (if c < n then "no. " ++ show (c + 1) else "again") (x0 + cw * (i2f c + 0.5)) (y0 - 10) (if floorI (sweep w) == c then aka else dimc) 14 C (cw - 4) | c <- [0 .. np - 1] ]
  ++ concat [ personPic (x0 - 28) (y0 + ch * (i2f i + 0.5) + min 16 (ch * 0.36)) (min 36 (ch * 0.75)) sumi : map (card i) r | (i, r) <- ixs (cells tab tau lam) ]
  ++ [ sayFit "stain on the left of a card = carry-over from the design before (darker = larger)" 48 (y + h - 16) dimc 14 L (bw - 32)
  -- ---- 右上：直前に来た回数
  , sheet sx y sw th "Design before -> design next: how many times" ]
  ++ concat [ [say (name a) (qx - 14) (qy + q0 * (i2f a + 0.66)) (colOf a) 15 C, say (name a) (qx + q0 * (i2f a + 0.5)) (qy - 6) (colOf a) 15 C]
              ++ [ Pictures [roundA 255 (mixCol panelc yuka (if v > 0 then 0.25 + 0.75 * min 1 (i2d v / i2d top) else 0.05)) 4 (qx + i2f b * q0 + 1) (qy + i2f a * q0 + 1) (q0 - 2) (q0 - 2), say (show v) (qx + q0 * (i2f b + 0.5)) (qy + q0 * (i2f a + 0.66)) (if v > 0 then panelc else dimc) 14 C] | (b, v) <- ixs r ]
            | (a, r) <- ixs pr ]
  ++ [ say "row = before, column = next" qx (qy + q0 * i2f n + 20) dimc 14 L ]
  ++ [ Pictures [ if ok then ringAt 255 2 okc (tx + 6) (b - 5) 11 else Pictures [seg 255 2 aka (tx + 1) (b - 10) (tx + 11) b, seg 255 2 aka (tx + 11) (b - 10) (tx + 1) b], sayBox s (tx + 20) b (tw - 20) (if ok then okc else aka) ]
     | (q, (ok, s)) <- ixs [(pos, "every design equally often at every position"), (even', "equally often right after each other design"), (plan w == 3, "equally often right after itself, too")], let b = y + 66 + 58 * i2f q ]
  -- ---- 右下：偏り
  ++ [ sheet sx yy sw hh "Differences: true (thick line), from the means (bars)", plotAxes g "" "seconds (from the overall mean)" [] [-8, -4 .. 8], seg 255 1 linec (gx g) (gY g 0) (gx g + gw g) (gY g 0) ]
  ++ [ Pictures [boxA 170 (colOf i) a (min v z) (b - a) (abs (v - z)), seg 255 4 ink (a - 7) (gY g t) (b + 7) (gY g t), say (name i) ((a + b) / 2) (gy g + gh g + 18) (colOf i) 15 C]
     | (i, (e, t)) <- ixs (zip me tr), let { a = gX g (i2d i + 0.24); b = gX g (i2d i + 0.76); v = gY g e; z = gY g 0 } ]
  ++ [ sayFit ("largest error: " ++ fmtN worst 2 ++ " s   (carry-over of " ++ name (n - 1) ++ ": +" ++ fmtN (heavy w) 0 ++ " s)") (sx + 16) (yy + hh - 58) (if worst < 0.005 then okc else aka) 15 L (sw - 30)
  , sayBox (at' [ "Position and design always go together. Their effects cannot be told apart."
                , "The bias of position is gone. But A always comes before B, so the carry-over stays."
                , "The error shrinks to 1/n of the carry-over. For zero, put the carry-over into the formula."
                , "Each design also follows itself equally often. Carry-over from one step before cancels exactly." ] (plan w) "") (sx + 16) (yy + hh - 34) (sw - 30) ink
  , note env "Computed with a model without noise (for noise see 04). If carry-over lasts two steps, add breaks in between"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    n = many w
    tab = planOf (plan w) n
    tau = truth n
    lam = carry n (heavy w)
    np = maximum (1 : map length tab)
    rows = length tab
    y = 122
    h = envH env - y - 34
    bw = (envW env - 62) * 0.52
    ch = min 84 ((h - 110) / i2f rows)
    cw = min 118 ((bw - 96) / i2f np)
    x0 = 32 + 66 + (bw - 90 - cw * i2f np) / 2
    y0 = y + 66 + (h - 120 - ch * i2f rows) / 2
    card i (t, p, c, v) =
      let { a = x0 + i2f c * cw + 4; b = y0 + i2f i * ch + 3; ww = cw - 8; hh' = ch - 6; lit = sweep w >= i2d c; stain = maybe 0 (\q -> min 1 (abs (at' lam q 0) / 8)) p; qc = mixCol (maybe ink colOf p) ink 0.2 }
      in Pictures (
        [ roundA 255 (mixCol (colOf t) panelc (if lit then 0 else 0.72)) 7 a b ww hh' ]
        ++ [ clipBox a b ww hh' 7 [ boxA (d2f (242 * stain * (1 - (i2d k + 0.5) / 14))) qc (a + ww * 0.6 * i2f k / 14) b (ww * 0.6 / 14) hh' | k <- [0 .. 13 :: Int] ] | lit, stain > 0.01 ]
        ++ [ say (name t) (a + ww / 2) (b + hh' * 0.5 + 3) (if lit then panelc else colOf t) (min 24 (hh' * 0.5)) C ]
        ++ [ say (fmtN v 0 ++ " s") (a + ww / 2) (b + hh' - 8) panelc 14 C | hh' > 40, lit ])
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    th = h * 0.42
    pr = pairsOf tab n
    top = maximum (1 : concat pr)
    q0 = min 38 ((th - 88) / i2f n)
    qx = sx + 62
    qy = y + 62
    off = [ v | (a, r) <- ixs pr, (b, v) <- ixs r, a /= b ]
    even' = length (nub off) == 1
    pos = and [ length (filter (\r -> at' r c (-1) == t) tab) * n == rows | t <- [0 .. n - 1], c <- [0 .. n - 1] ]
    tx = max (qx + q0 * i2f n + 24) (qx + 214)
    tw = sx + sw - tx - 10
    yy = y + th + 16
    hh = h - th - 16
    me = centered (meansOf tab tau lam)
    tr = centered tau
    worst = maxOf (zipWith (\a b -> abs (a - b)) me tr)
    g = G (sx + 52) (yy + 56) (sw - 72) (hh - 160) 0 (i2d n) (-9) 9

-- ---------- やってみよう ----------
-- 1. ↓ で持ち越しを 0 にしよう。どの作り方まで、ずれが 0 になる？
-- 2. 3 種類のお茶を飲みくらべる会の、順番の表を作ろう。何人いれば、つり合う？
-- 3. 案の数を 5 にすると、つり合い型の行数が 10 になる。なぜ 5 では足りない？
-- 4. ★ carry0 で、2 つの案の持ち越しを同じ大きさに。2 番の作り方のずれは？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ずらす表も、つり合い型も、どの案も各行に 1 回・各位置に同じ回数", and [ latin (planOf 1 n) n && latin (planOf 2 n) n | n <- ns ] && not (latin (planOf 0 4) 4))
  , ("つり合い型：ちがう案の続き方が、どれも同じ回数（偶数は 1 回ずつ、奇数は 2 回ずつ）", and [ v == (if a == b then 0 else if odd n then 2 else 1) | n <- ns, (a, r) <- ixs (pairsOf (planOf 2 n) n), (b, v) <- ixs r ])
  , ("最後をもう一度やると、自分の直後も同じ回数になる", and [ length (nub (concat (pairsOf (planOf 3 n) n))) == 1 | n <- ns ])
  , ("持ち越しが 0 なら、ずらすだけで、ぴったり", and [ near v 0 1e-9 | n <- ns, v <- gap 1 n (carry n 0) ] && big (gap 0 4 (carry 4 0)) > 1)
  , ("つり合い型に残るずれは、ちょうど −(持ち越し − その平均) ÷ n", and [ near v (-c / i2d n) 1e-9 | n <- ns, let l = carry n 8, (v, c) <- zip (gap 2 n l) (centered l) ])
  , ("最後をもう一度なら、持ち越しがあっても、ずれは 0", and [ near v 0 1e-9 | n <- ns, v <- gap 3 n (carry n 8) ])
  , ("ずれの大きさ：ずらすだけ ＞ つり合い型", and [ big (gap 1 n (carry n 8)) > 1.9 * big (gap 2 n (carry n 8)) | n <- ns ])
  , ("つり合い型で持ち越しも式に入れると、本当の差がもどる", and [ near v r 1e-6 | n <- ns, (v, r) <- zip (untangle (planOf 2 n) (truth n) (carry n 8)) (centered (truth n)) ]) ]
  where
    ns = [3, 4, 5, 6]
    latin t n = and [ length (filter (\r -> at' r c (-1) == v) t) * n == length t | v <- [0 .. n - 1], c <- [0 .. n - 1] ] && all ((== n) . length . nub) t
    gap k n lam = zipWith (-) (centered (meansOf (planOf k n) (truth n) lam)) (centered (truth n))
    big = maxOf . map abs

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
