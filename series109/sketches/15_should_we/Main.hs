-- ============================================
-- 15 はかるべきか ─ 感情をはかる技術の使いみちを 8 枚のカードにして、4 つの問いで並べる。点数は話し合いの出発点で、正解ではない
--   ① だれの役に立つ？　② 同意している？　③ 間違えたときの害は小さい？　④ いつでもやめられる？（どれも 0〜4、高いほどよい）
-- ↑↓（クリック） カード　1〜4 問い　← → その問いの重み　Z X カードの点数を直す　M 並べ方（合計・いちばん低い問い）　A 自動　R 最初から　S 保存
-- （はじめの点数は、この教材で仮につけたもの。となりの人とちがって当然。EU の規則は要点だけで、くわしくは専門の人に）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', isInfixOf, isPrefixOf, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

asks :: [(String, RGB)]                       -- 役に立つ・同意・害が小さい・やめられる
asks = [("useful", (255, 192, 96)), ("consent", (150, 224, 180)), ("low harm", (150, 204, 242)), ("can stop", (190, 160, 232))]

data Card = Card { cName :: String, cPts :: [Double], cSay, cRule :: String }    -- 使いみち、4 つの点数、ひとこと、EU の規則との関係（空なら、なし）

cards :: [Card]                               -- ★
cards =
  [ Card "Write my own mood in my own diary" [3, 4, 3, 4] "Only I read it, and I choose the words" ""                                       -- 自分の気分を、自分で日記に書く
  , Card "A game changes its difficulty by hand motion" [2, 3, 3, 4] "Switch it off: the usual game is back" ""                              -- ゲームが、手の動きでやさしさを変える
  , Card "A car warns a sleepy driver" [4, 3, 2, 2] "Useful. But if it rings too often?" "Use for safety is excepted from the prohibition"   -- 運転する人のねむけを、車が知らせる
  , Card "Study the voices of people who agreed" [3, 4, 3, 3] "They heard the plan and can stop midway" ""                                   -- 同意した人の声を、研究で調べる
  , Card "A chat robot changes its reply by your tone" [3, 2, 2, 3] "Do people know that it is a robot?" ""                                  -- 話し相手のロボットが、声の調子で返事を変える
  , Card "A shop camera uses faces for advertising" [1, 0, 2, 0] "Nobody notices being measured" ""                                          -- 店のカメラで、客の表情を広告に使う
  , Card "Find 'not concentrating' faces in a class" [2, 1, 1, 0] "There are many reasons to look down" "EU: emotion recognition in education is prohibited (except medical or safety use)"     -- 授業中の顔から「集中していない人」をさがす
  , Card "Office cameras give points to staff feelings" [1, 0, 0, 0] "Hard to refuse. It may touch the pay" "EU: emotion recognition in the workplace is prohibited (except medical or safety use)" ]    -- 職場のカメラで、社員の気持ちに点をつける

data World = World { autoOn :: !Bool, pts :: [[Double]], wt :: [Double], sel, ask :: !Int, byMin :: !Bool, tm :: !Double, slot :: [Double], share :: [(Int, Int)] }    -- 点数、重み、えらんだカードと問い、並べ方、時計、カードの場所、順位の幅

main :: IO ()
main = runSketch (sketch "109-15 Should we measure it" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = redo (World True (map cPts cards) even4 0 0 False 0 (map i2d [0 .. length cards - 1]) [])

even4 :: [Double]
even4 = [0.25, 0.25, 0.25, 0.25]

redo :: World -> World
redo w = w { share = swing (pts w) 600 15 }

total :: [Double] -> [Double] -> Double       -- 重みつきの合計（重みの合計は 1 → 0〜4）
total p w = sumOf (zipWith (*) p w)

bump :: [Double] -> Int -> Double -> [Double] -- k 番目の重みを d だけ動かし、残りは比をたもって、合計を 1 に
bump w k d = [ if i == k then v else if r > 1e-9 then q * (1 - v) / r else (1 - v) / 3 | (i, q) <- ixs w ]
  where v = clampv (at' w k 0 + d) 0 1
        r = 1 - at' w k 0

-- よい順のカードの番号。同じ点なら合計、それも同じならカードの番号
order :: [[Double]] -> [Double] -> Bool -> [Int]
order ps w low = map fst (orderBy snd [ (i, (negate (if low then minOf p else total p w), negate (total p w), i)) | (i, p) <- ixs ps ])

-- 重みをでたらめに n 通り決めたとき、それぞれのカードが取りうる順位の (上, 下)
swing :: [[Double]] -> Int -> Int -> [(Int, Int)]
swing ps n sd = foldl' one (map (const (99, 0)) ps) (withSeed sd (replicateR n (replicateR 4 (fmap (\u -> negate (log (1 - u))) rnd))))
  where one o w = let { z = sumOf w; rk = U.fromList (rankOf (order ps (map (/ z) w) False)) } in forceAll [ (min a r, max b r) | ((a, b), r) <- zip o (U.toList rk) ]
        forceAll xs = foldr (\(a, b) k -> a `seq` b `seq` k) xs xs

rankOf :: [Int] -> [Int]                      -- よい順の番号の列 → カードごとの順位（1 から）
rankOf od = map snd (orderBy fst (zip od [1 ..]))

step :: Double -> World -> World
step dt w0 = w { slot = zipWith (\s r -> s + (i2d (r - 1) - s) * min 1 (dt * 6)) (slot w) (rankOf (order (pts w) (wt w) (byMin w))) }
  where
    w | not (autoOn w0) = w0
      | tm w0 + dt <= 3.2 = w0 { tm = tm w0 + dt }
      | otherwise = let k = (sel w0 + 1) `mod` 8 in case k of
          4 -> w0 { tm = 0, sel = k, wt = [0.7, 0.1, 0.1, 0.1], ask = 0 }
          0 -> w0 { tm = 0, sel = k, wt = even4, byMin = not (byMin w0) }
          _ -> w0 { tm = 0, sel = k }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Should we measure it? 4 questions to sort the uses"
      ("UP DOWN card   1-4 question (" ++ nameA (ask w) ++ ")   LEFT RIGHT its weight   Z X change the points of the card   M sort by " ++ (if byMin w then "the lowest question" else "the weighted sum") ++ "   A auto   R restart   S save")
  -- ---- 左：カードの列
  , Pictures (map cardP ([ i | i <- [0 .. 7], i /= sel w ] ++ [sel w]))
  -- ---- 右上：重み
  , note "weights of the 4 questions (sum 1)" x1 122 cream 15 L
  , Pictures [ Pictures [note (show (k + 1) ++ " " ++ s) x1 y (if on then cream else dimc) (if on then 16 else 14) L, boxR 255 6 linec (x1 + 116) (y - 11) (rw - 171) 12, boxR 255 6 c (x1 + 116) (y - 11) (max 2 ((rw - 171) * d2f v)) 12, note (fmtN v 2) (x1 + rw) y (if on then cream else dimc) 14 R]
             | (k, ((s, c), v)) <- ixs (zip asks (wt w)), let { y = 150 + i2f k * 30; on = k == ask w } ]
  -- ---- 右中：えらんだカード
  , boxR 255 14 paper x1 y3 rw ph, note ("card " ++ show (sel w + 1)) (x1 + 18) (y3 + 26) (150, 90, 110) 14 L, para [cName card] (x1 + 18) (y3 + 52) (rw - 36) plum 17 23, noteFit (cSay card) (x1 + 18) (y3 + 104) (110, 80, 120) 14 L (rw - 36)
  , Pictures [ Pictures (note s (x1 + 18) y (if k == ask w then (200, 80, 60) else (90, 66, 104)) 14 L : note (fmtN v 0 ++ " / 4") (x1 + rw - 18) y plum 14 R : [ dot (if i2d q < v then mixCol c (90, 50, 90) 0.2 else (220, 206, 214)) (x1 + 128 + i2f q * 24) (y - 5) 15 | q <- [0 .. 3 :: Int] ])
             | (k, ((s, c), v)) <- ixs (zip asks (ptsOf (sel w))), let y = y3 + 130 + i2f k * 22 ]
  -- ---- 右下：規則と、順位の幅
  , if null (cRule card) then note "Look up laws and promises too, not only weights" x1 y4 dimc 14 L else Pictures [para [cRule card] x1 y4 rw (ruleCol card) 14 20, note "(EU AI Act: prohibitions apply from 2 Feb 2025)" x1 (y4 + 44) dimc 14 L]
  , note "With 600 other weights, this card is from" x1 y5 dimc 14 L, note (case drop (sel w) (share w) of { ((a, b) : _) -> "No. " ++ show a ++ " to No. " ++ show b; _ -> "" }) x1 (y5 + 28) amberc 22 L
  , para [if byMin w then "Lowest question: one 0 cannot be made up for by the others" else "Sum: high 'useful' can hide low 'consent'"] x1 (y5 + 54) rw cream 14 19
  , if envH env > 760 then note "A start for a talk: 'do not measure' is an answer" x1 (y5 + 96) coral 14 L else Blank
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (x0, wd, y0) = (40, envW env * 0.56, 108)
    rh = rowH env
    ranks = rankOf (order (pts w) (wt w) (byMin w))
    nameA k = fst (at' asks k ("", cream))
    ptsOf i = at' (pts w) i []
    card = at' cards (sel w) (Card "" [] "" "")
    ruleCol c = if "EU" `isPrefixOf` cRule c then coral else okc
    (paper, plum) = ((255, 246, 226), (58, 36, 72))
    cardP i = Pictures (
      [ if on then glowAt (x0 + wd / 2) (y + rh / 2) (wd * 0.5) amberc 0.16 else Blank, boxR (if on then 255 else 225) 10 (if on then paper else (226, 214, 226)) (x0 + 34) y (wd - 34) (rh - 9)
      , if null (cRule c) then Blank else boxR 255 4 (ruleCol c) (x0 + 34) y 8 (rh - 9), note (show (at' ranks i 0)) (x0 + 4) (y + rh * 0.55) (if on then amberc else dimc) 24 L
      , noteFit (cName c) (x0 + 54) (y + min 26 (rh * 0.42)) plum 16 L (wd - 160), boxR 255 4 (188, 172, 196) (x0 + 54) y2 full 11, note (fmtN (if byMin w then minOf p else total p (wt w)) 2) (x0 + wd - 16) (y + rh * 0.6) plum 22 R ]
      ++ [ boxR 255 2 (mixCol k (90, 50, 90) 0.22) (x0 + 54 + a) y2 l 11 | (a, l, (_, k)) <- zip3 (scanl (+) 0 ls) ls asks ])
      where c = at' cards i (Card "" [] "" "")
            p = ptsOf i
            on = i == sel w
            y = y0 + d2f (at' (slot w) i 0) * rh
            y2 = y + rh * 0.55
            full = wd - 170
            ls = zipWith (\v u -> full * d2f (v * u) / 4) p (wt w)
    x1 = x0 + wd + 44
    rw = envW env - x1 - 40
    (y3, ph) = (288, 218)
    y4 = y3 + ph + 28
    y5 = y4 + 78

rowH :: Env -> Float
rowH env = (envH env - 168) / 8

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "should_we" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrU -> pure w { sel = at' od (max 0 (at - 1)) 0, autoOn = False }
  ArrD -> pure w { sel = at' od (min 7 (at + 1)) 0, autoOn = False }
  Ch c | c >= '1' && c <= '4' -> pure w { ask = fromEnum c - 49, autoOn = False }
  ArrL -> pure w { wt = bump (wt w) (ask w) (-0.05), autoOn = False }
  ArrR -> pure w { wt = bump (wt w) (ask w) 0.05, autoOn = False }
  Ch 'z' -> pure (edit (-1))
  Ch 'x' -> pure (edit 1)
  Ch 'm' -> pure w { byMin = not (byMin w), autoOn = False }
  _ | Just (mx, my) <- clickOf env ev, mx < envW env * 0.56 + 40, my >= 108, my < 108 + 8 * rowH env -> pure w { sel = at' od (floorI (realToFrac ((my - 108) / rowH env))) 0, autoOn = False }
  _ -> pure w
  where od = order (pts w) (wt w) (byMin w)
        at = fromMaybe 0 (elemIndex (sel w) od)
        edit d = redo w { pts = modifyAt (sel w) (modifyAt (ask w) (\v -> clampv (v + d) 0 4)) (pts w), autoOn = False }

-- ---------- やってみよう ----------
-- 1. 「useful（役に立つ）」の重みを上げていこう。順位が上がるカードは？　それは、だれの役に立つ？
-- 2. M で「いちばん低い問い」の並べ方にすると、何が変わる？　合計では見えなかったものは？
-- 3. となりの人と、同じカードに点をつけよう（Z X）。いちばんちがった問いについて話そう
-- 4. ★ cards の 1 枚を、自分が思いついた使いみちに書きかえよう。いちばん困る人は、だれ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手計算：[4, 3, 2, 2] に重み 0.4, 0.3, 0.2, 0.1 → 3.1", near (total [4, 3, 2, 2] w) 3.1 1e-12)
  , ("重みを 300 回動かしても、合計はいつも 1", all (\v -> near (sumOf v) 1 1e-9 && all (>= -1e-12) v) walk && sumOf (zipWith (\a b -> abs (at' b 0 0 - at' a 0 0)) walk (drop 1 walk)) > 0.1)
  , ("カードをまぜて入れても、点数の並びは同じ（順番によらない）", length a == 8 && and (zipWith (\x y -> near x y 1e-12) a b) && at' a 0 0 > at' a 7 0)
  , ("4 つとも上のカードは、どんな重みでも下にならない", and dom && length dom > 1000)
  , ("重みを変えると、順位は入れかわる", take 1 e1 /= take 1 e2 && at' (at' ps (at' e1 0 0) []) 0 0 == 4)
  , ("EU の規則で禁止とされるのは、教育と職場の 2 枚だけ", length (filter (("prohibited (" `isInfixOf`) . cRule) cards) == 2 && "in education" `isInfixOf` ruleOf 6 && "workplace" `isInfixOf` ruleOf 7)
  , ("順位の幅は 1〜8 位の中にあり、4 つともいちばん低い「職場」のカードは、いつも 8 位", length s == 8 && all (\(x, y) -> x >= 1 && y <= 8 && x <= y) s && fmap fst (listToMaybe (drop 7 s)) == Just 8) ]
  where
    ps = map cPts cards
    w = [0.4, 0.3, 0.2, 0.1]
    (moves, quads) = withSeed 150 ((,) <$> replicateR 300 ((,) <$> rndInt 4 <*> fmap (\u -> if u < 0.5 then -0.05 else 0.05) rnd) <*> replicateR 200 (replicateR 4 rnd))
    walk = scanl (\v (k, d) -> bump v k d) even4 moves
    perm = [3, 1, 7, 0, 5, 2, 6, 4]
    tot = map (`total` w) ps
    a = [ at' tot i 0 | i <- order ps w False ]
    b = [ at' tot (at' perm k 0) 9 | k <- order [ at' ps i [] | i <- perm ] w False ]
    dom = [ at' r i 0 < at' r j 0 | q <- quads, let r = rankOf (order ps (map (/ sumOf q) q) False), (i, p) <- ixs ps, (j, o) <- ixs ps, i /= j, and (zipWith (>) p o) ]
    e1 = order ps [0.7, 0.1, 0.1, 0.1] False
    e2 = order ps [0.1, 0.7, 0.1, 0.1] False
    ruleOf i = maybe "" cRule (listToMaybe (drop i cards))
    s = swing ps 600 15

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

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

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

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
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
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

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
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

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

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
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
