-- ============================================
-- 04 同じ出来事、違う気持ち ─ 2 匹の灯りの生きものに同じことが起きる。気持ちを決めるのは、出来事そのものではなく「3 つの問い」への答え
--   ① のぞみ：かなう？ じゃま？　② 責任：自分？ ほかのだれか？ だれでもない？　③ 見こみ：もう起きた？ これから？
-- ← → 出来事　1 A ののぞみをかえる　2 B ののぞみをかえる　T 規則の表の並び　クリック 次の出来事　A 自動　R 最初から　S 画像を保存
-- （オートニー、クロア、コリンズの OCC モデル（1988）の考え方を、とても簡単にした、この教材の規則）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)

wishes :: [(String, P2)]                      -- ★ のぞみ (ことば, (庭がぬれる, にぎやかになる) への向き)：雨がほしい・晴れがほしい・にぎやかがいい・しずかがいい
wishes = [("I want rain", (1, 0)), ("I want sun", (-1, 0)), ("I like it lively", (0, 1)), ("I like it quiet", (0, -1))]

data Ev = Ev { eName :: String, eDoes :: !P2, eWho :: !Char, eChance :: !Double }    -- 効き目、だれがした（A・B・x ほかのだれか・- だれでもない）、これからの見こみ（0 なら、もう起きた）

events :: [Ev]                                -- ★ 出来事
events =
  [ Ev "It started to rain" (1, 0) '-' 0, Ev "It may rain tomorrow" (1, 0) '-' 0.7, Ev "A sang in a loud voice" (0, 1) 'A' 0, Ev "B watered the garden" (0.8, 0) 'B' 0
  , Ev "A travelling lamp beat a drum" (0, 1) 'x' 0, Ev "The festival will start soon" (0, 0.9) '-' 0.9, Ev "The clouds went away" (-1, 0) '-' 0, Ev "A put out the festival lights" (0, -1) 'A' 0 ]

data Want = Helps | Blocks | NoMatter deriving (Eq, Show)      -- かなう・じゃま・関係なし
data Resp = Self | Other | NoOne deriving (Eq, Show)           -- 自分・ほかのだれか・だれでもない
data Time = Past | Future deriving (Eq, Show)                  -- もう起きた・これから

data Rule = Rule { rWant :: Want, rResp :: Maybe Resp, rTime :: Maybe Time, rName, rJa :: String, rPos :: P2 }    -- Nothing は「どれでも」

rules :: [Rule]                               -- ★ 規則：のぞみ, 責任, 時, 気持ち, もとのことば, (快・不快, 覚醒)
rules =
  [ Rule Helps (Just NoOne) (Just Past) "joy" "うれしい" (0.8, 0.3), Rule Helps (Just Self) (Just Past) "pride" "ほこらしい" (0.8, 0.5)
  , Rule Helps (Just Other) (Just Past) "gratitude" "ありがたい" (0.7, 0), Rule Helps Nothing (Just Future) "hope" "楽しみ" (0.6, 0.7)
  , Rule Blocks (Just NoOne) (Just Past) "sadness" "かなしい" (-0.7, -0.5), Rule Blocks (Just Self) (Just Past) "regret" "くやむ" (-0.6, 0)
  , Rule Blocks (Just Other) (Just Past) "anger" "腹が立つ" (-0.8, 0.8), Rule Blocks Nothing (Just Future) "worry" "心配" (-0.5, 0.6)
  , Rule NoMatter Nothing Nothing "no matter" "気にならない" (0, -0.2) ]

data World = World { autoOn :: !Bool, ev' :: !Int, wish :: !(Int, Int), tm :: !Double, shown :: !(P2, P2), sorted :: !Bool }

main :: IO ()
main = runSketch (sketch "109-04 Same event, other feeling" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True 0 (0, 1) 0 ((0, 0), (0, 0)) False

drops :: [(Float, Float, Float)]              -- 雨つぶ・音符・星の場所と大きさ
drops = withSeed 4 (replicateR 90 (do { a <- rnd; b <- rnd; c <- rnd; pure (d2f a, d2f b, d2f (0.6 + 0.8 * c)) }))

evAt :: Int -> Ev
evAt k = at' events k (Ev "" (0, 0) '-' 0)

wishAt :: Int -> (String, P2)
wishAt k = at' wishes k ("", (0, 0))

data Answer = Answer { qWant :: Want, qResp :: Resp, qTime :: Time, qPower :: !Double }

appraise :: Char -> P2 -> Ev -> Answer        -- 3 つの問いに答える。強さ = のぞみへの効き目 × 見こみ
appraise who (wx, wy) e = Answer (if d > 1e-9 then Helps else if d < -1e-9 then Blocks else NoMatter) (if eWho e == '-' then NoOne else if eWho e == who then Self else Other)
    (if eChance e > 0 then Future else Past) (abs d * (if eChance e > 0 then eChance e else 1))
  where d = wx * fst (eDoes e) + wy * snd (eDoes e)      -- のぞみの向き × 効き目

rulesFor :: Want -> Resp -> Time -> [Int]     -- 当てはまる規則の番号
rulesFor a b c = [ i | (i, r) <- ixs rules, rWant r == a, maybe True (== b) (rResp r), maybe True (== c) (rTime r) ]

ruleAt :: Int -> Rule
ruleAt i = at' rules i (Rule NoMatter Nothing Nothing "" "" (0, 0))

ruleOf :: Answer -> Int                       -- 答え → 規則の番号
ruleOf q = at' (rulesFor (qWant q) (qResp q) (qTime q)) 0 8

step :: Double -> World -> World
step dt w0 = w { shown = (near' 'A' (fst (wish w)) (fst (shown w)), near' 'B' (snd (wish w)) (snd (shown w))) }
  where
    w | not (autoOn w0) = w0
      | tm w0 + dt > 4.5 = let { k = (ev' w0 + 1) `mod` length events; (a, b) = wish w0 } in w0 { tm = 0, ev' = k, wish = if k == 0 then ((a + 2) `mod` 4, (b + 2) `mod` 4) else (a, b) }
      | otherwise = w0 { tm = tm w0 + dt }
    near' who i (x, y) = let { q = appraise who (snd (wishAt i)) (evAt (ev' w)); (a, b) = rPos (ruleAt (ruleOf q)); p = max 0.35 (qPower q); u = min 1 (dt * 4) } in (x + (a * p - x) * u, y + (b * p - y) * u)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Same event, other feeling: three questions decide" "LEFT RIGHT event   1 wish of A   2 wish of B   T sort the rules   A auto   R restart   S save"
  -- ---- 庭
  , boxC cl 255 (mixCol night (if wet < 0 then (120, 80, 120) else dusk) 0.5) 40 top (wd - 80) sh
  , if wet < 0 then glowC cl (wd / 2) (top + 40) (sh * 0.9) amberc 0.8 else Blank
  , if loud < 0 then Pictures [ dotA 160 cream (40 + a * (wd - 80)) (top + b * sh * 0.7) (c * 2.4) | (a, b, c) <- drops ] else Blank
  , polyC cl 255 (38, 30, 60) (ellPts (wd / 2) (gy' + sh * 0.28) (wd * 1.1) (sh * 0.8))
  , if wet > 0 then Pictures [ linePA (170 * al) 2 skyc [(x, y), (x - 3, min gy' (y + 13))] | (a, b, c) <- drops, let { u = wrapF 1 (b + t * 0.7 * c); x = 40 + a * (wd - 80); y = top + u * sh } ] else Blank
  , if loud > 0 then Pictures [ Pictures [ell o c x y 13 10, boxA o c (x + 4) (y - 24) 2.5 24]
                              | (i, (a, b, d)) <- ixs (take 14 drops), let { u = wrapF 1 (b + t * 0.18 * d); o = 230 * al * (1 - u); x = wd / 2 + (a - 0.5) * wd * 0.5; y = gy' - 20 - u * sh * 0.8; c = at' [amberc, coral, lilac] (i `mod` 3) lilac } ] else Blank
  , boxR 200 22 (22, 16, 42) (wd / 2 - tw / 2) (top + 16) tw 44, note (eName e) (wd / 2) (top + 46) cream 22 C
  , if far then note ("(not yet: chance " ++ show (jsRound (100 * eChance e)) ++ " %)") (wd / 2) (top + 82) dimc 14 C else Blank
  , creature 0 'A' amberc (fst (wish w)) (fst (shown w)) qa, creature 1 'B' skyc (snd (wish w)) (snd (shown w)) qb
  -- ---- まん中：規則の表
  , note "only these 9 rules" (wd / 2) (gy' + 36) cream 15 C
  , Pictures [ Pictures [ boxR 230 6 (if a || b then mixCol panelc (if a then amberc else skyc) 0.35 else panelc) tx y 300 (rh - 4)
                        , noteFit (ruleText r) (tx + 8) (y + rh * 0.62) (if a || b then cream else dimc) 14 L 168, note (rName r) (tx + 266) (y + rh * 0.62) (moodCol (fst (rPos r))) 14 R
                        , if a then note "A" (tx + 270) (y + rh * 0.62) amberc 14 L else Blank, if b then note "B" (tx + 284) (y + rh * 0.62) skyc 14 L else Blank ]
             | (k, i) <- ixs order, let { r = ruleAt i; y = gy' + 52 + i2f k * rh; a = ruleOf qa == i; b = ruleOf qb == i } ]
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    (wd, t) = (envW env, envTime env)
    e = evAt (ev' w)
    top = 100
    sh = envH env * 0.36
    gy' = top + sh
    cl = (40, top, wd - 40, gy')
    (wet, loud) = eDoes e
    far = eChance e > 0
    al = if far then 0.45 else 1
    tw = textW (eName e) 22 + 60
    qa = appraise 'A' (snd (wishAt (fst (wish w)))) e
    qb = appraise 'B' (snd (wishAt (snd (wish w)))) e
    tx = wd / 2 - 150
    rh = min 33 ((envH env - gy' - 110) / 9)
    order = if sorted w then orderBy (\i -> negate (fst (rPos (ruleAt i)))) [0 .. 8] else [0 .. 8]
    ruleText r = case (rWant r, rResp r, rTime r) of
      (NoMatter, _, _) -> "no wish (any time)"
      (a, b, c) -> (if a == Helps then "helps" else "blocks") ++ ", " ++ maybe "anyone" (\q -> case q of { Self -> "self"; Other -> "other"; NoOne -> "nobody" }) b ++ ", " ++ maybe "any" (\q -> if q == Past then "past" else "future") c
    -- 生きもの 1 匹と、3 つの問いへの答え
    creature i nm c wi (v, a) q = Pictures
      [ lampCritter x (gy' - 62) 92 v a (secs env + i2d i), note [nm] (x + (if i == 0 then -74 else 58)) (gy' - 54) cream 24 L
      , boxR 255 19 paperc bx (gy' - 128) 190 38, note ("\"" ++ fst (wishAt wi) ++ "\"") (bx + 95) (gy' - 103) plumc 16 C
      , panelBox cx y0 cw (envH env - y0 - 44), note ("Answers of " ++ [nm]) (cx + 18) (y0 + 28) c 15 L
      , Pictures [ Pictures [note s (cx + 18) (y0 + 62 + i2f k * 34) dimc 14 L, noteFit u (cx + 160) (y0 + 62 + i2f k * 34) cream 16 L (cw - 175)] | (k, (s, u)) <- ixs
          [ ("1 my wish?", case qWant q of { Helps -> "comes true"; Blocks -> "is blocked"; _ -> "no relation" })
          , ("2 who did it?", case qResp q of { Self -> "myself"; Other -> "someone else"; _ -> "nobody" })
          , ("3 when?", if qTime q == Past then "it happened" else "future (" ++ show (jsRound (100 * eChance e)) ++ " %)") ] ]
      , seg 1 linec (cx + 18) (y0 + 158) (cx + cw - 18) (y0 + 158), note "rule:" (cx + 18) (y0 + 182) dimc 14 L, note (rName r) (cx + cw / 2) (y0 + 216) (moodCol (fst (rPos r))) 32 C
      , note "power" (cx + 18) (y0 + 251) dimc 14 L, boxR 255 6 linec (cx + 76) (y0 + 239) (cw - 146) 12, boxR 255 6 c (cx + 76) (y0 + 239) (max 1 ((cw - 146) * d2f (qPower q))) 12, note (fmtN (qPower q) 2) (cx + cw - 16) (y0 + 251) cream 14 R
      , note "power = effect on the wish x chance" (cx + 18) (y0 + 277) dimc 14 L ]
      where
        x = if i == 0 then wd * 0.22 else wd * 0.78
        bx = if i == 0 then x + 70 else x - 260
        cx = if i == (0 :: Int) then 40 else wd / 2 + 170
        cw = wd / 2 - 210
        y0 = gy' + 20
        r = ruleAt (ruleOf q)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "appraisal" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW { shown = shown w }
  ArrL -> pure (go (length events - 1))
  ArrR -> pure (go 1)
  Ch '1' -> pure w { wish = ((fst (wish w) + 1) `mod` 4, snd (wish w)), autoOn = False }
  Ch '2' -> pure w { wish = (fst (wish w), (snd (wish w) + 1) `mod` 4), autoOn = False }
  Ch 't' -> pure w { sorted = not (sorted w) }
  _ | Just _ <- clickOf env ev -> pure (go 1)
  _ -> pure w
  where go d = w { ev' = (ev' w + d) `mod` length events, autoOn = False }

-- ---------- やってみよう ----------
-- 1. 出来事はそのままで、1 を押して A ののぞみだけをかえよう。気持ちはどう変わる？
-- 2. 「A sang in a loud voice」では、同じ「かなう」でも A と B でことばがちがう。どの問いの答えがちがう？
-- 3. ★ events に自分の出来事を足そう。効き目が 0.3 のように小さいと、強さはどうなる？
-- 4. 「うらやましい」「ほっとする」を作るには、4 つ目の問いに何が必要だろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("3 × 3 × 2 = 18 通りの答えに、規則がちょうど 1 つずつ当てはまる", length all18 == 18 && all (== 1) all18)
  , ("のぞみを反対にすると、うれしい ↔ かなしい が入れかわる", nm 'A' 0 0 == "うれしい" && nm 'A' 1 0 == "かなしい")
  , ("まだ起きていないことなら、楽しみ ↔ 心配 が入れかわる", nm 'A' 0 1 == "楽しみ" && nm 'A' 1 1 == "心配")
  , ("同じ出来事・同じのぞみでも、したのが自分かどうかでことばが変わる", nm 'A' 3 2 == "くやむ" && nm 'B' 3 2 == "腹が立つ" && nm 'A' 2 2 == "ほこらしい" && nm 'B' 2 2 == "ありがたい")
  , ("どの出来事でも、反対ののぞみは快と不快を入れかえ、強さは変えない", length flips == 16 && and flips)
  , ("のぞみと関係ない出来事は「気にならない」（強さ 0）", nm 'A' 2 0 == "気にならない" && qPower (ans 'A' 2 0) == 0)
  , ("まだ起きていないことの強さは、見こみに比例する", near (qPower (ans 'A' 0 1)) 0.7 1e-12 && near (qPower (ans 'A' 2 5)) 0.81 1e-12) ]
  where
    all18 = [ length (rulesFor a b c) | a <- [Helps, Blocks, NoMatter], b <- [Self, Other, NoOne], c <- [Past, Future] ]
    ans who w k = appraise who (snd (wishAt w)) (evAt k)
    nm who w k = rJa (ruleAt (ruleOf (ans who w k)))
    flips = [ va * vb < 0 && near (qPower p) (qPower q) 1e-12
            | k <- [0 .. length events - 1], w <- [0, 2], who <- "AB", let { p = ans who w k; q = ans who (w + 1) k }, qWant p /= NoMatter
            , let { va = fst (rPos (ruleAt (ruleOf p))); vb = fst (rPos (ruleAt (ruleOf q))) } ]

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
-- ---- 長方形 (x0, y0, x1, y1) からはみ出した部分を切る（へこみのない多角形だけ）
type Clip = (Float, Float, Float, Float)

clipP :: Clip -> [(Float, Float)] -> [(Float, Float)]
clipP (x0, y0, x1, y1) = cut fst x0 1 . cut fst x1 (-1) . cut snd y0 1 . cut snd y1 (-1)
  where
    cut f v s ps = case ps of
      [] -> []
      _ -> concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
      where
        inside p = s * (f p - v) >= (0 :: Float)
        edge p q | inside p && inside q = [p]
                 | inside p = [p, meet p q]
                 | inside q = [meet p q]
                 | otherwise = []
        meet p@(a, b) q@(c, d) = let t = (v - f p) / (f q - f p) in (a + (c - a) * t, b + (d - b) * t)

polyC :: Clip -> Float -> RGB -> [(Float, Float)] -> Picture
polyC cl a c = polyA a c . clipP cl

boxC :: Clip -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
boxC cl a c x y w h = polyC cl a c [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]

glowC :: Clip -> Float -> Float -> Float -> RGB -> Double -> Picture    -- 切りとった光
glowC cl@(x0, y0, x1, y1) x y r c a
  | x - r >= x0 && x + r <= x1 && y - r >= y0 && y + r <= y1 = glowAt x y r c a
  | not (r > 0.5) || not (a > 0) = Blank
  | otherwise = Pictures [ polyC cl (255 * b) c (ellPts x y (2 * q) (2 * q)) | (q, b) <- glowRings r a ]
-- ---- 灯りの生きもの（ちょうちんのような体。顔の表情ではなく、灯りの色・明るさ・体ののびで気分を表す：この教材の決めごと）
lampCritter :: Float -> Float -> Float -> Double -> Double -> Double -> Picture    -- s 大きさ、v 快・不快、a 覚醒（−1〜1）、t 時刻
lampCritter x y s v a t = lampCol x y s a t (moodCol (clampv v (-1) 1))

lampCol :: Float -> Float -> Float -> Double -> Double -> RGB -> Picture           -- 色を決めて描く
lampCol x y s a t c = Pictures
  [ glowAt x yy (s * d2f (1.1 + 0.7 * k)) c (0.25 + 0.35 * k)
  , ell 90 (16, 12, 34) x (y + s * 0.56) (s * (0.8 - 0.2 * hop / s)) (s * 0.12)
  , ell 255 (mixCol c (255, 255, 255) 0.15) x yy w (s * st)
  , lineP lw edge (closed (ellPts x yy (w * 0.5) (s * st * 0.98))), lineP lw edge [(x, yy - s * st * 0.49), (x, yy + s * st * 0.49)]
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.17) (yy - s * st * 0.55) (s * 0.34) (s * 0.09)
  , boxR 255 3 (mixCol c night 0.6) (x - s * 0.15) (yy + s * st * 0.46) (s * 0.3) (s * 0.08)
  , dot (40, 28, 56) (x - s * 0.14) (yy - s * 0.02) (s * 0.075), dot (40, 28, 56) (x + s * 0.14) (yy - s * 0.02) (s * 0.075) ]
  where
    k = 0.5 + 0.5 * clampv a (-1) 1
    hop = d2f (abs (sin (t * (1.5 + 2 * k))) * 0.16 * k) * s
    st = d2f (1 + 0.12 * (k - 0.5) + 0.03 * sin (t * (1.5 + 3 * k)))
    yy = y - hop
    w = s * 0.86 / st
    lw = max 1 (s * 0.012)
    edge = mixCol c night 0.35
    closed ps = ps ++ take 1 ps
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
