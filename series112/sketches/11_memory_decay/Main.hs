-- ============================================
-- 11 おぼえた手順は薄れる ─ 練習の回数は同じ 5 回。まとめて練習するか、間をあけるか。最後の練習から t 日後に、どれだけ思い出せる？
-- 思い出しやすさ B = ln Σ (練習からの日数)^(−d)、思い出せる割合 = 1 ÷ (1 + e^((τ − B)/s))。ACT-R という理論の式の形をまねた模型。
-- d がいつも同じなら、最後の練習からの日数でくらべると、間をあける得は出ない（まとめたほうが上）。
-- 「まだよく思い出せるうちに練習すると、そのぶんは早く薄れる」という決まり d = a + c·e^(直前の B) を足すと、長い目で見て、間をあけたほうが残る。
-- 日数・割合の数は、この教材で決めた模型。あなたの記憶のことではない。
-- Z 薄れ方の決まり　← → 時間をずらす　↑↓ 効きの強さ c　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

plans :: [(String, [Double], RGB)]            -- ★ 練習する日
plans = [("crammed (1 hour apart)", [0, 1 / 24, 2 / 24, 3 / 24, 4 / 24], shu), ("1 day apart", [0, 1, 2, 3, 4], kin), ("1 week apart", [0, 7, 14, 21, 28], aoi)]

fixD, baseD, capD, tauB, noise, soon :: Double
fixD = 0.5                                    -- ★ いつも同じ d のときの d
baseD = 0.2                                   -- ★ 変わるときの a
capD = 1.5                                    -- ★ d の上限
tauB = 0.2                                    -- ★ 思い出せるかどうかの境目 τ
noise = 0.4                                   -- ★ ぼやけ s
soon = 1 / 1440                               -- 1 分より近い練習は、1 分前とみなす

act :: [(Double, Double)] -> Double -> Double -- 時刻 t の思い出しやすさ B（(練習した日, 薄れる速さ) の列から）
act ps t = let s = sumOf [ max soon (t - q) ** (-d) | (q, d) <- ps, q < t ] in if s > 0 then log s else -1 / 0

practice :: [Double] -> Bool -> Double -> [(Double, Double)]      -- 練習ごとの薄れる速さをつける
practice ts vary c = foldl' (\ps t -> ps ++ [(t, if vary then min capD (baseD + c * exp (act ps t)) else fixD)]) [] ts

recall :: Double -> Double
recall b = 1 / (1 + exp ((tauB - b) / noise))

after :: [(Double, Double)] -> Double -> Double       -- 最後の練習から h 日後の B
after ps h = act ps (maxOf (map fst ps) + h)

daysOf :: Double -> Double                    -- つまみ 0〜1 → 1 時間〜90 日（対数）
daysOf u = 1 / 24 * (90 * 24) ** clampv u 0 1

data World = World { vary, auto :: !Bool, gainC, now :: !Double }

start11 :: World
start11 = World True True 0.2 0

infoOf :: World -> [(String, RGB, [(Double, Double)])]
infoOf w = [ (nm, c, practice ts (vary w) (gainC w)) | (nm, ts, c) <- plans ]

main :: IO ()
main = runSketch (sketch "112-11 Remembered steps fade" start11)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "memory_decay" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | n > 1.12 = w { now = 0, vary = not (vary w) }
  | otherwise = w { now = n }
  where n = now w + dt / 10

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start11
  Ch 'z' -> m { vary = not (vary w) }
  ArrL -> m { now = clampv (now w - 0.05) 0 1 }
  ArrR -> m { now = clampv (now w + 0.05) 0 1 }
  ArrU -> m { gainC = min 0.5 (toFixed 2 (gainC w + 0.05)) }
  ArrD -> m { gainC = max 0 (toFixed 2 (gainC w - 0.05)) }
  _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "Remembered steps fade" "Z rule of fading   LEFT RIGHT move in time   UP DOWN strength c   A auto   R restart   S save" ]
  ++ [ note (40 + i2f i * (cw + 20)) 92 cw ch p i h q (i == argMax qs) | (i, (p, q)) <- ixs (zip ps qs) ]
  ++ [ graph ps h 40 y2 w2 (envH env - y2 - 40), side w ps (40 + w2 + 24) y2 (envW env - w2 - 104) (envH env - y2 - 40), autoBadge env (auto w), drawSelfTest env ])
  where
    ps = infoOf w
    h = daysOf (now w)
    qs = [ recall (after p h) | (_, _, p) <- ps ]
    cw = (envW env - 80 - 40) / 3
    ch = envH env * 0.4
    y2 = 92 + ch + 24
    w2 = envW env * 0.6

note :: Float -> Float -> Float -> Float -> (String, RGB, [(Double, Double)]) -> Int -> Double -> Double -> Bool -> Picture   -- 手順を書いた紙。思い出せる割合だけ、墨がのこる
note x y wd h (nm, c, ps) i t q best = Pictures (
  [ panelBox x y wd h, if best then frameR 3 c 12 x y wd h else Blank, say nm (x + 18) (y + 30) c 17 L ]
  ++ [ Pictures [dotA 255 (mixCol pale c a) (x + 32) (yy - 5) 22, say (show (k + 1)) (x + 32) yy shiro 14 C, say s (x + 54) yy (mixCol pale ink a) 16 L]
     | (k, s) <- ixs ["open the lid", "line up the paper", "choose the side", "set the number", "press green"], let { a = clampv (q * 1.05 + 0.18 * sin (i2d k * 2.4 + i2d i) * (1 - q) * 2 * q) 0.05 1; yy = y + 50 + (i2f k + 0.7) * lh } ]
  ++ [ say (fmtN (q * 100) 0 ++ " %") (x + wd - 20) (y + 74) ink 28 R, say "recalled" (x + wd - 20) (y + 96) dimc 14 R, seg 255 1.5 namari bx by (bx + bw) by, say "days of practice (a 36-day calendar)" bx (by - 20) dimc 14 L ]
  ++ [ seg 255 3 c (px d) (by - 12) (px d) (by + 6) | (d, _) <- ps ]
  ++ [ sayFit (whenIs t ++ " after the last practice   B = " ++ fmtN (after ps t) 2) bx (by + 30) ink 14 L bw ])
  where
    pale = (232, 236, 237)
    lh = (h - 150) / 5
    (bx, bw, by) = (x + 20, wd - 40, y + h - 56)
    px d = bx + d2f (d / 36) * bw

whenIs :: Double -> String
whenIs h = if h < 0.99 then fmtN (h * 24) 0 ++ " h" else fmtN h (if h < 10 then 1 else 0) ++ " days"

graph :: [(String, RGB, [(Double, Double)])] -> Double -> Float -> Float -> Float -> Float -> Picture
graph infos t x y wd h = Pictures (
  [ plotAxes g "time since the last practice (log scale)" "share recalled" [] [0, 0.5, 1] ]
  ++ [ say s (gX g (logBase 10 d)) (gy g + gh g + 17) dimc 14 C | (d, s) <- [(1 / 24, "1 h"), (0.25, "6 h"), (1, "1 day"), (7, "1 week"), (30, "30 d"), (90, "90 d")] ]
  ++ [ Pictures [drawCurve g c 3 [ (v, recall (after p (10 ** v))) | k <- [0 .. 100 :: Int], let v = gx0 g + (gx1 g - gx0 g) * i2d k / 100 ], dotA 255 c xt (gY g (recall (after p t))) 11] | (_, c, p) <- infos ]
  ++ [ seg 255 1.3 ink xt (gy g) xt (gy g + gh g), legend (gx g + 14) (gy g + gh g - 58) [ (c, nm) | (nm, c, _) <- infos ] ])
  where { g = G { gx = x + 48, gy = y + 26, gw = wd - 60, gh = h - 74, gx0 = logBase 10 (1 / 24), gx1 = logBase 10 90, gy0 = 0, gy1 = 1 }; xt = gX g (logBase 10 t) }

side :: World -> [(String, RGB, [(Double, Double)])] -> Float -> Float -> Float -> Float -> Picture
side w infos x y wd h = Pictures (
  [ panelBox x y wd h, sayFit (if vary w then "rule: easy practice fades sooner (c = " ++ fmtN (gainC w) 2 ++ ")" else "rule: the fading speed d is always 0.5") bx (y + 28) shu 15 L (wd - 36), say "fading speed d of practices 1 to 5" bx (y + 56) ink 14 L ]
  ++ [ Pictures [boxA 255 c bx (yy + 4) 14 14, Pictures [ say (fmtN d 2) (bx + 24 + i2f k * 60) (yy + 16) ink 14 L | (k, (_, d)) <- ixs p ]] | (i, (_, c, p)) <- ixs infos, let yy = y + 66 + i2f i * 28 ]
  ++ [ sayFit ("best after 1 hour: " ++ winner (1 / 24)) bx (y + 172) ink 14 L (wd - 36), sayFit ("best after 90 days: " ++ winner 90) bx (y + 194) ink 14 L (wd - 36)
     , sayBox (if vary w then "Only for tomorrow, cramming is fine. For steps you will use for long, leave gaps. The curves cross because of this added rule."
               else "With this rule cramming is always on top. Counted from the last day, the older practices are further away.") bx (y + 224) (wd - 36) dimc ])
  where { bx = x + 18; winner q = let (nm, _, _) = at' infos (argMax [ after p q | (_, _, p) <- infos ]) ("", ink, []) in nm; _ = h }

-- ---------- やってみよう ----------
-- 1. Z で決まりを切りかえよう。「間をあけるとよい」は、どちらの決まりから出てくる？
-- 2. 「まとめて」（crammed）と「1 週間おき」の順位が入れかわるのは、最後の練習から何日後？
-- 3. ↓ で c を 0 にすると、間をあける得はどうなる？
-- 4. ★ plans に「1 日、3 日、7 日、14 日と間をのばす」を入れて、くらべよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("練習しなければ、思い出しやすさは下がりつづける", and [ falling (after p) | p <- fs ++ vs ])
  , ("1 回だけの練習なら、B = −d·ln(日数) と一致", and [ near (act [(0, 0.5)] t) (-0.5 * log t) 1e-12 | t <- [0.5, 3, 40] ])
  , ("練習を 1 回足すと、思い出しやすさは上がる", and [ act [(0, 0.5), (1, 0.5), (2, 0.5)] (2 + h) > act [(1, 0.5), (2, 0.5)] (2 + h) | h <- hs ])
  , ("d が同じなら、最後の練習からそろえると、間をあける得は出ない（いつでも「まとめて」が上）", all (ordered fs) hs)
  , ("決まりを足すと、1 時間後は「まとめて」、30 日後は「1 週間おき」がいちばん", best vs (1 / 24) == 0 && best vs 30 == 2 && b vs 2 30 > b vs 0 30 + 0.3)
  , ("効きの強さ c を 0 にすると、間をあける得は消える", all (ordered (mk True 0)) hs)
  , ("2 つの線が交わるのは 1 回だけ", length [ () | h <- takeWhile (< 90) (iterate (* 1.05) 0.05), signum (b vs 0 h - b vs 2 h) /= signum (b vs 0 (h * 1.05) - b vs 2 (h * 1.05)) ] == 1)
  , ("思い出せる割合は 0〜1 で、B = τ のとき 1/2", near (recall tauB) 0.5 1e-12 && and [ q > 0 && q < 1 | p <- vs, h <- hs, let q = recall (after p h) ] && and [ d > 0 && d <= capD | p <- vs, (_, d) <- p ]) ]
  where
    mk v c = [ practice ts v c | (_, ts, _) <- plans ]
    fs = mk False 0
    vs = mk True 0.2
    hs = [1 / 24, 0.2, 1, 3, 7, 30, 90]
    falling f = and (zipWith (\p q -> f q < f p) hs (drop 1 hs))
    b ps i h = after (at' ps i []) h
    best ps h = argMax [ after p h | p <- ps ]
    ordered ps h = b ps 0 h > b ps 1 h && b ps 1 h > b ps 2 h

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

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

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 線の色と名前
legend x y items = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]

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
