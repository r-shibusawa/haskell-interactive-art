-- ============================================
-- 13 画面が変わっても崩れない ─ 部品の場所を数字で決めておくと、画面の幅が変わったとたんに、はみ出したり重なったりする。代わりに「決まり」を書いて、計算で並べる。
-- かならず守る決まり（= と ≧）：はしから 20、すき間 16、左右の柱は同じ幅、最小の幅。できれば守りたい願い（〜）：ちょうどよい幅。
-- 解き方：願いからのずれの 2 乗和が最小で、決まりを全部守る答え。効いている ≧ の組み合わせを全部ためす（小さな問題なので間に合う）。守りきれない幅では、右の柱を下へたたむ。
-- 画面のはしをドラッグ・← → 幅　1〜4 決まりの入／切　F 数字で決めた並べ方　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

edge, gap :: Double
edge = 20                                     -- ★ はしから、
gap = 16                                      -- ★ すき間

lows, wishes :: [Double]
lows = [130, 240, 130]                        -- ★ 左の柱・本文・右の柱の、最小の幅と、
wishes = [190, 560, 230]                      -- ★ ちょうどよい幅

paneNames, ruleNames, genres :: [String]
paneNames = ["left column", "main", "right column"]
ruleNames = ["20 from the edges", "side columns equal", "keep the minimum widths", "fold if it does not fit"]
genres = ["stories", "nature", "history", "life", "arts", "maps"]

-- ---- 小さな解き手
data Kind = Equal | AtLeast | Wish deriving Eq                             -- =、≧、〜（願い）
data Rule = Rule { ra :: ![Double], rb :: !Double, kind :: !Kind, strength :: !Double, says :: !String }     -- 係数の列、数、種類、願いの強さ、ことば
data Answer = Answer { good :: !Bool, sol :: ![Double], cost :: !Double }  -- 決まりを全部守れたか、答え、願いからのずれ

value :: Rule -> [Double] -> Double
value r v = sumOf (zipWith (*) (ra r) v)

costOf :: [Rule] -> [Double] -> Double
costOf rs v = sumOf [ strength r * (value r v - rb r) ** 2 | r <- rs, kind r == Wish ]

solve :: Int -> [Rule] -> Answer              -- どの ≧ が「ちょうど =」になるかを、全部ためす
solve n rules = foldl' try' (Answer False (replicate n 0) (1 / 0)) (subs ge)
  where
    pickK k = filter ((== k) . kind) rules
    (eq, ge, so) = (pickK Equal, pickK AtLeast, pickK Wish)
    hess = [ [ (if i == j then 1e-7 else 0) + sumOf [ strength r * at' (ra r) i 0 * at' (ra r) j 0 | r <- so ] | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]
    grad = [ sumOf [ strength r * at' (ra r) i 0 * rb r | r <- so ] | i <- [0 .. n - 1] ]
    subs rs = case rs of { [] -> [[]]; (r : q) -> concat [ [s, r : s] | s <- subs q ] }
    try' best act0
      | k > n || not (all (\u -> isFin u && abs u < 1e6) v) || not fits || c >= cost best - 1e-9 = best
      | otherwise = Answer True v c
      where
        act = eq ++ act0
        k = length act
        m = [ h ++ [ at' (ra r) i 0 | r <- act ] | (i, h) <- ixs hess ] ++ [ ra r ++ replicate k 0 | r <- act ]
        v = take n (solveLin m (grad ++ map rb act))
        fits = all (\r -> abs (value r v - rb r) < 1e-4) eq && all (\r -> value r v >= rb r - 1e-5) ge
        c = costOf so v

-- ---- 決まりを書く。未知数は、部品ごとの [左はし x, 幅 w] の順
rulesFor :: Double -> [Bool] -> [Int] -> [Rule]       -- idx = 横に並べる部品（0 左の柱、1 本文、2 右の柱）
rulesFor wide' use idx =
  (if on 0 then [Rule (u [(0, 1)]) edge Equal 0 "left edge at 20", Rule (u [(n - 2, 1), (n - 1, 1)]) (wide' - edge) Equal 0 "right edge at 20"] else [])
  ++ [ Rule (u [(2 * i + 2, 1), (2 * i, -1), (2 * i + 1, -1)]) gap Equal 0 ("gap 16 (" ++ show (i + 1) ++ ")") | i <- [0 .. length idx - 2] ]
  ++ [ Rule (u [(2 * a + 1, 1), (2 * c + 1, -1)]) 0 Equal 0 "side columns equal" | on 1, Just a <- [elemIndex 0 idx], Just c <- [elemIndex 2 idx] ]
  ++ concat [ [ Rule (u [(2 * i + 1, 1)]) low AtLeast 0 (nm ++ " >= " ++ fmtN low 0) | on 2 ] ++ [ Rule (u [(2 * i + 1, 1)]) wish Wish (if p == 1 then 1 else 4) (nm ++ " near " ++ fmtN wish 0) ]
            | (i, p) <- ixs idx, let { nm = at' paneNames p ""; low = at' lows p 0; wish = at' wishes p 0 } ]
  where
    n = 2 * length idx
    on i = at' use i False
    u ps = [ fromMaybe 0 (lookup i ps) | i <- [0 .. n - 1] ]

data Lay = Lay { idx :: ![Int], rules :: ![Rule], ans :: !Answer, broke :: !Bool }

layout :: Double -> [Bool] -> Lay             -- 入る並べ方を、上から順にためす：3 列 → 右の柱を下へ → 全部たて
layout wide' use = go (if at' use 3 False then [[0, 1, 2], [0, 1], [1]] else [[0, 1, 2]])
  where
    go plans = case plans of
      [] -> Lay [] [] (Answer False [] 0) True
      (p : more) | good s -> Lay p r s False
                 | null more -> Lay p r (solve n (filter ((/= AtLeast) . kind) r)) { good = False } True      -- 守れない ≧ は、あきらめて並べる
                 | otherwise -> go more
        where { r = rulesFor wide' use p; n = 2 * length p; s = solve n r }

allOn :: [Bool]
allOn = [True, True, True, True]

cards :: Double -> (Int, Double)              -- 本文の中の本：入るだけの列数で、幅は等しく
cards w = let n = clampI (floorI ((w + gap) / (92 + gap))) 1 6 in (n, max 4 ((w - i2d (n - 1) * gap) / i2d n))

data World = World { auto :: !Bool, wide :: !Double, use4 :: ![Bool], fixed :: !Bool, clock :: !Double, dragging :: !Bool }

start13 :: World
start13 = World True 900 allOn False 0 False

main :: IO ()
main = runSketch (sketch "114-13 A layout that survives" start13)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start13
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "layout_solver" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

room :: Env -> Box
room env = (30, 84, envW env * 0.68, envH env - 130)

step :: Env -> Double -> World -> World
step env dt w0 = w { wide = clampv (wide w) 270 (max 300 (min 1000 (f2d rw - 50))) }
  where
    (_, _, rw, _) = room env
    c = clock w0 + dt
    w = if auto w0 then w0 { clock = c, wide = 620 + 330 * cos (2 * pi * c / 12), fixed = fmod c 24 > 12 } else w0

scene :: Env -> World -> Picture
scene env w = view env
  [ yoruBg env, hudTitle env "A layout that survives" "drag the screen edge or LEFT RIGHT: width   1-4 rules on / off   F places fixed as numbers   A auto   R restart   S save"
  , roundA 170 (10, 15, 30) 8 x y rw h, toy (fixed w) (if fixed w then (layout 900 allOn) { idx = [0, 1, 2] } else lay) (px, py, ww, ph)
  , roundA 255 (if dragging w then enji else brass) 5 (ex + 3) (py + ph / 2 - 40) 9 80, seg 255 1 dimy px (y + 24) ex (y + 24), seg 255 1 dimy px (y + 18) px (y + 30), seg 255 1 dimy ex (y + 18) ex (y + 30)
  , say ("screen width " ++ fmtN (wide w) 0) (px + ww / 2) (y + 18) hoshi 14 C
  , side env w lay
  , note env (if fixed w then (255, 150, 130) else hoshi) (if fixed w then "Fixed as numbers: the places for width 900 are used as they are" else "Laid out by rules: solved again at every width")
  , autoBadge env (auto w), drawSelfTest env ]
  where
    (x, y, rw, h) = room env
    (px, py, ph) = (x + 20, y + 44, h - 64)
    ww = d2f (wide w)
    ex = px + ww
    lay = layout (wide w) (use4 w)

toy :: Bool -> Lay -> Box -> Picture          -- 小さな図書館の画面（はみ出した分は、四角どうしの重なりを計算して切る）
toy fix lay win@(x, y, ww, h) = Pictures (
  [ roundA 255 kami 10 x y ww h, gradPoly 16 (x, y) (x, y + 44) (\u -> col (mixCol (52, 66, 100) (38, 50, 80) u)) (cutBy (\(_, q) -> y + 44 - q) (roundPts 10 x y ww h))
  , put win "Night library" (x + 20) (y + 28) hoshi, rBox win 255 brass 13 (x + bx, y + 9, 100, 26), put win "Reserve" (x + bx + 50 - textW "Reserve" 14 / 2) (y + 27) ink ]
  ++ [ pane p (x + d2f a, top, d2f v, mainH) | p <- [0, 1, 2], Just (a, v) <- [spot p] ]
  ++ [ pane p (x + 20 + i2f i * (bw + 16), top + mainH + 16, bw, hB) | (i, p) <- ixs below ]
  ++ [ Pictures [roundA 255 enji 14 (x + ww - tw - 32) (top + 10) (tw + 26) 28, say tag (x + ww - 19) (top + 29) hoshi 14 R] | fix, Just (a, v) <- [spot 1], d2f (a + v) > ww ]
  ++ [ frameR 2 hoshi 10 x y ww h ])
  where
    v6 = sol (ans lay)
    spot p = fmap (\i -> (at' v6 (2 * i) 0, max 0 (at' v6 (2 * i + 1) 0))) (elemIndex p (idx lay))
    bx = if fix then 780 else ww - 120
    top = y + 62
    tall = h - 80
    below = [ p | p <- [0, 2], isNothing' (spot p) ]
    isNothing' = maybe True (const False)
    hB = if null below then 0 else 118
    mainH = tall - (if null below then 0 else hB + 16)
    bw = (ww - 40 - i2f (length below - 1) * 16) / i2f (max 1 (length below))
    tag = "runs off the edge >"
    tw = textW tag 14
    pane p b@(bx', by, w2, h2)
      | w2 < 3 = boxIn win 255 enji (bx' - 1.5, by, 3, h2)
      | otherwise = Pictures (rBox win 255 (at' [(226, 232, 214), (252, 248, 236), (238, 224, 206)] p kami) 8 b : maybe [] inner (cutBox win b))
      where
        inner q = case p of
          1 -> books q (bx' + 12, by + 12, w2 - 24, h2 - 24)
          0 -> put q "fields" (bx' + 12) (by + 24) ink : concat [ [boxIn q 255 (at' [enji, leafc, aizome, brass, fuji, dimc] i ink) (gx', gy' - 11, 6, 14), put q s (gx' + 12) gy' ink]
                 | (i, s) <- ixs genres, let { m = max 1 (floor ((w2 - 16) / 72)); (gx', gy') = if h2 < 140 then (bx' + 12 + i2f (i `mod` m) * 72, by + 48 + i2f (i `div` m) * 21) else (bx' + 12, by + 50 + i2f i * 26) }, gy' < by + h2 - 4 ]
          _ -> put q (if w2 < 135 then "this book" else "about this book") (bx' + 12) (by + 24) ink : [ put q (unwords (words s)) (bx' + 12) ly dimc | (i, s) <- ixs (wrapText (max 30 (w2 - 24)) 14 (if h2 < 140 && w2 < 260 then "A night tale of the stars. 3 copies on loan." else "A quiet night tale about a map of the stars. 3 copies on loan, 2 people waiting.")), let ly = by + 50 + i2f i * 21, ly < by + h2 - 4 ]

put :: Box -> String -> Float -> Float -> RGB -> Picture                   -- 左ぞろえの文字。窓からはみ出すなら書かない
put (x, _, w, _) s px py c = if px < x || px + textW s 14 > x + w then Blank else say s px py c 14 L

rBox :: Box -> Float -> RGB -> Float -> Box -> Picture                     -- 角のまるい四角。窓で切れるときは、角のある四角
rBox win a c r b@(x, y, w, h) = case cutBox win b of
  Just (_, _, w', h') | w' > w - 0.5 && h' > h - 0.5 -> roundA a c r x y w h
  Just q -> flatBox a c q
  Nothing -> Blank

books :: Box -> Box -> [Picture]              -- 本文の本
books win (x, y, w, h) = concat [ [ boxIn win 30 (0, 0, 0) (bx + 2, by + 3, cw, ch), rBox win 255 (at' [enji, leafc, aizome, brass, fuji] ((i + j * 3) `mod` 5) enji) 5 (bx, by, cw, ch), boxIn win 190 (255, 240, 210) (bx + cw * 0.16, by + ch * 0.16, cw * 0.68, ch * 0.2), boxIn win 36 (0, 0, 0) (bx, by + 4, cw * 0.07, ch - 8) ]
                                | j <- [0 .. rows - 1], i <- [0 .. n - 1], let { bx = x + i2f i * (cw + 16); by = y + i2f j * (ch + 10) } ]
  where
    (n, cw') = cards (f2d w)
    cw = d2f cw'
    ch = min 168 (cw * 1.45)
    rows = max 1 (floor ((h + 10) / (ch + 10))) :: Int

side :: Env -> World -> Lay -> Picture
side env w lay = Pictures (
  [ sheet x y sw h "The rules" ]
  ++ concat [ [ roundA 255 (if on then brass else linec) 12 (x + 14) yk (sw - 28) 25, say (show (i + 1) ++ " " ++ s ++ (if on then "" else " (off)")) (x + 26) (yk + 17) (if on then ink else dimc) 14 L ] | (i, (s, on)) <- ixs (zip ruleNames (use4 w)), let yk = y + 40 + i2f i * 30 ]
  ++ [ say ((if fixed w then "by rules: " else "answer: ") ++ at' ["3 columns", "right column below", "1 column"] (3 - length (idx lay)) "") (x + 16) (y + 186) ink 15 L ]
  ++ concat [ row r (y + 212 + i2f i * 23) | (i, r) <- ixs (rules lay) ]
  ++ [ seg 255 1 linec (x + 16) (yb - 20) (x + sw - 16) (yb - 20), say ("distance from the wishes  " ++ fmtN (sqrt (cost (ans lay))) 0) (x + 16) yb ink 14 L
     , sayBox msg (x + 16) (yb + 25) (sw - 32) (if broke lay || fixed w then enji else dimc) ])
  where
    (ax, y, aw, h) = room env
    x = ax + aw + 20
    sw = envW env - ax - aw - 50
    yb = y + h - 78
    row r q = case kind r of
      Wish -> [say ("~ " ++ says r) (x + 16) q dimc 14 L, say (fmtN v 0) (x + sw - 14) q (if abs (v - rb r) < 0.05 * rb r then leafc else brass) 14 R]
      _ -> [say ((if done then "ok  " else "NO  ") ++ says r) (x + 16) q (if done then ink else enji) 14 L, if kind r == Equal then Blank else say (if tight then "just fits" else fmtN v 0) (x + sw - 14) q (if tight then enji else dimc) 14 R]
      where { v = value r (sol (ans lay)); done = if kind r == Equal then abs (v - rb r) < 0.01 else v >= rb r - 0.01; tight = abs (v - rb r) < 0.5 }
    msg | fixed w && wide w < 880 = "With fixed numbers, \"Reserve\" is " ++ (if wide w < 780 then "gone off the screen." else "cut off.")
        | broke lay = "Too narrow for every rule. The minimum widths were given up."
        | and (use4 w) = "All rules kept, wishes as near as possible."
        | otherwise = "Whatever a switched-off rule held is now free to move."

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start13
  Ch 'f' -> hand { fixed = not (fixed w) }
  ArrR -> hand { wide = wide w + 20 }
  ArrL -> hand { wide = wide w - 20 }
  _ | d >= 1 && d <= 4 -> flipRule (d - 1)
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _
      | abs (mx - x - 20 - d2f (wide w) - 6) < 18 && inBox m (room env) -> hand { dragging = True, fixed = False }
      | mx > x + rw + 30, let i = floor ((my - y - 40) / 30), i >= 0, i < 4 -> flipRule i
    EventKey (MouseButton LeftButton) Up _ _ -> w { dragging = False }
    EventMotion _ | dragging w -> w { wide = f2d (mx - x - 26) }
    _ -> w
  where
    d = digitOf k
    m@(mx, my) = mouseP env
    (x, y, rw, _) = room env
    hand = w { auto = False }
    flipRule i = hand { use4 = modifyAt i not (use4 w), fixed = False }

-- ---------- やってみよう ----------
-- 1. 幅を少しずつせまくしよう。「just fits」（ぎりぎり）になるのは、どの決まりから？
-- 2. 4 を切って、いちばんせまくすると？ 3 も切ると？
-- 3. F で、数字で決めた並べ方とくらべよう。幅がいくつから困る？
-- 4. ★ wishes と lows を、スマートフォンでも読みやすい数に変えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("幅 290〜1000 のどれでも、かならず守る決まりを全部守る", and [ good (ans l) && all (kept (sol (ans l))) (rules l) | (_, l) <- lays ])
  , ("部品は画面の中にあり、重ならず、すき間は 16", and [ x i >= edge - 1e-3 && x i + x (i + 1) <= wd - edge + 1e-3 && (i == 0 || x i >= x (i - 2) + x (i - 1) + gap - 1e-3) | (wd, l) <- lays, let x j = at' (sol (ans l)) j 0, i <- [0, 2 .. 2 * length (idx l) - 2] ])
  , ("決まりを守るほかの並べ方で、願いにもっと近いものはない", and (withSeed 31 (fmap concat (mapM (\(wd, l) -> if length (idx l) /= 3 then pure [] else replicateR 20 (do
        r <- rnd
        let { a = 130 + r * 200; m = wd - 2 * edge - 2 * gap - 2 * a }
        pure (m < 240 || costOf (rules l) [0, a, 0, m, 0, a] >= cost (ans l) - 1e-3))) lays))))
  , ("1 列のとき、本文は「幅 − 40」", and [ near (at' (sol (ans l)) 1 0) (wd - 2 * edge) 1e-3 | (wd, l) <- lays, length (idx l) == 1 ])
  , ("たたむ境目は、最小の幅の合計（572）でぴったり", columns ed == 3 && columns (ed - 1) == 2 && columns (2 * edge + gap + 370 - 1) == 1)
  , ("たたまない設定でせますぎると、「守れない」と正直に答える", let z = layout (ed - 60) [True, True, True, False] in not (good (ans z)) && broke z && length (sol (ans z)) == 6 && all isFin (sol (ans z)))
  , ("ちょうどよい幅のとき、本文は願いどおり、柱は 2 つの願いのまん中", let v = sol (ans (layout (2 * edge + 2 * gap + 2 * 210 + 560) allOn)) in near (at' v 3 0) 560 0.01 && near (at' v 1 0) 210 0.01 && near (at' v 5 0) 210 0.01)
  , ("広くすると、どの部品もせまくはならない", let { t = sol (ans (layout 700 allOn)); u = sol (ans (layout 720 allOn)) } in and [ at' u i 0 >= at' t i 0 - 1e-6 | i <- [1, 3, 5] ]) ]
  where
    lays = [ (wd, layout wd allOn) | wd <- map i2d [290, 300 .. 1000 :: Int] ]
    kept v r = case kind r of { Equal -> abs (value r v - rb r) < 1e-3; AtLeast -> value r v >= rb r - 1e-3; Wish -> True }
    ed = 2 * edge + 2 * gap + sumOf lows
    columns wd = length (idx (layout wd allOn))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- ---- 窓の中だけに描く（四角どうしの重なりを計算して切る）
boxIn :: Box -> Float -> RGB -> Box -> Picture                           -- 塗った四角（透明度、色）
boxIn b a c q = maybe Blank (flatBox a c) (cutBox b q)

frameIn :: Box -> Float -> RGB -> Box -> Picture                         -- 太さ wt の枠
frameIn b wt c (x, y, w, h) = Pictures (map (boxIn b 255 c) [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)])
  where k = wt / 2

sayIn :: Box -> Float -> String -> Float -> Float -> RGB -> Picture      -- まん中ぞろえの文字（透明度つき）。窓からはみ出すなら書かない
sayIn (x, y, w, h) a s cx cy c
  | cx - k < x + 3 || cx + k > x + w - 3 || cy - 12 < y || cy + 4 > y + h = Blank
  | otherwise = Translate (cx - k) cy (Scale 1 (-1) (A.label 0 0 14 (colA a c) (asciiText s)))
  where k = textW s 14 / 2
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
