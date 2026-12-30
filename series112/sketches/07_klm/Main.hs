-- ============================================
-- 07 手順を秒に直す ─ 同じ仕事を、マウスとショートカットで。手順を小さな動作に分けて、秒を足す（キーストロークレベルモデル、1980）。
-- K キーを打つ（打つ速さで変わる）　P 指す 1.1 秒　B マウスのボタンを押す・はなす 0.1 秒ずつ　H 手をマウスとキーボードの間で移す 0.4 秒　M 考える 1.35 秒
-- M をどこに置くかは、分析する人が決める。置き方で合計も変わる：なし / まとまりごと / 多め。
-- 慣れた人が、まちがえずに行うときの見積もり。P は平均の値で、距離と大きさがわかればフィッツの式のほうが正確。手順の列は、この教材で決めた例。
-- 1〜4 仕事　Z M の置き方　← → キーを打つ時間 K　↑↓ やり方を選ぶ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Spot = TheWord | FileMenu | StyleMenu | ItemInMenu | BoldButton | SaveButton | Home deriving Eq

data Key' = Letter Char | Ctrl | WordBack | Enter deriving Eq

data Op = K Key' | P Spot | B | H | M | MoreM deriving Eq     -- MoreM は「多め」のときだけ数える M

data Kind = KK | KP | KB | KH | KM deriving (Eq, Enum)        -- 動作の 5 つの種類

kindOf :: Op -> Kind
kindOf o = case o of { K _ -> KK; P _ -> KP; B -> KB; H -> KH; _ -> KM }

secOf :: Double -> Kind -> Double             -- ★ 動作の秒数（K は打つ速さ k で変わる）
secOf k c = case c of { KK -> k; KP -> 1.1; KB -> 0.1; KH -> 0.4; KM -> 1.35 }

click :: Spot -> [Op]                         -- 指して、押して、はなす
click s = [P s, B, B]

type' :: String -> [Op]
type' = map (K . Letter)

jobs :: [(String, [(String, [Op])])]          -- ★ 仕事と、やり方ごとの手順
jobs =
  [ ("make a word bold", [("menu", [H, M] ++ click TheWord ++ [B, B, M] ++ click StyleMenu ++ [MoreM] ++ click ItemInMenu ++ [H]), ("button", [H, M] ++ click TheWord ++ [B, B, M] ++ click BoldButton ++ [H]), ("shortcut", [M, K Ctrl, K WordBack, MoreM, K Ctrl, K (Letter 'B')])])
  , ("save", [("menu", [H, M] ++ click FileMenu ++ [MoreM] ++ click ItemInMenu ++ [H]), ("button", [H, M] ++ click SaveButton ++ [H]), ("shortcut", [M, K Ctrl, K (Letter 'S')])])
  , ("find a word", [("menu", [H, M] ++ click FileMenu ++ [MoreM] ++ click ItemInMenu ++ [H, M] ++ type' "NEKO" ++ [K Enter]), ("shortcut", [M, K Ctrl, K (Letter 'F'), M] ++ type' "NEKO" ++ [K Enter])])
  , ("open by name", [("pick from list", [H, M] ++ click ItemInMenu ++ [H]), ("type the name", M : type' "KAWANONEKO" ++ [K Enter])]) ]

spotAt :: Spot -> (Double, Double)
spotAt s = case s of { TheWord -> (0.5, 0.56); FileMenu -> (0.07, 0.16); StyleMenu -> (0.25, 0.16); ItemInMenu -> (0.17, 0.42); BoldButton -> (0.62, 0.16); SaveButton -> (0.74, 0.16); Home -> (0.86, 0.86) }

planOf :: [Op] -> Int -> [Op]                 -- M の置き方に合わせて、数える動作だけ残す
planOf ops think = [ o | o <- ops, case o of { M -> think > 0; MoreM -> think > 1; _ -> True } ]

total :: [Op] -> Int -> Double -> Double
total ops think k = sumOf [ secOf k (kindOf o) | o <- planOf ops think ]

count :: [Op] -> Int -> [(Kind, Int)]         -- 種類ごとの数
count ops think = [ (c, length (filter ((== c) . kindOf) (planOf ops think))) | c <- [KK ..] ]

whereIs :: [Op] -> Double -> Double -> (Int, Double)      -- 時刻 t に、何番目の動作の、どこまで（0〜1）
whereIs ops t0 k = go 0 t0 ops
  where
    go !i t (o : r) = let d = secOf k (kindOf o) in if t < d then (i, t / d) else go (i + 1) (t - d) r
    go i _ [] = (i, 0)

data World = World { job, wayW, think, demo :: !Int, kSec, clock :: !Double, auto :: !Bool }

start07 :: World
start07 = World 0 0 1 0 0.2 0 True

waysOf :: World -> [(String, [Op])]
waysOf w = maybe [] snd (listToMaybe (drop (job w) jobs))

wayNow :: World -> Int
wayNow w = wayW w `mod` max 1 (length (waysOf w))

opsNow :: World -> (String, [Op])             -- いまのやり方（全部の動作）
opsNow w = at' (waysOf w) (wayNow w) ("", [])

main :: IO ()
main = runSketch (sketch "112-07 Turning steps into seconds" start07)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "klm" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | clock w <= total (snd (opsNow w)) (think w) (kSec w) + 1 = w
  | not (auto w) = w { clock = 0 }
  | wayW w + 1 < length (waysOf w) = w { clock = 0, wayW = wayW w + 1 }
  | otherwise = let d = demo w + 1 in w { clock = 0, wayW = 0, demo = d, job = d `mod` 4, think = at' [1, 1, 2, 1, 0] (d `mod` 5) 1 }
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07
  Ch 'z' -> hand w { think = (think w + 1) `mod` 3 }
  ArrL -> hand w { kSec = max 0.08 (toFixed 2 (kSec w - 0.04)) }
  ArrR -> hand w { kSec = min 0.6 (toFixed 2 (kSec w + 0.04)) }
  ArrU -> hand w { wayW = (wayNow w + n - 1) `mod` n }
  ArrD -> hand w { wayW = (wayNow w + 1) `mod` n }
  _ | d >= 1 && d <= 4 -> hand w { job = d - 1, wayW = 0 }
  _ -> w
  where { hand v = v { auto = False, clock = 0 }; d = digitOf k; n = max 1 (length (waysOf w)) }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Turning steps into seconds" "1-4 job   Z where to put M   LEFT RIGHT time per key   UP DOWN way of doing it   A auto   R restart   S save"
  , desk w 40 92 wd h, strips w 40 (h + 114) (envW env - 80) (envH env - h - 154), side w (40 + wd + 24) 92 (envW env - wd - 104) h, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env * 0.56; h = envH env * 0.5 }

-- 絵のための状態：カーソルの場所、手がマウスにあるか、打った文字、太字か、メニューが開いているか
data Desk = Desk { cur :: !(Double, Double), onMouse :: !Bool, typed :: String, bold, opened :: !Bool }

deskAfter :: Int -> [Op] -> Desk              -- 動作 ops を終えたあとの状態
deskAfter j = foldl' go (Desk (spotAt Home) False "" False False)
  where
    go s o = case o of
      P q -> s { cur = spotAt q, opened = q == FileMenu || q == StyleMenu, bold = if q == ItemInMenu || q == BoldButton then j == 0 else bold s }
      H -> s { onMouse = not (onMouse s) }
      K (Letter c) -> s { typed = typed s ++ [c], bold = bold s || j == 0 && c == 'B' }
      _ -> s

desk :: World -> Float -> Float -> Float -> Float -> Picture
desk w x y wd h = Pictures (
  [ frameBox x y wd h ("job " ++ show (job w + 1) ++ ": " ++ maybe "" fst (listToMaybe (drop (job w) jobs)) ++ "  -  " ++ fst (opsNow w)) ]
  ++ [ btn (px a) (py 0.115) (wd * b) (h * 0.09) s linec (o == Just (P q)) 14 | (a, b, s, q) <- [(0.03, 0.13, "file", Home), (0.21, 0.13, "style", Home), (0.58, 0.08, "B", BoldButton), (0.69, 0.1, "save", SaveButton)] ]
  ++ [ say "On the river, a" (px 0.465) ty ink 17 R, if sel then boxA 170 mizu (px 0.47) (ty - 20) 44 27 else Blank, say "cat" (px 0.475) ty (if bold st then shu else ink) 18 L, if bold st then say "cat" (px 0.475 + 1.2) ty shu 18 L else Blank, say "was watching." (px 0.475 + 50) ty ink 17 L
     , roundA 255 (226, 231, 233) 3 (px 0.32) (ty + 18) (wd * 0.4) 6, roundA 255 (226, 231, 233) 3 (px 0.32) (ty + 34) (wd * 0.3) 6 ]
  ++ [ btn (px 0.05) (py (0.215 + 0.088 * i2d i)) (wd * 0.23) (h * 0.084) s linec (i == 2 && o == Just (P ItemInMenu)) 14 | opened st || job w == 3 && even (wayNow w), (i, s) <- ixs items ]
  ++ [ Pictures [rectSF 1.6 aoi panelc 6 (px 0.62) (py 0.26) (wd * 0.32) (h * 0.1), sayFit (map low (filter (/= 'F') (typed st)) ++ "|") (px 0.64) (py 0.33) ink 15 L (wd * 0.28)] | job w >= 2, not (null (typed st)) || job w == 3 && odd (wayNow w) ]
  ++ [ key (px 0.13 + (i2f i + i2f j * 0.4) * kw) (ky + i2f j * h * 0.075) (kw - 3) [c] (down == Just (Letter c)) | (j, r) <- ixs ["QWERTYUIOP", "ASDFGHJKL", "ZXCVBNM"], (i, c) <- ixs r ]
  ++ [ key (px 0.02) (ky + h * 0.15) (wd * 0.1) "Ctrl" (down == Just Ctrl || held), key (px 0.6) (ky + h * 0.075) (wd * 0.09) "enter" (down == Just Enter), key (px 0.6) (ky + h * 0.15) (wd * 0.09) "<- word" (down == Just WordBack)
     , rectSF 1.6 ink panelc 16 (mx - 17) (my - 24) 34 50, if o == Just B then pieA 255 shu mx (my - 9) 31 pi (pi * 1.5) else Blank, seg 255 1.6 ink mx (my - 24) mx (my - 6)
     , cursorIcon (px cx) (py cy) 21 ink (o == Just B), ell 225 kin hx hy 52 30, say "hand" hx (hy + 5) ink 14 C ]
  ++ [ Pictures [roundA 225 ink 16 (px 0.5 - 70) (py 0.64 - 6) 140 32, say ("thinking" ++ replicate (1 + floorI (u * 2.9)) '.') (px 0.5 - 48) (py 0.64 + 15) shiro 15 L] | o == Just M || o == Just MoreM ])
  where
    px v = x + d2f v * wd
    py v = y + d2f v * h
    ops = planOf (snd (opsNow w)) (think w)
    (i0, u) = whereIs ops (clock w) (kSec w)
    o = listToMaybe (drop i0 ops)
    done = take i0 ops
    st = deskAfter (job w) done
    (cx, cy) = case o of { Just (P q) -> let { (a, b) = cur st; (c, d) = spotAt q; s = minJerk u } in (a + (c - a) * s, b + (d - b) * s); _ -> cur st }
    ty = py 0.58
    sel = job w == 0 && (P TheWord `elem` done || wayNow w == 2 && length done > 2)
    items = case job w of { 0 -> ["italic", "underline", "bold", "colour"]; 3 -> ["mountain map", "sea song", "river cat", "town book"]; j -> ["new", "open", if j == 1 then "save" else "find", "close"] }
    low c = toEnum (fromEnum c + 32)
    (ky, kw) = (py 0.76, wd * 0.042)
    down = case o of { Just (K c) | u < 0.75 -> Just c; _ -> Nothing }
    held = case (o, reverse done) of { (Just (K _), K Ctrl : _) -> True; _ -> False }
    key a b wk s on = Pictures [rectSF (if on then 2.4 else 1) (if on then shu else linec) (if on then (253, 226, 216) else panelc) 4 a b wk (h * 0.068), sayFit s (a + wk / 2) (b + h * 0.068 / 2 + 5) (if on then shu else dimc) 14 C (wk - 4)]
    (mx, my) = (px 0.86, py 0.86)
    v | o == Just H = if onMouse st then 1 - minJerk u else minJerk u
      | otherwise = if onMouse st then 1 else 0
    hx = px (0.36 + 0.5 * v)
    hy = py 0.89 - 30 * d2f (sin (pi * v))

colour :: Kind -> RGB
colour c = case c of { KK -> aoi; KP -> shu; KB -> (236, 150, 120); KH -> kin; KM -> namari }

letter :: Kind -> String
letter c = case c of { KK -> "K"; KP -> "P"; KB -> "B"; KH -> "H"; KM -> "M" }

strips :: World -> Float -> Float -> Float -> Float -> Picture     -- 下：やり方ごとの帯（同じ時間めもり）
strips w x y wd h = Pictures (panelBox x y wd h :
  [ Pictures ([ sayFit nm (x + 18) (yy + bh * 0.65) (if on then shu else ink) 15 L 126 ]
      ++ [ Pictures [Color (col (colour c)) (Polygon [(a + 0.5, yy), (a + d - 0.5, yy), (a + d - 0.5, yy + bh), (a + 0.5, yy + bh)]), if d > 13 then say (letter c) (a + d / 2) (yy + bh * 0.65) shiro 14 C else Blank] | (c, a, d) <- bars ]
      ++ [ say (fmtN v 2 ++ " s" ++ (if i == bst then " *" else "")) (bx + scaleX v + 10) (yy + bh * 0.66) (if i == bst then shu else ink) 16 L ]
      ++ [ seg 255 2.5 ink p (yy - 5) p (yy + bh + 5) | on, let p = bx + scaleX (min (clock w) v) ])
  | (i, ((nm, ops), v)) <- ixs (zip ways ts), let { yy = y + 14 + i2f i * lh; on = i == wayNow w; cs = map kindOf (planOf ops (think w)); ds = [ scaleX (secOf (kSec w) c) | c <- cs ]; bars = zip3 cs (scanl (+) bx ds) ds } ]
  ++ [ say (show s) (bx + scaleX (i2d s)) (y + h - 8) dimc 14 C | s <- [0 .. floorI top] ] ++ [ say "s" (bx + bw + 30) (y + h - 8) dimc 14 L, say "* fastest" (x + 18) (y + h - 8) dimc 14 L ])
  where
    ways = waysOf w
    ts = [ total ops (think w) (kSec w) | (_, ops) <- ways ]
    top = max 4 (maxOf ts)
    lh = (h - 40) / i2f (max 1 (length ways))
    bh = min 38 (lh - 14)
    (bx, bw) = (x + 150, wd - 270)
    scaleX v = d2f (v / top) * bw
    bst = argMin ts

side :: World -> Float -> Float -> Float -> Float -> Picture
side w x y wd h = Pictures (
  [ panelBox x y wd h, say "number x seconds" bx (y + 28) ink 16 L, say ("M: " ++ at' ["none", "one per chunk", "many"] (think w) "") (x + wd - 18) (y + 28) shu 15 R ]
  ++ [ Pictures [ if Just c == now then roundA 255 (253, 240, 232) 6 (bx - 8) yy (wd - 20) (lh - 4) else Blank, roundA 255 (colour c) 5 bx (yy + 5) 24 24, say (letter c) (bx + 12) (yy + 23) shiro 15 C, say nm (bx + 34) (yy + 22) ink 14 L
                , say (show n ++ " x " ++ fmtN s 2 ++ " = " ++ fmtN (i2d n * s) 2) (x + wd - 18) (yy + 22) ink 14 R ]
     | (i, ((c, n), nm)) <- ixs (zip (count ops (think w)) ["press a key", "point", "button down / up", "move the hand", "think"]), let { yy = y + 44 + i2f i * lh; s = secOf (kSec w) c } ]
  ++ [ sayBox note bx (y + 72 + 5 * lh) (wd - 36) dimc ])
  where
    bx = x + 18
    lh = min 40 ((h - 170) / 5)
    ops = snd (opsNow w)
    seq' = planOf ops (think w)
    now = fmap kindOf (listToMaybe (drop (fst (whereIs seq' (clock w) (kSec w))) seq'))
    line0 = (2 * secOf 0 KH + secOf 0 KP + 2 * secOf 0 KB) / 11
    note | job w == 3 = "Typing the name is faster only for people whose K is below " ++ fmtN line0 2 ++ " s (same number of M). The better screen depends on typing speed."
         | think w == 0 = "Without M every way looks short. The differences may look small, too."
         | think w == 2 = "Here M is also counted for searching inside a menu: an estimate closer to a beginner."
         | otherwise = "The shortcut is fast because it has no H and no P - if you remember it."

-- ---------- やってみよう ----------
-- 1. 4 の仕事で、← → を押して K を変えよう。やり方の順位が入れかわる K は？
-- 2. Z で M の置き方を変えると、合計は何秒変わる？ 順位は変わる？
-- 3. ふだん使う画面の「1 つの仕事」を、K・P・B・H・M に分けて書いてみよう。
-- 4. ★ jobs に、自分の手順を 1 つ足そう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("順に足した秒 = 種類ごとの「数 × 秒」の合計（別々の数え方）", and [ near (total o m k) (byKind (count o m) k) 1e-9 | o <- everyWay, m <- [0, 1, 2], k <- [0.12, 0.2, 0.28, 0.4] ])
  , ("手で計算した例：保存のショートカット = M + 2K = 1.75 秒、ボタン = 2H + M + P + 2B = 3.45 秒", near (total (way 1 2) 1 0.2) 1.75 1e-9 && near (total (way 1 1) 1 0.2) 3.45 1e-9)
  , ("M の置き方だけを変えると、合計は「M の数の差 × 1.35 秒」だけ変わる", and [ near (total o 2 0.2 - total o 0 0.2) (1.35 * i2d (numM o 2)) 1e-9 | o <- everyWay ] && or [ numM o 2 /= numM o 1 | o <- everyWay ])
  , ("どの手順でも、指す時は手がマウスに、打つ時はキーボードにある", all (handsOk False) everyWay)
  , ("仕事 4 は、K = 2.1 ÷ 11 秒を境に、速いやり方が入れかわる", near (gap k0) 0 1e-9 && gap (k0 - 0.03) < 0 && gap (k0 + 0.03) > 0)
  , ("途中の時刻から、いまの動作が正しくわかる", and [ j == i && near u 0.5 1e-6 | o <- everyWay, let { q = planOf o 2; ds = [ secOf 0.2 (kindOf v) | v <- q ] }, (i, (a, d)) <- ixs (zip (scanl (+) 0 ds) ds), let (j, u) = whereIs q (a + d / 2) 0.2 ])
  , ("保存は、ふつうの K（0.12〜0.28 秒）なら、いつもショートカットが最短", and [ argMin [ total o m k | (_, o) <- waysJ 1 ] == 2 | k <- [0.12, 0.2, 0.28], m <- [0, 1, 2] ]) ]
  where
    everyWay = [ o | (_, ws) <- jobs, (_, o) <- ws ]
    waysJ j = maybe [] snd (listToMaybe (drop j jobs))
    way j i = snd (at' (waysJ j) i ("", []))
    byKind cs k = sumOf [ i2d n * secOf k c | (c, n) <- cs ]
    numM o m = sum [ n | (KM, n) <- count o m ]
    handsOk h ops = case ops of
      [] -> not h
      H : r -> handsOk (not h) r
      o : r | kindOf o == KP || kindOf o == KB -> h && handsOk h r
            | kindOf o == KK -> not h && handsOk h r
            | otherwise -> handsOk h r
    k0 = 2.1 / 11
    gap k = total (way 3 1) 1 k - total (way 3 0) 1 k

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

-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

pieA :: Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture      -- おうぎ形（直径 d、角度 a → b、y は下向き）
pieA a c x y d t0 t1 = Color (colA a c) (Pictures (zipWith (\p q -> Polygon [(x, y), p, q]) ps (drop 1 ps)))
  where ps = arcPts x y d d t0 t1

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
