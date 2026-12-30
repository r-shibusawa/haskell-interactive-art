-- ============================================
-- 14 だれの責任？ ─ 坂の町で、荷物ロボットが花だんにつっこんだ（作り話。けがをした人はいない）。小さなことがいくつか重なったときだけ、事故になる。
-- 8 つの「小さなこと」を、かつ・または の木でつなぐ（フォールトツリー）。全部の組み合わせ 256 通りを足すと、事故の起きやすさが、ちょうど計算できる。
-- どれか 1 つを直すだけで止まる事故は多い。「だれのせいか」だけでなく「どこで止められたか」を見る。機械の記録があると、何が重なったのかが分かる。
-- 1〜8 直す／もどす　← → 事故をめくる　L 機械の記録　B いちばん効く 1 つを直す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Data.Bits (setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Part = Part { line1, line2 :: String, chance :: !Double, whose :: !Int }

parts :: [Part]                               -- ★ 小さなこと, 1 日に起きる確率, 関わる所（作り話の数）
parts =
  [ Part "steep" "route" 0.3 1                -- 急な坂の道をえらぶ
  , Part "wet" "road" 0.2 3                   -- 雨で、道がすべる
  , Part "too much" "load" 0.2 2              -- 荷物をのせすぎる
  , Part "worn" "wheels" 0.12 3               -- 車輪がすりへる
  , Part "check" "skipped" 0.15 1             -- 点検の日をとばす
  , Part "not tried" "on a slope" 0.1 0       -- 坂でためさずに出す
  , Part "no alert" "sound" 0.25 0            -- 知らせる音がない
  , Part "sign not" "noticed" 0.3 2 ]         -- 注意の札に気づかない

owners :: [String]                            -- 作った人、置いた人、使う人、天気・部品
owners = ["maker", "place owner", "user", "weather, parts"]

cureW :: Double                               -- ★ 直すと、確率は 10 分の 1 に
cureW = 0.1

data Tree = Leaf Int | And [Tree] | Or [Tree]

tree :: Tree                                  -- 花だんにつっこむ = すべり出す かつ 止められない。0 と 4 は、木の 2 か所に出てくる
tree = And [Or [And [Leaf 0, Leaf 1], And [Leaf 0, Leaf 2], And [Leaf 3, Leaf 4]], Or [Leaf 5, And [Leaf 6, Leaf 7], Leaf 4]]

-- ---- 木の計算（m = 8 つの小さなことの、起きた・起きないを 8 ビットで表した数）
holds :: Tree -> Int -> Bool
holds (Leaf i) m = testBit m i
holds (And ts) m = all (`holds` m) ts
holds (Or ts) m = any (`holds` m) ts

probs :: [Int] -> [Double]                    -- 直したもの（番号）の確率を、小さくする
probs cured = [ chance p * (if i `elem` cured then cureW else 1) | (i, p) <- ixs parts ]

weight :: [Double] -> Int -> Double
weight ps m = foldl' (\w (i, p) -> w * (if testBit m i then p else 1 - p)) 1 (ixs ps)

crash :: U.Vector Bool                        -- 256 通りのうち、事故になる組
crash = U.generate 256 (holds tree)

crashes :: [Int]
crashes = filter (crash U.!) [0 .. 255]

without :: Int -> Int -> Int
without i m = if testBit m i then m `xor` (setBit 0 i) else m

topOf :: [Double] -> Double                   -- 事故の起きやすさ（全部の組み合わせを足す）
topOf ps = sumOf (map (weight ps) crashes)

cutSets :: [Int]                              -- 最小の組：1 つでも欠けると、事故にならない
cutSets = [ m | m <- crashes, not (any (\q -> q /= m && (q .&. m) == q) crashes) ]

byCuts :: [Double] -> Double                  -- 包除原理：足して、重なりを引いて…
byCuts ps = sumOf [ (if odd (length c) then 1 else -1) * product [ p | (i, p) <- ixs ps, testBit u i ] | c <- drop 1 (subsets cutSets), let u = foldl' (.|.) 0 c ]
  where { subsets [] = [[]]; subsets (a : as) = let r = subsets as in r ++ map (a :) r }

byGate :: Tree -> [Double] -> Double          -- 枝が別々だと思ったかけ算（同じ出来事が 2 か所にあると、ずれる）
byGate (Leaf i) ps = at' ps i 0
byGate (And ts) ps = product (map (`byGate` ps) ts)
byGate (Or ts) ps = 1 - product (map (\t -> 1 - byGate t ps) ts)

shareOf :: (Int -> Int -> Bool) -> [Double] -> [Double]
shareOf f ps = [ if t > 0 then sumOf [ v | (m, v) <- ws, f i m ] / t else 0 | i <- [0 .. 7] ]
  where { ws = [ (m, weight ps m) | m <- crashes ]; t = sumOf (map snd ws) }

givenOf, stopsOf :: [Double] -> [Double]
givenOf = shareOf (\i m -> testBit m i)                    -- 事故が起きたとき、その小さなことも起きていた割合
stopsOf = shareOf (\i m -> not (crash U.! without i m))    -- その 1 つがなければ、止まっていた事故の割合

shares :: [Double]                            -- 4 つの所が全部手当てしたときの「へった分」を、順番によらず分ける（シャープレイ値）
shares = [ sumOf [ at' f k 1 * at' f (3 - k) 1 / 24 * (val g - val (setBit g w)) | g <- [0 .. 15], not (testBit g w), let k = length (filter (testBit g) [0 .. 3]) ] | w <- [0 .. 3] ]
  where
    f = [1, 1, 2, 6] :: [Double]
    vals = U.fromList [ topOf [ chance p * (if testBit g (whose p) then cureW else 1) | p <- parts ] | g <- [0 .. 15 :: Int] ]
    val g = vals U.! g

casesOf :: [Double] -> Int -> [Int]           -- 事故になった日だけを、くじで集める
casesOf ps n = withSeed 1414 (replicateR n (fmap (\r -> pick (r * topOf') ws) rnd))
  where
    ws = [ (m, weight ps m) | m <- crashes ]
    topOf' = sumOf (map snd ws)
    pick _ [] = 255
    pick u ((m, v) : r) = if u - v < 0 then m else pick (u - v) r

data Calc = Calc { risk, risk0 :: !Double, post, stop :: ![Double], daysC :: ![Int] }
data World = World { cured :: ![Int], caseNo :: !Int, logOn, auto :: !Bool, clock, tick :: !Double, calc :: !Calc }

calcOf :: [Int] -> Calc
calcOf c = let ps = probs c in Calc (topOf ps) (topOf (probs [])) (givenOf ps) (stopsOf ps) (casesOf ps 40)

cureTo :: [Int] -> World -> World
cureTo c w = w { cured = c, calc = calcOf c }

start14 :: World
start14 = World [] 0 True True 0 0 (calcOf [])

main :: IO ()
main = runSketch (sketch "124-14 Who is responsible" start14)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "responsibility" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w2) = w2
  | want /= cured w2 = cureTo want w2 { logOn = c /= 1 }
  | otherwise = w2 { logOn = c /= 1 }
  where
    w1 = w0 { clock = clock w0 + dt, tick = tick w0 + dt }
    w2 = if tick w1 > 6 then w1 { tick = 0, caseNo = (caseNo w1 + 1) `mod` 40 } else w1
    c = floorI (clock w2 / 12) `mod` 4
    want = at' [[], [], [4], [0, 5]] c []

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  ArrR -> m { caseNo = (caseNo w + 1) `mod` 40, tick = 0 }
  ArrL -> m { caseNo = (caseNo w + 39) `mod` 40, tick = 0 }
  Ch 'l' -> m { logOn = not (logOn w) }
  Ch 'b' -> case [ (topOf (probs (i : cs)), i) | i <- [0 .. 7], i `notElem` cs ] of { [] -> m; ts -> cureTo (sort (snd (minimum ts) : cs)) m }
  _ | digitOf k >= 1 && digitOf k <= 8 -> let i = digitOf k - 1 in cureTo (if i `elem` cs then filter (/= i) cs else sort (i : cs)) m
    | otherwise -> w
  where { m = w { auto = False }; cs = cured w }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "Who is responsible" "1-8 fix / undo   LEFT RIGHT turn the cases   L machine log   B fix the one that helps most   A auto   R restart   S save"
  , slope env (30, 84, lw, h * 0.47) w, treePic (30, 98 + h * 0.47, lw, h * 0.53 - 14) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.6; h = envH env - 124 }

caseOf :: World -> Int
caseOf w = at' (daysC (calc w)) (caseNo w) 0

slope :: Env -> Box -> World -> Picture       -- 坂の町：ロボットがすべって、花だんへ
slope env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", keepPic (show ("slope", on 1, on 0, x, y, w, h)) (clipBox (x + 8) (y + 8) (w - 16) (h - 16) 8 back) ]
  ++ [ clipBox (x + 8) (y + 8) (w - 16) (h - 16) 8 [ seg 150 1.5 (110, 134, 156) rx' ry' (rx' - 4) (ry' + 14) | i <- [0 .. 39 :: Int], let { rx' = x + i2f ((i * 83) `mod` 100) / 100 * w; ry' = y + d2f (fmod (i2d (i * 47) + t * 160) 100) / 100 * h } ] | on 1 ]
  ++ concat [ [ boxA 255 bin (px - 1) py 3 14, Translate px (py + k * 9) (Pictures [ dotA 255 (at' [ren, kara, sumi, panelc] (i `mod` 4) ren) 0 0 13, dotA 255 kara 0 0 5 ]) ] | i <- [0 .. 15 :: Int], let { px = ex + 34 + i2f (i `mod` 8) * 17; py = ey + 5 + i2f (i `div` 8) * 15; k = if u >= 1 && i `mod` 8 < 4 then 0.9 else 0 } ]
  ++ [ turnAt rx ry (if u > 0 && u < 1 then th * 0.7 + 0.05 * sin (t * 20) else if u >= 1 then 0.35 else th * 0.5) (concat [ [ roundA 255 (202, 156, 104) 3 (-s * 0.2) (-s * (1.16 + i * 0.2)) (s * 0.4) (s * 0.19), boxA 255 ren (-3) (-s * (1.16 + i * 0.2)) 6 (s * 0.19) ] | i <- if on 2 then [0, 1, 2] else [0] ] ++ [robotSide 0 0 s 1 0.8])
     , if u >= 1 then sayTag env "Into the flower bed (nobody was hurt)" (min ex (x + w - 130)) (ey - s * 1.05) badc else if u > 0 then sayTag env (if on 6 then "(no alert sound)" else "beep, beep") rx (max (y + 34) (ry - s * 1.5)) (if on 6 then dimc else rend) else Blank
     , roundA 220 panelc 8 (x + 14) (y + 14) 104 26, roundA 220 panelc 8 (x + w - 180) (y + 14) 166 26, say ("case " ++ show (caseNo st + 1) ++ " / 40") (x + 22) (y + 32) ink 15 L, say (if logOn st then "machine log: on (L)" else "machine log: off (L)") (x + w - 20) (y + 32) (if logOn st then okc else badc) 14 R ])
  where
    on = testBit (caseOf st)
    t = clock st
    u = clampv ((tick st - 1.4) / 2.6) 0 1
    roll = d2f (smooth01 (u * 0.98))
    (sx, sy, ex, ey) = (x + w * 0.16, y + h * 0.42, x + w * 0.76, y + h * 0.84)
    th = atan2 (f2d (ey - sy)) (f2d (ex - sx))
    (rx, ry, s) = (sx + (ex - sx) * roll, sy + (ey - sy) * roll, h * 0.36)
    road = if on 1 then (176, 164, 146) else (226, 204, 162)
    back = [ boxA 255 (if on 1 then (196, 206, 214) else (212, 230, 234)) x y w h, hillBand x w (y + h * 0.4) 14 (y + h) (198, 212, 178) 1 ]
      ++ [ houseFront (x + w * (0.02 + q * 0.76)) (y + h * (0.4 + q * 0.32)) (w * 0.11) (h * 0.36) (at' [(250, 232, 200), (240, 206, 180), (222, 226, 206)] (i `mod` 3) panelc) (at' [ren, sora, bin] (i `mod` 3) ren) 0.5 | i <- [0 .. 4], let q = i2f i / 5 ]
      ++ [ polyA 255 road [(x, sy - h * 0.12), (x, y + h), (x + w, y + h), (ex, ey + 4)], boxA 255 road (ex - 2) (ey + 2) w h ]
      ++ [ turnAt (x + 60) (sy - h * 0.13) 0 [ polyA 255 kara [(0, -20), (20, 0), (0, 20), (-20, 0)], polyA 255 ink [(-9, 6), (9, 6), (9, -6)] ] | on 0 ]

treePic :: Box -> World -> Picture            -- 木の絵：下の 8 つの札から、上の事故へ
treePic (x, y, w, h) st = Pictures (
  [ sheet x y w h "" ] ++ concat [ [ ln (px i, by - 6) (gate g) (on i) | i <- ms ] | (g, ms) <- ixs gates ] ++ [ ln (gate g) sP (ok g) | g <- [0 .. 2] ]
  ++ [ ln (gate 3) qP (ok 3), ln (px 5, by - 6) qP (on 5), ln (px 4, by - 6) qP (on 4), ln sP tP s1, ln qP tP s2
     , node tP "Into the flower bed (AND)" (s1 && s2) 15, node sP "Starts to slide (OR)" s1 14, node qP "Cannot be stopped (OR)" s2 14 ] ++ [ node (gate g) "AND" (ok g) 14 | g <- [0 .. 3] ]
  ++ concat [ [ roundA 255 (if fixed then palg else if v then palr else (246, 238, 220)) 8 bx (by - 6) (cw - 6) 84, if fixed then frameR 2 bin 8 bx (by - 6) (cw - 6) 84 else Blank, say (show (i + 1)) (px i) (by + 11) (if v then rend else dimc) 14 C
                , sayFit (line1 p) (px i) (by + 29) ink 14 C (cw - 10), sayFit (line2 p) (px i) (by + 45) ink 14 C (cw - 10), if not (logOn st) then hbar (bx + 6) (by + 60) (cw - 18) 8 (at' (post (calc st)) i 0) sumi else if fixed then say "fixed" (px i) (by + 67) okc 14 C else Blank ]
            | (i, p) <- ixs parts, let { bx = px i - cw / 2 + 3; v = lit && on i; fixed = i `elem` cured st } ])
  where
    on = testBit (caseOf st)
    lit = logOn st && tick st > 0.3
    cw = (w - 28) / 8
    by = y + h - 92
    px i = x + 14 + (i2f i + 0.5) * cw
    gates = [[0, 1], [0, 2], [3, 4], [6, 7]]
    gate g = (at' [(px 0 + px 1) / 2, (px 0 + px 2) / 2 + cw * 0.55, (px 3 + px 4) / 2, (px 6 + px 7) / 2] g 0, y + h * 0.54)
    ok g = all on (at' gates g [])
    (sP, qP, tP) = ((x + w * 0.27, y + h * 0.3), (x + w * 0.72, y + h * 0.3), (x + w * 0.5, y + 28))
    s1 = ok 0 || ok 1 || ok 2
    s2 = on 5 || ok 3 || on 4
    ln (ax, ay) (bx, by') v = seg 255 (if lit && v then 5 else 3) (if lit && v then ren else linec) ax ay bx by'
    node (nx, ny) s v sz = let ww = textW s sz + 26 in Pictures [ roundA 255 (if lit && v then ren else (238, 226, 204)) 14 (nx - ww / 2) (ny - 14) ww 28, say s nx (ny + 5) (if lit && v then panelc else ink) sz C ]

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "How often it happens", say (fmtN (1000 * risk c) 1 ++ " in 1000 days") (x + 18) (y + 58) ink 22 L, hbar (x + 18) (y + 70) (w - 36) 13 (risk c / risk0 c) ren, say (if risk c < risk0 c - 1e-9 then "before: " ++ fmtN (1000 * risk0 c) 1 else "nothing fixed") (x + w - 18) (y + 58) dimc 14 R
  , sayFit (if lg then "Accidents that stop if this one thing is missing" else "No log: only shares, not what happened that day") (x + 18) y1 ink 14 L (w - 36) ]
  ++ concat [ [ if lg && on i then roundA 255 palr 5 (x + 10) (yy - 16) (w - 20) 23 else Blank, sayFit (show (i + 1) ++ " " ++ line1 p ++ " " ++ line2 p) (x + 18) yy ink 14 L 164, hbar (x + 188) (yy - 9) (w - 250) 10 v (if lg then bin else sumi), say (pc v) (x + w - 18) yy ink 14 R ]
            | (k, (v, i)) <- ixs (sortBy (comparing (negate . fst)) (zip (if lg then stop c else post c) [0 ..])), let { yy = y1 + 26 + i2f k * 25; p = at' parts i (Part "" "" 0 0) } ]
  ++ [ if lg then sayBox (if null needed then "This case: many things overlapped. One fix was not enough." else "This case: without " ++ joinWith " or " (map (show . (+ 1)) needed) ++ ", it would have stopped.") (x + 18) (y1 + 228) (w - 36) rend else say "With the log (L), each case can be read" (x + 18) (y1 + 228) dimc 14 L
     , sayFit ("If all 4 sides act: " ++ fmtN (1000 * risk0 c) 1 ++ " -> " ++ fmtN (1000 * (risk0 c - tot)) 1 ++ " in 1000 days") (x + 18) y2 ink 14 L (w - 36) ]
  ++ [ roundA 255 (hue i) 4 (x + 18 + tw * d2f (sumOf (take i shares) / tot)) (y2 + 12) (tw * d2f (v / tot) - 2) 26 | (i, v) <- ixs shares ]
  ++ concat [ [ roundA 255 (hue i) 2 xx (yy - 11) 12 12, say (n ++ " " ++ pc (v / tot)) (xx + 18) yy ink 14 L ] | (i, (n, v)) <- ixs (zip owners shares), let { xx = x + 18 + i2f (i `mod` 2) * (tw / 2); yy = y2 + 60 + i2f (i `div` 2) * 22 } ]
  ++ [ sayBox "This only shares out \"how much it can go down\". How heavy a duty is, or who is to blame, is not decided by a calculation." (x + 18) (y2 + 106) (w - 30) dimc ]
  ++ [ say ("minimal combinations: " ++ show (length cutSets)) (x + 18) (y + h - 12) dimc 14 L | y2 + 164 < y + h - 16 ])
  where
    c = calc st
    lg = logOn st
    on = testBit (caseOf st)
    y1 = y + 112
    y2 = y1 + 276
    tw = w - 36
    tot = sumOf shares
    hue i = at' [sora, ren, kara, sumi] i ren
    needed = [ i | i <- [0 .. 7], on i, not (crash U.! without i (caseOf st)) ]

-- ---------- やってみよう ----------
-- 1. ← → で事故を 5 つめくろう。どの札が、よく赤くなる？
-- 2. B を 1 回、2 回、3 回。起きやすさは、どれだけへる？　まだ 0 にならないのは、どうして？
-- 3. L で記録をなくすと、何が分からなくなる？　記録には、だれのどんな情報が入る？
-- 4. ★ tree と parts を、自転車やエレベーターの作り話に書きかえてみよう（自己テストの 2 つめは、この木だけの答え）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全部の組み合わせを足した値が、最小の組からの式（包除原理）に合う", and [ near (topOf q) (byCuts q) 1e-12 | q <- [p0, probs [1], [ 0.05 + 0.1 * i2d i | i <- [0 .. 7 :: Int] ]] ])
  , ("最小の組は 7 通りで、木から手でたどった答えと同じ", sort [ concat [ show i | i <- [0 .. 7], testBit m i ] | m <- cutSets ] == sort ["014", "015", "0167", "024", "025", "0267", "34"])
  , ("どの最小の組も、1 つ欠けると事故にならない", and [ crash U.! m && and [ not (crash U.! without i m) | i <- [0 .. 7], testBit m i ] | m <- cutSets ])
  , ("枝ごとのかけ算は、同じ出来事が 2 回出ない木なら正しく、この木ではずれる", near (byGate apart p0) (sumOf [ weight p0 m | m <- [0 .. 255], holds apart m ]) 1e-12 && abs (byGate tree p0 - topOf p0) > 0.1 * topOf p0)
  , ("256 通りの確率は、足すと 1", near (sumOf (map (weight p0) [0 .. 255])) 1 1e-12)
  , ("どれを直しても、起きやすさはふえない", and [ topOf (probs [i]) <= topOf p0 + 1e-15 | i <- [0 .. 7] ])
  , ("4 つの所の分け前は、足すと、へった分の全部", near (sumOf shares) (topOf p0 - topOf (probs [0 .. 7])) 1e-12 && all (> 0) shares)
  , ("くじで集めた事故の中の割合が、計算に合う", let ds = casesOf p0 3000 in all (crash U.!) ds && and [ near (i2d (length (filter (`testBit` i) ds)) / 3000) g 0.04 | (i, g) <- ixs (givenOf p0) ]) ]
  where
    p0 = probs []
    apart = And [Or [Leaf 0, Leaf 1], Or [Leaf 2, And [Leaf 3, Leaf 5]]]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（絵本の町：クリーム色の空、れんが、びんの緑、からし色 = ロボット）
type RGB = (Float, Float, Float)

sky, panelc, ink, dimc, linec, ren, rend, palr, bin, bind, palg, kara, karad, palk, sora, pals, sumi, okc, badc :: RGB
sky = (250, 241, 220)                         -- 空
panelc = (255, 251, 241)                      -- 紙
ink = (60, 46, 42)                            -- 文字
dimc = (108, 92, 82)                          -- 小さい文字
linec = (228, 214, 188)
ren = (192, 88, 60)                           -- れんが
rend = (152, 56, 34)
palr = (246, 216, 200)
bin = (40, 96, 78)                            -- びんの緑
bind = (22, 72, 56)
palg = (208, 224, 208)
kara = (224, 168, 54)                         -- からし（ロボット）
karad = (138, 90, 8)
palk = (251, 232, 184)
sora = (104, 150, 176)                        -- 空の青
pals = (212, 228, 234)
sumi = (146, 98, 130)                         -- すみれ
okc = (30, 100, 70)
badc = (176, 44, 36)

five :: Int -> RGB                            -- 見分ける 5 色
five i = at' [ren, bin, sora, sumi, kara] (i `mod` 5) kara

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
box x y w h = Pictures [roundA 255 (250, 243, 228) 4 x y w h, Color (col linec) (poly (roundPts 4 x y w h))]
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 絵本の町のうしろ絵：空、屋根の列、丘
townBg :: Env -> Picture
townBg env = keepPic (show ("town", w, h)) (Pictures (
  [ boxA 255 (mixCol (252, 246, 230) (244, 226, 190) ((i2d k + 0.5) / 60)) 0 (i2f k * h / 60) w (h / 60 + 0.6) | k <- [0 .. 59 :: Int] ]
  ++ [ dotA 60 kara (w - 70) 34 60 ]
  ++ concat [ [ boxA 24 c x (60 - q) d q, polyA 24 c [(x - 3, 60 - q), (x + d + 3, 60 - q), (x + d / 2, 48 - q)] ]
            | i <- [0 .. 25 :: Int], let { x = w * 0.42 + i2f i * w * 0.026; q = 14 + i2f ((i * 7) `mod` 5) * 5; d = w * 0.024; c = at' [ren, bin, kara, sora] ((i * 3) `mod` 4) ren } ]
  ++ [ under' 30 bin h [ (x, h - 34 - 16 * sin (x / 170) - 8 * sin (x / 61)) | i <- [0 .. ceiling (w / 20) :: Int], let x = 20 * i2f i ] ]))
  where { w = envW env; h = envH env }

-- 左上の見出し（小さな家の印）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kara 31 31 20 15, polyA 255 ren [(27, 32), (55, 32), (41, 18)], boxA 255 bin 37 37 8 9, say t 64 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then rend else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 切り紙のような 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 30 ink 12 (x + 4) (y + 5) w h, roundA 255 panelc 12 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

under' :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 折れ線（左から右）より下、y = yb までを塗る
under' a c yb ps = Color (colA a c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + e, y2), (x2 + e, yb), (x1, yb)]) ps (drop 1 ps)))
  where e = if a >= 255 then 0.6 else 0                              -- 不透明な色なら、少し重ねて、つぎ目を見えなくする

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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

count :: Int -> Rand Bool -> Rand Int         -- n 回ためして、True になった回数
count n m = go n 0
  where go k !c = if k <= 0 then pure c else do { b <- m; go (k - 1) (if b then c + 1 else c) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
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
-- ---- 絵の道具：町の人とロボット。Side = 横から（(x, y) = 足もと、s = 高さ）、Top = 上から（k = 1 m のピクセル数、th = 向き）
hair, skin :: RGB
hair = (84, 60, 50)
skin = (240, 210, 180)

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture   -- 横から見た人。dir = −1 左向き、1 右向き、0 正面、最後は足の動き
personSide x y s c dir gait = Pictures
  [ ell 28 ink x y (s * 0.5) (s * 0.08)
  , capSeg 255 (s * 0.07) ink (x - s * 0.045) (y - s * 0.3) (x - s * 0.055 - q) (y - s * 0.03), capSeg 255 (s * 0.07) ink (x + s * 0.045) (y - s * 0.3) (x + s * 0.055 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.085, y - s * 0.7), (x + s * 0.085, y - s * 0.7), (x + s * 0.19, y - s * 0.24), (x - s * 0.19, y - s * 0.24)]
  , roundA 255 dk (s * 0.02) (x - s * 0.1) (y - s * 0.715) (s * 0.2) (s * 0.05), capSeg 255 (s * 0.05) dk (x + d * s * 0.03) (y - s * 0.62) (x + d * s * 0.1 + q * 0.5) (y - s * 0.4)
  , ell 255 skin x (y - s * 0.84) (s * 0.25) (s * 0.26), polyA 255 hair (arcPts (x - d * s * 0.015) (y - s * 0.86) (s * 0.28) (s * 0.27) pi (2 * pi))
  , ell 255 ink (x + d * s * 0.05 - s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03), ell 255 ink (x + d * s * 0.05 + s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03) ]
  where { q = maybe 0 (d2f . sin) gait * s * 0.1; d = i2f dir; dk = mixCol c ink 0.3 }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture     -- 横から見たロボット：からし色のポストのような形に、葉っぱのアンテナ。lit = むねの明かり 0〜1
robotSide x y s dir lit = Pictures
  [ ell 28 ink x y (s * 0.62) (s * 0.08), dotA 255 ink (x - w * 0.28) (y - s * 0.06) (s * 0.13), dotA 255 ink (x + w * 0.28) (y - s * 0.06) (s * 0.13)
  , seg 255 (max 1.3 (s * 0.022)) ink x (y - s * 0.86) x (y - s * 0.96), turnAt x (y - s * 0.96) (-0.5) [ell 255 bin (s * 0.05) 0 (s * 0.12) (s * 0.06)]
  , roundA 255 kara (w * 0.42) (x - w / 2) (y - s * 0.86) w (s * 0.7), roundA 255 kara (s * 0.05) (x - w / 2) (y - s * 0.4) w (s * 0.3)
  , boxA 255 (mixCol kara ink 0.18) (x - w / 2) (y - s * 0.4) w (s * 0.035), roundA 255 panelc (s * 0.09) (x - w * 0.36 + d * w * 0.06) (y - s * 0.74) (w * 0.72) (s * 0.27)
  , ell 255 ink (x + d * w * 0.14 - w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075), ell 255 ink (x + d * w * 0.14 + w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075)
  , dotA 255 (mixCol (mixCol kara ink 0.45) (255, 246, 190) lit) x (y - s * 0.27) (s * 0.1)
  , capSeg 255 (s * 0.05) arm (x - w * 0.5) (y - s * 0.36) (x - w * 0.62) (y - s * 0.22), capSeg 255 (s * 0.05) arm (x + w * 0.5) (y - s * 0.36) (x + w * 0.62) (y - s * 0.22) ]
  where { d = i2f dir; w = s * 0.5; arm = mixCol kara ink 0.25 }

sayTag :: Env -> String -> Float -> Float -> RGB -> Picture    -- ふきだし。(x, y) = 下のまん中。画面からはみ出さないように寄せる
sayTag env s x0 y c = Pictures [ roundA 26 ink 12 (x - w / 2 + 2) (y - 28) w 24, roundA 255 paper 12 (x - w / 2) (y - 31) w 25, polyA 255 paper [(x - 6, y - 8), (x + 6, y - 8), (x, y)], say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 20; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0); paper = (255, 255, 252) }

-- ---- 町の絵：家と木と丘
houseFront :: Float -> Float -> Float -> Float -> RGB -> RGB -> Double -> Picture   -- (x, y) = 左下のかど、壁と屋根の色、窓の明かり 0〜1
houseFront x y w h wall roofC lit = Pictures
  [ boxA 24 ink (x + 4) (y - h * 0.62 + 4) w (h * 0.62), boxA 255 (mixCol roofC ink 0.25) (x + w * 0.7) (y - h * 0.98) (w * 0.12) (h * 0.3), boxA 255 wall x (y - h * 0.64) w (h * 0.64)
  , polyA 255 roofC [(x - w * 0.08, y - h * 0.62), (x + w * 1.08, y - h * 0.62), (x + w / 2, y - h)]
  , roundA 255 door (w * 0.1) (x + w * 0.39) (y - h * 0.3) (w * 0.22) (h * 0.28), boxA 255 door (x + w * 0.39) (y - h * 0.15) (w * 0.22) (h * 0.15)
  , roundA 255 win 2 (x + w * 0.1) (y - h * 0.5) (w * 0.2) (h * 0.17), roundA 255 win 2 (x + w * 0.7) (y - h * 0.5) (w * 0.2) (h * 0.17) ]
  where { door = mixCol roofC ink 0.35; win = mixCol (92, 104, 118) (255, 222, 120) lit }

treeAt :: Float -> Float -> Float -> RGB -> Picture
treeAt x y s c = Pictures [ ell 24 ink x y (s * 0.6) (s * 0.1), boxA 255 (122, 84, 58) (x - s * 0.05) (y - s * 0.4) (s * 0.1) (s * 0.4), ell 255 c x (y - s * 0.66) (s * 0.56) (s * 0.7), ell 26 (255, 255, 255) (x - s * 0.08) (y - s * 0.74) (s * 0.26) (s * 0.36) ]

hillBand :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture    -- 丘：左、幅、高さの線、起伏、下のはし、色、ずれ
hillBand x w y amp base c ph = under' 255 c base [ (x + w * i / 40, y - amp * sin (i / 7 + ph) - amp * 0.4 * sin (i / 3.1 + 2 * ph)) | k <- [0 .. 40 :: Int], let i = i2f k ]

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
