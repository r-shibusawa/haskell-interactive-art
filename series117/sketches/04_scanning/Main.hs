-- ============================================
-- 04 スイッチ 1 つで選ぶ ─ 字が順に光り、ほしい所で 1 回押す。手や声や息など、動かせる所 1 つで字が書ける。
-- 1 つずつ光る方法だと、50 字なら平均 25.5 回待つ。行を選んでから列を選ぶと、平均 8.5 回。よく使う字を左上へ集めると、もっと短い。
-- 光る速さを上げると、待つ時間は減るが、押しそこねが増える。合成の利用者は、光ってから押すまでの時間がばらつく（この教材で決めた模型）。
-- 1〜3 並べ方　← → 光る速さ　SPACE か大きなスイッチをクリック 自分で押す　Z 1 字消す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, findIndex, foldl', nub, permutations, sort, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rowN, colN :: Int
rowN = 5
colN = 10

kana :: String                                -- 50 の字（画面ではローマ字で見せる）
kana = "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをんー、。゛"

ways :: [String]
ways = ["one by one", "row, then column", "row, then column; frequent letters at top left"]

sample :: String                              -- 使う回数を数えるための、合成の文
sample = "きょうは、あさからよくはれていたので、まちのひろばへいきました。はなをうるひと、ぱんをやくひと、うたをうたうひとがいて、とてもにぎやかでした。ともだちとならんで、あたたかいすーぷをのみました。またらいしゅうもいこうとおもいます。おみせのひとに、ありがとうといいました。"

goals :: [(String, String)]                   -- 書きたいことばと、英語の意味
goals = [("おはよう", "good morning"), ("ありか゛とう", "thank you"), ("またあした", "see you tomorrow"), ("いいてんき", "nice weather")]

rtM, rtS, fixT :: Double                      -- ★ 光ってから押すまでの平均とばらつき（秒）、押しそこねを取り消す時間（模型）
rtM = 0.32
rtS = 0.09
fixT = 0.8

-- ---- 並べ方と、かかる回数
marked :: [(Char, Char)]                      -- が → か、ぱ → は など（かな, 点を取ったかな）
marked = zip "がぎぐげござじずぜぞだぢづでどばびぶべぼぱぴぷぺぽ" "かきくけこさしすせそたちつてとはひふへほはひふへほ"

plain :: String -> String                     -- が → か + ゛、小さな字 → 大きな字
plain = concatMap (\q -> case lookup q marked of { Just b -> [b, '゛']; _ -> [fromMaybe q (lookup q (zip "ぁぃぅぇぉっゃゅょ" "あいうえおつやゆよ"))] })

voiced :: String -> String                    -- か + ゛ → が
voiced = foldl' (\o q -> case reverse o of { (c : r) | q == '゛', c `elem` map snd marked -> reverse r ++ take 1 [ a | (a, b) <- marked, b == c ]; _ -> o ++ [q] }) ""

sayKana :: String -> String                   -- 1 字ずつローマ字に
sayKana s = joinWith " " (map (\c -> concat (romaji noKanji [c])) s)

freqs :: String -> U.Vector Double            -- 使う割合（一度も出ない字にも、少しだけ）
freqs s = U.map (/ U.sum n) n
  where n = U.fromList [ 0.3 + i2d (length (filter (== c) s)) | c <- kana ]

freq :: U.Vector Double
freq = freqs (plain sample)

costOf :: Int -> Int -> Int                   -- 光る回数：1 つずつなら番号、行 → 列なら 行 + 列
costOf i way = if way == 0 then i + 1 else i `div` colN + 1 + i `mod` colN + 1

layout :: Int -> U.Vector Int                 -- 場所 → 字の番号。待つ回数の少ない所へ、よく使う字から順に
layout way = if way < 2 then U.enumFromN 0 50 else U.fromList (map snd (sort (zip cells order)))
  where
    cells = sortOn (\a -> (costOf a 2, a)) [0 .. 49]
    order = sortOn (\a -> (negate (freq U.! a), a)) [0 .. 49]

lays :: V.Vector (U.Vector Int)
lays = V.fromList (map layout [0, 1, 2])

layOf :: Int -> U.Vector Int
layOf k = fromMaybe (layout 0) (lays V.!? k)

meanCost :: U.Vector Int -> Int -> U.Vector Double -> Double
meanCost l way p = U.sum (U.imap (\i k -> p U.! k * i2d (costOf i way)) l)

lateP :: Double -> Double                     -- 押すのが間に合わず、次の所が光ってしまう割合
lateP t = 1 - normCdf ((t - rtM) / rtS)

timeOf :: Int -> Int -> Double -> Double      -- 1 字にかかる秒の平均。そこねたら、取り消してはじめから
timeOf i way t
  | way == 0 = (i2d i * t + rtM + fixT * e) / q
  | otherwise = (r * t + rtM + q * (c * t + rtM) + fixT * (1 - q * q)) / (q * q)
  where { e = lateP t; q = 1 - e; r = i2d (i `div` colN); c = i2d (i `mod` colN) }

pace :: Int -> Double -> Double
pace way t = U.sum (U.imap (\i k -> freq U.! k * timeOf i way t) (layOf way))

bestT :: Int -> Double
bestT way = snd (foldl' (\(m, b) t -> let v = pace way t in if v < m then (v, t) else (m, b)) (1 / 0, 0.3) (takeWhile (<= 1.5) (iterate (+ 0.02) 0.3)))

-- ---- 光を 1 つ進める・押す
data Live = Live { stage, lr, lc :: !Int, lt, wait :: !Double }

fresh :: Live
fresh = Live 0 0 0 0 (-1)

litNext :: Int -> Live -> Live
litNext way v
  | way == 0 = v { lc = (lc v + 1) `mod` 50 }
  | stage v == 0 = v { lr = (lr v + 1) `mod` rowN }
  | otherwise = v { lc = (lc v + 1) `mod` colN }

press :: Int -> Live -> (Maybe Int, Live)     -- 行を選んだだけなら Nothing、字を選んだら、その場所
press way v
  | way /= 0 && stage v == 0 = (Nothing, v { stage = 1, lc = 0, lt = 0, wait = -1 })
  | otherwise = (Just (if way == 0 then lc v else lr v * colN + lc v), fresh)

data World = World
  { way0 :: !Int, stepT :: !Double, live :: !Live, typed :: !String, goal, pressed, missed :: !Int, clock, noteT :: !Double, noteS :: !String, rng :: !Rng, auto :: !Bool }

start04 :: World
start04 = World 1 0.6 fresh "" 0 0 0 0 0 "" (rngOf 404) True

goalOf :: World -> (String, String)
goalOf w = at' goals (goal w) ("", "")

main :: IO ()
main = runSketch (sketch "117-04 One-switch scanning" start04)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "scanning" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | auto w0 && noteT w2 > 0 && not (null (noteS w2)) = w2
  | auto w0 = byUser dt w3
  | otherwise = w3
  where
    t = clock w0 + dt
    turn = at' [1, 2, 0] (phase t 14 3) 1
    w1 = if auto w0 then (if turn /= way0 w0 then setWay turn w0 else w0) { clock = t } else w0
    w2 = if noteT w1 > 0 then w1 { noteT = noteT w1 - dt } else w1
    w3 = w2 { live = run ((live w2) { lt = lt (live w2) + dt }) }
    run v = if lt v >= stepT w2 then run (litNext (way0 w2) v { lt = lt v - stepT w2 }) else v

setWay :: Int -> World -> World
setWay k w = w { way0 = k, live = fresh }

byUser :: Double -> World -> World            -- 合成の利用者：ほしい所が光ったら、少し遅れて押す
byUser dt w = case drop (length (typed w)) (fst (goalOf w)) of
  [] | noteT w - dt < -1.4 -> w { noteT = noteT w - dt, typed = "", goal = (goal w + 1) `mod` length goals, live = fresh }
     | otherwise -> w { noteT = noteT w - dt }
  (want : _) ->
    let at0 = fromMaybe 0 (U.elemIndex (fromMaybe 0 (elemIndex want kana)) (layOf (way0 w)))
        (r, c) = (at0 `div` colN, at0 `mod` colN)
        v0 = live w
        on | way0 w == 0 = lc v0 == at0
           | stage v0 == 0 = lr v0 == r
           | otherwise = lc v0 == c
        (z, g) = runRand randn (rng w)
        w1 = if on && wait v0 < 0 then w { rng = g, live = v0 { wait = max 0.08 (rtM + rtS * z) } } else w
        v = live w1
        v' = v { wait = wait v - dt }
        (hit, v2) = press (way0 w) v'
        w2 = w1 { live = v2, pressed = pressed w1 + 1 }
        oops s = w2 { missed = missed w2 + 1, noteT = 1, noteS = s, live = fresh }
    in if wait v < 0 then w1 else if wait v' > 0 then w1 { live = v' } else case hit of
         Nothing -> if lr v /= r then oops "Chose the next row. Start again" else w2
         Just i | i /= at0 -> oops ("Chose \"" ++ keyName (way0 w) i ++ "\". Undo, start again")
                | otherwise -> w2 { typed = typed w2 ++ [want], noteT = 0.8, noteS = "" }

keyName :: Int -> Int -> String
keyName way i = sayKana (take 1 (drop (layOf way U.! clampI i 0 49) kana))

mine :: World -> World                        -- 自分で押す
mine w0 = case hit of
  Just i | length (typed w1) < 16 -> w1 { typed = typed w1 ++ take 1 (drop (layOf (way0 w) U.! i) kana) }
  _ -> w1
  where
    w = if auto w0 then w0 { auto = False, typed = "", stepT = max (stepT w0) 0.8, live = fresh } else w0
    (hit, v) = press (way0 w) (live w)
    w1 = w { live = v, pressed = pressed w + 1, noteT = 0.8, noteS = "" }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit ways p of
      Just c -> (setWay c w) { auto = False }
      _ | inBox p (switchBox env) -> mine w
        | otherwise -> w
  | otherwise = case k of
      Ch 'a' -> let on = not (auto w) in w { auto = on, typed = if on && typed w /= take (length (typed w)) (fst (goalOf w)) then "" else typed w }
      Ch 'r' -> start04
      Spc -> mine w
      ArrR -> m { stepT = max 0.32 (stepT w - 0.04) }
      ArrL -> m { stepT = min 1.5 (stepT w + 0.04) }
      Ch 'z' -> m { typed = take (length (typed w) - 1) (typed w) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> (setWay (digitOf k - 1) m) { typed = "" }
      _ -> w
  where m = w { auto = False }

padBox, switchBox :: Env -> Box
padBox env = (30, 126, envW env * 0.6, envH env - 172)
switchBox env = let { (x, y, _, h) = padBox env; by = y + 90 + i2f rowN * cellH env + 14 } in (x + 34, by, 156, y + h - by - 14)

cellH :: Env -> Float
cellH env = let (_, _, _, h) = padBox env in min 64 ((h - 220) / i2f rowN)

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Choosing with one switch" "1-3 layout   LEFT RIGHT scan speed   SPACE or click the big switch to press it yourself   Z erase one   A auto   R restart   S save"
  , drawChips ways (way0 w), drawPad env w, drawGraph env w
  , note env "Press times and undo time are a model made for this sketch. They differ by person and by day.", autoBadge env (auto w), drawSelfTest env ]

drawPad :: Env -> World -> Picture
drawPad env w = Pictures (
  [ sheet x y wd h "" mori, roundA 255 (240, 234, 222) 8 (x + 18) (y + 18) (wd - 60) 56, sayFit (sayKana (voiced (typed w)) ++ (if envFrame env `mod` 60 < 30 then " |" else "")) (x + 34) (y + 56) ink 26 L (wd * 0.52) ]
  ++ [ say ("wants: " ++ filter (/= ' ') (sayKana (voiced g)) ++ " (" ++ en ++ ")") (x + wd - 54) (y + 52) dimc 14 R | auto w, let (g, en) = goalOf w ]
  ++ [ Pictures ([ roundA 255 (if lit then hima else if near1 then (250, 232, 184) else mixCol (246, 241, 232) (198, 216, 204) (freq U.! k / U.maximum freq)) 6 (bx + 2) (by + 2) (cw - 4) (ch - 4) ]
                 ++ [ frameR 3 ink 6 (bx + 3) (by + 3) (cw - 6) (ch - 6) | lit ] ++ [ say (sayKana (take 1 (drop k kana))) (bx + cw / 2) (by + ch / 2 + 8) ink 22 C ])
     | (i, k) <- ixs (U.toList (layOf (way0 w))), let { (r, c) = (i `div` colN, i `mod` colN); bx = x + 18 + i2f c * cw; by = y + 90 + i2f r * ch; one = way0 w == 0
       ; lit = if one then i == lc v else r == lr v && (stage v == 0 || c == lc v); near1 = not one && stage v == 1 && r == lr v } ]
  ++ [ roundA 255 kuri 10 (cx - 74) (cy - 2) 148 (sh / 2), ell 255 (mixCol coral ink 0.35) cx (cy + 6) 122 52, ell 255 coral cx (cy + (if dn then 4 else -8)) 122 50, say "PRESS" cx (cy + (if dn then 10 else -2)) ink 17 C ]
  ++ [ sayFit (if warn then "x " ++ noteS w else if auto w then "A synthetic user writes with one switch" else "Press when it lights. Letters: " ++ show (length (voiced (typed w))) ++ " (your record, not saved)") (x + 208) (sy + 26) (if warn then badc else ink) 14 L (wd - 226) ]
  ++ [ say ("presses " ++ show (pressed w) ++ "   misses " ++ show (missed w)) (x + 208) (sy + 50) dimc 14 L | auto w ]
  ++ [ say "Greener cell = letter used more often" (x + 208) (sy + 74) dimc 14 L ])
  where
    (x, y, wd, h) = padBox env
    (_, sy, _, sh) = switchBox env
    (cw, ch) = ((wd - 36) / i2f colN, cellH env)
    (cx, cy) = (x + 112, sy + sh / 2)
    v = live w
    dn = noteT w > 0.55
    warn = noteT w > 0 && not (null (noteS w))

curves :: [[(Double, Double)]]                -- 並べ方ごとの、光る時間 → 1 字にかかる秒
curves = [ [ (t, p) | i <- [0 .. 44 :: Int], let { t = 0.32 + i2d i * 0.027; p = pace k t }, p <= 20.4 ] | k <- [0 .. 2] ]

steps, bests :: [Double]
steps = [ meanCost (layOf k) k freq | k <- [0 .. 2] ]
bests = map bestT [0 .. 2]

drawGraph :: Env -> World -> Picture
drawGraph env w = Pictures (
  [ sheet x y wd h "Lights until a letter is chosen (weighted mean)" hima ]
  ++ [ Pictures [say s (x + 18) (yy + 13) (if k == way0 w then aka else ink) 14 L, patBox (at' [0, 1, 4] k 0) (x + 126) yy ((wd - 194) * d2f v / 26) 18 (cc k), say (fmtN v 1) (x + 134 + (wd - 194) * d2f v / 26) (yy + 14) ink 14 L]
     | (k, (s, v)) <- ixs (zip ["one by one", "row, column", "top left"] steps), let yy = y + 50 + i2f k * 34 ]
  ++ [ plotAxes g "time each light stays on [s]" "seconds per letter" [0.4, 0.8, 1.2] [0, 5, 10, 15, 20] ]
  ++ [ Pictures [drawCurve g (cc k) (if k == way0 w then 4.5 else 2) c, markEdge k (gX g b) (gY g (pace k b)) 7 (cc k) ink] | (k, (c, b)) <- ixs (zip curves bests) ]
  ++ [ seg 255 1.5 ink xx (gy g) xx (gy g + gh g), say ("Now: " ++ fmtN (stepT w) 2 ++ " s each") (x + 18) yy ink 15 L, say ("misses  " ++ fmtN (e * 100) 1 ++ " % per press") (x + 18) (yy + 25) (if e > 0.1 then badc else dimc) 14 L
     , say ("mean  " ++ fmtN (pace (way0 w) (stepT w)) 1 ++ " s per letter") (x + 18) (yy + 48) dimc 14 L
     , sayBox "Mark = the fastest point in this model. To the left, misses and redoing grow; to the right, waiting grows." (x + 18) (yy + 78) (wd - 36) dimc ])
  where
    (_, y, w0, h) = padBox env
    (x, wd) = (w0 + 50, envW env - w0 - 80)
    cc k = at' [sora, coral, mori] k ink
    g = G (x + 48) (y + 192) (wd - 68) (h - 410) 0.3 1.5 0 20
    xx = gX g (stepT w)
    yy = gy g + gh g + 64
    e = lateP (stepT w)

-- 種つきの試し：n 字を書いて、1 字の平均の秒
tryRun :: Double -> Int -> Int -> Rand Double
tryRun t n way = fmap (/ i2d n) (foldM (\ !tot _ -> letter tot) 0 [1 .. n])
  where
    cum = U.scanl1' (+) (U.map (freq U.!) (layOf way))
    letter tot = do
      u <- rnd
      let i = fromMaybe 49 (U.findIndex (u <) (U.take 49 cum))
          need = if way == 0 then [i] else [i `div` colN, i `mod` colN]
      go need need tot
    go _ [] !tot = pure tot
    go need (d : r) !tot = do
      z <- randn
      let { !rt = rtM + rtS * z; !tot' = tot + i2d d * t + rt }
      if rt > t then go need need (tot' + fixT) else go need r tot'

-- ---------- やってみよう ----------
-- 1. SPACE だけで「おはよう」（o ha yo u）を書いてみよう。1〜3 のどれが書きやすい？
-- 2. 速さを上げていくと、どこから押しそこねが気になる？
-- 3. よく使う字を集めると速い。その代わり、何がむずかしくなる？（字をさがす時間）
-- 4. ★ rtS（ばらつき）を 0.15 にすると、いちばんよい速さはどちらへ動く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("50 字。1 つずつは平均 (n + 1) ÷ 2 = 25.5 回、行 → 列は (行 + 1) ÷ 2 +（列 + 1）÷ 2 = 8.5 回", length kana == 50 && length (nub kana) == 50 && near (avg 0) 25.5 1e-9 && near (avg 1) (i2d (rowN + 1) / 2 + i2d (colN + 1) / 2) 1e-9 && near (meanCost (layout 1) 1 (U.replicate 50 (1 / 50))) 8.5 1e-9)
  , ("使う割合の合計は 1", near (U.sum freq) 1 1e-9)
  , ("光を本当に進めて数えた回数も、式と同じ", and [ walk i == (Just i, costOf i 1) | i <- [0, 7 .. 49] ] && (let (v, n) = go0 0 (\q -> lc q == 33) fresh 1 in fst (press 0 v) == Just 33 && n == 34))
  , ("左上へななめに集める並べ方は、2 × 3 の 720 通りの中でいちばん短い（横に順に並べるより短い）", near (cs mineO) (minOf (map cs (permutations [0 .. 5]))) 1e-12 && cs [0 .. 5] > minOf (map cs (permutations [0 .. 5])))
  , ("どの 2 字を入れかえても、これ以上は短くならない。字は 1 つも失わない", and [ meanCost (l3 U.// [(i, l3 U.! j), (j, l3 U.! i)]) 2 freq >= m3 - 1e-12 | i <- [0 .. 49], j <- [i + 1 .. 49] ] && sort (U.toList l3) == [0 .. 49] && m3 < meanCost (layout 0) 1 freq)
  , ("1 字にかかる時間：式と、9000 字の種つきの試しが合う", and (withSeed 44 (mapM (\(k, t) -> fmap (\a -> abs (a / pace k t - 1) < 0.04) (tryRun t 9000 k)) [ (k, t) | k <- [0, 1, 2], t <- [0.4, 0.7] ])))
  , ("速すぎても遅すぎても遅くなる。押すまでの平均より長い所に、いちばんよい速さがある", bt > rtM && bt < 1 && pace 1 0.33 > pace 1 bt && pace 1 1.4 > pace 1 bt && lateP 0.4 > lateP 0.6) ]
  where
    avg k = meanOf [ i2d (costOf i k) | i <- [0 .. 49] ]
    go0 way done v n = if done v || n > (99 :: Int) then (v, n) else go0 way done (litNext way v) (n + 1)
    walk i = let { (v1, n1) = go0 1 (\q -> lr q == i `div` colN) fresh 1; (_, v2) = press 1 v1; (v3, n2) = go0 1 (\q -> lc q == i `mod` colN) v2 (n1 + 1) } in (fst (press 1 v3), n2)
    p6 = [0.3, 0.24, 0.18, 0.13, 0.1, 0.05]
    cs o = sumOf [ at' p6 it 0 * i2d (i `div` 3 + i `mod` 3 + 2) | (i, it) <- ixs o ]
    mineO = map snd (sort (zip (sortOn (\a -> (a `div` 3 + a `mod` 3, a)) [0 .. 5 :: Int]) [0 .. 5]))
    l3 = layout 2
    m3 = meanCost l3 2 freq
    bt = bestT 1

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（町の掲示板：あたたかい灰色、さんご色、深い緑、ひまわり色）
type RGB = (Float, Float, Float)

board, kami, ink, coral, mori, hima, sora, kuri, aka, dimc, linec, okc, badc, panelc :: RGB
board = (226, 220, 209)                       -- 掲示板
kami = (255, 252, 245)                        -- 紙
panelc = kami
ink = (44, 42, 40)                            -- 文字
coral = (224, 98, 76)                         -- さんご
mori = (28, 98, 76)                           -- 深緑
hima = (244, 186, 44)                         -- ひまわり
sora = (62, 114, 168)                         -- 空
kuri = (128, 90, 66)                          -- 栗
aka = (172, 46, 32)                           -- 強い文字
dimc = (88, 82, 76)                           -- 小さい文字
linec = (212, 204, 192)
okc = (18, 96, 62)
badc = (170, 36, 24)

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

-- 掲示板の地：うすい丸・三角・四角の模様（ふつうの大きさのときは 1 回だけ作って使いまわす）
boardBg :: Env -> Picture
boardBg env = if envW env == 1280 && envH env == 800 then board1280 else boardOf (envW env) (envH env)

board1280 :: Picture
board1280 = boardOf 1280 800

boardOf :: Float -> Float -> Picture
boardOf w h = Pictures (boxA 255 board 0 0 w h : [ Translate x y tile | x <- takeWhile (< w) (iterate (+ 120) 0), y <- takeWhile (< h) (iterate (+ 80) 0) ])
  where
    g = colA 26 (120, 100, 76)
    tile = Color g (Pictures [Translate 20 20 (disc 5), Polygon [(56, 56), (65, 56), (65, 65), (56, 65)], Polygon [(100, 14), (106, 25), (94, 25)], Polygon [(20, 54), (26, 60), (20, 66), (14, 60)]])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 coral 0 18 12 28, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 456)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then aka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> RGB -> Picture     -- 1 枚の張り紙（見出しと、画びょうの色）
sheet x y w h ttl pin = Pictures
  [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) w h, roundA 255 kami 6 x y w h
  , dotA 60 (60, 46, 30) (x + w - 16) (y + 17) 12, dotA 255 pin (x + w - 18) (y + 14) 12, dotA 150 (255, 255, 255) (x + w - 20) (y + 12) 4
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L (w - 50) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

phase :: Double -> Double -> Int -> Int       -- 自動デモの番：時刻 t、1 つ per 秒、n 通りをくり返す
phase t per n = floorI (t / per) `mod` n

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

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
chipBoxes :: [String] -> [Box]
chipBoxes items = [ (l, 84, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) 30 ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Picture       -- 札を左から並べる（sel = 選んでいる番号。0 から）
drawChips items sel = Pictures [ Pictures [ roundA 255 (if i == sel then mori else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items)) ]

chipHit :: [String] -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items), inBox p b ]
-- ---- 形と模様（色だけに頼らないしるし）
markShape :: Int -> Float -> Float -> Float -> RGB -> Picture     -- k = 0 丸　1 四角　2 三角　3 ひし形　4 星　5 十字
markShape k x y r c = Pictures (map (Color (col c)) (markPolys k x y r))

markPolys :: Int -> Float -> Float -> Float -> [Picture]          -- しるしの形（へこんだ形は、へこみのない形に分ける）
markPolys k x y r = case k `mod` 6 of
  0 -> [Translate x y (disc r)]
  1 -> [Polygon (roundPts (r * 0.15) (x - r * 0.88) (y - r * 0.88) (r * 1.76) (r * 1.76))]
  4 -> [ Polygon (map at4 [(0, 0), star (2 * i - 1), star (2 * i), star (2 * i + 1)]) | i <- [0 .. 4] ]
  5 -> [Polygon (map at4 [(-1, -0.36), (1, -0.36), (1, 0.36), (-1, 0.36)]), Polygon (map at4 [(-0.36, -1), (0.36, -1), (0.36, 1), (-0.36, 1)])]
  q -> [Polygon (map at4 (if q == 2 then [(0, -1.1), (1.06, 0.8), (-1.06, 0.8)] else [(0, -1.2), (1.05, 0), (0, 1.2), (-1.05, 0)]))]
  where
    at4 (a, b) = (x + a * r, y + b * r)
    star :: Int -> (Float, Float)
    star i = let { q = if odd i then 0.52 else 1.2; a = i2f i * pi / 5 } in (q * sin a, -q * cos a)

markEdge :: Int -> Float -> Float -> Float -> RGB -> RGB -> Picture  -- ふちどりのある、しるし
markEdge k x y r c edge = Pictures [markShape k x y (r + max 1 (r * 0.16) * (if k `mod` 6 >= 2 then 1.4 else 0.7)) edge, markShape k x y (r - 0.3) c]

ringO :: Float -> Float -> RGB -> Float -> Float -> Picture       -- 中の空いた丸（太さ wt、直径 d）
ringO wt d c x y = ringAt 255 wt c x y d

patBox :: Int -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 模様つきの四角。k = 0 無地　1 ななめ線　2 点　3 横線　4 格子　5 逆のななめ線
patBox k x y w h c = patBoxG k x y w h c (mixCol c kami 0.62)

patBoxG :: Int -> Float -> Float -> Float -> Float -> RGB -> RGB -> Picture   -- 地の色も決める
patBoxG k0 x y w h c ground
  | w <= 0 || h <= 0 = Blank
  | k == 0 = boxA 255 c x y w h
  | otherwise = Pictures [boxA 255 ground x y w h, Color (col c) (Pictures (case k of { 1 -> up; 5 -> down; 4 -> up ++ down; 3 -> rows; _ -> dots }))]
  where
    k = k0 `mod` 6
    e = 2.12                                  -- 太さ 3 のななめ線の、横の半分の幅
    clipP ps = foldl' (flip cutBy) ps [\(a, _) -> a - x, \(a, _) -> x + w - a, \(_, b) -> b - y, \(_, b) -> y + h - b]
    poly' ps = [ Polygon q | let q = clipP ps, length q > 2 ]
    steps = takeWhile (< w + e) (iterate (+ 9) (-h))
    up = concat [ poly' [(x + i - e, y + h), (x + i + e, y + h), (x + i + h + e, y), (x + i + h - e, y)] | i <- steps ]
    down = concat [ poly' [(x + i - e, y), (x + i + e, y), (x + i + h + e, y + h), (x + i + h - e, y + h)] | i <- steps ]
    rows = concat [ poly' [(x, y + j - 1.5), (x + w, y + j - 1.5), (x + w, y + j + 1.5), (x, y + j + 1.5)] | j <- takeWhile (< h) (iterate (+ 8) 4) ]
    dots = concat [ poly' [ (x + i + 2.4 * cos a, y + j + 2.4 * sin a) | q <- [0 .. 7 :: Int], let a = i2f q * pi / 4 ]
                  | (r, j) <- zip [0 :: Int ..] (takeWhile (< h + 4) (iterate (+ 8) 5)), i <- takeWhile (< w + 4) (iterate (+ 10) (if odd r then 9 else 4)) ]
-- ---- かなの読み：画面の文字は ASCII だけなので、字を 1 つずつローマ字にする
kanaTab :: [(Char, String)]
kanaTab = zip "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをんーがぎぐげござじずぜぞだぢづでどばびぶべぼぱぴぷぺぽゃゅょ、。゛？［］"
  (words "a i u e o ka ki ku ke ko sa shi su se so ta chi tsu te to na ni nu ne no ha hi fu he ho ma mi mu me mo ya yu yo ra ri ru re ro wa o n - ga gi gu ge go za ji zu ze zo da ji zu de do ba bi bu be bo pa pi pu pe po ya yu yo , . \" ? [ ]")

hiraOf :: Char -> Char                        -- カタカナ → ひらがな
hiraOf c = if c >= 'ァ' && c <= 'ヶ' then toEnum (fromEnum c - 0x60) else c

-- 1 字ごとの読み（kanji = 漢字の読みの表。前の字、その字、次の字から決める）。きょ → k + yo、っ → 次の字のはじめの音、ことばの終わりの「は」→ wa
romaji :: (Char -> Char -> Char -> Maybe String) -> String -> [String]
romaji kanji s = go ' ' s
  where
    go _ [] = []
    go p (c : r) = one p c r : go c r
    base p c n = fromMaybe (fromMaybe [c] (kanji p c n)) (lookup (hiraOf c) kanaTab)
    one p c r
      | c == 'っ' || c == 'ッ' = case r of { (d : q) | (a : _) <- base c d (nxt q) -> if a == 'c' then "t" else [a]; _ -> "" }
      | c == 'は' && p /= ' ' && all (`elem` "、。") r = "wa"
      | hiraOf c `elem` "ゃゅょ" = drop (if hiraOf p `elem` "しちじ" then 1 else 0) (base p c (nxt r))
      | (d : _) <- r, hiraOf d `elem` "ゃゅょ" = let b = base p c d in take (length b - 1) b
      | otherwise = base p c (nxt r)
    nxt q = case q of { (d : _) -> d; _ -> ' ' }

noKanji :: Char -> Char -> Char -> Maybe String
noKanji _ _ _ = Nothing
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
