-- ============================================
-- 03 字幕の出し方 ─ 朝市で待ち合わせる 3 人の合成の会話に、字幕をつける。1 行の長さ、読む速さ、行の切れ目、出るまでの遅れを変える。
-- 1 画面は 2 行まで。出しておく時間 = 字の数 ÷ 読む速さ。前の字幕が消えるまで次は出ないので、読む速さがおそいと、話から遅れていく。
-- 声だけでなく、足音・ベル・笑い声も［ ］で書くと、何が起きたかが伝わる。会話の音は、話し手ごとに高さのちがう短い音で代用する。
-- 計算は日本語の字のまま。画面では、1 字ずつローマ字に直して見せる（- は、ことばのとちゅうで切れた所）。
-- 1〜3 行の切り方　← → 読む速さ　↑↓ 1 行の長さ　Z X 出るまでの遅れ　T 音の名前　クリックか Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

-- ★ 合成の会話：話しはじめる秒、話し手（−1 は物音）、ことば（| は切れ目）、画面に出す英語の意味
script0 :: [(Double, Int, String, String)]
script0 =
  [ (0.6, 0, "きょうの|朝市は、|いつもより|人が|多いね。", "The market is busier than usual today."), (4.0, -1, "［足音］", "footsteps"), (5.0, 1, "うん、|あっちの|角に、|焼きたての|パン屋さんが|来ているんだって。", "They say a fresh-bread baker is at that corner.")
  , (9.6, -1, "［自転車のベル］", "bicycle bell"), (10.6, 2, "わたしは|先に|花を|見てくるから、|あとで|時計台の|下で|会おう。", "I'll see the flowers first; meet later under the clock tower.")
  , (16.2, 0, "いいよ。|でも、|雨が|降りそうだから、|屋根の|ある|ほうに|しない？", "OK, but it may rain. Shall we meet under a roof?"), (21.4, -1, "［笑い声］", "laughter"), (22.6, 1, "じゃあ、|十時半に、|図書館の|入口で。", "Then half past ten, at the library entrance.") ]

readK :: Char -> Char -> Char -> Maybe String -- 漢字の読み（この会話の中だけ。前の字で変わるものもある）
readK p c _ = if c == '時' && p == '十' then Just "ji" else lookup c (zip "朝市人多角焼屋来先花見時計台下会雨降根十半図書館入口足音自転車笑声"
  (words "asa ichi hito oo kado ya ya ki saki hana mi to kei dai shita a ame fu ne juu han to sho kan iri guchi ashi oto ji ten sha wara goe"))

data Gl = Gl { gc :: !Char, gr :: !String, ge :: !Bool }     -- 1 字：もとの字、ローマ字、ことばの終わりか
type Tok = [Gl]

tokOf :: String -> [Tok]                      -- 切れ目で分ける
tokOf s = case break (== '|') s of { (a, _ : r) -> one a : tokOf r; (a, []) -> [one a] }
  where one a = [ Gl c r (i == length a - 1) | (i, (c, r)) <- ixs (zip a (romaji readK a)) ]

market :: [(Double, Int, [Tok])]
market = [ (t, k, tokOf s) | (t, k, s, _) <- script0 ]

glossOf :: Int -> String
glossOf i = case drop i script0 of { ((_, _, _, g) : _) -> g; _ -> "" }

lineText :: [Gl] -> String                    -- 1 行をローマ字で
lineText l = concat [ gr g ++ (if ge g && i < n then " " else "") | (i, g) <- ixs l ] ++ (if maybe True ge (listToMaybe (reverse l)) then "" else "-")
  where n = length l - 1

names, cuts :: [String]
names = ["Hana", "Sora", "Umi"]
cuts = ["cut by letter count", "cut between words", "between words, even lengths"]

bodyC :: Int -> RGB
bodyC i = at' [coral, sora, mori] i kuri

talkV, endT :: Double
talkV = 8                                     -- 話す速さ（1 秒に 8 字。この教材で決めた模型）
endT = 27                                     -- 会話の終わり

-- ---- 行の切り方
lenT :: [[a]] -> Int
lenT = sum . map length

rag :: [Int] -> Int -> Int                    -- 行のはしの空きの 2 乗の合計（小さいほど、そろっている）。行は長さの並びで渡す
rag ls lim = sum [ (lim - l) * (lim - l) | l <- ls ]

greedy, evenCut, chop :: Int -> [[a]] -> [[a]]
greedy lim ts = case ts of                    -- 入るだけ入れて、次の行へ
  [] -> [[]]
  (t0 : r) -> go t0 r
  where go cur xs = case xs of { [] -> [cur]; (w : r) | length cur + length w > lim && not (null cur) -> cur : go w r | otherwise -> go (cur ++ w) r }

evenCut lim ts = build 0                      -- そろえる：後ろから順に、残りをいちばんよく切る（動的計画法）
  where
    n = length ts
    lens = map length ts
    tab = foldr (\i acc -> cell i acc : acc) [(0, n)] [0 .. n - 1] :: [(Double, Int)]     -- i 番めからの（いちばん小さい空き, 次の切れ目）
    cell i acc = foldl' (\b c -> if fst c < fst b then c else b) (1 / 0, i + 1)
      [ (d * d + b, j + 1) | (j, len, (b, _)) <- zip3 [i ..] (takeWhile (<= lim) (drop 1 (scanl (+) 0 (drop i lens)))) acc, let d = i2d (lim - len) ]
    build i = if i >= n then [] else let j = max (i + 1) (snd (at' tab i (0, n))) in concat (take (j - i) (drop i ts)) : build j

chop lim ts = go (concat ts) where go s = if null s then [] else take lim s : go (drop lim s)     -- 字の数だけで切る

linesOf :: Int -> Int -> [[a]] -> [[a]]
linesOf way = case way of { 0 -> chop; 1 -> greedy; _ -> evenCut }

brokenN :: [[a]] -> [[a]] -> Int              -- とちゅうで切れたことばの数
brokenN ts ls = length [ () | p <- drop 1 (scanl (+) 0 (map length (take (length ls - 1) ls))), p `notElem` ends ]
  where ends = scanl (+) 0 (map length ts)

-- ---- 時間の計画：2 行ずつの画面に分け、前が消えてから次を出す
data Opt = Opt { cut, rate, lim :: !Int, late :: !Double, named :: !Bool } deriving Eq
data Cue = Cue { cWho, cSrc :: !Int, cLines :: ![[Gl]], cN :: !Int, said, cOnT, cOff :: !Double, cBroken :: !Int }

opt0 :: Opt
opt0 = Opt 2 6 14 0 True

plan :: Opt -> [Cue]
plan o = go 0 [ (i, s) | (i, s@(_, who, _)) <- ixs market, who >= 0 || named o ]
  where
    go _ [] = []
    go free ((i, (t, who, ts)) : r) = let { ls = linesOf (cut o) (lim o) ts; (cs, f) = pages (brokenN ts ls) 0 free ls; pages _ _ fr [] = ([], fr); pages b p fr q =
      let { (two, rest') = splitAt 2 q; n = lenT two; sd = t + i2d p / talkV; on = max (sd + late o) fr; off = on + maximum [i2d n / i2d (rate o), i2d n / talkV, 0.8]; (more, f') = pages 0 (p + n) off rest' } in (Cue who i two n sd on off b : more, f') } in cs ++ go f r

lag :: Cue -> Double
lag c = cOnT c - said c

data World = World { opt :: !Opt, cues :: ![Cue], now, clock :: !Double, com :: !Com }

start03 :: World
start03 = World opt0 (plan opt0) 0 0 com0

setOpt :: Opt -> World -> World
setOpt o w = if o == opt w then w else w { opt = o, cues = plan o }

main :: IO ()
main = runSketch (sketch "117-03 Captions" start03)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> runW com w (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "captions" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w, []) }

endOf :: World -> Double
endOf w = foldl' (\_ c -> max endT (cOff c)) endT (cues w) + 1.5

step :: Double -> World -> (World, [Snd])
step dt w0 = (w, bellsIn before t1)
  where
    t = now w0 + dt
    (before, t1) = if t > endOf w0 then (0, 0) else (now w0, t)
    ck = clock w0 + dt
    w1 = w0 { now = t1 }
    w = if cAuto (com w0) then setOpt (at' [Opt 2 6 14 0 True, Opt 0 6 14 0 True, Opt 2 4 14 0 True, Opt 2 6 18 2 False] (phase ck 9 4) opt0) w1 { clock = ck } else w1

bellsIn :: Double -> Double -> [Snd]             -- 時刻 a から b までに始まる音
bellsIn a b = concat [ if who >= 0 then voice t who ts else if t >= a && t < b then noise' k else [] | (k, (t, who, ts)) <- ixs market ]
  where
    voice t who ts = [ Blip (at' [330, 247, 415] who 330 * (1 + 0.03 * i2d (n `mod` 3))) (0.7 * i2d n / talkV) 0.35 Tri 0 | (p, n) <- zip (scanl (+) 0 (map length ts)) (map length ts), let q = t + i2d p / talkV, q >= a, q < b ]
    noise' k = case k of
      1 -> [ Blip 105 0.07 0.6 Tri (i2d i * 0.24) | i <- [0 .. 3 :: Int] ]
      3 -> [ Blip 1500 0.3 0.25 Sin (i2d i * 0.3) | i <- [0, 1 :: Int] ]
      _ -> [ Blip (520 - 30 * i2d i) 0.09 0.3 Tri (i2d i * 0.14) | i <- [0 .. 4 :: Int] ]

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = let w1 = w { com = firstClick (com w) } in case chipHit cuts p of
      Just c -> setOpt o { cut = c } w1 { com = (com w1) { cAuto = False } }
      _ -> w1
  | otherwise = case k of
      Ch 'a' -> w { com = (com w) { cAuto = not (cAuto (com w)) } }
      Ch 'r' -> start03 { com = (com w) { cAuto = True } }
      Ch 'q' -> w { com = toggleSound (com w) }
      ArrR -> set o { rate = clampI (rate o + 1) 3 10 }
      ArrL -> set o { rate = clampI (rate o - 1) 3 10 }
      ArrU -> set o { lim = clampI (lim o + 1) 10 22 }
      ArrD -> set o { lim = clampI (lim o - 1) 10 22 }
      Ch 'x' -> set o { late = clampv (late o + 0.5) 0 4 }
      Ch 'z' -> set o { late = clampv (late o - 0.5) 0 4 }
      Ch 't' -> set o { named = not (named o) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> set o { cut = digitOf k - 1 }
      _ -> w
  where
    o = opt w
    set q = setOpt q w { com = (com w) { cAuto = False } }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Captions" "1-3 line cutting   LEFT RIGHT reading speed   UP DOWN line length   Z X delay   T sound names   click or Q sound   A auto   R restart   S save"
  , drawChips cuts (cut (opt w)), drawStage w 30 y wd sh, drawTime w 30 (y + sh + 16) wd (h - sh - 16), drawSet w (wd + 50) y (envW env - wd - 80) h
  , soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]
  where { (y, wd, h) = (126, envW env * 0.64, envH env - 172); sh = h * 0.68 }

sayingLen :: [Tok] -> Double                  -- 話すのにかかる秒
sayingLen ts = i2d (lenT ts) / talkV

drawStage :: World -> Float -> Float -> Float -> Float -> Picture     -- 朝市の広場と、字幕
drawStage w x y wd h = Pictures [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) wd h, clipBox x y wd h 6 (back ++ concatMap stall [0 .. 3] ++ concatMap person [0 .. 2] ++ noises), maybe Blank caption cue ]
  where
    t = now w
    ev = find (\(_, (a, _, ts)) -> t >= a && t < a + max 1 (sayingLen ts)) (ixs market)
    cue = find (\c -> t >= cOnT c && t < cOff c) (cues w)
    back = [ boxA 255 (214, 228, 232) x y wd h, boxA 255 (226, 210, 182) x (y + h * 0.56) wd h ]
    stall i =
      let { bx = x + wd * (0.03 + i2f i * 0.25); bw = wd * 0.2; by = y + h * 0.2 }
      in [ boxA 255 kuri (bx + 6) (by + 20) 6 (h * 0.38), boxA 255 kuri (bx + bw - 12) (by + 20) 6 (h * 0.38), roundA 255 (mixCol kuri kami 0.4) 4 bx (y + h * 0.44) bw (h * 0.13) ]
         ++ [ Pictures [boxA 255 c (bx + i2f k * bw / 6) by (bw / 6 + 0.5) (h * 0.09 - 7), roundA 255 c 7 (bx + i2f k * bw / 6) by (bw / 6 + 0.5) (h * 0.09)] | k <- [0 .. 5 :: Int], let c = if odd k then kami else at' [coral, mori, hima, sora] i coral ]
         ++ [ markShape ((i + k) `mod` 5) (bx + 16 + i2f k * ((bw - 30) / 6)) (y + h * 0.42) 7 (at' [hima, coral, kami, mori] ((k + i) `mod` 4) hima) | k <- [0 .. 6] ]
    person i =
      let { px = x + wd * (0.24 + i2f i * 0.26); py = y + h * 0.8 + (if i == 1 then 8 else 0); s = h * 0.5; by = py - s - 40 }
      in folk px py s (bodyC i) (at' [4, 1, 2] i 0) (if i == 2 then -1 else 1)
         : concat [ [balloon (px + 16) by 86 36 kami (px + 12) (py - s * 0.92), voiceBars (px + 32) (by + 18) (bodyC i) t] | Just (_, (_, who, _)) <- [ev], who == i ]
    noises = case ev of
      Just (1, (a, _, _)) -> [ ell (220 - 40 * i2f i) (90, 74, 56) (x + wd * (0.9 - 0.045 * i2f (min 4 (floorI ((t - a) * 4)))) + i2f i * 24) (y + h * 0.79 + i2f (i `mod` 2) * 12) 18 9 | i <- [0 .. 4 :: Int] ]
      Just (k, (_, who, _)) | who < 0 -> let { cx = x + wd * (if k == 3 then 0.9 else 0.5); cy = y + h * 0.34 } in [ linePA 255 3 aka (arcPts cx cy d d (-0.8) 0.8) | i <- [0 .. 2 :: Int], let d = 30 + i2f i * 22 ] ++ [ markEdge (if k == 3 then 0 else 4) cx cy 11 hima ink ]
      _ -> []
    caption c =
      let { ls = map lineText (cLines c); gl = "(" ++ glossOf (cSrc c) ++ ")"; fs = 18; lh = 26; bw = maximum (textW gl 14 : map (`textW` fs) ls) + 30; bh = i2f (length ls) * lh + 36
          ; bx = x + wd / 2 - bw / 2 + 40; by = y + h - bh - 10; who = cWho c; tc = if who < 0 then hima else kami }
      in Pictures (
        [ roundA 232 (24, 24, 24) 8 (bx - 92) by (bw + 92) bh ]
        ++ (if who >= 0 then [markShape (at' [4, 1, 2] who 0) (bx - 74) (by + bh / 2) 9 (mixCol (bodyC who) kami 0.35), say (at' names who "") (bx - 58) (by + bh / 2 + 6) kami 16 L] else [say "sound" (bx - 74) (by + bh / 2 + 6) hima 16 L])
        ++ [ say l (bx + 8) (by + 6 + (i2f i + 0.76) * lh) tc fs L | (i, l) <- ixs ls ]
        ++ [ say gl (bx + 8) (by + bh - 10) (184, 176, 166) 14 L ])

drawTime :: World -> Float -> Float -> Float -> Float -> Picture     -- 上 = 話している時間、下 = 字幕が出ている時間
drawTime w x y wd h = Pictures (
  [ sheet x y wd h "Speech and caption times (slanted line = delay)" hima, say "speech" (x + 14) (a + 16) ink 14 L, say "caption" (x + 14) (b + 16) ink 14 L ]
  ++ [ patBox (pat who) (tx t) a (max 5 (d2f (sayingLen ts) * (wd - 94) / d2f end)) 22 (bodyC who) | (t, who, ts) <- market ]
  ++ [ Pictures [patBox (pat (cWho c)) (tx (cOnT c)) b (max 3 (tx (cOff c) - tx (cOnT c) - 2)) 22 (bodyC (cWho c)), seg 255 1.5 (if lag c > 2 then aka else dimc) (tx (said c)) (a + 23) (tx (cOnT c)) (b - 1)] | c <- cues w ]
  ++ [ seg 255 2 ink (tx (now w)) (y + 34) (tx (now w)) (y + h - 22) ]
  ++ [ say (show t ++ " s") (tx (i2d t)) (y + h - 8) dimc 14 C | t <- takeWhile ((<= end) . i2d) [0 :: Int, 5 ..] ])
  where
    end = endOf w
    tx t = x + 74 + (wd - 94) * d2f (t / end)
    (a, b) = (y + 44, y + h - 48)
    pat who = if who < 0 then 2 else at' [0, 1, 3] who 0

drawSet :: World -> Float -> Float -> Float -> Float -> Picture
drawSet w x y wd h = Pictures (
  [ sheet x y wd h "Caption settings now" sora ]
  ++ [ Pictures [say a (x + 18) yy dimc 14 L, say b (x + wd - 18) yy ink 15 R, hbar (x + 18) (yy + 10) (wd - 36) 10 v c]
     | (i, (a, b, v, c)) <- ixs [("reading speed", show (rate o) ++ " letters / s", (i2d (rate o) - 3) / 7, mori), ("line length", "up to " ++ show (lim o) ++ " letters", (i2d (lim o) - 10) / 12, sora), ("delay before showing", fmtN (late o) 1 ++ " s", late o / 4, coral)], let yy = y + 62 + i2f i * 52 ]
  ++ [ Pictures [say a (x + 18) (y0 + i2f i * 34) dimc 14 L, say b (x + wd - 18) (y0 + i2f i * 34) (if bad then badc else okc) 16 R]
     | (i, (a, b, bad)) <- ixs [("largest delay", fmtN mx 1 ++ " s", mx > 3), ("words cut in the middle", show br, br > 0), ("sounds not written", if named o then "0" else "3", not (named o))] ]
  ++ [ sayFit "Compare the cuts (2nd utterance)" (x + 18) (y0 + 122) ink 14 L (wd - 36) ]
  ++ concat [ roundA 255 (if k == cut o then (250, 228, 160) else (240, 234, 224)) 5 (x + 14) yb (wd - 28) 65 : say (show (k + 1)) (x + 22) (yb + 20) dimc 14 L : [ sayFit (lineText l) (x + 40) (yb + 20 + i2f i * 20) ink 14 L (wd - 60) | (i, l) <- ixs (take 3 (linesOf k (lim o) second)) ]
            | k <- [0 .. 2], let yb = y0 + 134 + i2f k * 70 ]
  ++ [ sayBox "Every word at this speed makes captions late. People and places decide what to give up." (x + 18) (y0 + 358) (wd - 36) dimc | h > 610 ])
  where
    o = opt w
    ls = map lag (cues w)
    mx = maxOf ls
    br = sum (map cBroken (cues w))
    y0 = y + 220
    second = case drop 2 market of { ((_, _, ts) : _) -> ts; _ -> [] }

-- ---------- やってみよう ----------
-- 1. 音を切ったまま見よう。T で音の名前を消すと、何が分からなくなる？
-- 2. 読む速さを 4 にすると、最後の約束「十時半」（juujihan）はいつ出る？
-- 3. 1 の切り方で、いちばん読みにくい行をさがそう
-- 4. ★ script0 に、自分の会話を足そう（ことばの切れ目に | を入れる。漢字を使ったら readK に読みを足す）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの行も長さの上限まで、1 画面は 2 行まで", and [ length (cLines q) <= 2 && all (\l -> not (null l) && length l <= lim o) (cLines q) | (o, c) <- runs, q <- c ])
  , ("ことばは 1 つも欠けず、順番も同じ", and [ map gc (concatMap (concat . cLines) c) == map gc (concat (concat texts)) | (_, c) <- runs ])
  , ("1 秒に出る字は、読む速さをこえない", and [ i2d (cN q) / (cOff q - cOnT q) <= i2d (rate o) + 1e-9 | (o, c) <- runs, q <- c ])
  , ("字幕は重ならず、話より先に出ない", and [ cOnT q >= said q + late o - 1e-9 | (o, c) <- runs, q <- c ] && and [ cOnT q >= cOff p - 1e-9 | (_, c) <- runs, (p, q) <- zip c (drop 1 c) ])
  , ("ことばの切れ目で切る方法は、ことばを割らない（字の数だけの方法は割る）", and [ brokenN t (linesOf way l t) == 0 | way <- [1, 2], l <- [10, 14, 22], t <- texts ] && any (\t -> brokenN t (linesOf 0 10 t) > 0) texts)
  , ("そろえる切り方は、全部の切り方の中でいちばん空きがそろう", and [ e == brute l t && e <= rag (map length (greedy l t)) l | t <- texts, l <- [10, 13, 16], let e = rag (map length (evenCut l t)) l ])
  , ("読む速さがはやいほど、遅れは大きくならない。話す速さと同じなら、物音のほかで遅れない", and (zipWith (\a b -> b <= a + 1e-9) lags (drop 1 lags)) && maxOf (take 1 lags) > 3 && maxOf (drop 4 lags) < 0.5) ]
  where
    texts = [ t | (_, _, t) <- market ]
    runs = [ (o, plan o) | way <- [0, 1, 2], l <- [10, 14, 22], r <- [3, 6, 10], let o = Opt way r l (i2d way) True ]
    lags = [ maxOf (map lag (plan opt0 { rate = r })) | r <- [3, 4, 5, 6, 8] ]
    brute l t = foldl' min maxBound [ rag c l | c <- splits (map length t), all (<= l) c ]
    splits ls = case ls of { [] -> [[]]; [a] -> [[a]]; (a : b : r) -> map (a :) (splits (b : r)) ++ splits (a + b : r) }     -- 切り方の全部（行の長さの並び）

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
-- ---- 絵の道具：人・ふきだし・矢印のしるし
folk :: Float -> Float -> Float -> RGB -> Int -> Float -> Picture     -- 合成の人（顔はかかない）。(x, y) = 足もと、s = 背の高さ、k = 胸のしるしの形、look = 向き（−1〜1）
folk x y s c k look = Pictures
  [ ell 40 (60, 46, 30) x y (s * 0.42) (s * 0.09), leg (-0.11), leg 0.025
  , roundA 255 c (s * 0.1) (x - s * 0.09) (y - s * 0.68) (s * 0.34) (s * 0.44)
  , ell 255 (236, 208, 178) hx (y - s * 0.82) (s * 0.27) (s * 0.29), polyA 255 (mixCol kuri ink 0.5) (arcPts hx (y - s * 0.85) (s * 0.3) (s * 0.28) pi (2 * pi)), markShape k x (y - s * 0.48) (s * 0.075) kami ]
  where { hx = x + look * s * 0.02; leg a = roundA 255 (mixCol c ink 0.45) (s * 0.03) (x + s * a) (y - s * 0.3) (s * 0.085) (s * 0.3) }

balloon :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- ふきだし。(tx, ty) = しっぽの先
balloon x y w h c tx ty = Pictures [polyA 255 c [(x + w * 0.36, y + h - 2), (x + w * 0.5, y + h - 2), (tx, ty)], roundA 255 c 12 x y w h]

handMark :: Float -> Float -> Float -> RGB -> Picture              -- 矢印のしるし（先が (x, y)）
handMark x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[a, b, d], [a, d, g], [a, g, i], [d, e, f, g]])), lineP 1.6 kami (map p [a, b, d, e, f, g, i, a]) ]
  where { p (u, v) = (x + u * s, y + v * s); a = (0, 0); b = (0, 1); d = (0.26, 0.77); e = (0.45, 1.14); f = (0.61, 1.06); g = (0.43, 0.7); i = (0.76, 0.69) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo = arrowA 255

arrowA :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture      -- 透明度つきの矢印
arrowA al x1 y1 x2 y2 c sw = Pictures [ seg al sw c x1 y1 (x2 - u * s) (y2 - v * s), polyA al c [(x2, y2), (x2 - u * s - v * s * 0.6, y2 - v * s + u * s * 0.6), (x2 - u * s + v * s * 0.6, y2 - v * s - u * s * 0.6)] ]
  where { d = max 0.001 (dist2 (x1, y1) (x2, y2)); u = (x2 - x1) / d; v = (y2 - y1) / d; s = 5 + sw * 2 }

voiceBars :: Float -> Float -> RGB -> Double -> Picture            -- 声のしるし（5 本の棒がゆれる）。t = 時刻
voiceBars x y c t = Pictures [ roundA 255 c 3 (x + i2f k * 12) (y - a / 2) 6 a | k <- [0 .. 4 :: Int], let a = d2f (5 + 9 * abs (sin (t * 7 + i2d k * 1.3))) ]
-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool } -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

firstClick, toggleSound :: Com -> Com         -- 最初のクリックで音が入る。Q で入り切り
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then mori else dimc) 14 L

-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
data Kind = Sin | Tri deriving Eq             -- 波の形（三角波は、奇数倍の 5 つの成分）
data Snd = Blip Double Double Double Kind Double   -- 短い音：高さ、秒、音量 0〜1、波の形、何秒後か

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす（自動テスト中は鳴らさない）
runW com old (w, ss) = w `seq` do
  unless isTestMode (wakeSound (com old) (com w))
  unless (isTestMode || not (cOn (com w)) || null ss) (playMix ss)
  pure w

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (wavOf (mixSnd ss)))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixSnd :: [Snd] -> U.Vector Double            -- 1 回に渡された音を、時刻のずれもふくめて 1 つの波にまぜる
mixSnd ss = U.map (* (1.2 / top)) y
  where
    y = U.generate (floorI (22050 * maxOf [ dur + after | Blip _ dur _ _ after <- ss ])) (\i -> let t = i2d i / 22050 in sumOf (map (at1 t) ss))
    top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    at1 t (Blip f0 dur vol kind after)        -- 直線で大きく、直線で小さく
      | u <= 0 || u >= dur = 0
      | otherwise = min 0.6 vol * env * wave
      where
        u = t - after
        a = min 0.02 (dur / 3)
        env = if u < a then u / a else (dur - u) / (dur - a)
        ph = 2 * pi * clampv f0 60 4000 * u
        wave = if kind == Sin then sin ph else 8 / (pi * pi) * (sin ph - sin (3 * ph) / 9 + sin (5 * ph) / 25)

wavOf :: U.Vector Double -> BB.Builder        -- 16 ビット・モノラルの WAV
wavOf x = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 22050, w32 44100, BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * master) (-0.1) 0.1))) <> r) mempty x ]
  where
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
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
