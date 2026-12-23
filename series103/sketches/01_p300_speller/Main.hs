-- ============================================
-- 01 P300 スペラー ─ 文字の表の行と列が、でたらめな順に 1 本ずつ光る。ねらった文字をふくむ行・列が光ったときだけ、約 300 ms あとに
-- 小さな山（P300 の模型）が出る。12 本（6 行 + 6 列）を 1 周として何周もくり返し、点数を足して、いちばん大きい行と列の交点を選ぶ。
-- くり返すほど正答率は上がるが、1 文字に時間がかかる。P300 が「信号として」どう見えるかは series99 の 06 へ
-- 配慮：画面の行・列は本当の速さでは光らせない（1.2 秒に 1 本、うすく・なめらかに明るくなるだけ。計算の中の順番は下の図に出す）
-- 文字をクリック ねらう文字　↑↓ くり返しの回数　← → 早送り　A 自動で打つ　C 消す　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sort)
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Sequence as Seq
import Data.Foldable (toList)

table :: String                               -- 6 × 6 の表
table = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"

autoWord :: String                            -- ★ 自動で打つ言葉（表にある文字だけ）
autoWord = "BRAIN2ART"

p3Uv, bgA, bgP :: Double
p3Uv = 7                                      -- ★ P300 の模型の高さ [µV]
bgA = 6                                       -- 背景の脳波：α の量 [µV]
bgP = 7                                       -- 背景の脳波：1/f ノイズの量 [µV]

soa, nEp, maxRep :: Int
soa = 44                                      -- 光と光の間隔 [点]（44 点 = 176 ms。12 本で 1 周 約 2.1 秒）
nEp = 200                                     -- 切り出す長さ（200 点 = 800 ms）
maxRep = 12                                   -- くり返しの上限

-- ---- 模型：背景の脳波は止めずに作りつづけ、ねらった行・列が光るたびに、300 ms あとの山を足す（山どうしは重なってもよい）
p3Shape :: Int -> Double
p3Shape i = let ms = i2d i * 1000 / fsHz in exp (-0.5 * sq ((ms - 300) / 50))

template :: Vec                               -- 平均 0 にした山の形
template = let o = U.generate nEp p3Shape in U.map (subtract (meanV o)) o

shuffle12 :: R [Int]                          -- 0〜11 をでたらめな順に（うしろから入れかえる）
shuffle12 = fmap U.toList (go 11 (U.enumFromN 0 12))
  where go i a = if i <= 0 then pure a else rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- 1 文字ぶんの記録。線の番号 0〜5 = 行、6〜11 = 列。lvSum は線ごとの点数、lvAvg は（ほか, ねらい）の波形の和、lvCnt はその回数
data Letter = Letter
  { lvWant :: !Int, lvAl :: !Rhythm, lvPk :: !Pink, lvT, lvDone :: !Int, lvSig :: !(Seq.Seq Double), lvOrder :: !(U.Vector Int)
  , lvSum :: !Vec, lvAvg0, lvAvg1 :: !Vec, lvCnt0, lvCnt1 :: !Int }

letterNew :: Int -> R Letter
letterNew want = do
  white <- noises 2 300
  let (_, !al) = rhythmRun (rhythmNew 10 6) (white 0)
      (_, !pk) = pinkRun pinkNew (white 1)
      zero = U.replicate nEp 0
  pure (Letter want al pk 0 0 Seq.empty U.empty (U.replicate 12 0) zero zero 0 0)

isHit :: Int -> Int -> Bool                   -- ねらいが want のとき、線 ln はねらいをふくむか
isHit want ln = if ln < 6 then ln == want `div` 6 else ln - 6 == want `mod` 6

-- n 点進める。12 本ごとに新しい順番をくじ引きし、800 ms たまった光から点数を足す（くじ引きの場所で区切って進める）
letterRun :: Double -> Int -> Letter -> R Letter
letterRun amp n r
  | n <= 0 = pure r
  | otherwise = do
      let cyc = soa * 12
          m = min n (cyc - lvT r `mod` cyc)
      new <- if lvT r `mod` cyc == 0 then shuffle12 else pure []
      white <- noises 2 m
      let order = lvOrder r U.++ U.fromList new
          (a, !al) = rhythmRun (lvAl r) (white 0)
          (p, !pk) = pinkRun (lvPk r) (white 1)
          bump t = let f = t `div` soa in sum' [ amp * p3Shape (t - k * soa) | k <- [max 0 (f - 4) .. f], isHit (lvWant r) (order U.! k) ]
          v = U.izipWith (\i x y -> bgA * x + bgP * y + bump (lvT r + i)) a p
          r' = scoreUp r { lvAl = al, lvPk = pk, lvT = lvT r + m, lvSig = lvSig r <> Seq.fromList (U.toList v), lvOrder = order }
      r' `seq` letterRun amp (n - m) r'

scoreUp :: Letter -> Letter                   -- 記録がたまった光の点数を足す
scoreUp r
  | lvDone r < U.length (lvOrder r) && lvT r >= s0 + nEp = scoreUp r'
  | otherwise = r
  where
    s0 = lvDone r * soa
    ln = lvOrder r U.! lvDone r
    ep = seqSlice s0 nEp (lvSig r)
    ep0 = U.map (subtract (meanV ep)) ep
    r1 = r { lvDone = lvDone r + 1, lvSum = U.accum (+) (lvSum r) [(ln, vecDot template ep)] }
    r' = if isHit (lvWant r) ln then r1 { lvAvg1 = U.zipWith (+) (lvAvg1 r) ep0, lvCnt1 = lvCnt1 r + 1 } else r1 { lvAvg0 = U.zipWith (+) (lvAvg0 r) ep0, lvCnt0 = lvCnt0 r + 1 }

seqSlice :: Int -> Int -> Seq.Seq Double -> Vec
seqSlice i n = U.fromList . toList . Seq.take n . Seq.drop i

choose :: Vec -> Int                          -- 36 個のマスの点数 = 行の点 + 列の点。いちばん大きいマス
choose s = argMaxV (U.generate 36 (\c -> ix s (c `div` 6) + ix s (6 + c `mod` 6)))

-- 種つきで nLetter 文字を打ち、1 周・2 周・… で決めたときの正答率
accuracyByRep :: Int -> Double -> Int -> Vec
accuracyByRep seed amp nLetter = U.map (/ i2d nLetter) (withSeed seed (go nLetter (U.replicate maxRep 0)))
  where
    go k ok | k <= 0 = pure ok
            | otherwise = do
                r0 <- rndInt 36 >>= letterNew
                hits <- laps 1 r0 []
                let !ok' = U.zipWith (+) ok (U.fromList (reverse hits))
                go (k - 1) ok'
    laps q r acc | q > maxRep = pure acc
                 | otherwise = do
                     r' <- letterRun amp (pointsFor q - lvT r) r   -- q 周ぶんの点数がそろう時刻まで
                     let !h = if choose (lvSum r') == lvWant r' then 1 else 0 :: Double
                     laps (q + 1) r' (h : acc)

pointsFor :: Int -> Int                       -- rep 周の点数がそろうまでの点の数
pointsFor rep = (rep * 12 - 1) * soa + nEp

letterSec :: Int -> Double                    -- rep 周で 1 文字を決めるのにかかる時間 [秒]
letterSec rep = i2d (pointsFor rep) / fsHz

accCurve :: Vec                               -- 60 文字の試し打ち（種つき）
accCurve = accuracyByRep 11 p3Uv 60

data Snap = Snap { snC, snWant, snT, snCnt0, snCnt1 :: !Int, snOrder :: ![Int], snSig, snAvg0, snAvg1 :: !Vec }   -- 右の図に出す 1 周ぶん

data World = World
  { wWant, wReps, wSpeed, wAutoPos :: !Int, wAuto :: !Bool, wAcc, wClock, wSnapAt :: !Double, wRng :: !Word32, wLet :: !Letter
  , wTyped, wMsg :: !String, wOk, wAll :: !Int, wBars :: !Vec, wSnap :: !(Maybe Snap) }

indexOf :: Char -> Int
indexOf ch = headOr 0 [ i | (i, c) <- zip [0 ..] table, c == ch ]

autoAt :: Int -> Int
autoAt k = indexOf (at' autoWord k 'A')

newLetter :: Int -> World -> World
newLetter want w = let (l, rng) = runSeed (wRng w) (letterNew want) in w { wWant = want, wLet = l, wRng = rng }

clearText :: World -> World
clearText w = newLetter (if wAuto w then autoAt 0 else wWant w) w { wTyped = "", wOk = 0, wAll = 0, wAutoPos = 0, wMsg = "", wSnap = Nothing }

world0 :: World
world0 = clearText World { wWant = 1, wReps = 5, wSpeed = 4, wAutoPos = 0, wAuto = True, wAcc = 0, wClock = 0, wSnapAt = 0, wRng = seedOf 1031, wLet = withSeed 1 (letterNew 1)
                         , wTyped = "", wMsg = "", wOk = 0, wAll = 0, wBars = U.replicate 12 0, wSnap = Nothing }

main :: IO ()
main = runSketch (sketch "103-01 P300 speller" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (U.sum accCurve `seq` pure world0)
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = snapUp w2 { wBars = U.imap (\i b -> b + 0.08 * ((if mx > mn then (ix s i - mn) / (mx - mn) else 0) - b)) (wBars w2) }   -- 棒はなめらかに動かす
  where
    acc = wAcc w0 + fsHz * i2d (wSpeed w0) * min 0.05 (realToFrac dt)
    n = floorI acc
    w1 = w0 { wAcc = acc - i2d n, wClock = wClock w0 + realToFrac dt }
    w2 = feed n w1
    s = lvSum (wLet w2)
    mx = maxV s
    mn = minV s

feed :: Int -> World -> World                 -- n 点進める。決まった回数がたまったら 1 文字を決める
feed n w
  | n <= 0 = w
  | lvT l < goal = w1
  | otherwise = feed (n - m) next
  where
    goal = pointsFor (wReps w)
    m = max 1 (min n (goal - lvT (wLet w)))
    (l, rng) = runSeed (wRng w) (letterRun p3Uv m (wLet w))
    w1 = w { wLet = l, wRng = rng }
    got = choose (lvSum l)
    ok = got == lvWant l
    name c = [at' table c '?']
    pos = (wAutoPos w + 1) `mod` length autoWord
    typed = wTyped w ++ name got
    w2 = w1 { wTyped = forceList (drop (length typed - 24) typed), wAll = wAll w + 1, wOk = wOk w + fromEnum ok, wMsg = "wanted " ++ name (lvWant l) ++ " -> judged " ++ name got ++ (if ok then " (correct)" else " (wrong)") }
    next = if wAuto w then newLetter (autoAt pos) w2 { wAutoPos = pos } else newLetter (wWant w) w2

-- 右の図は、等倍ならそのまま、早送りのときは 2.5 秒に 1 回だけ描きかえる（ちらつかせないため）
snapUp :: World -> World
snapUp w
  | wSpeed w == 1 || (late && cyc >= 0) = w { wSnap = Just sn, wSnapAt = wClock w }
  | otherwise = w
  where
    l = wLet w
    spanN = soa * 12
    cyc = lvT l `div` spanN - (if wSpeed w > 1 then 1 else 0)
    late = maybe True (const (wClock w - wSnapAt w > 2.5)) (wSnap w)
    c = min (wReps w - 1) (max 0 cyc)
    avg v k = U.map (/ i2d (max 1 k)) v
    !sn = Snap c (lvWant l) (lvT l) (lvCnt0 l) (lvCnt1 l) (forceList (U.toList (U.take 12 (U.drop (12 * c) (lvOrder l))))) (seqSlice (c * spanN) spanN (lvSig l)) (avg (lvAvg0 l) (lvCnt0 l)) (avg (lvAvg1 l) (lvCnt1 l))

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "P300 speller (model): rows and columns light up; find the letter that is wanted"
      ("click: letter to aim at   up/down: rounds (" ++ show reps ++ ")   left/right: fast forward (x" ++ show (wSpeed w) ++ ")   A: type by itself (" ++ (if wAuto w then "on" else "off") ++ ")   C: clear   R: reset   S: save")
  -- 左：文字の表。明るくなる行・列は「絵」で、1.2 秒に 1 本・うすく
  , Pictures (map cell [0 .. 35])
  , Pictures [ Pictures [ barH skyC (x0 + 6 * sz + 8) (y0 + i2f i * sz + 22) 60 14 (ix (wBars w) i)
                        , Color (col lineC) (rectTL bx (y0 + 6 * sz + 8) 14 44), Color (col skyC) (rectTL bx (y0 + 6 * sz + 52 - hh) 14 hh) ]
             | i <- [0 .. 5], let bx = x0 + i2f i * sz + 22, let hh = 44 * d2f (clampv (ix (wBars w) (6 + i)) 0 1) ]
  , notes 50 558 20 dimC [ "magenta: wanted   green dot: best now   blue bars: scores", "The screen does NOT flash at the real speed (1 line per", "1.2 s, faint). The real order is drawn at the lower right" ]
  , note "typed" 50 634 dimC, noteS 24 (if null (wTyped w) then "-" else wTyped w) 120 638 mintC
  , note (if null (wMsg w) then "measuring the first letter ..." else wMsg w) 50 664 inkC
  , note ("score " ++ show (wOk w) ++ " / " ++ show (wAll w) ++ (if wAll w > 0 then " (" ++ fmtN (100 * i2d (wOk w) / i2d (wAll w)) 0 ++ " %)" else "") ++ "   chance: 1/36 = 2.8 %") 50 688 inkC
  , noteS 15 (fmtN secL 1 ++ " s per letter, accuracy " ++ fmtN (100 * pA) 0 ++ " %") 50 714 mintC
  , noteS 15 ("-> " ++ fmtN (itrPerMin 36 pA secL) 1 ++ " bit/min") 50 736 mintC
  -- 右上：平均した波形
  , plotAxes g "time after the light [ms]" "averaged waves [uV]" [0, 300, 800] [-12, 0, 12]
  , maybe Blank (\s -> Pictures [ if snCnt0 s > 0 then wave dimC 1.5 (snAvg0 s) else Blank, if snCnt1 s > 0 then wave mageC 2.5 (snAvg1 s) else Blank ]) (wSnap w)
  , note ("magenta: wanted (" ++ cnt snCnt1 ++ ")  gray: rest (" ++ cnt snCnt0 ++ ")") 590 384 dimC
  -- 右上 2：くり返しと正答率・速さ
  , plotAxes g2 "rounds" "accuracy (blue), bit/min" [0, 3, 6, 9, 12] [0, 0.5, 1]
  , curveXY g2 skyC 2.5 (zip [1 ..] (U.toList accCurve)), curveXY g2 mintC 2.5 (zip [1 ..] (map (/ top) rpm))
  , vLine g2 (col ambrC) 1 (i2d reps)
  , note ("green top = " ++ fmtN top 0 ++ " bit/min") 980 384 dimC
  -- 右下：計算の中の光の順番と脳波
  , note ("order of the lights in the model (12 lines, " ++ fmtN (i2d spanN / fsHz) 1 ++ " s): round " ++ show (maybe 0 snC (wSnap w) + 1)) px (py - 12) inkC
  , panelBox px py pw 132
  , maybe Blank lights (wSnap w)
  , note "row" (px - 34) (py + 34) dimC, note "col" (px - 34) (py + 98) dimC
  , maybe Blank (\s -> traceRow (snSig s U.++ U.replicate (spanN - U.length (snSig s)) (0 / 0)) px 630 pw 0.6 inkC 1.2 0 spanN) (wSnap w)
  , scaleBar (px + 6) 700 20 0.6 0.2 (pw / i2f spanN * d2f fsHz)
  , note ("a bump of " ++ showNum p3Uv ++ " uV hides in an EEG of about " ++ fmtN (hypot bgA bgP) 0 ++ " uV") (px + 90) 704 dimC
  , note "A new order in each round: nobody can predict the wanted light" px 736 dimC
  , drawSelfTest env selfTest ]
  where
    reps = wReps w
    l = wLet w
    sz = 58
    x0 = 90
    y0 = 130
    q = realToFrac (envTime env) / 1.2 :: Double
    line0 = at' [3, 8, 0, 10, 5, 7, 1, 11, 4, 6, 2, 9] (floorI q `mod` 12) 0 :: Int
    glow = d2f (sq (sin (pi * (q - i2d (floorI q)))))
    best = choose (lvSum l)
    cell c =
      let (r, k) = c `divMod` 6
          x = x0 + i2f k * sz
          y = y0 + i2f r * sz
          e = if (if line0 < 6 then r == line0 else k == line0 - 6) then glow else 0
          on = c == lvWant l
      in Pictures [ Color (col (20 + 16 * e, 30 + 20 * e, 46 + 22 * e)) (rectTL (x + 2) (y + 2) (sz - 4) (sz - 4)), Color (col (if on then mageC else lineC)) (frameTL (if on then 3 else 1) (x + 2) (y + 2) (sz - 4) (sz - 4))
                  , sayC [at' table c ' '] (x + sz / 2) (y + sz / 2 + 10) 24 (col (if on then mageC else inkC))
                  , if c == best && lvDone l >= 12 then Color (col mintC) (circleAt (x + sz - 11) (y + 11) 8) else Blank ]
    pA = ix accCurve (reps - 1)
    secL = letterSec reps
    cnt f = maybe "0" (show . f) (wSnap w)
    g = graph 640 135 260 190 0 800 (-12) 12
    wave c sw v = curveXY g c sw [ (i2d i * 1000 / fsHz, a) | (i, a) <- zip [0 ..] (U.toList v) ]
    rpm = [ itrPerMin 36 p (letterSec (i + 1)) | (i, p) <- zip [0 ..] (U.toList accCurve) ]
    top = max 1 (foldl' max 0 rpm) * 1.15
    g2 = graph 980 135 (max 180 (envW env - 1030)) 190 0 (i2d maxRep) 0 1
    px = 640
    pw = envW env - 690
    py = 430
    spanN = soa * 12
    lights s = Pictures [ Color (col (if isHit (snWant s) ln then mageC else skyC)) (rectTL (px + i2f j / 12 * pw + 2) (py + 4 + i2f ln * 10.4) (pw / 12 - 4) 8)
                        | (j, ln) <- zip [0 ..] (snOrder s), (snC s * 12 + j) * soa <= snT s ]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev =
      let k = floor ((mx - 90) / 58) :: Int
          r = floor ((my - 130) / 58) :: Int
      in pure (if k >= 0 && k < 6 && r >= 0 && r < 6 then newLetter (r * 6 + k) w { wAuto = False } else w)
  | otherwise = case keyOf ev of
      Just KU -> pure (clearText w { wReps = min maxRep (wReps w + 1) })
      Just KD -> pure (clearText w { wReps = max 1 (wReps w - 1) })
      Just KR -> pure w { wSpeed = min 8 (wSpeed w * 2) }
      Just KL -> pure w { wSpeed = max 1 (wSpeed w `div` 2) }
      Just (KC 'a') -> pure (clearText w { wAuto = not (wAuto w) })
      Just (KC 'c') -> pure (clearText w)
      Just (KC 'r') -> pure world0 { wClock = wClock w }
      Just (KC 's') -> saveSvg "p300_speller" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↓ でくり返しを 1 周にすると、打った文字はどれくらい合っている？ ↑ で 10 周にすると？
-- 2. 右上のグラフで、正答率がいちばん高い回数と、ビット/分がいちばん高い回数をくらべよう
-- 3. まちがえた文字は、表のどこにある？ ねらいと同じ行や列に多くないか、見てみよう
-- 4. ★ p3Uv（山の高さ）を 2 にすると、何周いる？ ★ autoWord を自分の名前（ローマ字）に変えてみよう

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("10 周の正答率（" ++ fmtN (100 * ix a 9) 0 ++ " %）は 1 周（" ++ fmtN (100 * ix a 0) 0 ++ " %）より 30 % 以上高い", ix a 9 > ix a 0 + 0.3 && ix a 9 >= 0.8)
  , ("山がない（0 µV）なら、10 周しても当たらない（" ++ fmtN (100 * ix z 9) 0 ++ " % < 20 %）", ix z 9 < 0.2)
  , ("選ばれるマスは「行の点 + 列の点」が最大のマス = いちばんの行といちばんの列の交点"
    , choose (lvSum r) == argMaxV (U.take 6 (lvSum r)) * 6 + argMaxV (U.drop 6 (lvSum r)) && U.any (/= 0) (lvSum r))
  , ("1 周ごとに、6 行と 6 列がちょうど 1 回ずつ光る", all (\k -> sort (U.toList (U.take 12 (U.drop (12 * k) (lvOrder r)))) == [0 .. 11]) [0, 1] && U.length (lvOrder r) >= 24)
  , ("どの文字も、光るのは 12 本のうち 2 本（行と列）だけ", all (\c -> length (filter (isHit c) [0 .. 11]) == 2) [0 .. 35] && length table == 36 && and (zipWith (/=) (sort table) (drop 1 (sort table))))
  , ("点数の型（テンプレート）の平均は 0：一定のずれ（基線）には反応しない", near (U.sum template) 0 1e-9 && vecDot template template > 1)
  , ("自動で打つ言葉は、すべて表にある文字", not (null autoWord) && all (`elem` table) autoWord)
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    a = accuracyByRep 21 p3Uv 40
    z = accuracyByRep 22 0 40
    r = withSeed 23 (letterNew 14 >>= letterRun p3Uv (pointsFor 2))
    mk s = let q = withSeed s (letterNew 3 >>= letterRun p3Uv (5 * soa + nEp)) in intHash [U.fromList (toList (lvSig q)), U.map i2d (lvOrder q)]

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxV, minV :: Vec -> Double                   -- 最大と最小（空なら ∓∞）
maxV = U.foldl' max (-1 / 0)
minV = U.foldl' min (1 / 0)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP | LP                      -- 帯域通過（f0 で利得 1）、高域通過、低域通過

bqMake :: Kind -> Double -> Double -> Bq      -- 脳波用（250 Hz）
bqMake = bqMakeAt fsHz

bqMakeAt :: Double -> Kind -> Double -> Double -> Bq   -- 標本化周波数 fs [Hz] を決めて作る
bqMakeAt fs kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fs
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)
      LP -> ((1 - c) / 2, 1 - c, (1 - c) / 2)

data Mem = Mem !Int !Double !Double !Double !Double

-- 列を通す：y[n] = b0·x[n] + b1·x[n−1] + b2·x[n−2] − a1·y[n−1] − a2·y[n−2]。出力と、続きから始められる新しい状態を返す
bqRun :: Bq -> Vec -> (Vec, Bq)
bqRun f x = (y, f { hx1 = back x 0 (hx1 f) (hx2 f), hx2 = back x 1 (hx1 f) (hx2 f), hy1 = back y 0 (hy1 f) (hy2 f), hy2 = back y 1 (hy1 f) (hy2 f) })
  where
    n = U.length x
    y = U.unfoldrExactN n step (Mem 0 (hx1 f) (hx2 f) (hy1 f) (hy2 f))
    step (Mem i p1 p2 q1 q2) =
      let v = U.unsafeIndex x i
          o = cb0 f * v + cb1 f * p1 + cb2 f * p2 - ca1 f * q1 - ca2 f * q2
      in (o, Mem (i + 1) v p1 o q1)
    -- 新しい列の、うしろから k 番目（足りなければ前の記憶）
    back v k o1 o2 | n - 1 - k >= 0 = U.unsafeIndex v (n - 1 - k)
                   | k - n == 0 = o1
                   | otherwise = o2

impulse :: Int -> Vec                         -- 最初だけ 1、あとは 0
impulse n = U.generate n (\i -> if i == 0 then 1 else 0)

-- 白色ノイズ（RMS 1）を通したときの出力の RMS = √(Σ h[n]²)（h はインパルス応答）
bqNoiseGain :: Bq -> Double
bqNoiseGain f = vecNorm (fst (bqRun f (impulse 6000)))

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

-- 1/f に近いノイズ（1 次の低域通過 3 つの和）+ 0.5 Hz の高域通過（アンプの時定数のかわり）
data Pink = Pink { ps0, ps1, ps2 :: !Double, pHp :: !Bq }

pinkNew :: Pink
pinkNew = Pink 0 0 0 (bqMake HP 0.5 0.707)

pinkRaw :: Pink -> Vec -> (Vec, Pink)
pinkRaw (Pink s0 s1 s2 hp) w = (y, Pink (lastV s0 a) (lastV s1 b) (lastV s2 c) hp')
  where
    pole k m = U.postscanl' (\s v -> k * s + v * m)
    a = pole 0.99765 0.099046 s0 w
    b = pole 0.963 0.2965164 s1 w
    c = pole 0.57 1.0526913 s2 w
    (y, !hp') = bqRun hp (U.zipWith4 (\p q r v -> p + q + r + v * 0.1848) a b c w)
    lastV d v = if U.null v then d else U.last v

pinkGain :: Double                            -- 出力の RMS がほぼ 1 になる倍率
pinkGain = 1 / vecNorm (fst (pinkRaw pinkNew (impulse 20000)))

pinkRun :: Pink -> Vec -> (Vec, Pink)
pinkRun p w = let (y, !p') = pinkRaw p w in (U.map (* pinkGain) y, p')

-- ---- 情報転送率（ウォルポーの式）：N 個から 1 つを選ぶとき、正答率 P の 1 回の選択が運ぶ情報 [ビット]
-- B = log2 N + P·log2 P + (1 − P)·log2((1 − P)/(N − 1))　（どの選択肢も同じ確率で選ばれ、まちがいも残りに均等、という仮定）
itrBits :: Int -> Double -> Double
itrBits n p
  | n < 2 || not (p > 1 / i2d n) = 0          -- でたらめ（P = 1/N）以下は 0 とみなす（式そのものは、P が 1/N より下がるとまた増える）
  | p >= 1 = log2 (i2d n)                     -- 0·log 0 = 0 とみなす
  | otherwise = log2 (i2d n) + p * log2 p + (1 - p) * log2 ((1 - p) / (i2d n - 1))

log2 :: Double -> Double
log2 v = log v / log 2

itrPerMin :: Int -> Double -> Double -> Double   -- 1 回に sec 秒かかるときの [ビット/分]
itrPerMin n p sec = if sec > 0 then itrBits n p * 60 / sec else 0

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

-- めもり：たて uv [µV]、横 sec [秒]
scaleBar :: Float -> Float -> Double -> Double -> Double -> Float -> Picture
scaleBar x y uv uvPerPx sec pxPerSec = Pictures
  [ Color (col inkC) (Pictures [lineW 2 (x, y) (x, y - h), lineW 2 (x, y) (x + d2f sec * pxPerSec, y)])
  , note (showNum uv ++ " uV") (x + 6) (y - h / 2 + 5) inkC, note (showNum sec ++ " s") (x + 4) (y + 17) inkC ]
  where h = d2f (uv / uvPerPx)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
