-- ============================================
-- 14 筋電で手を動かす ─ 筋電で動く手（筋電義手）の考え方。前腕の 2 つの筋（曲げる筋・伸ばす筋）の筋電図から、「閉じる・開く・休む」を読み取る。
-- ①合成筋電図 2 チャンネル（1000 Hz、運動単位 30 個ずつ + となりの筋の混信 + 雑音）→ ②後ろ W ミリ秒の RMS → ③対数をとって 2 つの数の点に
-- → ④前もって測った 3 つの集まりの中心の、いちばん近いものに決める（最近傍の中心）→ ⑤ 2 回つづけて同じなら採用。25 ms ごとに判断
-- 窓 W が長い → まちがいは減るが、遅れる。短い → 速いが、まちがえる（03 と同じ入れ替わり）
-- ← 押している間 閉じる　→ 押している間 開く（何もしないと自動の台本）　↑ ↓ 窓 W　C 混信の大きさ　N 種　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Maybe (isJust)
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nu14, hop14 :: Int
nu14 = 30                                     -- 1 つの筋の単位の数
hop14 = 25                                    -- 判断の間隔 [ms]

wins14 :: [Int]
wins14 = [25, 50, 100, 150, 200, 300, 400]    -- ★ 窓の長さ [ms]

eff14, rest14, noise14, rise14 :: Double
eff14 = 0.35                                  -- ★ 力を入れたときの指令
rest14 = 0.012                                -- ★ 休みの指令
noise14 = 0.012                               -- ★ 計測の雑音 [mV]
rise14 = 0.06                                 -- 指令が立ち上がる時定数 [s]

names14 :: [String]                           -- 動作の番号 0・1・2 = 休む・閉じる・開く
names14 = ["rest", "close", "open"]

-- 2 つの筋の「生きた」合成筋電図の状態。単位は 0〜29 が曲げる筋、30〜59 が伸ばす筋
data Arm = Arm
  { aPh, aNx :: !(U.Vector Double), aE1, aE2 :: !Double     -- 発火までのたまり具合、次に発火する値、2 つの筋の指令
  , aRing :: !(U.Vector Double), aN :: !Int, aRng :: !Word32 }   -- これから出る波（筋ごとに 64 ms ぶん）、時計 [ms]、乱数の状態

type Chans = (U.Vector Double, U.Vector Double)   -- 2 チャンネルの電圧 [mV]
type Pt = (Double, Double)                 -- 特徴：2 チャンネルの log₁₀ RMS

data Dec = Dec !Int !Int                      -- 前回の答え、いま採用している判断

data World = World
  { wWin :: !Int, wCross :: !Double, wSeed :: !Int                                -- 窓の番号、混信、種
  , wArm :: !Arm, wTrace :: !Chans, wCents :: ![Pt], wDec :: !Dec, wFeat :: !(Maybe Pt)   -- 模型、最近の筋電図、3 つの中心、判断、いまの特徴
  , wClock :: !Int, wAcc :: !Double, wIt :: !Int, wChg :: !(Maybe Int)            -- 時計 [ms]、余った時間、つもり、つもりが変わった時刻
  , wConf :: !(U.Vector Int), wLags :: ![Double], wBars :: ![(Int, Int)]          -- 混同行列、遅れ、（つもり、判断）の列（新しい順）
  , wHeldL, wHeldR :: !Bool, wNow, wKeyT, wOpen :: !Double }                      -- 押しているキー、時刻、最後にキーを使った時刻、手の開き具合

world0 :: World
world0 = reset14 (World 3 0.15 5 (makeArm14 1) (U.empty, U.empty) [] (Dec 0 0) Nothing 0 0 0 Nothing U.empty [] [] False False 0 (-99) 0.5)

main :: IO ()
main = runSketch (sketch "100-14 Myoelectric hand" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure $! step (realToFrac dt) w
  , skDraw  = draw
  , skEvent = event }

pools14 :: V.Vector Unit                      -- 2 つの筋の単位の表（つづけて 60 個）
pools14 = V.fromList (makePool nu14 50 ++ makePool nu14 51)

tabs14 :: V.Vector (U.Vector Double)          -- それぞれの MUAP の形
tabs14 = V.map muapTable pools14

makeArm14 :: Int -> Arm
makeArm14 seed = Arm ph (U.replicate (2 * nu14) 1) rest14 rest14 (U.replicate 128 0) 0 rng
  where (ph, rng) = runR (U.fromList <$> timesR (2 * nu14) rnd) (seedOf seed)

-- n ミリ秒進める。intent k = k ミリ秒目のつもり（0 休む、1 閉じる、2 開く）、cr = 混信 → 2 チャンネルの電圧
runArm14 :: Int -> (Int -> Int) -> Double -> Arm -> (Arm, Chans)
runArm14 len intent cr a = runST $ do
  ph <- U.thaw (aPh a)
  nx <- U.thaw (aNx a)
  ring <- U.thaw (aRing a)
  o1 <- M.new len
  o2 <- M.new len
  let slot m t = 64 * m + (t .&. 63)
      -- 筋 m（単位 i）の 1 ms ぶん：発火したら、これからの波に MUAP を足す
      units !m !t !e !i !rng
        | i >= nu14 = pure rng
        | r == 0 = units m t e (i + 1) rng
        | otherwise = do
            p0 <- M.unsafeRead ph j
            nxt <- M.unsafeRead nx j
            let p = p0 + r / fsMu
            if p >= nxt
              then do
                M.unsafeWrite ph j (p - nxt)
                M.unsafeWrite nx j (nextIsi rng)
                U.iforM_ (V.unsafeIndex tabs14 j) (\k v -> M.unsafeModify ring (+ v) (slot m (t + k)))
                units m t e (i + 1) (rng + 2 * rngStep)
              else M.unsafeWrite ph j p >> units m t e (i + 1) rng
        where
          j = m * nu14 + i
          r = rateOf (V.unsafeIndex pools14 j) e
      go !k !e1 !e2 !rng
        | k >= len = pure (e1, e2, rng)
        | otherwise = do
            let it = intent k
                t = aN a + k
                e1' = e1 + ((if it == 1 then eff14 else rest14) - e1) * rise
                e2' = e2 + ((if it == 2 then eff14 else rest14) - e2) * rise
            r1 <- units 0 t e1' 0 rng
            r2 <- units 1 t e2' 0 r1
            raw1 <- M.unsafeRead ring (slot 0 t)
            raw2 <- M.unsafeRead ring (slot 1 t)
            M.unsafeWrite ring (slot 0 t) 0
            M.unsafeWrite ring (slot 1 t) 0
            M.unsafeWrite o1 k (raw1 + cr * raw2 + noise14 * gaussAt r2 0)
            M.unsafeWrite o2 k (raw2 + cr * raw1 + noise14 * gaussAt r2 1)
            go (k + 1) e1' e2' (r2 + 4 * rngStep)
  (e1, e2, rng) <- go 0 (aE1 a) (aE2 a) (aRng a)
  ph' <- U.unsafeFreeze ph
  nx' <- U.unsafeFreeze nx
  ring' <- U.unsafeFreeze ring
  v1 <- U.unsafeFreeze o1
  v2 <- U.unsafeFreeze o2
  pure (Arm ph' nx' e1 e2 ring' ((aN a + len) `mod` 5120000) rng, (v1, v2))
  where rise = 1 - exp (-1 / (fsMu * rise14))

feature14 :: Int -> Int -> Chans -> Pt     -- 番号 k まで（k をふくむ）の、後ろ win 点の RMS の対数
feature14 win k (a, b) = (f a, f b)
  where f v = logBase 10 (sqrt (U.foldl' (\s x -> s + x * x) 0 (U.slice i0 (k + 1 - i0) v) / i2d win) + 1e-6)
        i0 = max 0 (k + 1 - win)

-- 前もっての測定：3 つの動作を 2.5 秒ずつ → 特徴の平均（中心）
calibrate14 :: Int -> Int -> Double -> [Pt]
calibrate14 seed win cr = forceList (go (0 :: Int) (makeArm14 seed))
  where
    go c a | c >= 3 = []
           | otherwise = let (a', ch) = runArm14 2500 (const c) cr a
                             fs = [ feature14 win k ch | k <- [700 + hop14, 700 + 2 * hop14 .. 2499] ]
                             (!x, !y) = (meanOf (map fst fs), meanOf (map snd fs))
                         in (x, y) : go (c + 1) a'

nearest14 :: [Pt] -> Pt -> Int          -- いちばん近い中心の番号
nearest14 cs (x, y) = snd (foldl' (\(bd, b) (i, (p, q)) -> let d = (x - p) * (x - p) + (y - q) * (y - q) in if d < bd then (d, i) else (bd, b)) (1e9, 0) (zip [0 ..] cs))

decide14 :: [Pt] -> Pt -> Dec -> Dec    -- 2 回つづけて同じなら採用
decide14 cs f (Dec prev now) = let c = nearest14 cs f in Dec c (if c == prev then c else now)

script14 :: Double -> Int                     -- 自動の台本（8 秒でくり返し）
script14 t
  | q < 1 = 0
  | q < 2.6 = 1
  | q < 3.6 = 0
  | q < 5.2 = 2
  | q < 6 = 1
  | q < 7 = 2
  | otherwise = 0
  where q = t `mod'` 8

-- 台本どおりに動かした結果：正しさ（全部、力が一定の間だけ）、遅れの平均 [ms]、遅れをはかった回数、力が一定の間の判断の回数
data Score = Score { sAll, sSteady, sLag :: !Double, sNLag, sNSteady :: !Int }

runScript14 :: Int -> Int -> Double -> [Pt] -> Int -> Score
runScript14 seed win cr cs dur = go 0 (Dec 0 0) 0 0 False (0 :: Int) (0 :: Int) (0 :: Int) (0 :: Int) []
  where
    len = dur * 1000
    it k = script14 (i2d k / fsMu)
    (_, ch) = runArm14 len it cr (makeArm14 seed)
    go !k !dec !lastIt !tc !wait !n !ok !nS !okS lag
      | k >= len = Score (i2d ok / i2d n) (i2d okS / i2d nS) (meanOf (reverse lag)) (length lag) nS
      | k `mod` hop14 == 0 && k > win =
          let dec'@(Dec _ d) = decide14 cs (feature14 win k ch) dec
              hit = d == i
              steady = k - tc' > 500
          in go (k + 1) dec' i tc' (wait' && not hit) (n + 1) (ok + fromEnum hit) (nS + fromEnum steady) (okS + fromEnum (steady && hit)) (if wait' && hit then i2d (k - tc') : lag else lag)
      | otherwise = go (k + 1) dec i tc' wait' n ok nS okS lag
      where
        i = it k
        changed = i /= lastIt
        tc' = if changed then k else tc
        wait' = wait || changed

winOf :: World -> Int
winOf w = at' wins14 (wWin w) 150

reset14 :: World -> World
reset14 w = w { wArm = arm, wTrace = ch, wCents = calibrate14 (wSeed w * 100 + 7) (winOf w) (wCross w), wDec = Dec 0 0, wFeat = Nothing
              , wClock = 0, wAcc = 0, wIt = 0, wChg = Nothing, wConf = U.replicate 9 0, wLags = [], wBars = [] }
  where (arm, ch) = runArm14 500 (const 0) (wCross w) (makeArm14 (wSeed w * 100))

isAuto :: World -> Bool                       -- 4 秒キーを使わなければ、自動の台本
isAuto w = not (wHeldL w || wHeldR w) && wNow w - wKeyT w > 4

step :: Double -> World -> World
step dt w0 = v { wOpen = wOpen v + ((case d of { 1 -> 0; 2 -> 1; _ -> wOpen v }) - wOpen v) * 0.12 }   -- 閉じる・開くの間だけ指が動き、休むなら止まる
  where
    w = w0 { wNow = wNow w0 + dt }
    acc = wAcc w + min 50 (dt * 1000)
    n = floorI acc
    intent k | isAuto w = script14 (i2d (wClock w + k) / 1000)
             | wHeldL w = 1
             | wHeldR w = 2
             | otherwise = 0
    (arm, (a, b)) = runArm14 n intent (wCross w) (wArm w)
    glue old new = let x = old U.++ new in U.drop (U.length x - 3500) x
    v = foldl' (tick n intent) w { wArm = arm, wAcc = acc - i2d n, wTrace = let (p, q) = wTrace w in (glue p a, glue q b) } [0 .. n - 1]
    Dec _ d = wDec v

tick :: Int -> (Int -> Int) -> World -> Int -> World   -- 作った n ミリ秒のうち k ミリ秒目：つもりの変化を記録し、25 ms ごとに判断する
tick n intent w k
  | clock `mod` hop14 /= 0 = w1
  | otherwise = w1 { wFeat = Just f, wDec = dec, wConf = U.accum (+) (wConf w1) [(3 * it + d, 1)], wBars = take 120 ((it, d) : wBars w1)
                   , wLags = if caught then drop (length lags - 12) lags else wLags w1, wChg = if caught then Nothing else wChg w1 }
  where
    it = intent k
    clock = wClock w + 1
    w1 = w { wIt = it, wClock = clock, wChg = if it /= wIt w then Just (wClock w) else wChg w }
    f = feature14 (winOf w) (U.length (fst (wTrace w)) - n + k) (wTrace w)
    dec@(Dec _ d) = decide14 (wCents w) f (wDec w)
    caught = d == it && isJust (wChg w1)
    lags = wLags w1 ++ [ i2d (clock - c) | Just c <- [wChg w1] ]

hues14 :: [RGB]                               -- 休む・閉じる・開くの色
hues14 = [lineC, grnC, vioC]

hueOf :: Int -> RGB
hueOf k = at' hues14 k lineC

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Moving a hand with EMG: two muscles -> features -> decision -> hand"
      ("hold <-: close    hold ->: open    " ++ (if isAuto w then "(now: automatic script)" else "(now: your keys)") ++ "    Up/Down: window W = " ++ show win ++ " ms    C: crosstalk " ++ fmtN (wCross w * 100) 0 ++ " %    N: seed " ++ show (wSeed w) ++ "    S: save")
  -- 左上：2 チャンネルの筋電図（3 秒）
  , channel 150 "ch1 flexor (mV)" [] grnC (fst (wTrace w)), channel 280 "ch2 extensor (mV)" [-3, -2, -1, 0] vioC (snd (wTrace w))
  -- 左中：意図と判断の帯
  , noteR 14 "you" 74 432 dimC, noteR 14 "hand" 74 458 dimC
  , Pictures [ Pictures [Color (col (hueOf a)) (rectTL x 418 5 16), Color (col (if a == b then hueOf b else redC)) (rectTL x 444 5 16)] | (i, (a, b)) <- zip [1 ..] (wBars w), let x = 80 + i2f (120 - i) * 560 / 120 ]
  , note "green = close, violet = open, dark = rest, red = hand differs" 80 482 dimC
  -- 左下：混同行列
  , note "counts: you (rows), hand (columns)" 80 518 inkC
  , Pictures [ Pictures [noteC 14 nm (190 + 70 * i2f i) 541 dimC, noteR 14 nm 148 (568 + 30 * i2f i) dimC] | (i, nm) <- zip [0 ..] names14 ]
  , Pictures [ Pictures [Color (colA (30 + 190 * i2f c / i2f (rowSum i)) (if i == j then grnC else redC)) (rectTL (157 + 70 * i2f j) (550 + 30 * i2f i) 66 26), noteC 14 (show c) (190 + 70 * i2f j) (569 + 30 * i2f i) inkC]
             | i <- [0 .. 2], j <- [0 .. 2], let c = wConf w U.! (3 * i + j) ]
  , noteS 15 ("correct " ++ (if total > 0 then fmtN (i2d hits / i2d total * 100) 0 else "-") ++ " %") 400 566 inkC, note "(delay counts as an error)" 400 586 dimC
  , noteS 15 ("mean delay " ++ (if null (wLags w) then "-" else fmtN (meanOf (wLags w)) 0 ++ " ms")) 400 618 yelC, note "(until the hand catches up)" 400 638 dimC
  -- 右上：特徴の平面
  , plotAxes g "log10 RMS (ch1)" "log10 RMS (ch2)" [-2, -1, 0] [-2, -1, 0]
  , Pictures [ Color (colA (if c > 0 then 38 else 60) (hueOf c)) (rectTL (gx g + i2f i * gw g / 24) (gy g + gh g - i2f (j + 1) * gh g / 24) (gw g / 24) (gh g / 24))
             | i <- [0 .. 23 :: Int], j <- [0 .. 23 :: Int], let c = nearest14 (wCents w) (gx0 g + (i2d i + 0.5) / 10, gy0 g + (i2d j + 0.5) / 10) ]
  , Pictures [ Pictures [dotAt g (hueOf i) 14 x y, Color (col inkC) (ringAt (gX g x) (gY g y) 14 1.5), note nm (gX g x + 11) (gY g y + 5) inkC] | (i, nm, (x, y)) <- zip3 [0 ..] names14 (wCents w) ]
  , maybe Blank (\(x, y) -> dotAt g yelC 11 x y) (wFeat w)
  , drawHand14 1110 330 (d2f (wOpen w)) d
  , noteC 22 ("hand: " ++ at' names14 d "") 1110 480 (if d == wIt w then inkC else redC), noteC 15 ("you: " ++ at' names14 (wIt w) "") 1110 508 dimC
  , notes 730 560 22 dimC ["yellow = feature now: the nearest of 3 centres wins", "short window: the yellow point shakes; long: slow", "more crosstalk: the centres come closer", "Only the idea. A real prosthesis has more movements,", "electrodes and safety systems"]
  , toyNote env, drawSelfTest env selfTest ]
  where
    win = winOf w
    Dec _ d = wDec w
    rowSum i = max 1 (U.sum (U.slice (3 * i) 3 (wConf w)))
    hits = sum [ wConf w U.! k | k <- [0, 4, 8] ]
    total = U.sum (wConf w)
    g = graph 730 150 230 230 (-2.2) 0.2 (-2.2) 0.2
    channel y nm xt c v =
      let gC = graph 80 y 560 90 (-3) 0 (-1) 1
          ns = U.length v
          ww = i2f win / 3000 * gw gC
      in Pictures [ plotAxes gC "" nm xt [-1, 0, 1], curveXY gC (col c) 1.2 [ (i2d (i - ns) / 1000, v U.! i) | i <- [max 0 (ns - 3000), max 0 (ns - 3000) + 3 .. ns - 1] ]
                  , Color (makeColorI 255 255 255 25) (rectTL (gx gC + gw gC - ww) y ww (gh gC)) ]

-- 正面から見た手。o = 0 にぎる、1 開く
drawHand14 :: Float -> Float -> Float -> Int -> Picture
drawHand14 x y o d = Pictures
  ( [ boxC skin inkC (x - 48) (y - 10) 96 90, boxC skin inkC (x - 32) (y + 80) 64 46 ]
 ++ [ Pictures [part (x - 36 + 24 * i2f i, y - 4) a (-10) (-h) 20 (h + 6), if o < 0.5 then Color (col inkC) (thickLine 2 (turn (x - 36 + 24 * i2f i, y - 4) a (-6, 12 - h)) (turn (x - 36 + 24 * i2f i, y - 4) a (6, 12 - h))) else Blank]
    | (i, len) <- zip [0 :: Int ..] [62, 74, 70, 54], let a = (i2f i - 1.5) * 0.13 * o, let h = 18 + (len - 18) * o ]
 ++ [ part (x + 46, y + 44) (-1.9 + 0.95 * o + (1 - o) * 0.1) (-11) (negate (24 + 34 * o)) 22 (28 + 34 * o) ] )
  where
    skin = case d of { 1 -> (70, 110, 84); 2 -> (88, 80, 120); _ -> panelC }
    turn (tx, ty) a (p, q) = (tx + p * cos a - q * sin a, ty + p * sin a + q * cos a)
    part o0 a l t wd ht = let ps = map (turn o0 a) [(l, t), (l + wd, t), (l + wd, t + ht), (l, t + ht)] in Pictures [Color (col skin) (Polygon ps), Color (col inkC) (thickPath 2 (ps ++ take 1 ps))]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyLeft) st _ _ -> pure w { wHeldL = st == Down, wKeyT = wNow w }
  EventKey (SpecialKey KeyRight) st _ _ -> pure w { wHeldR = st == Down, wKeyT = wNow w }
  _ -> case keyOf ev of
    Just KU | wWin w < length wins14 - 1 -> new w { wWin = wWin w + 1 }
    Just KD | wWin w > 0 -> new w { wWin = wWin w - 1 }
    Just (KC 'c') -> new w { wCross = if wCross w >= 0.75 then 0 else roundTo 2 (wCross w + 0.15) }
    Just (KC 'n') -> new w { wSeed = wSeed w `mod` 9 + 1 }
    Just (KC 's') -> saveSvg "myoelectric_hand" env (draw env w) >> pure w
    _ -> pure w
  where new v = pure $! reset14 v

-- ---------- やってみよう ----------
-- 1. ← と → を押したり離したりして、手を動かそう。どれくらい遅れて感じる？（数字は左下）
-- 2. ↓ で窓を 25 ms にすると、速くなる代わりに何が起きる？ 400 ms では？ 使いやすいのはどこ？
-- 3. C で混信を 75 % にすると、3 つの中心の間はどうなる？ まちがいは増える？
-- 4. ★ eff14 を 0.1（弱い力）にすると、「休む」と見分けられる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("力が一定の間の判断：" ++ fmtN (sSteady r * 100) 1 ++ " % 正しい（> 90 %、" ++ show (sNSteady r) ++ " 回。練習とは別の種）", sSteady r > 0.9 && sNSteady r > 200)
  , ("切りかえの間もふくめると " ++ fmtN (sAll r * 100) 0 ++ " %：遅れのぶん下がる", sAll r < sSteady r && sAll r > 0.6)
  , ("窓が長いほど遅れる：50 ms で " ++ fmtN (sLag a) 0 ++ "、400 ms で " ++ fmtN (sLag b) 0 ++ " ms", sLag b > sLag a + 40 && sNLag a >= 8 && sNLag b >= 8)
  , ("窓が短いほど特徴がふらつく（" ++ fmtN s1 3 ++ " > " ++ fmtN s2 3 ++ "）", s1 > 1.5 * s2 && s2 > 0)
  , ("中心の位置：「閉じる」は ch1、「開く」は ch2 が大きく、「休む」は両方小さい", fst cl > snd cl + 0.3 && snd op > fst op + 0.3 && fst rs < fst cl - 0.5 && snd rs < snd op - 0.5)
  , ("混信が大きいと、「閉じる」と「開く」の中心が近づく", gap (calibrate14 907 150 0.75) < 0.6 * gap cs)
  , ("同じ種 → 同じ筋電図、ちがう種 → ちがう筋電図", hashOf 3 == valHash (emg 3) && hashOf 3 /= hashOf 4) ]
  where
    cs = calibrate14 907 150 0.15
    [rs, cl, op] = take 3 (cs ++ repeat (0, 0))
    r = runScript14 301 150 0.15 cs 16
    a = runScript14 301 50 0.15 (calibrate14 907 50 0.15) 16
    b = runScript14 301 400 0.15 (calibrate14 907 400 0.15) 16
    long = snd (runArm14 5000 (const 1) 0.15 (makeArm14 11))
    spread win = let v = [ fst (feature14 win k long) | k <- [900 + hop14, 900 + 2 * hop14 .. 4999] ]
                     m = meanOf v
                 in sqrt (meanOf [ (q - m) * (q - m) | q <- v ])
    s1 = spread 50
    s2 = spread 400
    gap q = let (x1, y1) = at' q 1 (0, 0)
                (x2, y2) = at' q 2 (0, 0)
            in hypot (x1 - x2) (y1 - y2)
    emg s = fst (snd (runArm14 600 (const 1) 0.15 (makeArm14 s)))
    hashOf = valHash . emg

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- ---- 運動単位の道具（模型）：番号 i = 0（小さい）〜 n − 1（大きい）。指令の強さ e は 0〜1
-- 参加するしきい値、単収縮の大きさ、MUAP の大きさは、番号とともに指数関数で大きくなる。大きい単位ほど数が少ない、を表す決まった形
fsMu, thrLo, thrHi, rateMin, rateMax, rateGain, isiCv :: Double
fsMu = 1000                                   -- 標本化周波数 [Hz]
thrLo = 0.02                                  -- ★ いちばん小さい単位が参加する指令の強さ
thrHi = 0.60                                  -- ★ いちばん大きい単位が参加する指令の強さ
rateMin = 8                                   -- ★ 参加した直後の発火 [回/s]
rateMax = 35                                  -- ★ 発火の上限 [回/s]
rateGain = 45                                 -- ★ 指令 1 あたりの発火の増え方
isiCv = 0.15                                  -- ★ 発火の間隔のばらつき（標準偏差 ÷ 平均）

-- 運動単位：参加する指令、単収縮の山の力 [mN]、山までの時間 [s]、MUAP の高さ [mV]、幅 [s]、山が先（1）か谷が先（−1）か
data Unit = Unit { uThr, uTw, uTc, uAmp, uWid, uSgn :: !Double }

makePool :: Int -> Int -> [Unit]              -- n 個の運動単位の表（種 seed）
makePool n seed = forceList (withSeed seed (mapM one [0 .. n - 1]))
  where
    one i = do
      let q = if n > 1 then i2d i / i2d (n - 1) else 0
      a <- rnd                                -- 電極までの距離のちがいで ± 20 %
      w <- rnd
      s <- rnd
      pure $! Unit { uThr = thrLo * (thrHi / thrLo) ** q, uTw = 5 * 40 ** q, uTc = 0.090 * (1 / 3) ** q
                   , uAmp = 0.03 * 12 ** q * (0.8 + 0.4 * a), uWid = 0.0016 + 0.0010 * w, uSgn = if s < 0.5 then 1 else -1 }

rateOf :: Unit -> Double -> Double            -- 指令 e での発火 [回/s]
rateOf u e = if e < uThr u then 0 else min rateMax (rateMin + rateGain * (e - uThr u))

muap :: Unit -> Double -> Double              -- MUAP の形 [mV]：山と谷が 1 つずつの二相性の波（ガウス関数の微分）。面積は 0
muap u t = let z = t / uWid u in negate (uSgn u) * uAmp u * z * exp (0.5 - 0.5 * z * z)

muapTable :: Unit -> U.Vector Double          -- 1 ms ごとの表。まん中が t = 0
muapTable u = U.generate (2 * m + 1) (\k -> muap u (i2d (k - m) / fsMu))
  where m = ceilI (5 * uWid u * fsMu)

nextIsi :: Word32 -> Double                   -- 次の発火までにためる量（1 ± ばらつき。± 3σ まで。正規乱数を 1 つ使う）
nextIsi s = 1 + isiCv * clampv (gaussAt s 0) (-3) 3

-- ---- 数の列を 1e-6 に丸めて作る整数のハッシュ（FNV-1a 32 ビット。同じ種 → 同じ値、を確かめる）
valHash :: U.Vector Double -> Word32
valHash = U.foldl' byte4 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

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

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boxC :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 色 f で塗り、色 s でふちどった長方形
boxC f s x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL 1.5 x y w h)]

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

-- ---- 自己テストの道具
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
