-- ============================================
-- 11 睡眠段階の模型 ─ 眠っているあいだ、脳波は 30 秒の区間ごとに「段階」に分けて読まれる：
-- 覚醒（α が多い）・N1（うとうと：θ、目がゆっくり動く）・N2（紡錘波 = 12〜15 Hz の短いかたまり）・N3（深い睡眠：大きな δ）・REM。
-- REM の脳波は N1 に似ていて脳波だけでは見分けにくいので、眼の動き（EOG：すばやい動き）と、あごの筋電（EMG：いちばん小さい）も使う。
-- ここでは「一晩の模型」（約 90 分の周期をくり返す 8 時間 = 960 区間）を種から作り、区間ごとに 3 つの信号を合成して、
-- 5 つの特徴と簡単な「もし〜なら」の規則で段階を付け、一晩の図（ヒプノグラム）にする。モデルの段階と規則の判定を見くらべる
-- これは合成データの模型で、本物の睡眠の記録や判定法ではない。前後の区間のつながりを使う方法（HMM）はシリーズ 70
-- クリック 区間を選ぶ（下の図）　← → 前後の区間　N 区間ごとのばらつき（0〜3）　R 別の夜（種を変える）　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nEp, nSamp, perFrame :: Int
nEp = 960                                     -- 一晩 960 区間（8 時間）
nSamp = 7500                                  -- 1 区間の点の数（30 秒 × 標本化 250 Hz）
perFrame = 1                                  -- 1 フレームに判定を進める区間の数

epochSec :: Double
epochSec = 30                                 -- 1 区間 30 秒

stageNames :: [String]                        -- 段階 0〜4：覚醒・REM・N1・N2・N3
stageNames = ["wake", "REM", "N1", "N2", "N3"]

stageCol :: Int -> RGB
stageCol s = at' [(255, 160, 88), (255, 118, 160), (104, 204, 222), (178, 160, 255), (122, 150, 255)] s dimC

data Eye = Still | Slow | Fast deriving Eq    -- 眼の動き：なし・ゆっくり・すばやい

-- ★ 段階ごとの信号の作り方：脳波の [δ, θ, α, β, 背景] [µV] とあごの筋電 [µV]、眼の動き、紡錘波があるか
recipe :: Int -> ([Double], Eye, Bool)
recipe st = at' [ ([4, 4, 25, 6, 5, 12], Still, False), ([4, 10, 3, 4, 5, 1.2], Fast, False), ([5, 12, 5, 4, 5, 7], Slow, False)
                , ([7, 10, 2, 3, 5, 5], Still, True), ([45, 6, 2, 2, 5, 4], Still, False) ] st ([], Still, False)

thrDr, thrEmg, thrEog, thrAr, thrSpUv :: Double   -- ★ 規則のしきい値
thrDr = 0.55                                  -- δ の割合
thrEmg = 3                                    -- 筋電 [µV]
thrEog = 6                                    -- 眼のすばやい動き [µV]
thrAr = 0.35                                  -- α の割合
thrSpUv = 7                                   -- 紡錘波とみなす大きさ [µV]

thrSp :: Int
thrSp = 2                                     -- 紡錘波の数

-- ---- 一晩の模型：段階の並び（長さ 960）。約 90 分の周期で、前半は N3 が長く、後半は REM が長い
nightPlan :: Int -> U.Vector Int
nightPlan seed = U.fromList (take nEp (concatMap (\(st, n) -> replicate n st) (withSeed (7000 + seed) begin)))
  where
    begin = do
      a <- rndInt 10
      rest <- cycles 0 (12 + a)
      pure ((0, 12 + a) : rest)
    cycles c len
      | len >= nEp = pure []
      | otherwise = do
          n1 <- fmap (6 +) (rndInt 5)
          n2 <- fmap (50 +) (rndInt 20)
          deep <- if c < 4 then fmap (\r -> [(4, at' [70, 50, 30, 10] c 10 + r - 6)]) (rndInt 12) else pure []
          n2' <- fmap (20 +) (rndInt 12)
          rem' <- fmap (\r -> at' [20, 35, 45, 55, 60] (min c 4) 60 + r - 5) (rndInt 10)
          u <- rnd
          up <- if u < 0.5 then fmap (\r -> [(0, 1 + r)]) (rndInt 3) else pure []
          let part = [(2, n1), (3, n2)] ++ deep ++ [(3, n2'), (1, rem')] ++ up
          rest <- cycles (c + 1 :: Int) (len + sum (map snd part))
          pure (part ++ rest)

-- ---- 1 区間の 3 つの信号を合成する（種 + 区間の番号から、いつでも同じものを作り直せる）
data Epoch = Epoch { eEeg, eEog, eEmg :: !Vec }

emgHp :: Bq
emgHp = bqMake HP 20 0.707

emgGain :: Double                             -- 筋電の RMS を 1 にする倍率
emgGain = 1 / bqNoiseGain emgHp

makeEpoch :: Int -> Int -> Int -> Double -> Epoch
makeEpoch seed ep st vary = withSeed (seed * 100000 + ep + 1) $ do
  let (base, eye, spindle) = recipe st
  -- 区間ごとのばらつき（本物はお手本どおりではない）
  rc <- if vary > 0 then fmap (zipWith (\b z -> b * exp (0.3 * vary * z)) base) (timesR 6 randn) else pure base
  w <- noises 7 nSamp                         -- 1 点ごとの順番：背景 → δ θ α β → 眼の背景 → 筋電
  let k i = at' rc i 0
      brain = mixV nSamp ((k 4, fst (pinkRun pinkNew (w 0))) : [ (k b, fst (rhythmRun (bandRhythm b) (w (b + 1)))) | b <- [0 .. 3] ])
      eyes = U.map (3 *) (fst (pinkRun pinkNew (w 5)))
      chin = U.map ((k 5 * emgGain) *) (fst (bqRun emgHp (w 6)))
  spins <- if spindle then rndInt 3 >>= \m -> timesR (4 + m) oneSpindle else pure []
  moves <- case eye of
    Still -> pure []
    Slow -> fmap (\ph -> [(0, U.generate nSamp (\i -> 40 * sin ((2 * pi * 0.25 * i2d i) / fsHz + ph)))]) (rndRange 0 (2 * pi))
    Fast -> rndInt 7 >>= \m -> timesR (10 + m) oneJump
  pure (Epoch (addBursts brain spins) (addBursts eyes moves) chin)
  where
    -- 紡錘波：13.5 Hz、0.6〜1.2 秒、山の高さ 25 µV を 4〜6 個
    oneSpindle = do
      len <- fmap (\v -> jsRound (fsHz * v)) (rndRange 0.6 1.2)
      i0 <- rndInt (nSamp - len)
      ph <- rndRange 0 (2 * pi)
      pure (i0, U.generate len (\k -> 25 * 0.5 * (1 - cos ((2 * pi * i2d k) / i2d len)) * sin ((2 * pi * 13.5 * i2d k) / fsHz + ph)))
    -- すばやい眼の動き：40 ms で動いて、0.2〜0.5 秒とどまり、40 ms でもどる を 10〜16 回
    oneJump = do
      hold <- fmap (\v -> jsRound (fsHz * v)) (rndRange 0.2 0.5)
      i0 <- rndInt (nSamp - hold - 20)
      side <- fmap (\u -> if u < 0.5 then -1 else 1) rnd
      a <- fmap (side *) (rndRange 40 90)
      pure (i0, U.generate (hold + 20) (\k -> a * min 1 (min (i2d k / 10) (i2d (hold + 20 - k) / 10))))

addBursts :: Vec -> [(Int, Vec)] -> Vec       -- 短い波を、それぞれの始まりの点から足す
addBursts x bs = if null bs then x else U.accum (+) x [ (i0 + k, v) | (i0, s) <- bs, (k, v) <- zip [0 ..] (U.toList s) ]

-- ---- 特徴を 5 つ計算する：δ の割合、α の割合、紡錘波の数、眼のすばやい動き [µV]、筋電 [µV]
data Feat = Feat { fDr, fAr :: !Double, fSp :: !Int, fEog, fEmg :: !Double }

features :: Epoch -> Feat
features d = Feat (psdBand psd 512 0.5 4 / tot) (psdBand psd 512 8 12 / tot) sp (rmsOf (U.zipWith (-) (U.drop 10 (eEog d)) (eEog d))) (rmsOf (eEmg d))
  where
    psd = welchPsd (eEeg d) 512
    tot = psdBand psd 512 0.5 30
    -- 紡錘波：12〜15 Hz のあたりだけ通し、0.5 秒ごとの RMS がしきい値をこえた回数
    y = fst (bqRun (bqMake BP 13.5 6) (eEeg d))
    win = 125
    sp = length [ () | i <- [0, win .. nSamp - win], rmsOf (U.slice i win y) > thrSpUv ]
    -- 眼の動きは、40 ms（10 点）はなれた 2 点の差の RMS

-- ---- 規則（上から順にためす）
ruleStage :: Feat -> Int
ruleStage f
  | fDr f > thrDr = 4                         -- δ が半分以上 → N3
  | fEmg f < thrEmg && fEog f > thrEog = 1    -- 筋電がとても小さく、眼がすばやく動く → REM
  | fAr f > thrAr = 0                         -- α が多い → 覚醒
  | fSp f >= thrSp = 3                        -- 紡錘波が 2 回以上 → N2
  | otherwise = 2                             -- どれでもない → N1

scoreEpoch :: Int -> Int -> Int -> Double -> Int
scoreEpoch seed ep st vary = ruleStage (features (makeEpoch seed ep st vary))

clockOf :: Int -> String                      -- 区間の番号 → 時間:分
clockOf ep = let m = floorI (i2d ep * epochSec / 60) in show (m `div` 60) ++ ":" ++ drop 1 (show (100 + m `mod` 60))

-- 夜の種、ばらつき、段階の並び、判定した段階（はじめから順に）、選んだ区間とその信号・特徴
data World = World { wSeed, wVary :: !Int, wPlan, wScored :: !(U.Vector Int), wSel :: !Int, wData :: !Epoch, wFeat :: !Feat }

startNight :: Int -> Int -> Int -> World
startNight seed vary sel = World seed vary plan U.empty sel d (features d)
  where plan = nightPlan seed
        d = epochAt seed vary plan sel

epochAt :: Int -> Int -> U.Vector Int -> Int -> Epoch
epochAt seed vary plan ep = makeEpoch seed ep (stageAt plan ep) (i2d vary)

stageAt :: U.Vector Int -> Int -> Int
stageAt p i = if i >= 0 && i < U.length p then p U.! i else 0

select :: Int -> World -> World
select ep0 w = if ep == wSel w then w else w { wSel = ep, wData = d, wFeat = features d }
  where ep = max 0 (min (nEp - 1) ep0)
        d = epochAt (wSeed w) (wVary w) (wPlan w) ep

world0 :: World
world0 = startNight 1 0 200

main :: IO ()
main = runSketch (sketch "99-11 Sleep stages" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> let n = U.length (wScored w)
                            new = U.generate (min perFrame (nEp - n)) (\k -> scoreEpoch (wSeed w) (n + k) (stageAt (wPlan w) (n + k)) (i2d (wVary w)))
                        in pure (if n >= nEp then w else w { wScored = wScored w U.++ new })
  , skDraw  = draw
  , skEvent = event }

hypX, hypY1, hypY2, hypH :: Float             -- 下の 2 つの図の位置と高さ
hypX = 90
hypY1 = 484
hypY2 = 618
hypH = 84

hypW :: Env -> Float
hypW env = envW env - hypX - 40

drawHypno :: Env -> Float -> U.Vector Int -> String -> Picture
drawHypno env y arr title = Pictures
  [ note title hypX (y - 10) inkC, panelBox hypX y w hypH
  , Pictures [ Pictures [Color (col lineC) (lineW 1 (hypX, yOf s) (hypX + w, yOf s)), sayR (at' stageNames s "") (hypX - 8) (yOf s + 5) 14 (col (stageCol s))] | s <- [0 .. 4] ]
  , Pictures [ sayC (show hh ++ " h") (hypX + w * i2f hh / 8) (y + hypH + 17) 14 (col dimC) | hh <- [0 .. 8 :: Int] ]
  , Pictures (zipWith runLine runs (drop 1 (map Just runs) ++ [Nothing])) ]
  where
    w = hypW env
    yOf s = y + (i2f s + 0.5) * hypH / 5
    xOf i = hypX + w * i2f i / i2f nEp
    -- 同じ段階が続くところ：(段階, はじめ, おわりの次)
    runs = go 0
    go i | i >= U.length arr = []
         | otherwise = let s = stageAt arr i
                           j = i + U.length (U.takeWhile (== s) (U.drop i arr))
                       in (s, i, j) : go j
    runLine (s, i, j) next = Pictures
      [ Color (col (stageCol s)) (rectTL (xOf i) (yOf s - 2) (max 1 (xOf j - xOf i)) 4)
      , case next of
          Just (s2, _, _) -> Color (col dimC) (lineW 1 (xOf j, yOf s) (xOf j, yOf s2))
          Nothing -> Blank ]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Sleep stage model: features and rules draw the chart of a night (hypnogram)"
      ("click: choose an epoch (lower charts)   left/right: previous / next epoch   N: variation (" ++ show (wVary w) ++ ")   R: another night (seed " ++ show (wSeed w) ++ ")   S: save")
  -- 左上：選んだ区間の 3 つの信号
  , note ("epoch " ++ show ep ++ " (" ++ clockOf ep ++ " after going to bed), model") 30 112 inkC
  , Pictures (zipWith row [0 ..] [("EEG", "brain", eEeg d, 3, lavC, 50), ("EOG", "eyes", eEog d, 3, tealC, 50), ("EMG", "chin", eEmg d, 1.5, orangeC, 20)])
  , note ("30 s (1 epoch), sampling " ++ showNum fsHz ++ " Hz") x0 412 dimC
  -- 右上：特徴と規則
  , note "features (bars), thresholds (lines)" fx 112 inkC
  , Pictures (zipWith feat [0 ..]
      [ ("delta share", fDr f, 1, thrDr, fmtN (fDr f) 2), ("chin muscle", fEmg f, 16, thrEmg, fmtN (fEmg f) 1 ++ " uV"), ("fast eye movement", fEog f, 16, thrEog, fmtN (fEog f) 1 ++ " uV")
      , ("alpha share", fAr f, 1, thrAr, fmtN (fAr f) 2), ("number of spindles", i2d (fSp f), 12, i2d thrSp, show (fSp f)) ])
  , noteS 15 ("stage of the model: " ++ at' stageNames st "") fx 362 (stageCol st)
  , noteS 15 ("rule says: " ++ at' stageNames rs "" ++ (if rs == st then "  (match)" else "  (different)")) fx 386 (if rs == st then okC else badC)
  , note "rules: much delta -> N3 / small muscle and fast eyes -> REM / much alpha -> wake / 2 or more spindles -> N2 / else -> N1" 30 440 dimC
  -- 下：ヒプノグラム 2 つ
  , drawHypno env hypY1 plan "a model night (the true stages, made from a seed)"
  , drawHypno env hypY2 scored ("judged by the rules (" ++ show n ++ " / " ++ show nEp ++ " epochs), match with the model " ++ (if n > 0 then fmtN (100 * i2d agree / i2d n) 1 else "0") ++ " %")
  , Color (col badC) (Pictures [ Line [(xAt i, hypY2 - 6), (xAt i, hypY2 - 1)] | i <- [0 .. n - 1], stageAt scored i /= stageAt plan i ])
  , Color (col inkC) (Line [(xAt ep, hypY1 - 2), (xAt ep, hypY2 + hypH + 2)])
  , note ("model night [min]: " ++ concat [ nm ++ " " ++ showNum (i2d (U.length (U.filter (== s) plan)) / 2) ++ "   " | (s, nm) <- zip [0 ..] stageNames ] ++ " synthetic data, for learning, not medical") hypX (hypY2 + hypH + 42) dimC
  , drawSelfTest env selfTest ]
  where
    (ep, plan, scored, d, f) = (wSel w, wPlan w, wScored w, wData w, wFeat w)
    n = U.length scored
    agree = U.length (U.filter id (U.zipWith (==) scored plan))
    st = stageAt plan ep
    rs = ruleStage f
    xAt i = hypX + hypW env * (i2f i + 0.5) / i2f nEp
    x0 = 110
    tw = min 640 (envW env - 620)
    row r (a, b, v, uvpp, c, uv) =
      let y = 178 + 90 * i2f (r :: Int)
          bx = x0 + tw + 10
      in Pictures [ baseLine x0 y tw, note a 30 (y - 4) c, note b 30 (y + 14) c, traceRow v x0 y tw uvpp c 1 0 nSamp
                  , Color (col inkC) (lineW 2 (bx, y + 18) (bx, y + 18 - d2f (uv / uvpp))), note (showNum uv ++ " uV") (bx + 6) (y + 14) inkC ]
    fx = x0 + tw + 110
    bw = max 120 (envW env - fx - 190)
    feat r (nm, v, top, thr, s) =
      let y = 140 + 40 * i2f (r :: Int)
          tx = fx + bw * d2f (thr / top)
      in Pictures [note nm fx (y + 4) dimC, barH lavC fx (y + 10) bw 10 (v / top), Color (col orangeC) (lineW 2 (tx, y + 5) (tx, y + 25)), note s (fx + bw + 10) (y + 20) inkC]

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev, my > 470, my < 720, mx >= hypX, mx <= hypX + hypW env = pure (select (floor ((mx - hypX) / hypW env * i2f nEp)) w)
  | otherwise = case keyOf ev of
      Just KL -> pure (select (wSel w - 1) w)
      Just KR -> pure (select (wSel w + 1) w)
      Just (KC 'n') -> pure (startNight (wSeed w) ((wVary w + 1) `mod` 4) (wSel w))
      Just (KC 'r') -> pure (startNight (wSeed w + 1) (wVary w) (wSel w))
      Just (KC 's') -> saveSvg "sleep_stages" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. 下の図をクリックして、5 つの段階の区間を 1 つずつ見よう。波形のどこがちがう？ 棒はしきい値のどちら側？
-- 2. REM と N1 の脳波だけを見くらべて、見分けられる？ 眼の動きと筋電を見ると？
-- 3. N でばらつきを 1・2・3 にしよう。一致の割合はどう下がる？ どの段階とどの段階をまちがえやすい？
-- 4. ★ thrDr（δ の割合のしきい値）を 0.3 や 0.8 にすると、N3 の長さはどう変わる？

-- ---- 自己テスト（合成した区間だけ）
selfTest :: [(String, Bool)]
selfTest =
  [ ("ばらつきなしの区間では、規則の判定が作った段階と一致する（5 段階 × 3 区間 = " ++ show hit ++ " / " ++ show tot ++ "）", hit == tot && tot == 15)
  , ("δ の割合は N3 がいちばん大きく（" ++ fmtN (av fDr 4) 2 ++ "）、α の割合は覚醒がいちばん大きい（" ++ fmtN (av fAr 0) 2 ++ "）。ほかの段階はしきい値より下"
    , av fDr 4 > thrDr && maximum (others fDr 4) < thrDr && av fAr 0 > thrAr && maximum (others fAr 0) < thrAr)
  , ("あごの筋電は REM がいちばん小さく（" ++ fmtN (av fEmg 1) 1 ++ " µV）、眼のすばやい動きは REM がいちばん大きい（" ++ fmtN (av fEog 1) 1 ++ " µV、ほかは " ++ fmtN (maximum (others fEog 1)) 1 ++ " 以下）"
    , av fEmg 1 < minimum (others fEmg 1) && av fEog 1 > 1.5 * maximum (others fEog 1))
  , ("紡錘波の数は N2 で " ++ fmtN (av sp 3) 1 ++ " 回（2 回以上）、N1 で " ++ fmtN (av sp 2) 1 ++ " 回（2 回未満）。脳波の大きさは N3（" ++ fmtN (rmsE 4) 0 ++ " µV）が N1（" ++ fmtN (rmsE 2) 0 ++ " µV）の 2 倍以上"
    , all ((>= 2) . fSp) (feats 3) && all ((< 2) . fSp) (feats 2) && rmsE 4 > 2 * rmsE 2 && rmsE 4 < 100 && rmsE 2 > 5)
  , ("一晩の模型：5 つの段階の区間の合計が 960（8 時間）、覚醒から始まり、N3 は前半に多く（" ++ show n3a ++ " と " ++ show n3b ++ "）、REM は後半に多い（" ++ show ra ++ " と " ++ show rb ++ "）"
    , U.length p == nEp && sum cnt == nEp && all (> 0) cnt && stageAt p 0 == 0 && n3a > n3b && rb > ra)
  , ("同じ種・同じ区間なら同じ信号、別の区間ならちがう（1e-6 に丸めたハッシュ）。一晩の模型も種で決まる"
    , sig 77 == sig 77 && intHash [eEeg (makeEpoch 3 77 3 0)] /= intHash [eEeg (makeEpoch 3 78 3 0)] && planHash 1 == intHash [U.map i2d p] && planHash 2 /= intHash [U.map i2d p])
  , ("ばらつき 3 では規則がまちがえはじめる（一致 " ++ show ok3 ++ " / 30：全部は合わないが、半分以上は合う）", ok3 < 30 && ok3 > 15) ]
  where
    made = [ [ (rmsOf (eEeg d), features d) | q <- [0 .. 2], let d = makeEpoch 3 (st * 10 + q) st 0 ] | st <- [0 .. 4] ]
    feats st = map snd (at' made st [])
    rmsE st = sum' (map ((/ 3) . fst) (at' made st []))
    hit = length [ () | st <- [0 .. 4], f <- feats st, ruleStage f == st ]
    tot = sum (map length made)
    sp f = i2d (fSp f)
    av g st = meanOf (map g (feats st))
    others g st = [ av g s | s <- [0 .. 4], s /= st ]
    p = nightPlan 1
    cnt = [ U.length (U.filter (== s) p) | s <- [0 .. 4] ]
    (front, back) = U.splitAt (nEp `div` 2) p
    count s v = U.length (U.filter (== s) v)
    (n3a, n3b, ra, rb) = (count 4 front, count 4 back, count 1 front, count 1 back)
    sig ep = let d = makeEpoch 3 ep 3 0 in intHash [eEeg d, eEog d, eEmg d]
    planHash s = intHash [U.map i2d (nightPlan s)]
    ok3 = length [ () | st <- [0 .. 4], q <- [0 .. 5], scoreEpoch 5 (st * 10 + q) st 3 == st ]

-- ==================================================
-- ここから下は「脳をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜の記録室：藍色の部屋、ラベンダーの波形、オレンジの合図）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (20, 22, 43)                            -- 背景（夜の藍色）

inkC :: RGB
inkC = (236, 232, 224)                        -- 文字（オフホワイト）

lavC :: RGB
lavC = (178, 160, 255)

orangeC :: RGB
orangeC = (255, 160, 88)

tealC :: RGB
tealC = (104, 204, 222)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (156, 159, 194)

panelC :: RGB
panelC = (30, 33, 62)

lineC :: RGB
lineC = (70, 74, 116)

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

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

vecNorm :: Vec -> Double
vecNorm a = sqrt (vecDot a a)

-- ---- ディジタルフィルタ（2 次の IIR = バイカッド。係数は RBJ の「クックブック」の形）。標本化周波数 fsHz = 250 Hz
fsHz :: Double                                -- 脳波計の標本化周波数 [Hz]（1 秒に 250 点）
fsHz = 250

-- 係数 5 つと、1 つ前・2 つ前の入力と出力
data Bq = Bq { cb0, cb1, cb2, ca1, ca2, hx1, hx2, hy1, hy2 :: !Double }

data Kind = BP | HP                           -- 帯域通過（f0 で利得 1）、高域通過

bqMake :: Kind -> Double -> Double -> Bq
bqMake kind f0 q = Bq (n0 / d0) (n1 / d0) (n2 / d0) ((-2 * c) / d0) ((1 - al) / d0) 0 0 0 0
  where
    w0 = (2 * pi * f0) / fsHz
    c = cos w0
    al = sin w0 / (2 * q)
    d0 = 1 + al
    (n0, n1, n2) = case kind of
      BP -> (al, 0, negate al)
      HP -> ((1 + c) / 2, negate (1 + c), (1 + c) / 2)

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

-- ---- 高速フーリエ変換（基数 2。長さは 2 のべき）。X[k] = Σ x[n]·exp(−2πi·kn/N)
fft :: U.Vector Double -> U.Vector Double -> (U.Vector Double, U.Vector Double)
fft re0 im0 = runST $ do
  re <- U.thaw re0
  im <- U.thaw im0
  let n = U.length re0
      -- ビットを逆順にした番号へ並べかえる
      reorder !i !j = when (i < n) $ do
        let next bit k = if k .&. bit /= 0 then next (bit `shiftR` 1) (k `xor` bit) else k `xor` bit
            j' = next (n `shiftR` 1) j
        when (i < j') (M.unsafeSwap re i j' >> M.unsafeSwap im i j')
        reorder (i + 1) j'
      -- 長さ len の変換を、半分の長さの変換 2 つから作る
      stage len = when (len <= n) $ do
        let ang = (-2 * pi) / i2d len
        blocks len (len `shiftR` 1) (cos ang) (sin ang) 0
        stage (len * 2)
      blocks !len !half !wr !wi !i = when (i < n) $ do
        fly half wr wi i 0 1 0
        blocks len half wr wi (i + len)
      fly !half !wr !wi !i !k !cr !ci = when (k < half) $ do
        ur <- M.unsafeRead re (i + k)
        ui <- M.unsafeRead im (i + k)
        pr <- M.unsafeRead re (i + k + half)
        qi <- M.unsafeRead im (i + k + half)
        let vr = pr * cr - qi * ci
            vi = pr * ci + qi * cr
        M.unsafeWrite re (i + k) (ur + vr)
        M.unsafeWrite im (i + k) (ui + vi)
        M.unsafeWrite re (i + k + half) (ur - vr)
        M.unsafeWrite im (i + k + half) (ui - vi)
        fly half wr wi i (k + 1) (cr * wr - ci * wi) (cr * wi + ci * wr)
  reorder 1 0
  stage 2
  (,) <$> U.unsafeFreeze re <*> U.unsafeFreeze im

hannWin :: Int -> U.Vector Double
hannWin n = U.generate n (\i -> 0.5 - 0.5 * cos ((2 * pi * i2d i) / i2d n))

-- 1 区間（x の start から nseg 点）の片側パワースペクトル密度 [単位²/Hz]。全部の周波数で足して df をかけると、区間の 2 乗平均（窓の重みつき）
segPsd :: Vec -> Int -> Int -> Bool -> Vec
segPsd x start nseg useHann = U.generate (h + 1) (\k -> (if k == 0 || k == h then 1 else 2) * (sq (U.unsafeIndex re k) + sq (U.unsafeIndex im k)) / (ws * fsHz))
  where
    h = nseg `div` 2
    seg = U.generate nseg (\i -> ix x (start + i))
    win = hannWin nseg
    ws = if useHann then vecDot win win else i2d nseg
    (re, im) = fft (if useHann then U.zipWith (*) seg win else seg) (U.replicate nseg 0)

-- 長い記録を nseg 点の区間（半分ずつ重ねる）に分け、スペクトルを平均する（ウェルチ法）。k 番目は周波数 k·fs/nseg
welchPsd :: Vec -> Int -> Vec
welchPsd x nseg = if null segs then U.replicate (h + 1) 0 else U.map (/ i2d (length segs)) (foldl' (U.zipWith (+)) (U.replicate (h + 1) 0) segs)
  where
    h = nseg `div` 2
    segs = [ segPsd x s nseg True | s <- takeWhile (\s -> s + nseg <= U.length x) [0, h ..] ]

-- f1 ≤ f < f2 の帯域のパワー [単位²]（密度 × 周波数の刻み df の和）
psdBand :: Vec -> Int -> Double -> Double -> Double
psdBand p nseg f1 f2 = U.ifoldl' (\s k v -> let f = i2d k * df in if f >= f1 && f < f2 then s + v * df else s) 0 p
  where df = fsHz / i2d nseg

-- ---- 合成の脳波：リズム = 白色ノイズを共振するバイカッド（帯域通過）に通したもの。背景 = 1/f に近いノイズ（本物の記録は使わない。単位は µV）
bandLo, bandHi, bandF0, bandQ :: [Double]
bandLo = [0.5, 4, 8, 13, 30]                  -- 帯域の境目 [Hz]（教科書によって少しちがう）
bandHi = [4, 8, 13, 30, 45]
bandF0 = [2, 6, 10, 20, 38]                   -- 各リズムの中心の周波数
bandQ = [1.5, 4, 6, 4, 6]                     -- ★ 各リズムの鋭さ Q

data Rhythm = Rhythm { rF :: !Bq, rG :: !Double }

rhythmNew :: Double -> Double -> Rhythm
rhythmNew f0 q = let f = bqMake BP f0 q in Rhythm f (1 / bqNoiseGain f)

-- 白色ノイズの列 → RMS がほぼ 1 のリズム（と、続きの状態）
rhythmRun :: Rhythm -> Vec -> (Vec, Rhythm)
rhythmRun (Rhythm f g) w = let (y, !f') = bqRun f w in (U.map (* g) y, Rhythm f' g)

bandRhythm :: Int -> Rhythm                   -- b 番目の帯域のリズム（0〜4 = δ〜γ）
bandRhythm b = at' bandRhythms b (rhythmNew 10 6)

bandRhythms :: [Rhythm]
bandRhythms = zipWith rhythmNew bandF0 bandQ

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

-- 何倍かして足し合わせる（列の長さは同じ）
mixV :: Int -> [(Double, Vec)] -> Vec
mixV n = foldl' (\s (k, v) -> U.zipWith (\a b -> a + k * b) s v) (U.replicate n 0)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- 脳波計の 1 行：arr[i0 .. i0+n) を、横幅 w に。たては uvPerPx [µV/ピクセル]、上がプラス
traceRow :: Vec -> Float -> Float -> Float -> Double -> RGB -> Float -> Int -> Int -> Picture
traceRow arr x y w uvPerPx c sw i0 n = Color (col c) (polyline sw
  [ (x + i2f i / i2f n * w, y - d2f (clampv (v / uvPerPx) (-400) 400)) | i <- [0, stride .. min n (U.length arr - i0) - 1], let v = ix arr (i0 + i), isFin v ])
  where stride = max 1 (floor (i2f n / w)) :: Int

baseLine :: Float -> Float -> Float -> Picture    -- 波形の 0 の線
baseLine x y w = Color (col lineC) (lineW 1 (x, y) (x + w, y))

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
