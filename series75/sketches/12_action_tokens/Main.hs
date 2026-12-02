-- ============================================
-- 75-12 行動を言葉のように（トークン）─ 連続の行動（ハンドルの切り方 a、−1〜1）を K 個の区間に分け、区間の番号 = トークンにする。
--   小さな MLP + ソフトマックスが「いまの状態（観測）・前の 2 つのトークン・時刻 → 次のトークンの確率」を学び、1 つずつ確率で選んで行動の列を生成する（自己回帰）。
--   文章を 1 語ずつ作る言語モデルと同じ形なので、視覚・言語・行動モデル（シリーズ 77 の VLA）は行動をこうしてトークンにすることがある。
--   区間を細かくすると誤差は減るが、選ぶ候補（K）が増えて学ぶのがむずかしくなる。
-- 操作：← → 区間の数 K / ↑↓ 温度（確率のとがり具合）/ スペース 引き直す / R 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nStep, ctx :: Int
nStep = 24                                    -- ★ 行動の数
ctx = 2                                       -- ★ 見る前のトークンの数

speed, turn, obR :: Double
speed = 0.1                                   -- ★ 1 歩の長さ
turn = 0.2                                    -- ★ ハンドル 1 のときの曲がり方 [rad]
obR = 0.3                                     -- ★ 障害物の半径

kList :: [Int]
kList = [4, 8, 16, 32, 64]                    -- ★ えらべる区間の数

nDemo, nDraw, hid, bs, stepsPerFrame, trainMax, warmChunk :: Int
nDemo = 400
nDraw = 24
hid = 48
bs = 64
stepsPerFrame = 4
trainMax = 4000
warmChunk = 20                                -- ← → や R の直後の 200 回の学習を、1 コマにこの回数ずつ（画面を止めないため）

type St = (Double, Double, Double)            -- 状態 (x, y, θ)

-- 生成した 1 本：トークンの列と、各歩の確率
data Seq = Seq { sqToks :: [Int], sqProbs :: [Arr] }

data World = World
  { wKIdx     :: !Int
  , wTemp     :: !Double
  , wDemoA    :: V.Vector [Double]            -- お手本の行動の列
  , wDemoS    :: V.Vector Double              -- お手本の最初の y
  , wDemoSt   :: V.Vector (V.Vector St)       -- お手本の各歩の前の状態
  , wDemoTok  :: V.Vector (U.Vector Int)      -- いまの K でのお手本のトークン（毎回作らないように）
  , wRms      :: [Double]                     -- K ごとの誤差（RMS）
  , wNet      :: !Net
  , wOpt      :: !Adam
  , wSteps    :: !Int
  , wLossAcc  :: !Double
  , wLossHist :: [Double]
  , wDrawn    :: [Seq]
  , wFrame    :: !Int
  , wWarm     :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

world0 :: World
world0 = finishWarm (rebuild (makeDemos (World 2 1 V.empty V.empty V.empty V.empty [] (Net []) (makeAdam (Net [])) 0 0 [] [] 0 0 (rngOf 1) [])))

main :: IO ()
main = runSketch (sketch "75-12 Action tokens" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world0 { wTest = selfTest }
      forceW w `seq` pure w
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

withRng :: World -> R a -> (a, World)
withRng w m = let (a, g) = runWith (wRng w) m in (a, w { wRng = g })

curK :: World -> Int
curK w = at' kList (wKIdx w) 16

wrapA :: Double -> Double
wrapA a0 = let up a = if a > pi then up (a - 2 * pi) else a
               dn a = if a < negate pi then dn (a + 2 * pi) else a
           in dn (up a0)

rollout :: [Double] -> Double -> [(Double, Double)]   -- 行動の列 → 通った道（向き θ を a·turn ずつ変えながら進む）
rollout acts y0 = go (-1.15) y0 0 acts
  where go x y th as = (x, y) : case as of
          [] -> []
          (a : rest) -> let th' = th + turn * a in go (x + speed * cos th') (y + speed * sin th') th' rest

-- お手本：上（side = 1）か下の中継点 → ゴールへハンドルを切る（少しゆらぎ）
demoActs :: Double -> Double -> R [Double]
demoActs side y0 = go 0 (-1.15) y0 0 (0 :: Int) []
  where
    wp k = if k == 0 then (-0.05, side * 0.62) else (1.2, 0)
    go s x y th k acc
      | s >= nStep = pure (reverse acc)
      | otherwise = do
          let k' = if k == 0 && x > -0.2 then 1 else k
              (wx, wy) = wp k'
              want = atan2 (wy - y) (wx - x)
          z <- randn
          let a = clampv (2.2 * wrapA (want - th) + 0.12 * z) (-1) 1
              th' = th + turn * a
          go (s + 1) (x + speed * cos th') (y + speed * sin th') th' k' (a : acc)

statesOf :: [Double] -> Double -> [St]         -- 各歩の前の状態 (x, y, θ)
statesOf acts y0 = go (-1.15) y0 0 acts
  where go x y th as = case as of
          [] -> []
          (a : rest) -> let th' = th + turn * a in (x, y, th) : go (x + speed * cos th') (y + speed * sin th') th' rest

makeDemos :: World -> World
makeDemos w0 =
  let (rows, w) = withRng w0 { wRng = rngOf 7512 } $ mapM (\k -> do
                    y0 <- (\u -> -0.1 + 0.2 * u) <$> rnd
                    as <- demoActs (if odd k then 1 else -1) y0
                    pure (as, y0)) [0 .. nDemo - 1 :: Int]
      demoA = V.fromList (map fst rows)
  in w { wDemoA = demoA, wDemoS = V.fromList (map snd rows), wDemoSt = V.fromList [ V.fromList (statesOf a y) | (a, y) <- rows ]
       , wRms = [ rmsQuant demoA k | k <- kList ] }

encodeTok :: Double -> Int -> Int              -- ★ 連続 → トークン（区間の番号）
encodeTok a k = floorI (clampv (i2d (floorI (((a + 1) / 2) * i2d k))) 0 (i2d (k - 1)))

decodeTok :: Int -> Int -> Double              -- ★ トークン → 区間のまん中の値
decodeTok t k = -1 + (2 * (i2d t + 0.5)) / i2d k

inW :: Int -> Int
inW k = ctx * (k + 1) + tembN + 4

-- 入力 = 前の ctx 個のトークン（足りない所は「始め」の記号 K）の one-hot + 時刻の特徴 + いまの状態（観測）
inputRow :: Int -> U.Vector Int -> St -> Int -> Arr
inputRow k hist (x, y, th) s = U.create $ do
  row <- UM.replicate (inW k) 0
  forM_ [0 .. ctx - 1] $ \c -> let j = s - 1 - c
                                   tk = if j >= 0 then hist U.! j else k
                               in UM.write row (c * (k + 1) + tk) 1
  let o = ctx * (k + 1)
  forM_ (zip [0 ..] (tEmb (i2d s / i2d nStep))) $ \(i, v) -> UM.write row (o + i) v
  UM.write row (o + tembN) x
  UM.write row (o + tembN + 1) y
  UM.write row (o + tembN + 2) (cos th)
  UM.write row (o + tembN + 3) (sin th)
  pure row

rebuild :: World -> World
rebuild w0 =
  let k = curK w0
      (n, w) = withRng w0 { wRng = rngOf (7512 + k) } (makeNet [inW k, hid, k])
  in w { wNet = n, wOpt = makeAdam n, wSteps = 0, wLossAcc = 0, wLossHist = [], wWarm = 200
       , wDemoTok = V.map (\as -> U.fromList (map (`encodeTok` k) as)) (wDemoA w) }

-- ミニバッチ：お手本の列からランダムな位置を選び、(前のトークン, 時刻) → 次のトークン
batchOf :: World -> Int -> R (Arr, [Int])
batchOf w b = do
  let k = curK w
  rows <- replicateR b $ do
    u1 <- rnd
    u2 <- rnd
    let d = floorI (u1 * i2d nDemo)
        s = floorI (u2 * i2d nStep)
        toks = wDemoTok w V.! d
    pure (inputRow k toks ((wDemoSt w V.! d) V.! s) s, toks U.! s)
  pure (U.concat (map fst rows), map snd rows)

lrAt :: Int -> Double
lrAt s = 0.01 * (0.1 + 0.9 * 0.5 * (1 + cos (pi * min 1 (i2d s / i2d trainMax))))

trainSome :: Int -> World -> World
trainSome k0 w0 = go k0 w0
  where
    go 0 w = w
    go i w
      | wSteps w >= trainMax = w
      | otherwise =
          let ((x, ys), w1) = withRng w (batchOf w bs)
              (loss, mg) = ceStep (wNet w) x ys bs (curK w) (Just (zeroGrads (wNet w)))   -- ★ 交差エントロピー
              (n, o) = adamStep (wNet w) (wOpt w) (maybe [] id mg) (lrAt (wSteps w))
              st = wSteps w + 1
              acc = wLossAcc w + loss
              w2 = if st `mod` 50 == 0 then w1 { wLossHist = wLossHist w ++ [acc / 50], wLossAcc = 0 } else w1 { wLossAcc = acc }
          in go (i - 1) w2 { wNet = n, wOpt = o, wSteps = st }

finishWarm :: World -> World
finishWarm w = if wWarm w > 0 then resample (trainSome (wWarm w) w { wWarm = 0 }) else w

-- ★ 自己回帰：1 つ選んでは、それを次の入力に
generateSeq :: Net -> Int -> Double -> R Seq
generateSeq net k tp = go 0 [] [] (-1.15, 0, 0)
  where
    go s toks probs st@(x, y, th)
      | s >= nStep = pure (Seq (reverse toks) (reverse probs))
      | otherwise = do
          let row = inputRow k (U.fromList (reverse toks)) st s
              z = U.map (/ tp) (netOut net row 1)
              p = softmaxAt z 0 k
          tk <- pickCat p
          let th' = th + turn * decodeTok tk k                  -- 選んだ行動で 1 歩進め、次の観測に
          go (s + 1) (tk : toks) (p : probs) (x + speed * cos th', y + speed * sin th', th')

resample :: World -> World
resample w0 = let (d, w) = withRng w0 (replicateR nDraw (generateSeq (wNet w0) (curK w0) (wTemp w0))) in w { wDrawn = d }

hitsObs :: [(Double, Double)] -> Bool
hitsObs = any (\(x, y) -> hypot x y < obR)

rmsQuant :: V.Vector [Double] -> Int -> Double
rmsQuant demoA k = let es = [ sq (a - decodeTok (encodeTok a k) k) | d <- V.toList demoA, a <- d ] in sqrt (sumOf es / i2d (length es))

step :: World -> World
step w
  | wWarm w > 0 = let k = min warmChunk (wWarm w)
                      w1 = trainSome k w { wWarm = wWarm w - k }
                  in if wWarm w1 == 0 then resample w1 else w1
  | otherwise =
      let fc = wFrame w + 1
          w1 = trainSome stepsPerFrame w { wFrame = fc }
      in forceW (if fc `mod` 45 == 0 then resample w1 else w1)

forceW :: World -> World
forceW w = wLossAcc w `seq` sum (map (sum . sqToks) (wDrawn w)) `seq` w

draw :: Env -> World -> Picture
draw env w = view env
  [ paper env
  , hudTitle env "Actions as words (tokens): pick one token at a time by probability"
      ("Left/Right number of bins K = " ++ show k ++ "   Up/Down temperature " ++ fmtN (wTemp w) 2 ++ "   Space draw again   R retrain   (training "
       ++ show (wSteps w) ++ " / " ++ show trainMax ++ ")")
  , panelBox 40 110 s s
  , Color (col obsc) (uncurry circleAt (vP vw (0, 0)) (2 * f2 obR * vs vw))
  , Color (colA 80 verm) (Pictures [ polyline 1.3 (map (vP vw) (rollout (wDemoA w V.! i) (wDemoS w V.! i))) | i <- [0, 19 .. V.length (wDemoA w) - 1] ])
  , Pictures [ Color (colA 150 (if h then badc else indigo)) (polyline 1.8 [ vP vw (clampv x (-1.4) 1.4, clampv y (-1.4) 1.4) | (x, y) <- pts ]) | (pts, h) <- paths ]
  , note ("red = demos, blue = paths from tokens (" ++ show nDraw ++ ": up " ++ show nUp ++ " / down " ++ show (nDraw - nUp) ++ ", hits " ++ show nHit ++ ")") 40 (110 + s + 20) ink 14
  -- ---- 右上：連続の行動と、トークンにした階段
  , plotAxes g1 "time (step)" "action a of one demo (red) and its token value (ochre)" [0, 12, 23] [-1, 0, 1]
  , if k <= 32 then Color (colA 120 linec) (Pictures [ rectTL (gx g1) (gY g1 (-1 + (2 * i2d j) / i2d k)) (gw g1) 1 | j <- [1 .. k - 1] ]) else Blank
  , drawCurve g1 demo1 verm 2.5
  , drawCurve g1 [ decodeTok (encodeTok a k) k | a <- demo1 ] ochre 2
  -- ---- 右中：区間の数と誤差
  , plotAxes g2 "number of bins K" "" [] [0, 0.15, 0.3]
  , note "RMS error: dots = measured," (gx g2) (gy g2 - 28) ink 14
  , note "line = 1 / (K sqrt 3)" (gx g2) (gy g2 - 8) ink 14
  , Pictures [ sayT (show kk) (gX g2 (i2d i)) (gy g2 + gh g2 + 4) 14 (col dimc) True | (i, kk) <- zip [0 :: Int ..] kList ]
  , drawCurve g2 [ 1 / (i2d kk * sqrt 3) | kk <- kList ] dimc 1.5
  , Pictures [ Color (col (if i == wKIdx w then verm else ochre)) (circleAt (gX g2 (i2d i)) (gY g2 r) (if i == wKIdx w then 11 else 7)) | (i, r) <- zip [0 :: Int ..] (wRms w) ]
  , plotAxes g3 "training (x 50)" "cross-entropy" [0, 40, 80] [0, i2d (jsRound (log (i2d k)))]
  , drawCurve g3 (wLossHist w) indigo 2
  -- ---- 右下：1 本目の 6 歩目の、次のトークンの確率
  , case wDrawn w of
      (sq0 : _) | gy g4 + gh g4 < envH env - 20 ->
        let p = at' (sqProbs sq0) 5 U.empty
            chosen = at' (sqToks sq0) 5 (-1)
        in Pictures [ plotAxes g4 "token (bin index)" ("Path 1, step 6: next-token probs (sum " ++ fmtN (U.sum p) 3 ++ "), blue = picked") [0, i2d k] [0, 1]
                    , Pictures [ Color (col (if j == chosen then indigo else linec)) (rectTL (gX g4 (i2d j) + 0.5) (gY g4 pj) (max 1 (gw g4 / i2f k - 1)) (gy g4 + gh g4 - gY g4 pj))
                               | (j, pj) <- zip [0 ..] (U.toList p) ] ]
      _ -> Blank
  , drawSelfTest env (wTest w) ]
  where
    k = curK w
    s = min (envH env - 170) (envW env * 0.42)
    vw = VW (40 + s / 2) (110 + s / 2) (s / 2.8)
    paths = [ let pts = rollout (map (`decodeTok` k) (sqToks sq0)) 0 in (pts, hitsObs pts) | sq0 <- wDrawn w ]
    nHit = length (filter snd paths)
    nUp = length [ () | (pts, _) <- paths, snd (at' pts 12 (0, 0)) > 0 ]
    demo1 = if V.length (wDemoA w) > 1 then wDemoA w V.! 1 else []
    px = 40 + s + 50
    pw = envW env - px - 40
    ghh = max 70 (min 140 ((envH env - 420) / 3))
    g1 = G px 135 pw ghh 0 (i2d (nStep - 1)) (-1) 1
    g2 = G px (135 + ghh + 64) (pw * 0.5) ghh 0 (i2d (length kList - 1)) 0 0.3
    g3 = G (px + pw * 0.58) (gy g2) (pw * 0.42) ghh 0 (i2d trainMax / 50) 0 (log (i2d k) + 0.3)
    g4 = G px (gy g2 + ghh + 64) pw ghh 0 (i2d k) 0 1

event :: Env -> Event -> World -> IO World
event _ ev w0 = pure $ case ev of
  EventKey (SpecialKey KeyLeft) Down _ _ -> rebuild w { wKIdx = max 0 (wKIdx w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> rebuild w { wKIdx = min (length kList - 1) (wKIdx w + 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> resample w { wTemp = min 3 (wTemp w * 1.25) }
  EventKey (SpecialKey KeyDown) Down _ _ -> resample w { wTemp = max 0.2 (wTemp w / 1.25) }
  EventKey (SpecialKey KeySpace) Down _ _ -> resample w
  EventKey (Char c) Down _ _
    | c `elem` "rR" -> rebuild w
  _ -> w0
  where w = finishWarm w0                     -- キーの前に、残っている最初の学習をすませる（乱数の順番を p5.js 版と同じに）

-- ---------- やってみよう ----------
-- 1. K = 4 にすると、道はどうなる？ 誤差のグラフと見くらべよう
-- 2. 温度を 0.3 まで下げると（いちばん確率の高いトークンばかり）、上と下の割合は？ 3 まで上げると？
-- 3. K = 64 では学習がおそい？ 交差エントロピーのグラフの高さ（log K）にも注目
-- 4. inputRow の「いまの状態」を 0 にすると（トークンだけ見る）、道はどうなる？ 観測がいるのはなぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 7523
  qs <- mapM (\k -> replicateR 500 $ do
                 a <- (\u -> u * 2 - 1) <$> rnd
                 let t = encodeTok a k
                 pure (t >= 0 && t < k, abs (decodeTok t k - a) * i2d k)) kList
  let inRange = all fst (concat qs)
      worst = foldl' maxN 0 (map snd (concat qs))
  okS <- replicateR 30 $ do
    z <- U.fromList <$> replicateR 5 ((* 30) <$> randn)
    let p = softmaxAt z 0 5
    pure (near (U.sum p) 1 1e-12 && U.all (>= 0) p)
  let k = 8
      ys = [3, 0, 7, 5]
      x = U.concat [ inputRow k (U.fromList ys) (0.1 * i2d n, -0.2, 0.3 * i2d n) n | n <- [0 .. 3] ]
  n0 <- makeNet [inW k, 7, k]
  let (_, gr) = ceStep n0 x ys 4 k (Just (zeroGrads n0))
  gc <- gradCheck n0 (\n -> fst (ceStep n x ys 4 k Nothing)) (maybe [] id gr) 6
  as <- mapM (\j -> demoActs (if odd j then 1 else -1) 0) [0 .. 59 :: Int]
  let dA = V.fromList as
      dSt = V.fromList [ V.fromList (statesOf a 0) | a <- as ]
  n1 <- makeNet [inW k, 24, k]
  let rows = [ (inputRow k tk ((dSt V.! d) V.! s) s, tk U.! s) | n <- [0 .. 199 :: Int], let d = n `mod` 60, let s = n `mod` nStep, let tk = U.fromList (map (`encodeTok` k) (dA V.! d)) ]
      ex = U.concat (map fst rows)
      eys = map snd rows
      l0 = fst (ceStep n1 ex eys 200 k Nothing)
      (n1', _) = foldl' (\(nn, o) _ -> let (_, g2) = ceStep nn ex eys 200 k (Just (zeroGrads nn)) in adamStep nn o (maybe [] id g2) 0.01) (n1, makeAdam n1) [1 .. 200 :: Int]
  pure
    [ ("トークン → 値の誤差 ≤ 区間の半分（= 1/K）（K = 4〜64、2500 個）", worst <= 1 + 1e-12)
    , ("はしの値もトークンの範囲 0〜K−1 に入る（a = −1 → 0、a = 1 → K − 1）", inRange && encodeTok (-1) 16 == 0 && encodeTok 1 16 == 15)
    , ("ソフトマックスの確率は 0 以上で合計 = 1（大きな数でも、30 通り）", and okS)
    , ("交差エントロピーの勾配（p − one-hot）を逆伝播した値 = 中心差分（相対誤差 < 1e-4）", gc < 1e-4)
    , ("200 回学習すると交差エントロピーが下がる", fst (ceStep n1' ex eys 200 k Nothing) < l0) ]

-- ==================================================
-- ここから下は「生成モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 数の並び（点の集まり [x0, y0, x1, y1, …] やネットの入力）は Arr = U.Vector Double
-- ==================================================
-- ---- 色と小さな道具（インクのにじみ：生成りの紙、墨の文字、藍 = 生成したもの、朱 = お手本・データ）
type RGB = (Float, Float, Float)

bgc, ink, indigo, verm, moss, ochre, plum, teal, dimc, panelc, linec, okc, badc, obsc :: RGB
bgc = (245, 241, 232)                         -- 背景（生成りの紙）
ink = (30, 32, 44)                            -- 文字（墨）
indigo = (46, 64, 152)                        -- 藍 = 生成したもの
verm = (218, 72, 40)                          -- 朱 = お手本・データ
moss = (60, 126, 84)
ochre = (186, 132, 24)
plum = (126, 66, 140)
teal = (22, 122, 136)
dimc = (114, 108, 100)
panelc = (234, 228, 216)
linec = (192, 184, 170)
okc = (36, 128, 68)
badc = (200, 40, 50)
obsc = (60, 56, 70)                           -- 障害物

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- 層 Layer：重み lW（W[o * nin + i] = 入力 i → 出力 o の重み）とバイアス lB
-- まとめて計算：入力 X は B 行 × nin 列を 1 本の Arr に並べたもの（行 = 1 つの例）
data Layer = Layer { lNin, lNout :: !Int, lW, lB :: !Arr }
newtype Net = Net { netL :: [Layer] }
type Grads = [(Arr, Arr)]                     -- 層ごとの (∂損失/∂W, ∂損失/∂b)
data Adam = Adam { adT :: !Int, adM, adV :: Grads }

makeNet :: [Int] -> R Net                     -- 重みは randn() × √(1/入力の数)
makeNet sizes = makeNetG sizes 1

makeNetG :: [Int] -> Double -> R Net          -- gain 倍の重みで
makeNetG sizes gain = do
  ls <- mapM (\(nin, nout) -> do
                let sc = gain * sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) (fmap (* sc) randn)
                pure (Layer nin nout (U.fromList ws) (U.replicate nout 0))) (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls))

forceNet :: Net -> Net                        -- 中身を計算しきる（遅延をためない）
forceNet n = foldr (\l acc -> lW l `seq` lB l `seq` acc) () (netL n) `seq` n

netSizes :: Net -> [Int]
netSizes (Net ls) = case ls of
  [] -> []
  (l : _) -> lNin l : map lNout ls

-- 1 つの層の前向き（B 行まとめて）。最後の層だけ tanh をかけない
-- 速くするため出力 4 つを同時に計算する（それぞれの足す順番は 1 つずつのときと同じ）
layerFwd :: Bool -> Layer -> Int -> Arr -> Arr
layerFwd lastL (Layer nin nout w b) bsz h = U.create $ do
  out <- UM.unsafeNew (bsz * nout)
  let act s = if lastL then s else tanh s
      ix = U.unsafeIndex
      goN n = when (n < bsz) $ goO n 0 >> goN (n + 1)
      goO n o
        | o + 3 < nout = do
            let hi = n * nin
                r0 = o * nin
                r1 = r0 + nin
                r2 = r1 + nin
                r3 = r2 + nin
                oi = n * nout + o
                sm !a0 !a1 !a2 !a3 i
                  | i >= nin = do
                      UM.unsafeWrite out oi (act a0)
                      UM.unsafeWrite out (oi + 1) (act a1)
                      UM.unsafeWrite out (oi + 2) (act a2)
                      UM.unsafeWrite out (oi + 3) (act a3)
                  | otherwise = let hv = ix h (hi + i)
                                in sm (a0 + ix w (r0 + i) * hv) (a1 + ix w (r1 + i) * hv) (a2 + ix w (r2 + i) * hv) (a3 + ix w (r3 + i) * hv) (i + 1)
            sm (ix b o) (ix b (o + 1)) (ix b (o + 2)) (ix b (o + 3)) 0
            goO n (o + 4)
        | o < nout = do
            let hi = n * nin
                r = o * nin
                sm !s i = if i >= nin then s else sm (s + ix w (r + i) * ix h (hi + i)) (i + 1)
            UM.unsafeWrite out (n * nout + o) (act (sm (ix b o) 0))
            goO n (o + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- 前向き：各層の出力を順に（acts !! 0 = 入力、最後が答え）。逆伝播で使う
netRun :: Net -> Arr -> Int -> [Arr]
netRun (Net ls) x bsz = go x ls
  where nl = length ls
        go h [] = [h]
        go h (l : rest) = let o = layerFwd (length rest == 0) l bsz h in o `seq` (h : go o rest)
        _ = nl

netOut :: Net -> Arr -> Int -> Arr              -- 答えだけ（B 行）
netOut net x bsz = lastOr U.empty (netRun net x bsz)

zeroGrads :: Net -> Grads
zeroGrads (Net ls) = [ (U.replicate (U.length (lW l)) 0, U.replicate (U.length (lB l)) 0) | l <- ls ]

-- ★ 逆伝播：gOut = ∂損失/∂出力（B 行）を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を grads に足す。
--   grads が Nothing なら重みの勾配は作らない。戻り値 = (足した grads, ∂損失/∂入力)
--   足す順番は p5.js 版と同じ（例の番号 n の順、出力 o の順。勾配が 0 の所はとばす）
netBack :: Net -> [Arr] -> Int -> Arr -> Maybe Grads -> (Maybe Grads, Arr)
netBack (Net ls) acts bsz gOut mg = go (reverse (zip3 [0 :: Int ..] ls acts)) gOut []
  where
    gsV = fmap V.fromList mg
    go [] g done = (fmap (const done) mg, g)
    go ((k, Layer nin nout w _, h) : rest) g done =
      let gin = backIn (k > 0) nin nout bsz w h g
          done' = case gsV of
            Nothing -> done
            Just gv -> let (gw0, gb0) = gv V.! k
                           gw = backW nin nout bsz h g gw0
                           gb = U.generate nout $ \o ->
                                  let sm !s n = if n >= bsz then s else
                                                  let gv' = U.unsafeIndex g (n * nout + o) in sm (if gv' == 0 then s else s + gv') (n + 1)
                                  in sm (U.unsafeIndex gb0 o) 0
                       in gw `seq` gb `seq` ((gw, gb) : done)
      in (if k > 0 then gin `seq` () else ()) `seq` go rest gin done'   -- 入力についての勾配は使うときだけ計算する

-- ∂損失/∂入力：gin[n, i] = Σ_o g[n, o] · W[o, i]（o の順に足す）。隠れ層なら tanh の微分 1 − tanh² を掛ける
backIn :: Bool -> Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backIn hidden nin nout bsz w h g = U.create $ do
  out <- UM.unsafeNew (bsz * nin)
  let ix = U.unsafeIndex
      fin j v = if hidden then let hj = ix h j in v * (1 - hj * hj) else v
      goN n = when (n < bsz) $ goI n 0 >> goN (n + 1)
      goI n i
        | i + 3 < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !a0 !a1 !a2 !a3 o
                  | o >= nout = do
                      UM.unsafeWrite out j (fin j a0)
                      UM.unsafeWrite out (j + 1) (fin (j + 1) a1)
                      UM.unsafeWrite out (j + 2) (fin (j + 2) a2)
                      UM.unsafeWrite out (j + 3) (fin (j + 3) a3)
                  | otherwise = let gv = ix g (oi + o)
                                    r = o * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (o + 1)
                                   else sm (a0 + gv * ix w r) (a1 + gv * ix w (r + 1)) (a2 + gv * ix w (r + 2)) (a3 + gv * ix w (r + 3)) (o + 1)
            sm 0 0 0 0 0
            goI n (i + 4)
        | i < nin = do
            let oi = n * nout
                j = n * nin + i
                sm !s o = if o >= nout then s else let gv = ix g (oi + o) in sm (if gv == 0 then s else s + gv * ix w (o * nin + i)) (o + 1)
            UM.unsafeWrite out j (fin j (sm 0 0))
            goI n (i + 1)
        | otherwise = pure ()
  goN 0
  pure out

-- ∂損失/∂W：gW[o, i] = もとの値 + Σ_n g[n, o] · h[n, i]（n の順に足す）
backW :: Int -> Int -> Int -> Arr -> Arr -> Arr -> Arr
backW nin nout bsz h g gw0 = U.create $ do
  out <- UM.unsafeNew (nout * nin)
  let ix = U.unsafeIndex
      goO o = when (o < nout) $ goI o 0 >> goO (o + 1)
      goI o i
        | i + 3 < nin = do
            let j = o * nin + i
                sm !a0 !a1 !a2 !a3 n
                  | n >= bsz = do
                      UM.unsafeWrite out j a0
                      UM.unsafeWrite out (j + 1) a1
                      UM.unsafeWrite out (j + 2) a2
                      UM.unsafeWrite out (j + 3) a3
                  | otherwise = let gv = ix g (n * nout + o)
                                    hi = n * nin + i
                                in if gv == 0 then sm a0 a1 a2 a3 (n + 1)
                                   else sm (a0 + gv * ix h hi) (a1 + gv * ix h (hi + 1)) (a2 + gv * ix h (hi + 2)) (a3 + gv * ix h (hi + 3)) (n + 1)
            sm (ix gw0 j) (ix gw0 (j + 1)) (ix gw0 (j + 2)) (ix gw0 (j + 3)) 0
            goI o (i + 4)
        | i < nin = do
            let j = o * nin + i
                sm !s n = if n >= bsz then s else let gv = ix g (n * nout + o) in sm (if gv == 0 then s else s + gv * ix h (n * nin + i)) (n + 1)
            UM.unsafeWrite out j (sm (ix gw0 j) 0)
            goI o (i + 1)
        | otherwise = pure ()
  goO 0
  pure out

-- grads に足すとき（Nothing を渡さない版）
netBackG :: Net -> [Arr] -> Int -> Arr -> Grads -> (Grads, Arr)
netBackG net acts bsz g gs = let (m, gx) = netBack net acts bsz g (Just gs) in (maybe gs id m, gx)

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep (Net ls) (Adam t0 ms vs) grads lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v = runST $ do
        let n = U.length p
        p' <- UM.unsafeNew n
        m' <- UM.unsafeNew n
        v' <- UM.unsafeNew n
        forM_ [0 .. n - 1] $ \j -> do
          let gj = clampv (U.unsafeIndex g j) (-1e3) 1e3
              mj = b1 * U.unsafeIndex m j + (1 - b1) * gj
              vj = b2 * U.unsafeIndex v j + (1 - b2) * gj * gj
          UM.unsafeWrite m' j mj
          UM.unsafeWrite v' j vj
          UM.unsafeWrite p' j (U.unsafeIndex p j - (lr * (mj / c1)) / (sqrt (vj / c2) + 1e-8))
        (,,) <$> U.unsafeFreeze p' <*> U.unsafeFreeze m' <*> U.unsafeFreeze v'
      one l (gw, gb) (mw, mb) (vw, vb) =
        let (w', mw', vw') = upd (lW l) gw mw vw
            (b', mb', vb') = upd (lB l) gb mb vb
        in (l { lW = w', lB = b' }, (mw', mb'), (vw', vb'))
      rs = zipWith4' one ls grads ms vs
      ls' = [ a | (a, _, _) <- rs ]
      ms' = [ b | (_, b, _) <- rs ]
      vs' = [ c | (_, _, c) <- rs ]
      net' = forceNet (Net ls')
  in foldr (\(a, b) acc -> a `seq` b `seq` acc) () (ms' ++ vs') `seq` (net', Adam t ms' vs')
  where zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
        zipWith4' _ _ _ _ _ = []

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の平均（B 行）。勾配を grads に足して (損失, grads) を返す
mseStep :: Net -> Arr -> Arr -> Int -> Grads -> (Double, Grads)
mseStep net x y bsz gs =
  let acts = netRun net x bsz
      out = lastOr U.empty acts
      bd = i2d bsz
      e j = U.unsafeIndex out j - U.unsafeIndex y j
      loss = U.foldl' (\s j -> let ej = e j in s + 0.5 * ej * ej) 0 (U.enumFromN 0 (U.length out))
      g = U.generate (U.length out) (\j -> e j / bd)
      (gs', _) = netBackG net acts bsz g gs
  in (loss / bd, gs')

mseLoss :: Net -> Arr -> Arr -> Int -> Double
mseLoss net x y bsz =
  let out = netOut net x bsz
      s = U.ifoldl' (\a j o -> let e = o - U.unsafeIndex y j in a + 0.5 * (e * e)) 0 out
  in s / i2d bsz

-- 1 つの重みを書きかえたネット（勾配チェック用）。isB = バイアスなら True
setParam :: Net -> Int -> Bool -> Int -> Double -> Net
setParam (Net ls) k isB j v = Net [ if i /= k then l else if isB then l { lB = lB l U.// [(j, v)] } else l { lW = lW l U.// [(j, v)] } | (i, l) <- zip [0 ..] ls ]

-- ★ 勾配チェック：手で書いた勾配と、重みを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
--   lossOf = 書きかえたネットでの損失。調べる重みは乱数で count 個ずつ選ぶ
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net@(Net ls) lossOf grads count = foldlR one 0 [ (k, isB) | k <- [0 .. length ls - 1], isB <- [False, True] ]
  where
    h = 1e-5
    one worst (k, isB) = do
      let l = at' ls k (Layer 0 0 U.empty U.empty)
          p = if isB then lB l else lW l
          (gw, gb) = at' grads k (U.empty, U.empty)
          g = if isB then gb else gw
          n = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d n)
                    old = p U.! j
                    lp = lossOf (setParam net k isB j (old + h))
                    lm = lossOf (setParam net k isB j (old - h))
                    num = (lp - lm) / (2 * h)
                    err = abs (num - g U.! j) / maxN 1e-6 (abs num + abs (g U.! j))
                pure (maxN wst err)) worst [1 .. min count n]

-- ---- 時刻の埋め込み：t（0〜1）を sin と cos の特徴にして入力に足す（ネットが「いまどの段か」を知るため）
tembF :: [Double]
tembF = [1, 2, 4, 8]                          -- ★ 周波数（× π）

tembN :: Int
tembN = 1 + 2 * length tembF                  -- 特徴の数（t そのもの + sin・cos）

tEmb :: Double -> [Double]                    -- [t, sin(πt), cos(πt), sin(2πt), …]
tEmb t = t : concat [ [sin (f * pi * t), cos (f * pi * t)] | f <- tembF ]

-- 入力の行を組み立てる：[x（dim 個）, 時刻の特徴, 条件（cdim 個）]。tOf n = 行 n の時刻、cs = 条件（B × cdim、なければ空）
buildIn :: Arr -> Int -> Int -> (Int -> Double) -> Arr -> Int -> Arr
buildIn xs bsz dim tOf cs cdim =
  let w = dim + tembN + cdim
      rows = V.generate bsz (\n -> U.fromListN tembN (tEmb (tOf n)))
  in U.generate (bsz * w) $ \k ->
       let (n, c) = k `quotRem` w
       in if c < dim then xs U.! (n * dim + c)
          else if c < dim + tembN then (rows V.! n) U.! (c - dim)
          else cs U.! (n * cdim + c - dim - tembN)

-- ---- ソフトマックスと交差エントロピー（カテゴリを確率で選ぶ）
softmaxAt :: Arr -> Int -> Int -> Arr         -- z[at..at+K) → 確率（大きな数でもあふれないよう最大を引く）
softmaxAt z at k =
  let m = foldl' (\a j -> maxN a (z U.! (at + j))) (-1 / 0) [0 .. k - 1]
      es = U.generate k (\j -> exp (z U.! (at + j) - m))
      s = U.foldl' (+) 0 es
  in U.map (/ s) es

pickCat :: Arr -> R Int
pickCat p = do
  u <- rnd
  let go k c = if k >= U.length p then U.length p - 1 else let c' = c + p U.! k in if u < c' then k else go (k + 1) c'
  pure (go 0 0)

-- ★ 交差エントロピー −log p[正解] の平均。勾配 ∂/∂z = p − one-hot（を B で割る）。grads が Nothing なら損失だけ
ceStep :: Net -> Arr -> [Int] -> Int -> Int -> Maybe Grads -> (Double, Maybe Grads)
ceStep net x ys bsz k mg =
  let acts = netRun net x bsz
      out = lastOr U.empty acts
      ps = [ softmaxAt out (n * k) k | n <- [0 .. bsz - 1] ]
      loss = foldl' (\l (p, y) -> l - log (maxN 1e-300 (p U.! y))) 0 (zip ps ys)
      g = U.concat [ U.imap (\j pj -> (pj - (if j == y then 1 else 0)) / i2d bsz) p | (p, y) <- zip ps ys ]
  in (loss / i2d bsz, case mg of
                        Nothing -> Nothing
                        Just gs -> Just (fst (netBackG net acts bsz g gs)))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- 点の集まり [x0, y0, …] を画面に（y は上向き。r > 0 なら −r〜r の外は描かない）
dots :: Arr -> RGB -> Float -> Float -> VW -> Double -> Picture
dots pts c a d vw r = Color (colA a c) (Pictures [ circleAt (vX vw x) (vY vw y) d
                                                 | i <- [0 .. U.length pts `div` 2 - 1]
                                                 , let x = pts U.! (2 * i)
                                                       y = pts U.! (2 * i + 1)
                                                 , not (r > 0 && (abs x > r || abs y > r)), isFin x, isFin y ])

-- 正方形の窓（−r〜r）の枠と見出し
frameBox :: VW -> Double -> String -> Picture
frameBox vw r lab = Pictures [ Color (col linec) (frameTL 1 (vX vw (negate r)) (vY vw r) (2 * f2 r * vs vw) (2 * f2 r * vs vw))
                             , if null lab then Blank else note lab (vX vw (negate r)) (vY vw r - 8) ink 14 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- 紙の地（にじみの点 260 個。乱数の列は使わない）
paper :: Env -> Picture
paper env = Pictures [ Color (colA 5 indigo) (circleAt (f2 hx * envW env) (f2 hy * envH env) (20 + 90 * f2 hr)) | k <- [0 .. 259 :: Int]
                     , let kd = i2d k
                           hx = fract1 (abs (sin (kd * 12.9898) * 43758.5453))
                           hy = fract1 (abs (sin (kd * 78.233) * 12345.678))
                           hr = fract1 (abs (sin (kd * 3.7))) ]
  where fract1 v = v - i2d (floorI v)

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)
