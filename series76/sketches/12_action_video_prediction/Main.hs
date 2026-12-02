-- ============================================
-- 76-12 操作できる動画 ─ 「いまの画像・1 つ前の画像・行動（パドルを左 / そのまま / 右）」から次の画像を予測するモデルを学び、そのモデルだけでゲームを動かす（操作できる世界のおもちゃ版）
-- モデル：画素ごとに、まわり 7 × 7 マス（2 コマぶん）と行動から「次にその画素が光るか」を小さな MLP（隠れ 32）で予測。どの画素も同じ MLP（たたみこみと同じ考え方）
-- 左 = 本物のゲーム、まん中 = 本物の画像から 1 コマ先を予測、右 = モデルの夢：自分の予測だけを次の入力にして、同じ操作で進む
-- 操作：← → パドルを動かす（さわらなければ自動）/ D 夢を本物に合わせ直す / スペース モデルを最初から学び直す / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
{-# OPTIONS_GHC -O2 #-}                         -- 学習が重いので最適化を強く
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

padW, pr, pin, tick :: Int
padW = 2                                      -- ★ パドルの半分の幅
pr = 3                                        -- ★ 見るまわりの半径
pin = 2 * (2 * pr + 1) * (2 * pr + 1) + 3     -- 入力の数（7 × 7 × 2 + 行動 3）
tick = 6                                      -- ★ 何コマごとにゲームを進めるか

hid12, buf12, perFrame12, patchBatch, dreamLen :: Int
hid12 = 32                                    -- ★ 隠れ層
buf12 = 4000                                  -- ★ データの最大数
perFrame12 = 6                                -- ★ 1 コマに学ぶ回数
patchBatch = 48                               -- ★ ミニバッチ（画素の数）
dreamLen = 16                                 -- ★ 夢を何コマ見たら本物に合わせ直すか

lr12 :: Double
lr12 = 2e-3                                   -- ★ 学習率

accSlice :: Int
accSlice = 2                                  -- 「ぴったり当たる割合」を 1 コマに何枚ずつ調べるか（40 枚を 20 コマに分ける）

-- ゲーム：ボールの左上 (bx, by)、速さ (vx, vy)、パドルの中心 px、当たったか hit（1 打ち返した / −1 落とした）、出直した直後 fresh
data Game = Game { gBx, gBy, gVx, gVy, gPx, gHit, gFresh :: !Int }

-- 1 つの記録：(いまの画像, 1 つ前の画像, 行動, 次の画像)
type Trans = (U.Vector Double, U.Vector Double, Int, U.Vector Double)

-- 調べている途中の「ぴったり当たる割合」：(そのときのネット, データ, 調べた枚数, 当たった枚数)
type AccJob = (Net, Seq.Seq Trans, Int, Int)

data World = World
  { wGame     :: !Game
  , wPrev, wCur, wDreamCur, wDreamPrev :: !(U.Vector Double)
  , wNet      :: !Net
  , wTrans    :: Seq.Seq Trans
  , wSteps    :: !Int
  , wLastAct  :: !Int
  , wHits     :: (Int, Int)
  , wAcc      :: [Double]
  , wJob      :: Maybe AccJob
  , wRunNo    :: !Int
  , wNoise    :: !Int
  , wDreamAge :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-12 Action-conditioned video" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

emptyPx :: U.Vector Double
emptyPx = U.replicate npix 0

world0 :: World
world0 = restart (World (Game 0 0 1 1 8 0 0) emptyPx emptyPx emptyPx emptyPx (Net [] 0) Seq.empty 0 1 (0, 0) [] Nothing 0 0 0 (rngOf 1) [])

-- ---- 本物のゲーム：2 × 2 画素のボールが 1 コマに 1 画素ずつ斜めに動く。下の段のパドルで打ち返す。落としたら上から
pongNew :: R Game
pongNew = do
  bx <- rndInt 11
  by <- rndInt 5
  u <- rnd
  pure (Game (2 + bx) (1 + by) (if u < 0.5 then -1 else 1) 1 8 0 0)

-- a：0 = 左、1 = そのまま、2 = 右
pongStep :: Game -> Int -> R Game
pongStep g0 a = do
  let px = max padW (min (pixN - padW) (gPx g0 + (a - 1)))
      fresh = max 0 (gFresh g0 - 1)
      (vx, nx) = let n = gBx g0 + gVx g0 in if n < 0 || n > pixN - 2 then (negate (gVx g0), gBx g0 - gVx g0) else (gVx g0, n)
      (vy, ny) = let n = gBy g0 + gVy g0 in if n < 0 then (negate (gVy g0), gBy g0 - gVy g0) else (gVy g0, n)
      g = g0 { gPx = px, gFresh = fresh, gHit = 0, gVx = vx, gVy = vy }
  if ny > pixN - 3
    then if gBx g0 + 1 >= px - padW && gBx g0 <= px + padW - 1
           then pure g { gVy = negate vy, gBx = nx, gBy = gBy g0 - vy, gHit = 1 }        -- パドルに当たった
           else if ny > pixN - 2
             then do { k <- rndInt 11; pure g { gBx = 2 + k, gBy = 0, gVy = 1, gHit = -1, gFresh = 2 } }   -- 落とした → 上から
             else pure g { gBx = nx, gBy = ny }
    else pure g { gBx = nx, gBy = ny }

pongPixels :: Game -> U.Vector Double
pongPixels g = U.generate npix (\k -> let r = k `div` pixN
                                          c = k `mod` pixN
                                          ball = r >= gBy g && r < gBy g + 2 && c >= gBx g && c < gBx g + 2
                                          pad = r == pixN - 1 && c >= gPx g - padW && c < gPx g + padW
                                      in if ball || pad then 1 else 0)

-- ---- モデル：画素 (r, c) のまわり 7 × 7 を 2 コマぶん（外は −1 = 壁）+ 行動 3 個 → 次のその画素
patchIn :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> U.Vector Double
patchIn cur prev a r c = U.generate pin f
  where
    side = 2 * pr + 1
    f i | i < 2 * side * side =
            let im = if i < side * side then cur else prev
                j = i `mod` (side * side)
                rr = r + j `div` side - pr
                cc = c + j `mod` side - pr
            in if rr < 0 || rr >= pixN || cc < 0 || cc >= pixN then -1 else outAt im (rr * pixN + cc)
        | otherwise = if i - 2 * side * side == a then 1 else 0

predictFrame :: Net -> U.Vector Double -> U.Vector Double -> Int -> U.Vector Double
predictFrame net cur prev a = U.generate npix (\k -> outAt (mlpOut net (patchIn cur prev a (k `div` pixN) (k `mod` pixN))) 0)

-- 半分は「何かが光っている近く」から、半分はどこでも（真っ黒な画素ばかりにならないように）
samplePatch :: Trans -> R (U.Vector Double, U.Vector Double)
samplePatch (cur, prev, a, nxt) = do
  u <- rnd
  (r, c) <- if u < 0.5
    then do
      let act = V.fromList [ k | k <- [0 .. npix - 1], outAt cur k /= 0 || outAt prev k /= 0 || outAt nxt k /= 0 ]
      i <- rndInt (V.length act)
      let k = if V.null act then 0 else act V.! max 0 (min (V.length act - 1) i)
      dr <- rndInt 3
      dc <- rndInt 3
      pure (max 0 (min (pixN - 1) (k `div` pixN + dr - 1)), max 0 (min (pixN - 1) (k `mod` pixN + dc - 1)))
    else do { r <- rndInt pixN; c <- rndInt pixN; pure (r, c) }
  pure (patchIn cur prev a r c, U.singleton (outAt nxt (r * pixN + c)))

trainStep :: Seq.Seq Trans -> Net -> R Net
trainStep trans net = do
  ps <- replicateR patchBatch (do { k <- rndInt (Seq.length trans); samplePatch (Seq.index trans (max 0 (min (Seq.length trans - 1) k))) })
  let xs = V.fromList (map fst ps)
      ys = V.fromList (map snd ps)
  pure (if Seq.null trans then net else mlpTrain net xs ys [0 .. patchBatch - 1] lr12)

binarize :: U.Vector Double -> U.Vector Double
binarize = U.map (\v -> if v > 0.5 then 1 else 0)

-- 1 コマ先がぴったり全部当たるか（q 枚目の記録で）
exactOk :: Net -> Seq.Seq Trans -> Int -> Bool
exactOk net trans q =
  let (cur, prev, a, nxt) = Seq.index trans ((q * 131) `mod` Seq.length trans)
  in binarize (predictFrame net cur prev a) == nxt

restart :: World -> World
restart w =
  let ((net, trans, game, pv, cu), g) = runWith (wRng w) $ do
        seedRng (76 + wRunNo w)
        n <- mlpNew [pin, hid12, 1]
        g0 <- pongNew                           -- はじめに、でたらめな操作で 1500 コマぶんのデータ
        let p0 = pongPixels g0
        (_, _, _, tr) <- foldlR (\(gg, p, c, acc) _ -> do
                                   a <- rndInt 3
                                   gg' <- pongStep gg a
                                   let nx = pongPixels gg'
                                   pure (gg', c, nx, if gFresh gg' == 0 then acc Seq.|> (c, p, a, nx) else acc)) (g0, p0, p0, Seq.empty) [1 .. 1500 :: Int]
        gm <- pongNew
        let prevP = pongPixels gm
        gm' <- pongStep gm 1
        pure (n, tr, gm', prevP, pongPixels gm')
  in syncDream w { wNet = net, wSteps = 0, wAcc = [], wJob = Nothing, wTrans = trans, wHits = (0, 0), wGame = game, wPrev = pv, wCur = cu
                 , wRunNo = wRunNo w + 1, wRng = g }

syncDream :: World -> World
syncDream w = w { wDreamCur = wCur w, wDreamPrev = wPrev w, wDreamAge = 0 }

-- 矢印キーがあればそれ、なければ自動：ボールを追いかける（ときどきずれる）
chooseAction :: Env -> World -> R (Int, Int)
chooseAction env w
  | isDown env (SpecialKey KeyLeft) = pure (0, wNoise w)
  | isDown env (SpecialKey KeyRight) = pure (2, wNoise w)
  | otherwise = do
      nz <- if envFrame env `mod` 60 == 0 then fmap (subtract 2) (rndInt 5) else pure (wNoise w)
      let g = wGame w
          target = i2d (gBx g + 1 + nz) + i2d (gVx g) * i2d (max 0 (pixN - 2 - gBy g)) * 0.5
          p = i2d (gPx g)
      pure (if target > p + 0.5 then 2 else if target < p - 0.5 then 0 else 1, nz)

step :: Env -> World -> World
step env w0 =
  let ((w2, job), g) = runWith (wRng w0) $ do
        net <- foldlR (\n _ -> trainStep (wTrans w0) n) (wNet w0) [1 .. perFrame12]
        let w1 = w0 { wNet = net, wSteps = wSteps w0 + perFrame12 }
        w' <- if envFrame env `mod` tick == 0 then tickGame w1 else pure w1
        pure (w', wJob w')
      -- 「ぴったり当たる割合」：p5.js 版は 60 コマに 1 回まとめて調べる。ここではそのときのネットとデータを取っておき、20 コマに分けて調べる
      job1 = if envFrame env `mod` 60 == 1 then Just (wNet w2, wTrans w2, 0, 0) else job
  in case job1 of
       Just (n, tr, q, ok)
         | Seq.null tr -> w2 { wJob = Nothing, wRng = g }
         | otherwise ->
             let q' = min 40 (q + accSlice)
                 ok' = ok + length (filter id [ exactOk n tr k | k <- [q .. q' - 1] ])
             in if q' >= 40 then w2 { wJob = Nothing, wAcc = pushCap 120 (i2d ok' / 40) (wAcc w2), wRng = g }
                else w2 { wJob = Just (n, tr, q', ok'), wRng = g }
       Nothing -> w2 { wRng = g }
  where
    tickGame w1 = do                          -- ゲームを 1 コマ進める：本物と夢に同じ操作
      (a, nz) <- chooseAction env w1
      gm <- pongStep (wGame w1) { gHit = 0 } a
      let n = pongPixels gm
          tr0 = if gFresh gm == 0 then wTrans w1 Seq.|> (wCur w1, wPrev w1, a, n) else wTrans w1   -- 上から出直した直後の 2 コマは学ばない
          tr = if Seq.length tr0 > buf12 then Seq.drop 1 tr0 else tr0
          (h1, h2) = wHits w1
          hits = (h1 + (if gHit gm == 1 then 1 else 0), h2 + (if gHit gm == -1 then 1 else 0))
          d = binarize (predictFrame (wNet w1) (wDreamCur w1) (wDreamPrev w1) a)   -- 夢：自分の予測（0 / 1 にそろえる）を次の入力に
          w' = w1 { wGame = gm, wTrans = tr, wHits = hits, wLastAct = a, wNoise = nz, wPrev = wCur w1, wCur = n
                  , wDreamPrev = wDreamCur w1, wDreamCur = d, wDreamAge = wDreamAge w1 + 1 }
      pure (if wDreamAge w' >= dreamLen then syncDream w' else w')

draw :: Env -> World -> Picture
draw env w = view env
  [ tankBg env
  , hudTitle env "Action-conditioned video: play the paddle game inside a model that predicts the next image (toy)"
      "Left/Right move the paddle (automatic when untouched)   D re-sync the dream   Space relearn the model   R reset"
  , drawPixels pixN pixN (wCur w) 40 y0 s ink False
  , drawPixels pixN pixN (U.map (\v -> clampv v 0 1) one) (40 + gap) y0 s aqua False
  , drawPixels pixN pixN (wDreamCur w) (40 + 2 * gap) y0 s gold False
  , note "the real game" 40 (y0 - 10) ink 15
  , note "predict 1 frame ahead" (40 + gap) (y0 - 10) aqua 15
  , note "the model's dream" (40 + 2 * gap) (y0 - 10) gold 15
  , note ("action: " ++ at' ["<- left", ". stay", "right ->"] (wLastAct w) "" ++ " (dream gets it too)") 40 by ink 14
  , note ("returned " ++ show (fst (wHits w)) ++ "   missed " ++ show (snd (wHits w))) 40 (by + 24) dimc 13
  , note ("dream frame " ++ show (wDreamAge w) ++ " (re-sync every " ++ show dreamLen ++ " / D)") (40 + 2 * gap) by dimc 13
  , plotAxes g "time -> (every second)" "share of frames predicted exactly (40 frames)" [] [0, 0.5, 1]
  , drawCurve g (wAcc w) aqua 2
  , panelBox 40 (by + 60) (gap - 40) 160
  , note ("steps " ++ show (wSteps w)) 56 (by + 88) ink 14
  , note ("data " ++ show (Seq.length (wTrans w)) ++ " frames") 56 (by + 112) dimc 13
  , note "same MLP at every pixel" 56 (by + 140) dimc 13
  , note "-> same rule anywhere" 56 (by + 160) dimc 13
  , note "(ball, walls, paddle)" 56 (by + 180) dimc 13
  , note "After a miss the ball restarts at random -> those 2 frames are not learned" 40 (envH env - 40) dimc 13
  , drawSelfTest env (wTest w) ]
  where
    one = predictFrame (wNet w) (wCur w) (wPrev w) (wLastAct w)
    s = i2f (max 8 (min 16 (floor ((envW env - 200) / 3 / i2f pixN) :: Int)))
    y0 = 130
    gap = i2f pixN * s + 40
    by = y0 + i2f pixN * s + 30
    g = G (40 + gap) (by + 70) (min 520 (envW env - gap - 120)) 140 0 119 0 1

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart w)
  EventKey (Char c) Down _ _
    | c == 'd' || c == 'D' -> pure (syncDream w)
    | c == 'r' || c == 'R' -> pure (restart w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学び始めの夢はどんな絵？ ボールが消えたり増えたりするのはいつ？
-- 2. 夢の中でパドルを動かすと、夢のボールも打ち返される？
-- 3. pr を 2 にすると（まわり 5 × 5 だけ見る）、壁やパドルではね返れる？（壁が見えない画素が出る）
-- 4. 夢を合わせ直さずに長く進めると、何が起きる？（03 の「予測を重ねるとずれる」）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  g <- pongStep (Game 7 (pixN - 3) 1 1 8 0 0) 1
  seedRng 121
  g2 <- pongStep (Game 0 (pixN - 2) 1 1 12 0 0) 1
  g3 <- pongStep (Game 5 5 1 1 padW 0 0) 0
  let cur = pongPixels (Game 6 5 1 1 8 0 0)
      x = patchIn cur cur 2 0 0
      tr0 = (cur, cur, 1, pongPixels (Game 7 6 1 1 8 0 0))
  seedRng 122
  n1 <- mlpNew [pin, 4, 1]
  sp <- replicateR 6 (samplePatch tr0)
  let xs = V.fromList (map fst sp)
      ys = V.fromList (map snd sp)
      a = pongPixels (Game 5 5 1 1 8 0 0)
      b = pongPixels (Game 6 5 1 1 9 0 0)
      pa = predictFrame n1 a a 1
      pb = predictFrame n1 b b 1
  seedRng 123
  net0 <- mlpNew [pin, 16, 1]
  gg0 <- pongNew
  let p00 = pongPixels gg0
  (_, _, _, _, trans) <- foldlR (\(gg, p, c, ac, acc) _ -> do
                                   u <- rnd
                                   ac' <- if u < 0.2 then rndInt 3 else pure ac
                                   gg' <- pongStep gg ac'
                                   let nx = pongPixels gg'
                                   pure (gg', c, nx, ac', acc Seq.|> (c, p, ac', nx))) (gg0, p00, p00, 1, Seq.empty) [1 .. 300 :: Int]
  fs <- replicateR 200 (do { k <- rndInt (Seq.length trans); samplePatch (Seq.index trans k) })
  let fx = V.fromList (map fst fs)
      fy = V.fromList (map snd fs)
      l0 = mlpLoss net0 fx fy
  net1 <- foldlR (\n _ -> trainStep trans n) net0 [1 .. 200 :: Int]
  pure
    [ ("パドルの上ではね返る：下向き → 上向き", gVy g == -1 && gBy g == pixN - 4 && gHit g == 1)
    , ("落としたら上から出直す（y = 0、下向き）", gHit g2 == -1 && gBy g2 == 0 && gVy g2 == 1)
    , ("パドルは画面の外へ出ない", gPx g3 == padW)
    , ("まわりの入力：7 × 7 × 2 + 3 = 101 個、画面の外は −1、行動「右」は最後の 1", U.length x == pin && outAt x 0 == -1 && outAt x (pin - 1) == 1 && outAt x (pin - 3) == 0)
    , ("画素の MLP の逆伝播の勾配 = 中心差分（相対 1e-4）", mlpGradCheck n1 xs ys < 1e-4)
    , ("同じ MLP をどの画素にも：ボールとパドルを 1 画素右にずらすと、予測も 1 画素右にずれる（はし以外）"
      , and [ near (outAt pb (r * pixN + c + 1)) (outAt pa (r * pixN + c)) 1e-12 | r <- [3 .. 7], c <- [3 .. 8] ])
    , ("200 回学ぶと、画素の予測の損失が半分より小さくなる", mlpLoss net1 fx fy < 0.5 * l0) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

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

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み lW の (o · 入力の数 + i) 番目 = 入力 i → 出力 o。lMW lVW lMB lVB は Adam の平均と 2 乗の平均
data Layer = Layer { lIn, lOut :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !(U.Vector Double) }

data Net = Net { nL :: [Layer], nT :: !Int }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = V.Vector (U.Vector Double)                 -- データ（入力や答えの列）

-- 重みは種つきの乱数で（wscale / √入力の数 倍の正規分布）、バイアスは 0
mlpNew :: [Int] -> R Net
mlpNew = mlpNewS 1

mlpNewS :: Double -> [Int] -> R Net
mlpNewS wscale sizes = do
  ls <- mapM mk (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls 0))
  where
    mk (nin, nout) = do
      let sc = (if wscale == 0 then 1 else wscale) / sqrt (i2d nin)
          z n = U.replicate n 0
      ws <- replicateR (nin * nout) randn
      pure (Layer nin nout (U.fromList (map (* sc) ws)) (z nout) (z (nin * nout)) (z (nin * nout)) (z nout) (z nout))

-- 各層の出力を全部返す（acts !! 0 = 入力、最後 = 答え。逆伝播で使う）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = x : go x (nL net)
  where
    go _ [] = []
    go h (l : rest) = let o = layerFwd (null rest) l h in o `seq` (o : go o rest)

-- 1 つの層：o_i = Σ_j W(i·入力 + j) h_j + b_i（最後の層以外は tanh）。0 の入力は飛ばす（画像は 0 が多い）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h = U.create $ do
  let nin = min (lIn l) (U.length h)
      nout = lOut l
      w = lW l
  o <- UM.replicate nout 0
  let goJ !j = when (j < nin) $ do
        let hj = U.unsafeIndex h j
        when (hj /= 0) (goI j hj 0)
        goJ (j + 1)
      goI !j !hj !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        UM.unsafeWrite o i (v + U.unsafeIndex w (i * lIn l + j) * hj)
        goI j hj (i + 1)
      fin !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        let s = v + U.unsafeIndex (lB l) i
        UM.unsafeWrite o i (if lastL then s else tanh s)
        fin (i + 1)
  goJ 0
  fin 0
  pure o

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す（mg が Nothing なら足し込まない = noParam）
mlpBackward :: Net -> Maybe (MG s) -> [U.Vector Double] -> U.Vector Double -> ST s (U.Vector Double)
mlpBackward net mg acts dy = go (reverse (zip3 [0 :: Int ..] (nL net) boxes)) dy
  where
    boxes = maybe (repeat Nothing) (map Just) mg
    go [] g = pure g
    go ((li, l, box) : rest) g0 = do
      let nin = lIn l
          nout = lOut l
          w = lW l
          inp = U.take nin (at' acts li U.empty U.++ U.replicate nin 0)   -- 長さを nin にそろえる
          g = U.take nout (g0 U.++ U.replicate nout 0)
      gin <- UM.replicate nin 0
      let goI !i = when (i < nout) $ do
            let gi = U.unsafeIndex g i
                r = i * nin
            when (gi /= 0) $ do
              case box of
                Just (gw, gb) -> do
                  v0 <- UM.unsafeRead gb i
                  UM.unsafeWrite gb i (v0 + gi)
                  let goW !j = when (j < nin) $ do
                        let hj = U.unsafeIndex inp j
                        when (hj /= 0) $ do
                          v <- UM.unsafeRead gw (r + j)
                          UM.unsafeWrite gw (r + j) (v + gi * hj)
                        goW (j + 1)
                  goW 0
                Nothing -> pure ()
              let goG !j = when (j < nin) $ do
                    v <- UM.unsafeRead gin j
                    UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                    goG (j + 1)
              goG 0
            goI (i + 1)
          goT !j = when (j < nin) $ do                   -- tanh の微分 = 1 − tanh²
            let hj = U.unsafeIndex inp j
            v <- UM.unsafeRead gin j
            UM.unsafeWrite gin j (v * (1 - hj * hj))
            goT (j + 1)
      goI 0
      when (li > 0) (goT 0)
      g' <- U.unsafeFreeze gin
      go rest g'

-- 箱をいくつか用意して body を走らせ、(body の結果, ネットごとの勾配) を返す（p5.js 版の mlpZero → mlpBackward … → gW, gb）
withGrads :: [Net] -> (forall s. [MG s] -> ST s a) -> (a, [Grads])
withGrads nets body = runST $ do
  mgs <- mapM newMG nets
  a <- body mgs
  gs <- mapM (mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1)) mgs
  pure (a, gs)

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = headOr [] (snd (withGrads [net] (\mgs -> forM_ samples (\(x, dyOf) -> do
  let acts = mlpForward net x
  _ <- mlpBackward net (Just (headOr [] mgs)) acts (dyOf (lastOr U.empty acts))
  pure ()))))

-- Adam（勾配は nb 個の平均にする。±50 で切る）
adamStep :: Net -> Grads -> Double -> Double -> Net
adamStep net gs lr nb = forceNet (Net (zipWith upd (nL net) (gs ++ repeat (U.empty, U.empty))) t)
  where
    t = nT net + 1
    b1 = 0.9
    b2 = 0.999
    c1 = 1 - b1 ** i2d t
    c2 = 1 - b2 ** i2d t
    upd l (gw, gb) =
      let (w', mw', vw') = one (lW l) gw (lMW l) (lVW l)
          (b', mb', vb') = one (lB l) gb (lMB l) (lVB l)
      in l { lW = w', lB = b', lMW = mw', lVW = vw', lMB = mb', lVB = vb' }
    one p g m v =
      let gi k = clampv (outAt g k / nb) (-50) 50
          m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
          v' = U.imap (\k vk -> let q = gi k in b2 * vk + (1 - b2) * q * q) v
          p' = U.izipWith (\k pk mk -> pk - (lr * mk / c1) / (sqrt (U.unsafeIndex v' k / c2) + 1e-8)) p m'
      in (p', m', v')

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` lMW l `seq` lVW l `seq` lMB l `seq` lVB l `seq` u) () (nL n) `seq` n

-- 平均二乗誤差 ½ mean Σ (y − ŷ)²
mlpLoss :: Net -> DS -> DS -> Double
mlpLoss net xs ys =
  let n = V.length xs
      one !s k = let o = mlpOut net (xs V.! k)
                     y = ys V.! k
                 in foldl' (\a i -> let d = U.unsafeIndex o i - outAt y i in a + 0.5 * (d * d)) s [0 .. U.length o - 1]
  in if n == 0 then 0 else foldl' one 0 [0 .. n - 1] / i2d n

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> DS -> DS -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> v - outAt (ys V.! k) i) o) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 数 1 つ（ネット n の層 k の W か b の i 番目）を v にしたネットたち
setParam :: [Net] -> Int -> Int -> Bool -> Int -> Double -> [Net]
setParam nets n k isB i v = modifyAt n (\net -> net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }) nets

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ every ごとに 1 つずつ（p5.js 版と同じ番号）
gradAgreeN :: Int -> [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgreeN every nets gss lossFn = foldl' one 0 cases
  where
    hh = 1e-5
    cases = [ (n, k, isB, i, p, g)
            | (n, net, gs) <- zip3 [0 ..] nets gss
            , (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
            , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
            , i <- [0, max 1 (U.length p `div` every) .. U.length p - 1] ]
    one worst (n, k, isB, i, p, g) =
      let keep = p U.! i
          lp = lossFn (setParam nets n k isB i (keep + hh))
          lm = lossFn (setParam nets n k isB i (keep - hh))
          fd = (lp - lm) / (2 * hh)
          gi = outAt g i
      in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))

gradAgree :: [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgree = gradAgreeN 5

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
  in gradAgreeN 7 [net] [g] (\ns -> mlpLoss (headOr net ns) xs ys)

-- ---- 16 × 16 の「ボールが跳ねる」動画。ボール = やわらかい丸（ガウスのふくらみ）、壁ではね返る
pixN, npix :: Int
pixN = 16                                     -- ★ 画像の大きさ
npix = pixN * pixN

ballR :: Double
ballR = 2.2                                   -- ★ ボールの半径（画素）

data Ball = Ball { bX, bY, bVx, bVy :: !Double }

ballNew :: R Ball
ballNew = do
  x <- rnd
  y <- rnd
  s1 <- rnd
  m1 <- rnd
  s2 <- rnd
  m2 <- rnd
  let p = i2d pixN
  pure (Ball (2 + x * (p - 4)) (2 + y * (p - 4)) ((if s1 < 0.5 then -1 else 1) * (0.5 + m1 * 0.7)) ((if s2 < 0.5 then -1 else 1) * (0.5 + m2 * 0.7)))

-- 1 コマ進める（壁で鏡のようにはね返る）
ballStep :: Ball -> Ball
ballStep (Ball x0 y0 vx0 vy0) =
  let p = i2d pixN
      x1 = x0 + vx0
      y1 = y0 + vy0
      (x2, vx1) = if x1 < 1.5 then (3 - x1, abs vx0) else (x1, vx0)
      (x3, vx2) = if x2 > p - 1.5 then (2 * (p - 1.5) - x2, negate (abs vx1)) else (x2, vx1)
      (y2, vy1) = if y1 < 1.5 then (3 - y1, abs vy0) else (y1, vy0)
      (y3, vy2) = if y2 > p - 1.5 then (2 * (p - 1.5) - y2, negate (abs vy1)) else (y2, vy1)
  in Ball x3 y3 vx2 vy2

-- 位置 (x, y) のボールの画像（長さ 256）。明るさ = exp(−d²/(2R²))
ballPixelsAt :: Double -> Double -> U.Vector Double
ballPixelsAt x y = U.create $ do
  px <- UM.replicate npix 0
  forM_ [max 0 (floorI (y - 4)) .. min (pixN - 1) (ceilI (y + 4))] $ \r ->
    forM_ [max 0 (floorI (x - 4)) .. min (pixN - 1) (ceilI (x + 4))] $ \c -> do
      let dx = i2d c + 0.5 - x
          dy = i2d r + 0.5 - y
          d2 = dx * dx + dy * dy
      when (d2 < 16) $ UM.unsafeModify px (+ exp (negate d2 / (2 * ballR * ballR))) (r * pixN + c)
  pure px

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

ballPixels :: Ball -> U.Vector Double
ballPixels b = ballPixelsAt (bX b) (bY b)

-- 動画の切れはし nClip 本 × len コマ（種は呼ぶ前に決める）
ballClips :: Int -> Int -> R [[U.Vector Double]]
ballClips nClip len = replicateR nClip $ do
  b <- ballNew
  pure (map ballPixels (take len (iterate ballStep b)))

-- ---- 画素の配列を拡大して描く（0〜1 → 色）。左上 (x, y)、1 画素 = s ピクセル。signed なら + は赤、− は青
drawPixels :: Int -> Int -> U.Vector Double -> Float -> Float -> Float -> RGB -> Bool -> Picture
drawPixels w h px x y s (tr, tg, tb) signed = Pictures
  [ Translate (x + i2f w * s / 2) (y + i2f h * s / 2) (Scale 1 (-1) (pixelImage w h s pixel))
  , Color (col linec) (frameTL 1 x y (s * i2f w) (s * i2f h)) ]
  where
    q v = fromIntegral (c8 v)
    pixel i j =
      let v = f2 (outAt px (j * w + i))
          a = clampF' (abs v) 0 1
          u = clampF' v 0 1
      in if signed
           then (if v > 0 then (q (40 + a * 215), q (50 + a * 70), q (60 + a * 40)) else (q (20 + a * 60), q (50 + a * 170), q (60 + a * 190)))
           else (q (6 + u * (tr - 6)), q (30 + u * (tg - 30)), q (40 + u * (tb - 40)))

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
