-- ============================================
-- 77-11 途中の考えを書き出す ─ 「赤いブロックを左の箱へ、それから緑のブロックを右の箱へ」のような長い指示。
-- 左：指示をまず「サブ目標の列」に書き出し（① 赤 → 左、② 緑 → 右）、1 つずつ方策に渡す。終わったかは机を見て確かめてから次へ。
-- 右：長い指示を丸ごと方策に渡す。単語の袋にすると「どの色をどの箱へ」の組が消え、今どこまで進んだかも自分で考えないといけない
-- 2 つの方策は同じ形・同じお手本・同じ学習の回数。ちがうのは、言葉の渡し方だけ（書き出しは区切りの語で分けるだけの簡単な規則のおもちゃ版）
-- 操作：1 2 3 作業の長さ（サブ目標の数）/ スペース 別の場面 / T 学習をやり直す
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}                         -- 学習が重いので最適化を強く
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hid11, steps11, nEp11, nTest11 :: Int
hid11 = 32                                    -- ★ 方策の幅
steps11 = 3                                   -- ★ 1 コマに学習する回数（それぞれ）
nEp11 = 300                                   -- ★ お手本の数（長さ 1〜3 をまぜる）
nTest11 = 20                                  -- ★ 成功率を測る場面の数（長さごと）

lr11 :: Double
lr11 = 0.006                                  -- ★ 学習率

evalSteps :: Int
evalSteps = 300                               -- 1 フレームに成功率の測定で動かす歩数（だいたい）

sep :: String
sep = "、それから"

type Task = [(Int, Int)]                      -- サブ目標 = (色, 左右) の列

-- 1 つの試し：場面、作業、書き出したサブ目標（単語の袋）、丸ごとの単語の袋、いまのサブ目標、歩数
data Ep = Ep { epW :: SimW, epTask :: Task, epSteps :: [[Int]], epBags :: [Vec], epWhole :: Vec, epCur, epT :: !Int }

data EvalQ = EvalQ { eqK, eqN :: !Int, eqC, eqD :: [Int] }

data Res = Res { rsC, rsD :: [Double], rsAt :: !Int }

-- 測る予定の 1 回：作業の長さ、場面の種、書き出すか、その時点の方策
data Job = Job { jbK, jbSd :: !Int, jbCot :: !Bool, jbPol :: Film }

data World = World
  { wDataC, wDataD :: Seq.Seq Sample
  , wPolC, wPolD   :: !Film
  , wIt            :: !Int
  , wRes           :: Maybe Res
  , wEval          :: Maybe EvalQ
  , wLen           :: !Int
  , wDemo          :: [Ep]
  , wSeed          :: !Int
  , wJobs          :: Seq.Seq Job
  , wTalC, wTalD   :: [Int]                   -- 測った成功の数（長さごと）
  , wResAt         :: Maybe Int               -- 予定が全部すんだら結果にする（その学習の回数）
  , wTest          :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-11 Chain-of-thought subgoals" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      let w = world1
      Seq.length (wDataC w) `seq` pure w { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 =
  let (dc, dd) = withSeed 5 buildData11
      w = initPol11 9 (World dc dd (emptyFilm) emptyFilm 0 Nothing Nothing 2 [] 11 Seq.empty [0, 0, 0] [0, 0, 0] Nothing [])
  in newDemo11 11 w
  where emptyFilm = Film vocabN hid11 (optNew [])

makeTask :: Int -> R Task
makeTask k = do
  cs <- fmap (take k) (shuffleArr [0, 1, 2])
  mapM (\c -> do { s <- rndInt 2; pure (c, s) }) cs

taskText :: Task -> String
taskText task = joinWith sep [ instrText c s | (c, s) <- task ]

joinWith :: String -> [String] -> String
joinWith sp xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sp ++) rest

-- 文字列を区切り sp で分ける（split と同じ）
splitOn :: String -> String -> [String]
splitOn sp = go ""
  where
    go acc s
      | null s = [reverse acc]
      | sp `isPrefixOf` s = reverse acc : go "" (drop (length sp) s)
      | otherwise = case s of
          (c : r) -> go (c : acc) r
          [] -> [reverse acc]

-- 書き出し：区切り「、それから」で分ける（簡単な規則）
writeSteps :: String -> [[Int]]
writeSteps text = map toIds (splitOn sep text)

-- お手本：サブ目標を順にやる。同じ (状態, 答え) に、2 通りの言葉をつける
buildData11 :: R (Seq.Seq Sample, Seq.Seq Sample)
buildData11 = foldlR one (Seq.empty, Seq.empty) [1 .. nEp11]
  where
    one (dc, dd) _ = do
      w <- worldRand 3 2
      k <- rndInt 3
      task <- makeTask (1 + k)
      let whole = bagOfWords (toIds (taskText task))
          (_, dc', dd') = foldl' (\(wc, ac, ad) (c, s) ->
                              let (_, seg, wc') = collectDemo wc (blockOf wc c) (sideBox wc s) (bagOfWords (toIds (instrText c s))) 120
                              in (wc', ac Seq.>< Seq.fromList seg, ad Seq.>< Seq.fromList [ sm { smL = whole } | sm <- seg ])) (w, dc, dd) task
      pure (dc', dd')

initPol11 :: Int -> World -> World
initPol11 sd w =
  let pc = withSeed sd (filmNew vocabN hid11)
      pd = withSeed sd (filmNew vocabN hid11)
  in w { wPolC = pc, wPolD = pd, wIt = 0, wRes = Nothing, wEval = Nothing, wJobs = Seq.empty, wTalC = [0, 0, 0], wTalD = [0, 0, 0], wResAt = Nothing }

newEp :: Task -> Int -> Ep
newEp task sd =
  let w = withSeed sd (worldRand 3 2)
      st = writeSteps (taskText task)
  in Ep w task st (map bagOfWords st) (bagOfWords (toIds (taskText task))) 0 0

goalDone :: Ep -> Bool
goalDone ep = all (\(c, s) -> bIn (blockAt (epW ep) (blockOf (epW ep) c)) == sideBox (epW ep) s) (epTask ep)

-- 1 歩。cot なら今のサブ目標だけを渡し、できたら次へ
stepEp :: Film -> Film -> Bool -> Ep -> Ep
stepEp pc pd cot ep0 =
  let w0 = epW ep0
      (c0, s0) = at' (epTask ep0) (epCur ep0) (0, 0)
      ep = if cot && epCur ep0 < length (epTask ep0) - 1 && bIn (blockAt w0 (blockOf w0 c0)) == sideBox w0 s0 && swHeld w0 < 0 then ep0 { epCur = epCur ep0 + 1 } else ep0
      l = if cot then at' (epBags ep) (epCur ep) U.empty else epWhole ep
  in ep { epW = worldStep (epW ep) (polActF (if cot then pc else pd) (epW ep) l), epT = epT ep + 1 }

runEp :: Film -> Film -> Int -> Int -> Bool -> Int
runEp pc pd k sd cot = fst (runEpN pc pd k sd cot)

-- (成功したら 1, 動いた歩数)
runEpN :: Film -> Film -> Int -> Int -> Bool -> (Int, Int)
runEpN pc pd k sd cot = go (newEp (withSeed sd (makeTask k)) (sd + 1)) 0
  where
    go ep t | t >= 150 * k = (0, t)
            | otherwise = let ep' = stepEp pc pd cot ep in if goalDone ep' then (1, t + 1) else go ep' (t + 1)

newDemo11 :: Int -> World -> World
newDemo11 sd w = let task = withSeed sd (makeTask (wLen w)) in w { wSeed = sd, wDemo = [newEp task (sd + 1), newEp task (sd + 1)] }

step :: World -> World
step w0 = demoStep (evalStep (startEval (train w0)))
  where
    train w | wIt w >= 20000 = w
            | otherwise = foldl' (\x _ -> let n = Seq.length (wDataC x)
                                              i1 = withSeed (3000 + wIt x) (replicateR 32 (rndInt n))
                                          in x { wPolC = forceFilm (filmTrain (wPolC x) (wDataC x) i1 lr11), wPolD = forceFilm (filmTrain (wPolD x) (wDataD x) i1 lr11), wIt = wIt x + 1 }) w [1 .. steps11]
    startEval w = if noEval w && wIt w `mod` 600 < steps11 && wIt w > 0 then w { wEval = Just (EvalQ 1 0 [0, 0, 0] [0, 0, 0]) } else w
    -- p5.js 版と同じフレームで「どの場面を・その時点のどの方策で」測るかを決めて予定（wJobs）に入れ、
    -- 実際に動かすのは 1 フレームに evalSteps 歩くらいまで（成功率の数は p5.js 版と同じ。出るのが少し遅れる）
    evalStep w = runJobs (case wEval w of
      Nothing -> w
      Just q0 ->
        let one (q, js) _ = if eqK q > 3 then (q, js) else
              let sd = 9000 + eqK q * 100 + eqN q
                  jobs = [Job (eqK q) sd True (wPolC w), Job (eqK q) sd False (wPolD w)]
                  q1 = q { eqN = eqN q + 1 }
              in (if eqN q1 >= nTest11 then q1 { eqN = 0, eqK = eqK q1 + 1 } else q1, js Seq.>< Seq.fromList jobs)
            (q2, jobs2) = foldl' one (q0, wJobs w) [1, 2 :: Int]
        in if eqK q2 > 3 then w { wJobs = jobs2, wResAt = Just (wIt w), wEval = Nothing }
           else w { wEval = Just q2, wJobs = jobs2 })
    runJobs w = let go x budget = case Seq.viewl (wJobs x) of
                      Seq.EmptyL -> x
                      j Seq.:< rest
                        | budget > 0 ->
                            let (r, used) = runEpN (jbPol j) (jbPol j) (jbK j) (jbSd j) (jbCot j)
                                x' = if jbCot j then x { wTalC = forceI (modifyAt (jbK j - 1) (+ r) (wTalC x)) } else x { wTalD = forceI (modifyAt (jbK j - 1) (+ r) (wTalD x)) }
                            in r `seq` go x' { wJobs = rest } (budget - used)
                        | otherwise -> x
                    w1 = go w (evalSteps :: Int)
                in case wResAt w1 of
                     Just at | Seq.null (wJobs w1) ->
                       w1 { wRes = Just (Res (map (\v -> i2d v / i2d nTest11) (wTalC w1)) (map (\v -> i2d v / i2d nTest11) (wTalD w1)) at), wResAt = Nothing, wTalC = [0, 0, 0], wTalD = [0, 0, 0] }
                     _ -> w1
    lim w = 150 * wLen w
    demoStep w = go w 0
      where
        go x s | s > 1 = x
               | otherwise =
                   let ep = at' (wDemo x) s (newEp [] 0)
                   in if not (goalDone ep) && epT ep < lim x
                        then go x { wDemo = setAt s (stepEp (wPolC x) (wPolD x) (s == 0) ep) (wDemo x) } (s + 1)
                        else if epT ep > lim x + 90 then newDemo11 (wSeed x + 1) x
                        else go x { wDemo = setAt s ep { epT = epT ep + 1 } (wDemo x) } (s + 1)
    forceI xs = foldl' (flip seq) () xs `seq` xs
    noEval w = case wEval w of { Nothing -> True; Just _ -> False }

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Chain-of-thought subgoals: write a long instruction out as a list of subgoals, then act"
      "1 2 3 task length (number of subgoals)   Space another scene   T retrain   (same policy shape, same demos, same steps; only how the words are given differs)" ]
  -- ---- 2 つの机
  ++ concat [ [ drawTable vw (epW ep) False
              , note (if s == 0 then "Write out, then act" else "Give it all at once") (vwX vw) 276 (if s == 0 then mblue else mred) 16
              , note (if done then "Success!" else if epT ep >= lim then "Time up" else "step " ++ show (epT ep)) (vwX vw + 200) 276 (if done then mgreen else dimc) 14 ]
            | (s, ep) <- zip [0 :: Int ..] (wDemo w), let done = goalDone ep, let vw = VW (30 + i2f s * 330) 290 300 ]
  ++ [ noteWrap ("Instruction: \"" ++ glossText (taskText (epTask ep0)) ++ "\"") 30 106 670 ink 14
     , note "Written-out steps:" 30 150 mblue 14 ]
  ++ [ note t 180 (150 + 18 * i2f i) (if i == epCur ep0 then mblue else dimc) 14 | (i, t) <- zip [0 :: Int ..] stepTexts ]
  ++ [ noteWrap ("Whole bag of words = { " ++ unwords (map glossTok (uniq (toIds (taskText (epTask ep0))))) ++ " }  (pairs and order are lost)") 30 214 670 mred 14
  -- ---- 成功率
     , note ("Success rate by task length (" ++ show nTest11 ++ " new scenes each)" ++ maybe "" (\r -> "  at step " ++ show (rsAt r)) (wRes w)) gx' (gy' - 14) ink 14
     , Color (col whiteC) (rectTL gx' gy' gw' gh'), Color (col linec) (frameTL 1 gx' gy' gw' gh') ]
  ++ concat [ [ Color (colA 210 (if s == 1 then mred else mblue)) (rectTL bx (gy' + gh' - h) 50 h) ]
              ++ [ note (fmtN (v * 100) 0 ++ "%") (bx + 4) (gy' + gh' - h - 6) ink 14 | Just _ <- [wRes w] ]
              ++ [ note ("length " ++ show (k + 1)) (bx + 16) (gy' + gh' + 20) dimc 14 | s == 0 ]
            | k <- [0 .. 2], s <- [0, 1 :: Int]
            , let v = maybe 0 (\r -> at' (if s == 1 then rsD r else rsC r) k 0) (wRes w)
            , let bx = gx' + 30 + i2f k * 160 + i2f s * 60
            , let h = gh' * f2 v ]
  ++ [ legend gx' (gy' + gh' + 50) [(mblue, "write out, then act"), (mred, "give it all at once")]
     , case wEval w of
         Just q -> note ("measuring... length " ++ show (eqK q) ++ ", " ++ show (eqN q) ++ " / " ++ show nTest11) (gx' + 260) (gy' + gh' + 50) dimc 14
         Nothing | not (Seq.null (wJobs w)) -> note ("measuring... " ++ show (Seq.length (wJobs w)) ++ " runs left") (gx' + 260) (gy' + gh' + 50) dimc 14
         Nothing -> case wRes w of
           Nothing -> note ("measured every 600 steps (now " ++ show (wIt w) ++ ")") (gx' + 260) (gy' + gh' + 50) dimc 14
           Just _ -> Blank ]
  ++ [ note t gx' (gy' + gh' + 110 + i2f i * 20) dimc 14 | (i, t) <- zip [0 :: Int ..] (concatMap (wrapText (envW env - gx' - 30) 14) tips) ]
  ++ [ drawSelfTest env (wTest w) ])
  where
    ep0 = at' (wDemo w) 0 (newEp [] 0)
    lim = 150 * wLen w
    gx' = 720; gy' = 140; gw' = 500; gh' = 260
    stepTexts = [ "(" ++ show (i + 1) ++ ") " ++ glossIds st | (i, st) <- zip [0 :: Int ..] (epSteps ep0) ]
    uniq = foldl' (\a v -> if v `elem` a then a else a ++ [v]) []
    tips = [ "Given all at once, the policy cannot tell which color goes to which box, nor how far it has got."
           , "The same bag of words means different motions in different scenes, so even length-1 tasks get harder."
           , ""
           , "Written out, it becomes short tasks one at a time"
           , "(but the failures of the short tasks add up with the length)." ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (newDemo11 (wSeed w) w { wLen = fromEnum c - fromEnum '0' })
    | c == 't' || c == 'T' -> pure (newDemo11 (wSeed w) (initPol11 (9 + envFrame env) w))
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (newDemo11 (wSeed w + 1) w)
  _ -> pure w

-- 速い方策（道具の polAct と同じ計算・同じ足す順番。成功率を測るときにたくさん呼ぶので、ループで書く）
polActF :: Film -> SimW -> Vec -> Act
polActF m w l = outToAct w (filmOutF m (polFeat w) l)

filmOutF :: Film -> Vec -> Vec -> Vec
filmOutF m x l =
  let hh = fmH m; nl = fmNl m
      w1 = filmP m 0; b1 = filmP m 1; gm = filmP m 2; bt = filmP m 3; w2 = filmP m 4; b2 = filmP m 5; w3 = filmP m 6; b3 = filmP m 7
      ix = U.unsafeIndex
      ks = U.filter (\k -> let v = ix l k in v /= 0 && not (isNaN v)) (U.enumFromN 0 (min nl (U.length l)))
      xs = U.generate polNx (\j -> vecAt x j)
      a1 = U.generate hh (\i ->
             let s = loopSum 0 polNx (ix b1 i) (\j -> ix w1 (i * polNx + j) * ix xs j)
                 gs = U.foldl' (\acc k -> acc + ix gm (i * nl + k) * ix l k) 0 ks
                 bs = U.foldl' (\acc k -> acc + ix bt (i * nl + k) * ix l k) 0 ks
             in tanh (gs * s + bs))
      a2 = U.generate hh (\i -> tanh (loopSum 0 hh (ix b2 i) (\j -> ix w2 (i * hh + j) * ix a1 j)))
  in U.generate 3 (\i -> loopSum 0 hh (ix b3 i) (\j -> ix w3 (i * hh + j) * ix a2 j))

loopSum :: Int -> Int -> Double -> (Int -> Double) -> Double
loopSum j0 n acc0 f = go j0 acc0
  where go !j !acc = if j >= n then acc else go (j + 1) (acc + f j)
{-# INLINE loopSum #-}

-- 方策の数を全部計算しておく（学習の計算の予約がたまらないように）
forceFilm :: Film -> Film
forceFilm m = let o = fmOpt m in foldl' (\u v -> v `seq` u) () (oP o ++ oM o ++ oV o) `seq` m

-- ---------- やってみよう ----------
-- 1. 長さ 1・2・3 で、2 つの成功率はどうちがう？ 書き出すほうの成功率は、長さとともにどう下がる？
-- 2. 「赤 → 左、緑 → 右」と「赤 → 右、緑 → 左」は、丸ごと渡すほうにとって同じ入力になる。たしかめよう
-- 3. 丸ごと渡すほうに、単語の袋でなく「順番つき」で渡したら救える？（07 の注意のように）
-- 4. 書き出しの区切りを「、次に」でも分けられるように writeSteps を書きかえよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tasks = withSeed 1 (mapM (\k -> replicateR 5 (makeTask k)) [1 .. 3])
      wsOk = and [ length st == k && and [ fromIds ids == instrText c s && notElem unkId ids | (ids, (c, s)) <- zip st task ]
                 | (k, ts) <- zip [1 ..] tasks, task <- ts, let st = writeSteps (taskText task) ]
      a = bagOfWords (toIds (taskText [(0, 0), (1, 1)]))
      b = bagOfWords (toIds (taskText [(0, 1), (1, 0)]))
      exOk = and [ let task = withSeed (40 + k) (makeTask k)
                       ep = newEp task (41 + k)
                       wf = foldl' (\wc (c, s) -> let (_, _, wc') = collectDemo wc (blockOf wc c) (sideBox wc s) U.empty 120 in wc') (epW ep) task
                   in goalDone ep { epW = wf }
                 | k <- [1 .. 3] ]
      ((dc, dd), f) = withSeed 5 $ do
        dat <- buildData11
        m <- filmNew vocabN 10
        pure (dat, m)
      w0 = initPol11 9 (World dc dd (Film vocabN hid11 (optNew [])) (Film vocabN hid11 (optNew [])) 0 Nothing Nothing 2 [] 11 Seq.empty [0, 0, 0] [0, 0, 0] Nothing [])
      idx = [ (i * 37) `mod` Seq.length dc | i <- [0 .. 299] ]
      c0 = filmLoss (wPolC w0) dc idx
      d0 = filmLoss (wPolD w0) dd idx
      (pc, pd) = foldl' (\(x, y) k -> let i1 = withSeed (3000 + k) (replicateR 32 (rndInt (Seq.length dc)))
                                      in (filmTrain x dc i1 lr11, filmTrain y dd i1 lr11)) (wPolC w0, wPolD w0) [0 .. 59]
  in [ ("書き出し：長さ k の指示から、ちょうど k 個のサブ目標（それぞれ 1 つの指示の文）", wsOk)
     , ("丸ごとの単語の袋：「赤 → 左、緑 → 右」と「赤 → 右、緑 → 左」が同じ入力になる", a == b)
     , ("お手本は、長さ 1・2・3 の作業をサブ目標の順に全部やりとげる", exOk)
     , ("方策の勾配（FiLM）= 中心差分（相対誤差 < 1e-4）", filmGradCheck f dd [0, 50, 100, 150] < 1e-4)
     , ("60 回の学習で、2 つの方策とも損失が下がる", filmLoss pc dc idx < c0 && filmLoss pd dd idx < d0) ]

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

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

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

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


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

-- ---- 小さな語彙（この教材のために作った 32 語）。番号 = 並びの位置
vocab :: [String]
vocab = [ "<始>", "<?>", "<終>"
        , "赤い", "緑の", "黄色い", "青い", "紫の"                 -- 色（ブロックは赤・緑・黄、箱は青・紫）
        , "ブロック", "箱", "もの", "机", "全部"                    -- もの
        , "左", "右", "まん中"                                       -- 場所
        , "を", "に", "へ", "の", "と", "、", "。"                  -- つなぎ
        , "つかんで", "入れて", "置いて", "押して", "運んで", "片づけて"   -- 動き
        , "まず", "次に", "それから" ]                               -- 順番

-- 画面に出すときの書き方（gloss は日本語を出せないので、英語・つなぎの語はローマ字）
vocabEn :: [String]
vocabEn = [ "<BOS>", "<?>", "<EOS>"
          , "red", "green", "yellow", "blue", "purple"
          , "block", "box", "thing", "table", "all"
          , "left", "right", "middle"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "grab", "put-in", "place", "push", "carry", "clear-up"
          , "first", "next", "then" ]

-- ローマ字（日本語の単語そのものを見せたいとき：01 の単語分けなど）
vocabRo :: [String]
vocabRo = [ "<BOS>", "<?>", "<EOS>"
          , "akai", "midori-no", "kiiroi", "aoi", "murasaki-no"
          , "burokku", "hako", "mono", "tsukue", "zenbu"
          , "hidari", "migi", "mannaka"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "tsukande", "irete", "oite", "oshite", "hakonde", "katazukete"
          , "mazu", "tsugini", "sorekara" ]

romaTok :: Int -> String
romaTok k = at' vocabRo k "<?>"

vocabN, unkId :: Int
vocabN = 32
unkId = 1

vocabAt :: Int -> String                      -- 番号の語（なければ "<?>"）
vocabAt k = at' vocab k "<?>"

glossTok :: Int -> String                     -- 番号の語を画面用に
glossTok k = at' vocabEn k "<?>"

wordId :: String -> Int                       -- 語の番号（なければ <?> = 1）
wordId w = headOr unkId [ i | (i, v) <- zip [0 ..] vocab, v == w ]

-- 文 → 番号の列（いちばん長く一致する語から取る「最長一致」）。知らない文字は <?> 1 つにまとめる
toIds :: String -> [Int]
toIds = go False
  where
    go _ [] = []
    go unk s@(c : rest)
      | c == ' ' = go unk rest
      | otherwise = case longest s of
          Nothing -> if unk then go True rest else unkId : go True rest
          Just (k, n) -> k : go False (drop n s)
    longest s = foldl' (\b (k, w) -> let n = length w in if n > maybe 0 snd b && w `isPrefixOf` s then Just (k, n) else b) Nothing (drop 3 (zip [0 ..] vocab))

fromIds :: [Int] -> String                    -- 番号の列 → 文
fromIds = concatMap vocabAt

-- 文を画面用に：語は glossTok、知らない語は unkWords の書き方（なければ <?>）、語のあいだは空白
glossIds :: [Int] -> String
glossIds = unwords . map glossTok

glossText :: String -> String
glossText = unwords . go
  where
    go [] = []
    go s@(c : rest)
      | c == ' ' = go rest
      | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
          [] -> let (u, r) = spanUnk s in (headOr "<?>" [ e | (j, e) <- unkWords, j == u ]) : go r
          ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in glossTok k : go (drop n s)
    spanUnk s = case s of
      [] -> ([], [])
      (c : r) | c == ' ' || any (`isPrefixOf` s) (drop 3 vocab) -> ([], s)
              | otherwise -> let (a, b) = spanUnk r in (c : a, b)

unkWords :: [(String, String)]                -- 語彙にない語の画面での書き方
unkWords = [("ボール", "booru(ball)"), ("棚", "tana(shelf)")]

colName, colEn :: [String]
colName = ["赤い", "緑の", "黄色い", "青い", "紫の"]   -- 色の番号 0〜4（0〜2 = ブロック、3・4 = 箱）
colEn = ["red", "green", "yellow", "blue", "purple"]

colRgb :: Int -> RGB
colRgb k = at' [(214, 52, 44), (52, 164, 80), (236, 196, 36), (40, 92, 214), (140, 70, 184)] k ink

tableRgb :: RGB                               -- 机の色
tableRgb = (226, 210, 180)

-- 画像に描く物：Item { 種類 0 ブロック / 1 箱 / 2 手先, 色, x, y }
data Item = Item { itKind, itCol :: !Int, itX, itY :: !Double }

-- ---- 2D の「つかんで運ぶ」シミュレータ。机は 0〜1 の正方形（y は奥が 1）。ロボットの手先（ex, ey）が動き、ブロックをつかんで箱へ
-- ブロック Block { 色（0 赤・1 緑・2 黄）, x, y, 入った箱の番号（なければ −1）}、箱 BoxT { 色（3 青・4 紫）, x, y }
data Block = Block { bCol :: !Int, bX, bY :: !Double, bIn :: !Int }

data BoxT = BoxT { xCol :: !Int, xX, xY :: !Double }

data SimW = SimW { swBlocks :: [Block], swBoxes :: [BoxT], swEx, swEy :: !Double, swHeld :: !Int, swT :: !Int }

type Act = (Double, Double, Double)           -- 行動 [vx, vy, g]

vmax, grabR, boxR :: Double
vmax = 0.035                                  -- ★ 1 歩で動ける距離
grabR = 0.07                                  -- ★ つかめる距離
boxR = 0.1                                    -- ★ 箱に入ったとみなす距離

worldNew :: [(Int, Double, Double)] -> [(Int, Double, Double)] -> SimW
worldNew bls bxs = SimW [ Block c x y (-1) | (c, x, y) <- bls ] [ BoxT c x y | (c, x, y) <- bxs ] 0.5 0.08 (-1) 0

-- ランダムな場面（ブロック nb 個、箱 nx 個。箱は左右に 1 つずつ、重ならないように置く）
worldRand :: Int -> Int -> R SimW
worldRand nb nx = do
  u <- rnd
  let side = if u < 0.5 then 0 else 1 :: Int
      free pts x y r = all (\(px, py, pr) -> hypot (px - x) (py - y) > r + pr) pts
      place pts tries mk r lim = do
        (x, y) <- mk
        let t' = tries + 1
        if not (free pts x y r) && t' < lim then place pts t' mk r lim else pure (x, y, t')
      boxLoop (pts, bxs, tries) i = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure ((if i `mod` 2 == side then 0.1 else 0.62) + a * 0.28, 0.55 + b * 0.35) }) 0.1 500
        pure (pts ++ [(x, y, 0.1)], bxs ++ [(3 + i `mod` 2, x, y)], t')
  (pts1, bxs, tries1) <- foldlR boxLoop ([], [], 0 :: Int) [0 .. nx - 1]
  cols <- fmap (take nb) (shuffleArr [0, 1, 2])
  let blockLoop (pts, bls, tries) c = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure (0.08 + a * 0.84, 0.12 + b * 0.4) }) 0.06 900
        pure (pts ++ [(x, y, 0.06)], bls ++ [(c, x, y)], t')
  (_, bls, _) <- foldlR blockLoop (pts1, [], tries1) cols
  pure (worldNew (sortBy (\(a, _, _) (b, _, _) -> compare a b) bls) bxs)

blockOf :: SimW -> Int -> Int                 -- 色 c のブロックの番号（なければ −1）
blockOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBlocks w), bCol b == c ]

boxOf :: SimW -> Int -> Int
boxOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBoxes w), xCol b == c ]

blockAt :: SimW -> Int -> Block
blockAt w i = at' (swBlocks w) i (Block 0 0 0 (-1))

boxAt :: SimW -> Int -> BoxT
boxAt w i = at' (swBoxes w) i (BoxT 3 0 0)

-- 行動 a = [vx, vy, g]：手先を動かす（速さに上限）、g > 0.5 なら閉じる（つかむ）、≤ 0.5 なら開く（はなす）
worldStep :: SimW -> Act -> SimW
worldStep w (a0, a1, a2) =
  let vx0 = clampv a0 (-1) 1 * vmax
      vy0 = clampv a1 (-1) 1 * vmax
      l = hypot vx0 vy0
      (vx, vy) = if l > vmax then (vx0 * (vmax / l), vy0 * (vmax / l)) else (vx0, vy0)
      ex = clampv (swEx w + vx) 0 1
      ey = clampv (swEy w + vy) 0 1
      bl0 = if swHeld w >= 0 then modifyAt (swHeld w) (\b -> b { bX = ex, bY = ey }) (swBlocks w) else swBlocks w
      w1 = w { swEx = ex, swEy = ey, swT = swT w + 1, swBlocks = bl0 }
  in if a2 > 0.5 && swHeld w1 < 0
       then let (best, _) = foldl' (\(bi, bd) (i, b) -> let d = hypot (bX b - ex) (bY b - ey) in if bIn b < 0 && d < bd then (i, d) else (bi, bd)) (-1, grabR) (zip [0 ..] bl0)
            in if best >= 0 then w1 { swHeld = best, swBlocks = modifyAt best (\b -> b { bX = ex, bY = ey }) bl0 } else w1
     else if a2 <= 0.5 && swHeld w1 >= 0
       then let b = blockAt w1 (swHeld w1)
                k = foldl' (\kk (i, x) -> if hypot (xX x - bX b) (xY x - bY b) < boxR then i else kk) (bIn b) (zip [0 ..] (swBoxes w1))
            in w1 { swHeld = -1, swBlocks = modifyAt (swHeld w1) (\bb -> bb { bIn = k }) bl0 }
     else w1

-- 目標の点へ向かう速度（−1〜1 に正規化）
moveToward :: SimW -> Double -> Double -> (Double, Double)
moveToward w tx ty =
  let dx = tx - swEx w
      dy = ty - swEy w
      l = hypot dx dy / vmax
  in if l > 1 then (dx / vmax / l, dy / vmax / l) else (dx / vmax, dy / vmax)

-- お手本（スクリプトの専門家）：ブロック bi を箱 xi へ。戻り値 [vx, vy, g]
expertAct :: SimW -> Int -> Int -> Act
expertAct w bi xi
  | bIn b == xi = (0, 0, 0)
  | swHeld w >= 0 && swHeld w /= bi = (0, 0, 0)            -- ちがう物を持っていたら、はなす
  | swHeld w /= bi = let (v0, v1) = moveToward w (bX b) (bY b) in (v0, v1, if hypot (bX b - swEx w) (bY b - swEy w) < 0.05 then 1 else 0)
  | otherwise = let (v0, v1) = moveToward w (xX x) (xY x) in (v0, v1, if hypot (xX x - swEx w) (xY x - swEy w) < 0.05 then 0 else 1)
  where
    b = blockAt w bi
    x = boxAt w xi

-- 画像を作るための物の一覧（image の Item）
sceneItems :: SimW -> [Item]
sceneItems w = [ Item 1 (xCol b) (xX b) (xY b) | b <- swBoxes w ] ++ [ Item 0 (bCol b) (bX b) (bY b) | b <- swBlocks w ] ++ [Item 2 0 (swEx w) (swEy w)]

-- ---- 机と腕を描く。VW { 机の左上 x y, 1 辺の画素数 s }
data VW = VW { vwX, vwY, vwS :: !Float }

tX, tY :: VW -> Double -> Float
tX vw x = vwX vw + f2 x * vwS vw
tY vw y = vwY vw + (1 - f2 y) * vwS vw

-- 机・箱・腕・ブロック・手先のつめ（noArm = True なら腕とつめを描かない）
drawTable :: VW -> SimW -> Bool -> Picture
drawTable vw w noArm = Pictures (
  [ Color (col tableRgb) (rectTL (vwX vw) (vwY vw) s s) ]
  ++ [ Color (col (colRgb (xCol x))) (frameTL (s * 0.018) (tX vw (xX x) - s * 0.07) (tY vw (xY x) - s * 0.07) (s * 0.14) (s * 0.14)) | x <- swBoxes w ]
  ++ [ drawArm vw (swEx w) (swEy w) | not noArm ]
  ++ [ Color (col (colRgb (bCol b))) (rectTL (tX vw (bX b) - r) (tY vw (bY b) - r) (2 * r) (2 * r)) | b <- swBlocks w ]
  ++ (if noArm then [] else
      let g = s * (if swHeld w >= 0 then 0.045 else 0.06)
          ex = tX vw (swEx w)
          ey = tY vw (swEy w)
      in [ Color (col ink) (Pictures [lineW 2 (ex - g, ey - 6) (ex - g, ey + 6), lineW 2 (ex + g, ey - 6) (ex + g, ey + 6)]) ]))
  where
    s = vwS vw
    r = s * 0.035

-- 机の手前のまん中に根元がある 2 関節の腕（絵のための逆運動学。肘は外側に曲げる）
drawArm :: VW -> Double -> Double -> Picture
drawArm vw ex ey =
  let bx = 0.5; by = -0.12; l1 = 0.68; l2 = 0.62
      dx = ex - bx
      dy = ey - by
      d = clampv (hypot dx dy) 0.08 (l1 + l2 - 1e-6)
      c = clampv ((d * d - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if ex < bx then 1 else -1) * acos c
      q1 = atan2 dy dx - atan2 (l2 * sin q2) (l1 + l2 * cos q2)
      mx = bx + l1 * cos q1
      my = by + l1 * sin q1
      s = vwS vw
  in Pictures
       [ Color (colA 200 (120, 126, 138)) (Pictures [ lineW (s * 0.04) (tX vw bx, tY vw by) (tX vw mx, tY vw my), lineW (s * 0.03) (tX vw mx, tY vw my) (tX vw ex, tY vw ey) ])
       , Color (col ink) (Pictures [ circleAt (tX vw bx) (tY vw by) (s * 0.07), circleAt (tX vw mx) (tY vw my) (s * 0.035) ]) ]

-- ---- いろいろな形のパラメータ（Double の並び）をまとめて Adam で動かす道具
-- Opt { oP = パラメータの並びのリスト, oM・oV = Adam の m・v, oT = 回数 }
data Opt = Opt { oP, oM, oV :: [Vec], oT :: !Int }

optNew :: [Vec] -> Opt
optNew ps = Opt ps (map zeroLike ps) (map zeroLike ps) 0
  where zeroLike p = U.replicate (U.length p) 0

-- 勾配 gs（nb 個の和）で 1 回動かす
optStep :: Opt -> [Vec] -> Double -> Double -> Opt
optStep o gs lr nb =
  let t = oT o + 1
      c1 = 1 - 0.9 ** i2d t
      c2 = 1 - 0.999 ** i2d t
      r = zipWith4' (adamVec c1 c2 lr nb) (oP o) gs (oM o) (oV o)
  in Opt [ p | (p, _, _) <- r ] [ m | (_, m, _) <- r ] [ v | (_, _, v) <- r ] t

-- 勾配 gs と、lossFn（パラメータ → 損失）の中心差分をくらべ、相対誤差の最大を返す（各並びの 6 か所くらい）
optGradCheck :: [Vec] -> ([Vec] -> Double) -> [Vec] -> Double
optGradCheck ps lossFn gs =
  let h = 1e-5
      one worst (k, p) =
        let g = at' gs k U.empty
            st = max 1 (U.length p `div` 6)
        in foldl' (\wst i -> let kp = U.unsafeIndex p i
                                 lp = lossFn (setAt k (p U.// [(i, kp + h)]) ps)
                                 lm = lossFn (setAt k (p U.// [(i, kp - h)]) ps)
                                 fd = (lp - lm) / (2 * h)
                                 gi = vecAt g i
                             in maxN wst (abs (fd - gi) / maxN 1e-7 (abs fd + abs gi))) worst [0, st .. U.length p - 1]
  in foldl' one 0 (zip [0 ..] ps)

-- ---- 言葉で条件づけた方策（FiLM：言葉のベクトルで、1 層目の特徴に掛け算 γ と足し算 β をする）。勾配は手で書いた逆伝播
-- 入力 x = 腕とまわりの物の状態（polFeat）、l = 指示の単語の袋（bagOfWords）。出力 = [行き先の x, y（手先からの差 × 3）, つかむ(+1)/はなす(−1)]
polNx :: Int
polNx = 16

sideBox :: SimW -> Int -> Int                 -- side 0 = 左の箱、1 = 右の箱
sideBox w side = let l = if xX (boxAt w 0) < xX (boxAt w 1) then 0 else 1 in if side == 0 then l else 1 - l

-- 手先の位置・持っているか・3 つのブロック（赤・緑・黄の順）と 2 つの箱（左・右の順）への差・箱に入ったか
polFeat :: SimW -> Vec
polFeat w = U.fromList (
  [swEx w - 0.5, swEy w - 0.5, if swHeld w >= 0 then 1 else 0]
  ++ concat [ let b = blockAt w (blockOf w c) in [(bX b - swEx w) * 3, (bY b - swEy w) * 3] | c <- [0 .. 2] ]
  ++ concat [ let x = boxAt w (sideBox w s) in [(xX x - swEx w) * 3, (xY x - swEy w) * 3] | s <- [0, 1] ]
  ++ [ if bIn (blockAt w (blockOf w c)) >= 0 then 1 else 0 | c <- [0 .. 2] ])

bagOfWords :: [Int] -> Vec                    -- 単語の袋（順番は捨てる）
bagOfWords ids = U.accum (\_ v -> v) (U.replicate vocabN 0) [ (i, 1) | i <- ids, i >= 0, i < vocabN ]

-- お手本の「答え」：行き先（ブロック or 箱）までの差 × 3 と、つかむ/はなす
demoLabel :: SimW -> Int -> Int -> Vec
demoLabel w bi xi =
  let (tx, ty) = if swHeld w == bi then (xX (boxAt w xi), xY (boxAt w xi)) else (bX (blockAt w bi), bY (blockAt w bi))
      dd = hypot (tx - swEx w) (ty - swEy w)
  in U.fromList [(tx - swEx w) * 3, (ty - swEy w) * 3, if swHeld w == bi then (if dd < 0.05 then -1 else 1) else (if dd < 0.05 then 1 else -1)]

-- (状態, 言葉, 答え) の組
data Sample = Sample { smX, smL, smY :: !Vec }

-- お手本を最後まで動かして、(状態, 言葉, 答え) を集める。戻り値 (成功したか, 集めた組（順に）, 最後の場面)
collectDemo :: SimW -> Int -> Int -> Vec -> Int -> (Bool, [Sample], SimW)
collectDemo w0 bi xi l maxT = go w0 0 []
  where
    go w t acc
      | t >= maxT = (bIn (blockAt w bi) == xi, reverse acc, w)
      | bIn (blockAt w bi) == xi = (True, reverse acc, w)
      | otherwise = go (worldStep w (expertAct w bi xi)) (t + 1) (Sample (polFeat w) l (demoLabel w bi xi) : acc)

-- モデル：パラメータは fmOpt の oP = [W1, b1, Gm, Bt, W2, b2, W3, b3]
data Film = Film { fmNl, fmH :: !Int, fmOpt :: !Opt }

filmNew :: Int -> Int -> R Film
filmNew nl h = do
  w1 <- randArr (h * polNx) (1 / sqrt (i2d polNx))
  gm <- randArr (h * nl) 0.5
  bt <- randArr (h * nl) 0.1
  w2 <- randArr (h * h) (1 / sqrt (i2d h))
  w3 <- randArr (3 * h) (1 / sqrt (i2d h))
  let z n = U.replicate n 0
  pure (Film nl h (optNew [w1, z h, gm, bt, w2, z h, w3, z 3]))

filmP :: Film -> Int -> Vec
filmP m k = at' (oP (fmOpt m)) k U.empty

-- 途中の値：z = W1 x + b1、γ = Gm l、h1 = tanh(γ ⊙ z + β)、h2 = tanh(W2 h1 + b2)、出力 o = W3 h2 + b3
data FF = FF { ffZ, ffG, ffA1, ffA2, ffO :: !Vec }

filmFwd :: Film -> Vec -> Vec -> FF
filmFwd m x l =
  let hh = fmH m; nl = fmNl m
      w1 = filmP m 0; b1 = filmP m 1; gm = filmP m 2; bt = filmP m 3; w2 = filmP m 4; b2 = filmP m 5; w3 = filmP m 6; b3 = filmP m 7
      ks = [ k | k <- [0 .. nl - 1], let v = vecAt l k, v /= 0, not (isNaN v) ]
      zs = U.generate hh (\i -> foldl' (\s j -> s + U.unsafeIndex w1 (i * polNx + j) * vecAt x j) (U.unsafeIndex b1 i) [0 .. polNx - 1])
      gs = U.generate hh (\i -> foldl' (\s k -> s + U.unsafeIndex gm (i * nl + k) * vecAt l k) 0 ks)
      bs = U.generate hh (\i -> foldl' (\s k -> s + U.unsafeIndex bt (i * nl + k) * vecAt l k) 0 ks)
      a1 = U.generate hh (\i -> tanh (U.unsafeIndex gs i * U.unsafeIndex zs i + U.unsafeIndex bs i))
      a2 = U.generate hh (\i -> tanh (foldl' (\s j -> s + U.unsafeIndex w2 (i * hh + j) * U.unsafeIndex a1 j) (U.unsafeIndex b2 i) [0 .. hh - 1]))
      o = U.generate 3 (\i -> foldl' (\s j -> s + U.unsafeIndex w3 (i * hh + j) * U.unsafeIndex a2 j) (U.unsafeIndex b3 i) [0 .. hh - 1])
  in FF zs gs a1 a2 o

-- 逆伝播：サンプルを順に、dyOf 出力 答え = ∂損失/∂出力。8 つの並びの勾配の和
filmGrads :: Film -> [Sample] -> (Vec -> Vec -> Vec) -> [Vec]
filmGrads m samples dyOf = runST $ do
  let hh = fmH m; nl = fmNl m; nx = polNx
      w2 = filmP m 4; w3 = filmP m 6
  gs <- mapM (\p -> UM.replicate (U.length p) 0) (oP (fmOpt m))
  let g k = at' gs k (headOr (error "film") gs)
      gW1 = g 0; gb1 = g 1; gGm = g 2; gBt = g 3; gW2 = g 4; gb2 = g 5; gW3 = g 6; gb3 = g 7
  forM_ samples $ \smp -> do
    let x = smX smp; l = smL smp
        f = filmFwd m x l
        dy = dyOf (ffO f) (smY smp)
        a1 = ffA1 f; a2 = ffA2 f
    d2 <- UM.replicate hh 0
    d1 <- UM.replicate hh 0
    forM_ [0 .. 2] $ \i -> do
      let di = vecAt dy i
      UM.unsafeModify gb3 (+ di) i
      forM_ [0 .. hh - 1] $ \j -> do
        UM.unsafeModify gW3 (+ di * U.unsafeIndex a2 j) (i * hh + j)
        UM.unsafeModify d2 (+ U.unsafeIndex w3 (i * hh + j) * di) j
    forM_ [0 .. hh - 1] $ \i -> do
      d2i <- UM.unsafeRead d2 i
      let ai = U.unsafeIndex a2 i
          u = d2i * (1 - ai * ai)
      UM.unsafeModify gb2 (+ u) i
      forM_ [0 .. hh - 1] $ \j -> do
        UM.unsafeModify gW2 (+ u * U.unsafeIndex a1 j) (i * hh + j)
        UM.unsafeModify d1 (+ U.unsafeIndex w2 (i * hh + j) * u) j
    forM_ [0 .. hh - 1] $ \i -> do
      d1i <- UM.unsafeRead d1 i
      let ai = U.unsafeIndex a1 i
          u = d1i * (1 - ai * ai)
          dz = u * U.unsafeIndex (ffG f) i
      forM_ [0 .. nl - 1] $ \k -> do
        let lk = vecAt l k
        when (lk /= 0 && not (isNaN lk)) $ do
          UM.unsafeModify gGm (+ u * U.unsafeIndex (ffZ f) i * lk) (i * nl + k)
          UM.unsafeModify gBt (+ u * lk) (i * nl + k)
      UM.unsafeModify gb1 (+ dz) i
      forM_ [0 .. nx - 1] $ \j -> UM.unsafeModify gW1 (+ dz * vecAt x j) (i * nx + j)
  mapM U.freeze gs

pickS :: Seq.Seq Sample -> [Int] -> [Sample]
pickS dat idx = [ Seq.index dat k | k <- idx, k >= 0, k < Seq.length dat ]

filmLoss :: Film -> Seq.Seq Sample -> [Int] -> Double
filmLoss m dat idx =
  let s = foldl' (\acc smp -> let o = ffO (filmFwd m (smX smp) (smL smp)) in foldl' (\a i -> let e = vecAt o i - vecAt (smY smp) i in a + 0.5 * (e * e)) acc [0 .. 2]) 0 (pickS dat idx)
  in if null idx then 0 else s / i2d (length idx)

-- ミニバッチ idx で 1 回（二乗誤差 → Adam）
filmTrain :: Film -> Seq.Seq Sample -> [Int] -> Double -> Film
filmTrain m dat idx lr =
  let gs = filmGrads m (pickS dat idx) (\o y -> U.imap (\i v -> v - vecAt y i) o)
  in m { fmOpt = optStep (fmOpt m) gs lr (i2d (max 1 (length idx))) }

filmGradCheck :: Film -> Seq.Seq Sample -> [Int] -> Double
filmGradCheck m dat idx =
  let n = i2d (length idx)
      gs = filmGrads m (pickS dat idx) (\o y -> U.imap (\i v -> (v - vecAt y i) / n) o)
  in optGradCheck (oP (fmOpt m)) (\ps -> filmLoss m { fmOpt = (fmOpt m) { oP = ps } } dat idx) gs

arrive :: Double
arrive = 0.03                                 -- ★ 行き先がこれより近ければ「着いた」→ 持っていなければつかむ、持っていればはなす

-- 方策の出力 o（行き先 × 3、つかむ）→ シミュレータの行動（行き先へ向かう速度、つかむ/はなす）
outToAct :: SimW -> Vec -> Act
outToAct w o =
  let (v0, v1) = moveToward w (swEx w + vecAt o 0 / 3) (swEy w + vecAt o 1 / 3)
      at = hypot (vecAt o 0) (vecAt o 1) / 3 < arrive
      g = if swHeld w >= 0 then (if at || vecAt o 2 < 0 then 0 else 1) else (if at || vecAt o 2 > 0 then 1 else 0)
  in (v0, v1, g)

polAct :: Film -> SimW -> Vec -> Act
polAct m w l = outToAct w (ffO (filmFwd m (polFeat w) l))

instrText :: Int -> Int -> String             -- 「赤いブロックを左の箱へ」
instrText ci side = at' colName ci "" ++ "ブロックを" ++ (if side == 0 then "左" else "右") ++ "の箱へ"

instrEn :: Int -> Int -> String               -- 画面用：red block -> left box
instrEn ci side = at' colEn ci "?" ++ " block -> " ++ (if side == 0 then "left" else "right") ++ " box"

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 白い枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col whiteC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveXs g arr (col c) sw i2d

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（色 c、太さ sw、矢じりの大きさ hs）
arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine c sw (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color (col c) (Pictures
       [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- Math.log10（10 のべきはぴったり）
log10J :: Double -> Double
log10J v = let r = log v / log 10
               k = i2d (jsRound r)
           in if isFin r && 10 ** k == v then k else r

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lbl =
  let pos = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null pos then (0.01, 1) else (minimum pos, maximum pos)
      l0 = i2d (floorI (log10J lo))
      l1 = max (l0 + 1) (i2d (ceiling' (log10J hi)))
      ceiling' v = negate (floorI (negate v))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = l0, gy1 = l1 }
  in Pictures
       [ plotAxes gg "training steps" lbl [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show (e :: Int)) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [round l0 .. round l1] ]
       , drawCurve gg (map (\v -> log10J (maxN v 1e-12)) hist) c 2 ]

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
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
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

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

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

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
