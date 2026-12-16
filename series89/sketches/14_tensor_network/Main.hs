-- ============================================
-- 14 テンソルネットワークを描く 【古典】
-- 点 = テンソル、線 = 2 つのテンソルが共有する添字（その添字について掛けて足し合わせる = 縮約）、切れた線 = 外に残る添字。
-- 鎖 A—B—C を縮約すると行列の積、三角形を縮約すると「A·B·C の対角成分の和」（06 の行列乗算の式）になる。
-- 全部の添字を一度に回すより、2 つずつ順にまとめるほうが、掛け算の回数（手間）が少なくて済む。
-- 操作：クリック（空いた場所） 点を足す　点から点へドラッグ 線をつなぐ / 外す　点をクリック 外に出る足 0 → 1 → 2 本
--       点を空いた場所へドラッグ 動かす　1 鎖　2 三角形　3 足つきの三角形　4 全部消す　↑ ↓ 添字の大きさ d　N 数を入れかえる
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy, transpose)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator)
import Data.List (nub)
maxNodes14, maxWork14 :: Int
maxNodes14 = 6                                -- ★ 点の数の上限
maxWork14 = 200000                            -- ★ 数を実際に計算する手間の上限

data Node = Node { nX, nY :: !Float, nOpen :: !Int }

-- 1 つのテンソル：添字の番号の列と、数の列（添字の番号が先のものほど上の桁）
data TN = TN { tnIds :: [Int], tnD :: !(U.Vector Int) }

-- ネットワークの添字：各点のテンソル、外に出る足の番号、添字の数
data Net = Net { netList :: [TN], netOpen :: [Int], netTotal :: !Int }

-- 2 つずつまとめる計画の 1 段
data Step = Step { stA, stB :: !Int, stNa, stNb :: String, stPw, stWork :: !Int }

-- 画面に出す結果
data Res = Res { rsIdx, rsOpen :: !Int, rsSteps :: [Step], rsBrute, rsPairW :: !Int, rsPair, rsBruteT :: Maybe TN, rsSame :: Maybe Bool }

data World = World
  { wNodes :: [Node]
  , wEdges :: [(Int, Int)]
  , wD     :: !Int
  , wSeed  :: !Int
  , wFrom  :: !Int                            -- ドラッグを始めた点（-1 = なし）
  , wDownAt :: !(Float, Float)
  , wRes   :: Res }

main :: IO ()
main = runSketch (sketch "89-14 Tensor network" world0)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = preset14 1 (World [] [] 2 14 (-1) (0, 0) (evalNetwork [] [] 2 14))

preset14 :: Int -> World -> World
preset14 q w =
  let (ns, es) | q == 1 = ([Node 200 400 1, Node 420 400 0, Node 640 400 1], [(0, 1), (1, 2)])
               | q == 2 || q == 3 = let o = if q == 3 then 1 else 0 in ([Node 260 540 o, Node 580 540 o, Node 420 270 o], [(0, 1), (1, 2), (2, 0)])
               | otherwise = ([], [])
  in recompute w { wNodes = ns, wEdges = es }

recompute :: World -> World
recompute w = w { wRes = evalNetwork (wNodes w) (wEdges w) (wD w) (wSeed w) }

-- ---- ネットワークの計算。添字には通し番号をつける：線 e は番号 e、点 p の外に出る足は線の数 + 通し番号
-- 各点のテンソル。数は種から決める（−2〜2 の整数）
networkTensors :: [Node] -> [(Int, Int)] -> Int -> Int -> Net
networkTensors nodes edges d seed =
  let ne = length edges
      go _ [] = []
      go nextOpen ((p, nd) : rest) =
        let ids = [ e | (e, (a, b)) <- zip [0 ..] edges, a == p || b == p ] ++ [nextOpen .. nextOpen + nOpen nd - 1]
            dat = withSeed (seed * 100 + p) (replicateR (d ^ length ids) (fromInteger <$> rndSmall 2))
        in TN ids (U.fromList dat) : go (nextOpen + nOpen nd) rest
      total = ne + sum (map nOpen nodes)
  in Net (go ne (zip [0 ..] nodes)) [ne .. total - 1] total

-- 添字の値 assign（番号 → 値）のときの、ids の並びでの通し番号
posIn :: [Int] -> (Int -> Int) -> Int -> Int
posIn ids assign d = foldl' (\k i -> k * d + assign i) 0 ids

-- c 番目の割り当て：添字 0〜n−1 を d 進数の桁に（添字 0 がいちばん上の桁）
digitOf :: Int -> Int -> Int -> Int -> Int
digitOf d n c a = (c `div` (d ^ (n - 1 - a))) `mod` d

-- 全部の添字を一度に回す：d^(添字の数) 通り
bruteContract :: Net -> Int -> TN
bruteContract net d =
  let n = netTotal net
      opens = netOpen net
      term c = let as = digitOf d n c
                   p = foldl' (\acc t -> acc * (tnD t U.! posIn (tnIds t) as d)) 1 (netList net)
               in (posIn opens as d, p)
  in TN opens (U.accum (+) (U.replicate (d ^ length opens) 0) [ term c | c <- [0 .. d ^ n - 1] ])

-- 2 つをまとめる：両方にある添字は足し合わせて消える。手間 = d^(出てくる添字の種類)
contractPair :: TN -> TN -> Int -> (TN, Int)
contractPair ta tb d =
  let ia = tnIds ta
      ib = tnIds tb
      uni = ia ++ [ x | x <- ib, x `notElem` ia ]
      outIds = [ x | x <- uni, not (x `elem` ia && x `elem` ib) ]
      n = length uni
      slot i = length (takeWhile (/= i) uni)
      term c = let as i = digitOf d n c (slot i)
               in (posIn outIds as d, (tnD ta U.! posIn ia as d) * (tnD tb U.! posIn ib as d))
  in (TN outIds (U.accum (+) (U.replicate (d ^ length outIds) 0) [ term c | c <- [0 .. d ^ n - 1] ]), d ^ n)

-- 線の順に 2 つずつまとめる計画：各段の手間（数は計算しない）。最後に、つながっていない部分どうしを掛ける
pairPlan :: [Node] -> [(Int, Int)] -> Int -> [Step]
pairPlan nodes edges d =
  let net = networkTensors nodes edges 1 0
      n = length nodes
      st0 = ([0 .. n - 1], map tnIds (netList net), [ [c] | c <- take n "ABCDEF" ], [])
      merge (own, ids, names, steps) a b =
        let ida = at' ids a []
            idb = at' ids b []
            uni = ida ++ [ x | x <- idb, x `notElem` ida ]
            stp = Step a b (at' names a "") (at' names b "") (length uni) (d ^ length uni)
            ids' = setAt a [ x | x <- uni, not (x `elem` ida && x `elem` idb) ] ids
            names' = setAt a ("(" ++ at' names a "" ++ at' names b "" ++ ")") names
            own' = map (\o -> if o == b then a else o) own
        in (own', ids', names', steps ++ [stp])
      st1 = foldl' (\st@(own, _, _, _) (e0, e1) -> let a = at' own e0 0; b = at' own e1 0 in if a /= b then merge st a b else st) st0 edges
      roots = let (own, _, _, _) = st1 in nub own
      (_, _, _, steps) = case roots of
        (r0 : rs) -> foldl' (\st r -> merge st r0 r) st1 rs
        [] -> st1
  in steps

-- 計画どおりに、数を実際に計算する
pairContract :: [Node] -> [(Int, Int)] -> Int -> Int -> (TN, Int)
pairContract nodes edges d seed =
  let net = networkTensors nodes edges d seed
      cur0 = netList net
      (cur, work, lastA) = foldl' (\(cs, wk, _) s -> let (r, wr) = contractPair (at' cs (stA s) dummy) (at' cs (stB s) dummy) d
                                                    in (setAt (stA s) r cs, wk + wr, stA s)) (cur0, 0, 0) (pairPlan nodes edges d)
      t = at' cur lastA dummy
      want = netOpen net
      k = length (tnIds t)
      -- 添字の順番を、外に出る足の通し番号の順にそろえる
      out = U.replicate (U.length (tnD t)) 0 U.// [ (posIn want as d, tnD t U.! c) | c <- [0 .. U.length (tnD t) - 1], let as i = digitOf d k c (length (takeWhile (/= i) (tnIds t))) ]
  in if null cur0 then (TN [] (U.fromList [1]), 0) else (TN want out, work)
  where dummy = TN [] (U.fromList [1])

-- 画面に出す数をまとめて計算（手間が大きすぎるときは、大きさだけ）
evalNetwork :: [Node] -> [(Int, Int)] -> Int -> Int -> Res
evalNetwork nodes edges d seed =
  let net = networkTensors nodes edges 1 0
      nIdx = netTotal net
      nOpen' = length (netOpen net)
      steps = pairPlan nodes edges d
      bw = if null nodes then 0 else d ^ nIdx * max 1 (length nodes - 1)
      pw = sum (map stWork steps)
      pr = if not (null nodes) && all ((<= maxWork14) . stWork) steps then Just (fst (pairContract nodes edges d seed)) else Nothing
      br = if not (null nodes) && d ^ nIdx <= maxWork14 then Just (bruteContract (networkTensors nodes edges d seed) d) else Nothing
      same = case (pr, br) of
        (Just a, Just b) -> Just (tnD a == tnD b)
        _ -> Nothing
  in Res nIdx nOpen' steps bw pw pr br same

nodeAt14 :: [Node] -> (Float, Float) -> Int
nodeAt14 ns (x, y) = headOr (-1) [ p | (p, nd) <- zip [0 ..] ns, (nX nd - x) ^ (2 :: Int) + (nY nd - y) ^ (2 :: Int) < 32 * 32 ]

inField14 :: (Float, Float) -> Bool
inField14 (x, y) = x > 50 && x < 790 && y > 170 && y < 720

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Draw a tensor network: contract the indices joined by lines"
        "Click add a node   Drag node->node join / remove a line   Click a node: open legs 0->1->2   1 chain   2 triangle   3 triangle with legs   4 clear   Up/Down size d   N new numbers" "[classical]"
    , panelBox 30 100 780 640 ]
  ++ concat [ [ Color (col teal) (thickLine 4 (nX a, nY a) (nX b, nY b)), Color (col panelc) (circleAt mx' my' 24), noteC [inm !! (e `mod` 12)] mx' my' teal 15 ]
            | (e, (ea, eb)) <- zip [0 ..] es, let a = at' ns ea nd0; b = at' ns eb nd0; mx' = (nX a + nX b) / 2; my' = (nY a + nY b) / 2 ]
  ++ concat [ [ Color (col verm) (thickLine 4 (nX nd, nY nd) (ex, ey)), noteC [inm !! ((length es + oc) `mod` 12)] (ex + cos ang * 14) (ey + sin ang * 14) verm 15 ]
            | (oc, (nd, q)) <- zip [0 :: Int ..] [ (nd, q) | nd <- ns, q <- [0 .. nOpen nd - 1] ]
            , let ang = -pi / 2 + (if q > 0 then 0.7 else if nOpen nd > 1 then -0.7 else 0)
                  ex = nX nd + cos ang * 70
                  ey = nY nd + sin ang * 70 ]
  ++ [ Color (col dimc) (dashLine 2 (nX nd) (nY nd) mx my 6 6) | wFrom w >= 0 && envDown env, let nd = at' ns (wFrom w) nd0 ]
  ++ concat [ [ Color (col panelc) (circleAt (nX nd) (nY nd) 56), Color (col ink) (ringAt (nX nd) (nY nd) 56 2.5)
              , noteC [nm !! p] (nX nd) (nY nd) ink 20, noteC (show deg ++ " legs") (nX nd) (nY nd + 42) dimc 14 ]
            | (p, nd) <- zip [0 ..] ns, let deg = length [ () | (a, b) <- es, a == p || b == p ] + nOpen nd ]
  ++ [ note "Teal line = shared index (vanishes when contracted)   Red line = open index" 50 130 dimc 14
     , note ("Up to " ++ show maxNodes14 ++ " nodes. Drag a node to an empty place to move it") 50 150 dimc 14 ]
  ++ [ note "Click an empty place to add a node" 300 420 dimc 16 | null ns ]
  -- 右：大きさと手間
  ++ [ panelBox (px - 20) 100 430 640
     , note ("Index size d = " ++ show d ++ "   nodes " ++ show (length ns) ++ ", lines " ++ show (length es) ++ ", open " ++ show (rsOpen r)) px 140 ink 15
     , note ("Result size: d^" ++ show (rsOpen r) ++ " = " ++ show (d ^ rsOpen r) ++ " numbers" ++ (case rsOpen r of { 0 -> " (a number)"; 1 -> " (vector)"; 2 -> " (matrix)"; _ -> "" })) px 172 verm 15
     , note ("All at once: d^" ++ show (rsIdx r) ++ " x " ++ show (max 1 (length ns - 1)) ++ " = " ++ show (rsBrute r) ++ " mults") px 214 ink 14
     , note ("Two at a time, in order: total " ++ show (rsPairW r)) px 240 teal 14
     , Color (col dimc) (rectTL px 254 (380 * i2f (rsBrute r) / topW) 10)
     , Color (col teal) (rectTL px 268 (380 * i2f (rsPairW r) / topW) 10)
     , note "Merge order (= order the lines were drawn)" px 312 ink 14 ]
  ++ [ note (show (s + 1) ++ ". " ++ stNa t ++ " with " ++ stNb t ++ ": d^" ++ show (stPw t) ++ " = " ++ show (stWork t) ++ " mults") px (338 + i2f s * 24) dimc 14
     | (s, t) <- zip [0 :: Int ..] (take 6 (rsSteps r)) ]
  ++ [ note "Result numbers" px ry ink 14 ]
  ++ resultLines
  ++ [ note ("seed " ++ show (wSeed w) ++ "   numbers in the nodes: integers -2..2") px 722 dimc 14
     , drawSelfTest env selfTest ] )
  where
    ns = wNodes w
    es = wEdges w
    d = wD w
    r = wRes w
    nm = "ABCDEF"
    inm = "ijklmnpqrstu"
    nd0 = Node 0 0 0
    (mx, my) = mouseP env
    px = 850
    ry = 500
    topW = i2f (maximum [rsBrute r, rsPairW r, 1])
    resultLines
      | null ns = [ note "(no nodes)" px (ry + 28) dimc 14 ]
      | otherwise = case rsPair r of
          Nothing -> [ note "Too much work: numbers are not computed" px (ry + 28) dimc 14, note "(only size and work)" px (ry + 48) dimc 14 ]
          Just t ->
            let vals = U.toList (tnD t)
                per = if rsOpen r >= 2 then d else 8
            in [ note (show v) (px + i2f (k `mod` per) * (380 / i2f per)) (ry + 30 + i2f (k `div` per) * 24) ink 14 | (k, v) <- zip [0 :: Int ..] (take 16 vals) ]
               ++ [ note "... (first 16)" px (ry + 30 + i2f ((16 + per - 1) `div` per) * 24) dimc 14 | length vals > 16 ]
               ++ [ note (case rsSame r of { Nothing -> "(all-at-once skipped: too much work)"; Just True -> "Both ways agree on every number"; Just False -> "The two answers differ?" })
                         px 690 (if rsSame r == Just False then badc else okc) 14 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let p = toP5 env pos
        f = nodeAt14 (wNodes w) p
        w1 = w { wDownAt = p, wFrom = f }
    in pure (if f < 0 && inField14 p && length (wNodes w) < maxNodes14 then recompute w1 { wNodes = wNodes w ++ [Node (fst p) (snd p) 0] } else w1)
  EventKey (MouseButton LeftButton) Up _ pos ->
    let p@(mx, my) = toP5 env pos
        from = wFrom w
        ns = wNodes w
        to = nodeAt14 ns p
        moved = hyp (mx - fst (wDownAt w)) (my - snd (wDownAt w))
        es = wEdges w
        hasE = [ k | (k, (a, b)) <- zip [0 :: Int ..] es, (a == from && b == to) || (b == from && a == to) ]
        w' | to == from && moved < 6 = w { wNodes = modifyAt from (\nd -> nd { nOpen = (nOpen nd + 1) `mod` 3 }) ns }
           | to >= 0 && to /= from = case hasE of
               (k : _) -> w { wEdges = [ e | (j, e) <- zip [0 ..] es, j /= k ] }
               [] -> w { wEdges = es ++ [(from, to)] }
           | to < 0 && inField14 p = w { wNodes = modifyAt from (\nd -> nd { nX = mx, nY = my }) ns }
           | otherwise = w
    in pure (if from < 0 || from >= length ns then w { wFrom = -1 } else recompute w' { wFrom = -1 })
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure (preset14 (fromEnum c - fromEnum '0') w)
    | c == 'n' || c == 'N' -> pure (recompute w { wSeed = wSeed w + 1 })
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (recompute w { wD = min 4 (wD w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (recompute w { wD = max 2 (wD w - 1) })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 鎖（1）で ↑ を押して d を大きくしよう。「一度に全部」は d⁴、「順にまとめる」は d³ のペースで増える
-- 2. 三角形（2）は答えがただの数。A と B を先にまとめる（行列の積）と、あとは対角成分を足すだけ
-- 3. 4 で全部消して、点を 4 つ置き、四角形につないでみよう。外の足を 1 本ずつ出すと、結果はいくつの数になる？
-- 4. 線を引く順番を変えると、「順にまとめる」手間が変わることがある。いちばん少ない順番を探そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let chunk d v = [ [ v U.! (e * d + j) | j <- [0 .. d - 1] ] | e <- [0 .. d - 1] ]
      trials = [ (okC, okT) | d <- [2, 3], sd <- [1 .. 5]
               , let two = [Node 0 0 1, Node 0 0 1]
                     net = networkTensors two [(0, 1)] d sd
                     ma = chunk d (tnD (at' (netList net) 0 dummy))
                     mb = chunk d (tnD (at' (netList net) 1 dummy))
                     pm = matMul (transposeL ma) mb
                     got = U.toList (tnD (fst (pairContract two [(0, 1)] d sd)))
                     okC = got == concat pm
                     tri = [Node 0 0 0, Node 0 0 0, Node 0 0 0]
                     ed = [(0, 1), (1, 2), (2, 0)]
                     n3 = networkTensors tri ed d sd
                     ms = map (chunk d . tnD) (netList n3)
                     qm = matMul (matMul (transposeL (at' ms 0 [])) (at' ms 1 [])) (at' ms 2 [])
                     tr = sum [ mAt qm a a | a <- [0 .. d - 1] ]
                     okT = U.head (tnD (fst (pairContract tri ed d sd))) == tr && U.head (tnD (bruteContract n3 d)) == tr ]
      dummy = TN [] (U.fromList [0])
      randNets = withSeed 1414 $ replicateR 12 $ do
        n <- (2 +) <$> rndInt 3
        opens <- replicateR n (rndInt 2)
        picks <- mapM (\(a, b) -> (\k -> ((a, b), k)) <$> rndInt 2) [ (a, b) | a <- [0 .. n - 1], b <- [a + 1 .. n - 1] ]
        pure (map (Node 0 0) opens, [ e | (e, k) <- picks, k == 1 ])
      okR = and [ rsSame (evalNetwork ns es 2 (50 + t)) == Just True | (t, (ns, es)) <- zip [0 ..] randNets ]
      cases = length randNets
      chain = [Node 0 0 1, Node 0 0 0, Node 0 0 1]
      ce = [(0, 1), (1, 2)]
      r2 = evalNetwork chain ce 2 1
      r3 = evalNetwork chain ce 3 1
      rt = evalNetwork [Node 0 0 0, Node 0 0 0, Node 0 0 0] [(0, 1), (1, 2), (2, 0)] 3 1
      pd r = maybe [] (U.toList . tnD) (rsPair r)
      ra = evalNetwork chain ce 2 7
      rb = evalNetwork chain ce 2 7
      rc = evalNetwork chain ce 2 8
  in [ ("2 点の鎖の縮約 = 行列の積（d = 2, 3、種 5 通り、全成分が一致）", all fst trials)
     , ("三角形の縮約 = 行列の積 Aᵀ·B·C の対角成分の和（2 通りの計算とも、10 例）", all snd trials)
     , ("乱数で作ったネットワーク " ++ show cases ++ " 個：「順にまとめる」と「一度に全部」の答えが全部の数で一致", okR && cases == 12)
     , ("鎖の手間：d = 2 で 16 と 32、d = 3 で 54 と 162（2·d³ と 2·d⁴）", rsPairW r2 == 16 && rsBrute r2 == 32 && rsPairW r3 == 54 && rsBrute r3 == 162)
     , ("三角形の手間（d = 3）：順にまとめると d³ + d² = 36、一度に全部だと 2·d³ = 54。結果は数 1 個", rsPairW rt == 36 && rsBrute rt == 54 && length (pd rt) == 1)
     , ("同じ種なら同じ答え、種を変えると答えが変わる", pd ra == pd rb && not (null (pd ra)) && pd ra /= pd rc) ]

-- ==================================================
-- ここから下は「テンソルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 行列とテンソルの成分は Integer（いくらでも大きな整数。p5.js 版の BigInt）で、ランクと行列式は誤差なしで計算する
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙：紺のインク、朱色と青緑のしるし）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

paperC, ink, verm, teal, okc, badc, dimc, panelc, linec, gold, plum, hiC :: RGB
paperC = (246, 244, 236)                      -- 背景（方眼紙）
ink = (24, 40, 72)                            -- 文字（紺）
verm = (214, 69, 40)                          -- 朱色
teal = (22, 130, 132)                         -- 青緑
okc = (30, 126, 88)
badc = (196, 52, 40)
dimc = (104, 114, 132)
panelc = (255, 254, 250)
linec = (203, 212, 222)
gold = (198, 148, 30)
plum = (126, 74, 150)
hiC = (255, 226, 150)                         -- 光らせるマスの色

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 方眼紙の背景（20 px ごとの細い線、100 px ごとに少し濃く。p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Pictures
  ( Color (col paperC) (rectTL 0 0 (envW env) (envH env))
  : [ Color (colA (if x `mod` 100 == 0 then 150 else 70) linec) (Line [(i2f x, 0), (i2f x, envH env)]) | x <- [0, 20 .. floor (envW env) - 1 :: Int] ]
  ++ [ Color (colA (if y `mod` 100 == 0 then 150 else 70) linec) (Line [(0, i2f y), (envW env, i2f y)]) | y <- [0, 20 .. floor (envH env) - 1 :: Int] ] )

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

-- いちばん小さい値の番号（同点なら小さい番号）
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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 整数の行列の正確な計算（Integer。分数を出さない消去法）
type Mat = [[Integer]]                        -- 整数の行列（行のリスト）

-- 行列の i 行 j 列（なければ 0）
mAt :: Num a => [[a]] -> Int -> Int -> a
mAt m i j = at' (at' m i []) j 0

-- ランク = 消去法で残る段の数。割り算は必ず割り切れるので、誤差はゼロ（p5.js 版の rankExact）
rankExact :: Mat -> Int
rankExact m0 = go m0 0 1 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c prev rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) prev rk
          (pre, p : post) ->
            let piv = at' p c 0
                rest = drop 1 pre ++ take 1 pre ++ post      -- JavaScript と同じ行の入れかえ
                upd r = let f = at' r c 0
                        in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
            in go (map upd rest) (c + 1) piv (rk + 1)

-- 正方行列の行列式（p5.js 版の detBig）
detBig :: Mat -> Integer
detBig m0 = if null m0 then 1 else go m0 0 1 1
  where
    go rows c prev sgn = case rows of
      [] -> sgn * prev
      _ -> case break (\r -> at' r c 0 /= 0) rows of
        (_, []) -> 0
        (pre, p : post) ->
          let piv = at' p c 0
              rest = drop 1 pre ++ take 1 pre ++ post
              sgn' = if null pre then sgn else negate sgn
              upd r = let f = at' r c 0
                      in [ if j <= c then 0 else (v * piv - f * pv) `quot` prev | (j, v, pv) <- zip3 [0 :: Int ..] r p ]
          in go (map upd rest) (c + 1) piv sgn'

-- p で割った余りの世界（有限体 F_p）でのランク。p は小さい素数
rankModP :: Mat -> Integer -> Int
rankModP m0 p = go (map (map (`mod` p)) m0) 0 0
  where
    ncol = case m0 of { (r : _) -> length r; [] -> 0 }
    go rows c rk
      | c >= ncol || null rows = rk
      | otherwise = case break (\r -> at' r c 0 /= 0) rows of
          (_, []) -> go rows (c + 1) rk
          (pre, q : post) ->
            let inv = powMod (at' q c 0) (p - 2) p           -- フェルマーの小定理で逆数
                rest = drop 1 pre ++ take 1 pre ++ post
                upd r = let f = (at' r c 0 * inv) `mod` p
                        in if f == 0 then r else zipWith (\v qv -> (v - f * qv) `mod` p) r q
            in go (map upd rest) (c + 1) (rk + 1)

powMod :: Integer -> Integer -> Integer -> Integer
powMod b0 e0 p = go (b0 `mod` p) e0 1
  where go b e acc = if e <= 0 then acc else go (b * b `mod` p) (e `div` 2) (if odd e then acc * b `mod` p else acc)

matMul :: Num a => [[a]] -> [[a]] -> [[a]]
matMul a b = let bt = transposeL b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

transposeL :: [[a]] -> [[a]]
transposeL = transpose

matEq :: Eq a => [[a]] -> [[a]] -> Bool
matEq = (==)

identMat :: Num a => Int -> [[a]]
identMat n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- 直和 A ⊕ B：ななめに並べる
dirSumMat :: Num a => [[a]] -> [[a]] -> [[a]]
dirSumMat a b =
  let ca = length (headOr [] a)
      cb = length (headOr [] b)
  in [ r ++ replicate cb 0 | r <- a ] ++ [ replicate ca 0 ++ r | r <- b ]

-- クロネッカー積 A ⊗ B：A の各成分を「その数 × B」のブロックに置きかえる
kronMat :: Num a => [[a]] -> [[a]] -> [[a]]
kronMat a b = [ [ x * y | x <- ra, y <- rb ] | ra <- a, rb <- b ]

rndSmall :: Int -> R Integer                  -- −a 〜 a の整数
rndSmall a = fmap (\k -> toInteger (k - a)) (rndInt (2 * a + 1))

rndMat :: Int -> Int -> Int -> R Mat          -- 成分が −a 〜 a の R × C 行列（行の順に引く）
rndMat r c a = replicateR r (replicateR c (rndSmall a))

-- ランクがちょうど r の R × C 整数行列（乱数で作り、ランクを確かめて、ちがえば作り直す）
matOfRank :: Int -> Int -> Int -> Int -> R Mat
matOfRank rr cc r a = go (0 :: Int)
  where
    go tries
      | tries >= 200 = do
          m <- rndMat rr cc 0
          pure [ [ if i == j && i < r then 1 else v | (j, v) <- zip [0 ..] row ] | (i, row) <- zip [0 ..] m ]
      | otherwise = do
          m <- if r == 0 then rndMat rr cc 0 else matMul <$> rndMat rr r a <*> rndMat r cc a
          if rankExact m == r then pure m else go (tries + 1)

-- 行列式が 0 でない n × n 整数行列
invertibleMat :: Int -> Int -> R Mat
invertibleMat n a = go (0 :: Int)
  where go tries = if tries >= 200 then pure (identMat n) else do
          m <- rndMat n n a
          if detBig m /= 0 then pure m else go (tries + 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          '⊗' -> "(x)"; '⊕' -> "(+)"; '⟨' -> "<"; '⟩' -> ">"; 'ᵀ' -> "^T"; '⁴' -> "^4"; '‖' -> "||"; '₂' -> "_2"; '⁻' -> "^-"; '¹' -> "1"
          '≅' -> "~="; '∈' -> " in "; '∑' -> "sum "; '∏' -> "prod "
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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出し・確かさの札（[classical] など）・操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> String -> Picture
hudTitle env t s tier = Pictures
  ( say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col teal)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ] )

-- p5.js 版の noteC：中央揃え・上下も中央
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayM s x y (max 14 sz) (col c)

-- 行列を方眼に描く（p5.js 版の drawMat）。マスの中身は (大きさ, 書く文字)。
-- mcol = 色、hi i j = 光らせる色（Nothing なら光らせない）、nums = 数字を書くか
drawMatS :: [[(Double, String)]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Bool -> Picture
drawMatS m x y cell (cr, cg, cb) hi nums = Pictures (cells ++ txt)
  where
    big = foldl' max 1 [ abs v | r <- m, (v, _) <- r ]
    cells = [ Pictures [ Color (fillOf i j v) (rectTL (x + i2f j * cell) (y + i2f i * cell) cell cell)
                       , Color (col linec) (frameTL 1 (x + i2f j * cell) (y + i2f i * cell) cell cell) ]
            | (i, r) <- zip [0 ..] m, (j, (v, _)) <- zip [0 ..] r ]
    fillOf i j v = case hi i j of
      Just h -> col h
      Nothing -> if v /= 0 then colA (40 + 150 * realToFrac (min 1 (abs v / big))) (cr, cg, cb) else col panelc
    txt = if nums && cell >= 18
            then [ sayM s (x + i2f j * cell + cell / 2) (y + i2f i * cell + cell / 2 + 1) (max 14 (min 15 (cell * 0.5))) (col ink)
                 | (i, r) <- zip [0 ..] m, (j, (_, s)) <- zip [0 ..] r ]
            else []

-- 整数の行列を描く（光らせるマスなし）
drawMat :: [[Integer]] -> Float -> Float -> Float -> RGB -> Picture
drawMat m x y cell c = drawMatS (intCells m) x y cell c (\_ _ -> Nothing) True

-- 整数の行列を描く（光らせるマスあり）
drawMatH :: [[Integer]] -> Float -> Float -> Float -> RGB -> (Int -> Int -> Maybe RGB) -> Picture
drawMatH m x y cell c hi = drawMatS (intCells m) x y cell c hi True

intCells :: [[Integer]] -> [[(Double, String)]]
intCells = map (map (\v -> (fromInteger v, show v)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
