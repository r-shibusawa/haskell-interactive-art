-- ============================================
-- 71-02 簡単なことほど難しい ─ モラベックのパラドックス
-- 左：三目並べ（チェスの小さな親戚）を先読み（ミニマックス + αβ 枝刈り）で指す。数千の局面を読むだけで、一度も負けない
-- 右：でこぼこの物を押して、丸い的に入れる。子どもでもできるのに、摩擦・接触・見まちがいで何度も失敗する
-- 操作：スペース 一時停止 / F 早送り / ↑↓ 物の位置を見るセンサのノイズ / R 数え直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Bits ((.&.), shiftL, testBit, popCount)
goalP :: (Double, Double)
goalP = (80, 50)                              -- ★ 的の位置（cm）

goalR, pushSpeed :: Double
goalR = 4                                     -- ★ 的の半径（cm）
pushSpeed = 20                                -- ★ 押し棒の速さ（cm/秒）

trialSteps :: Int
trialSteps = 240 * 8                          -- 1 回の試行は 8 秒まで

pushDt :: Double
pushDt = 1 / 240                              -- ★ 物理の 1 歩（秒）

lines3 :: [[Int]]
lines3 = [[0, 1, 2], [3, 4, 5], [6, 7, 8], [0, 3, 6], [1, 4, 7], [2, 5, 8], [0, 4, 8], [2, 4, 6]]

-- ---- 三目並べ：1 = AI（×）、2 = でたらめに打つ相手（○）。盤 = (× のマスのビット, ○ のマスのビット)
type Board = (Int, Int)

cellOf :: Board -> Int -> Int
cellOf (xs, os) i = if testBit xs i then 1 else if testBit os i then 2 else 0

place :: Board -> Int -> Int -> Board
place (xs, os) i who = if who == 1 then (xs + shiftL 1 i, os) else (xs, os + shiftL 1 i)

lineMasks :: [Int]
lineMasks = [ sum [ shiftL 1 i | i <- ln ] | ln <- lines3 ]

-- 勝った人（1 か 2）、全部うまって引き分けなら 3、まだなら 0
winnerOf :: Board -> Int
winnerOf (xs, os) = go lineMasks
  where go [] = if popCount (xs + os) == 9 then 3 else 0
        go (m : ms) | xs .&. m == m = 1
                    | os .&. m == m = 2
                    | otherwise = go ms

-- ★ ミニマックス：自分の番は最大、相手の番は最小の値を選ぶ（勝ち +1、引き分け 0、負け −1）。prune = αβ 枝刈りを使うか
--   戻り値 = (値, 読んだ局面の数)
minimax :: Board -> Int -> Int -> Int -> Bool -> (Int, Int)
minimax b who alpha0 beta0 prune = case winnerOf b of
  1 -> (1, 1)
  2 -> (-1, 1)
  3 -> (0, 1)
  _ -> go 0 (if who == 1 then -2 else 2) alpha0 beta0 1
  where
    go !i !best !alpha !beta !cnt
      | i >= 9 = (best, cnt)
      | cellOf b i /= 0 = go (i + 1) best alpha beta cnt
      | otherwise =
          let (v, c) = minimax (place b i who) (3 - who) alpha beta prune
              (best', alpha', beta') = if who == 1 then (max best v, max alpha v, beta) else (min best v, alpha, min beta v)
          in if prune && alpha' >= beta' then (best', cnt + c)   -- この先は読まなくても答えが変わらない
             else go (i + 1) best' alpha' beta' (cnt + c)

-- いちばん良い手（と読んだ局面の数）
bestMove :: Board -> (Int, Int)
bestMove b = let (mv, _, n) = foldl' one (-1, -2, 0) [0 .. 8] in (mv, n)
  where one (best, bv, n) i
          | cellOf b i /= 0 = (best, bv, n)
          | otherwise = let (v, c) = minimax (place b i 1) 2 (-2) 2 True in if v > bv then (i, v, n + c) else (best, bv, n + c)

freeCells :: Board -> [Int]
freeCells b = [ i | i <- [0 .. 8], cellOf b i == 0 ]

-- ---- 押す仕事
type P2 = (Double, Double)

-- 物：形（重心が原点）、位置、角度、速度、角速度、質量、慣性モーメント、いちばん遠い頂点まで
data Obj = Obj { oVs :: [P2], ox, oy, oth, ovx, ovy, oom, oMass, oInertia, oRmax :: !Double }

-- 押し棒（円）
data Pusher = Pusher { ux', uy', ur, uvx, uvy :: !Double }

-- 多角形の面積・重心・慣性モーメント（密度 1、重心まわり）
polyProps :: [P2] -> (Double, Double, Double, Double)
polyProps vs =
  let n = length vs
      edges = zip vs (drop 1 vs ++ take 1 vs)
      (a0, cx0, cy0, i0) = foldl' (\(a, cx, cy, ii) ((x0, y0), (x1, y1)) ->
                                     let cr = x0 * y1 - x1 * y0
                                     in (a + cr, cx + (x0 + x1) * cr, cy + (y0 + y1) * cr, ii + cr * (x0 * x0 + x0 * x1 + x1 * x1 + y0 * y0 + y0 * y1 + y1 * y1)))
                                  (0, 0, 0, 0) (if n == 0 then [] else edges)
      a = a0 / 2
      cx = cx0 / (6 * a)
      cy = cy0 / (6 * a)
  in (a, cx, cy, i0 / 12 - a * (cx * cx + cy * cy))

-- でこぼこの物：5〜7 角形を種つきの乱数で（重心が原点になるように動かす）
makeObject :: Double -> R Obj
makeObject r = do
  n <- rndInt 5 7
  vs <- mapM (\i -> do
                u1 <- rnd
                let a = (i2d i + 0.3 * (u1 - 0.5)) * 2 * pi / i2d n
                u2 <- rnd
                let rr = r * (0.65 + 0.6 * u2)
                pure (rr * cos a, rr * sin a)) [0 .. n - 1]
  let (area, cx, cy, inertia) = polyProps vs
      vs' = [ (x - cx, y - cy) | (x, y) <- vs ]
      mass = 1
  pure (Obj vs' 0 0 0 0 0 0 mass (inertia / area * mass) (foldl' maxN (-1 / 0) [ hypot x y | (x, y) <- vs' ]))

worldVerts :: Obj -> [P2]
worldVerts o = let c = cos (oth o); s = sin (oth o) in [ (ox o + c * x - s * y, oy o + s * x + c * y) | (x, y) <- oVs o ]

insidePoly :: [P2] -> Double -> Double -> Bool
insidePoly ws px py = foldl' (\inn ((xi, yi), (xj, yj)) -> if (yi > py) /= (yj > py) && px < ((xj - xi) * (py - yi)) / (yj - yi) + xi then not inn else inn)
                             False (zip ws (lastOr (0, 0) ws : ws))

-- 多角形の辺の上で (px, py) にいちばん近い点と距離
closestOnPoly :: [P2] -> Double -> Double -> (P2, Double)
closestOnPoly ws px py = foldl' one ((0, 0), 1 / 0) (zip ws (drop 1 ws ++ take 1 ws))
  where one (best, bd) ((ax, ay), (bx, by)) =
          let dx = bx - ax
              dy = by - ay
              dd = dx * dx + dy * dy
              t = clampv (((px - ax) * dx + (py - ay) * dy) / (if dd == 0 then 1 else dd)) 0 1
              qx = ax + t * dx
              qy = ay + t * dy
              d = hypot (px - qx) (py - qy)
          in if d < bd then ((qx, qy), d) else (best, bd)

signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

-- ★ 1 歩：押し棒（円、速度 (uvx, uvy) で動く）と物の接触 → 床の摩擦 → 位置を進める
pushStep :: Obj -> Pusher -> Double -> Double -> Double -> Obj
pushStep o pu mu muC gAcc =
  let ws = worldVerts o
      ((qx, qy), cd) = closestOnPoly ws (ux' pu) (uy' pu)
      inn = insidePoly ws (ux' pu) (uy' pu)
      pen = if inn then ur pu + cd else ur pu - cd
      o1 = if pen > 0 && cd > 1e-9 then contact else o
      contact =
        let nx0 = (qx - ux' pu) / cd
            ny0 = (qy - uy' pu) / cd
            (nx, ny) = if inn then (negate nx0, negate ny0) else (nx0, ny0)   -- n = 押し棒 → 物
            rx = qx - ox o
            ry = qy - oy o
            vcx = ovx o - oom o * ry - uvx pu
            vcy = ovy o + oom o * rx - uvy pu
            vn = vcx * nx + vcy * ny
            rn = rx * ny - ry * nx
            kn = 1 / oMass o + (rn * rn) / oInertia o
            oc = if vn < 0
                   then let jn = negate vn / kn
                            tx = negate ny
                            ty = nx
                            vt = vcx * tx + vcy * ty
                            rt = rx * ty - ry * tx
                            kt = 1 / oMass o + (rt * rt) / oInertia o
                            jt = clampv (negate vt / kt) (negate muC * jn) (muC * jn)
                        in o { ovx = ovx o + (jn * nx + jt * tx) / oMass o, ovy = ovy o + (jn * ny + jt * ty) / oMass o
                             , oom = oom o + (rn * jn + rt * jt) / oInertia o }
                   else o
        in oc { ox = ox oc + nx * pen * 0.8, oy = oy oc + ny * pen * 0.8 }   -- めりこみを戻す
      -- 床の摩擦（クーロン）：速さを μ g dt だけ減らす。0 を通りこして逆向きにはしない
      sp = hypot (ovx o1) (ovy o1)
      dv = mu * gAcc * pushDt
      (vx2, vy2) = if sp <= dv then (0, 0) else (ovx o1 - (ovx o1 / sp) * dv, ovy o1 - (ovy o1 / sp) * dv)
      dw = (mu * gAcc * pushDt * oMass o1 * 0.6 * oRmax o1) / oInertia o1
      om2 = if abs (oom o1) <= dw then 0 else oom o1 - signum' (oom o1) * dw
  in o1 { ovx = vx2, ovy = vy2, oom = om2, ox = ox o1 + vx2 * pushDt, oy = oy o1 + vy2 * pushDt, oth = oth o1 + om2 * pushDt }

-- ---- 押す試行：物の形・床の摩擦・接触の摩擦・置き場所を毎回乱数で
data Trial = Trial
  { tO :: Obj, tMu, tMuC :: !Double, tPu :: Pusher, tK, tPhase :: !Int
  , tOx, tOy :: !Double                       -- センサが見た物の位置
  , tDone :: String                           -- "" / "ok" / 失敗の理由
  , tWait :: !Int, tPath :: [P2] }

newTrial :: R Trial
newTrial = do
  o0 <- makeObject 7
  u1 <- rnd
  u2 <- rnd
  u3 <- rnd
  let o = o0 { ox = 25 + 10 * u1, oy = 30 + 40 * u2, oth = u3 * 2 * pi }
  mu <- rnd
  muC <- rnd
  pure (Trial o (0.2 + 0.7 * mu) (0.2 + 0.6 * muC) (Pusher 8 50 2.5 0 0) 0 0 (ox o) (oy o) "" 0 [])

orOne :: Double -> Double
orOne v = if v == 0 || isNaN v then 1 else v

-- ★ 押し方（見る → 決める → 動く）：物の後ろに回りこみ、的の方向へ押す。ずれたら回りこみ直す
trialStep :: Double -> Trial -> R Trial
trialStep sensSd t0 = do
  t <- if tK t0 `mod` 24 == 0                   -- 見る（10 Hz、ノイズつき）
         then do n1 <- randn
                 n2 <- randn
                 pure t0 { tOx = ox (tO t0) + sensSd * n1, tOy = oy (tO t0) + sensSd * n2 }
         else pure t0
  let o = tO t
      pu = tPu t
      dx = fst goalP - tOx t
      dy = snd goalP - tOy t
      dl = orOne (hypot dx dy)
      ux = dx / dl
      uy = dy / dl
      back = oRmax o + ur pu + 3
      bx = tOx t - ux * back
      by = tOy t - uy * back
      ax = tOx t - ux' pu
      ay = tOy t - uy' pu
      al = orOne (hypot ax ay)
      cosA = (ax * ux + ay * uy) / al
      (tx0, ty0, ph) = if tPhase t == 0
                         then (bx, by, if hypot (bx - ux' pu) (by - uy' pu) < 1.5 then 1 else 0)
                         else (tOx t + ux * 5, tOy t + uy * 5, if cosA < 0.85 then 0 else 1)
      (tx, ty) = if ph == 0   -- 回りこむ：物にぶつからないよう、円の外を回る
                   then let ex = ux' pu - tOx t
                            ey = uy' pu - tOy t
                            el = orOne (hypot ex ey)
                            sg0 = signum' (ex * negate uy + ey * ux)
                            sg = if sg0 == 0 || isNaN sg0 then 1 else sg0
                        in if el < back - 0.5 then (tOx t + (ex / el) * (back + 1), tOy t + (ey / el) * (back + 1))
                           else if (ex * ux + ey * uy) / el > -0.3 then (tOx t - uy * sg * (back + 1), tOy t + ux * sg * (back + 1))
                           else (tx0, ty0)
                   else (tx0, ty0)
      vx = tx - ux' pu
      vy = ty - uy' pu
      vl = hypot vx vy
      sp = min pushSpeed (vl * 8)
      pvx = if vl > 1e-9 then (vx / vl) * sp else 0
      pvy = if vl > 1e-9 then (vy / vl) * sp else 0
      pu' = pu { uvx = pvx, uvy = pvy, ux' = ux' pu + pvx * pushDt, uy' = uy' pu + pvy * pushDt }
      o' = pushStep o pu' (tMu t) (tMuC t) 981
      k = tK t + 1
      path = if k `mod` 12 == 0 then tPath t ++ [(ox o', oy o')] else tPath t
      done | hypot (ox o' - fst goalP) (oy o' - snd goalP) < goalR && hypot (ovx o') (ovy o') < 1 = "ok"
           | ox o' < 0 || ox o' > 100 || oy o' < 0 || oy o' > 100 = "went out"     -- 外へ出た
           | k >= trialSteps = "time up"                                          -- 時間切れ
           | otherwise = ""
  pure t { tO = o', tPu = pu', tPhase = ph, tK = k, tPath = path, tDone = done }

-- ---- 世界
data World = World
  { wBoard   :: !Board
  , wTurn    :: !Int
  , wOver    :: !Int                          -- 0 = 対局中、1 勝ち / 2 負け / 3 引き分け
  , wWait    :: !Int
  , wWin, wDraw, wLose, wMoves, wNodes, wLastNodes :: !Int
  , wFull    :: !Int                          -- αβ なしで全部読んだときの局面の数
  , wTrial   :: Trial
  , wOk, wN, wSteps :: !Int
  , wRunning :: !Bool
  , wFast    :: !Bool
  , wRecent  :: [Bool]
  , wSens    :: !Double                       -- ★ 物の位置を見るときのノイズ（cm）
  , wRng     :: !Rng
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-02 Moravec's paradox" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest, wFull = fullTree }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetAll (World (0, 0) 1 0 0 0 0 0 0 0 0 0 dummyTrial 0 0 0 True False [] 1.5 (rngOf 71) 0 [])
  where dummyTrial = fst (runWith (rngOf 1) newTrial)

resetAll :: World -> World
resetAll w =
  let w1 = newGame w { wWin = 0, wDraw = 0, wLose = 0, wMoves = 0, wNodes = 0 }
      (tr, g) = runWith (wRng w1) newTrial
  in w1 { wOk = 0, wN = 0, wSteps = 0, wRecent = [], wTrial = tr, wRng = g }

newGame :: World -> World
newGame w = w { wBoard = (0, 0), wTurn = if (wWin w + wDraw w + wLose w) `mod` 2 == 0 then 1 else 2, wOver = 0, wWait = 0 }

gameTick :: World -> World
gameTick w
  | wOver w /= 0 = if wWait w + 1 > 40 then newGame w else w { wWait = wWait w + 1 }
  | otherwise =
      let (mv, w1) = if wTurn w == 1
                       then let (m, n) = bestMove (wBoard w) in (m, w { wLastNodes = n, wMoves = wMoves w + 1, wNodes = wNodes w + n })
                       else let free = freeCells (wBoard w)
                                (k, g) = runWith (wRng w) (rndInt 0 (length free - 1))
                            in (at' free k 0, w { wRng = g })
          b = place (wBoard w1) mv (wTurn w1)
          win = winnerOf b
          w2 = w1 { wBoard = b, wTurn = 3 - wTurn w1, wOver = win }
      in case win of
           1 -> w2 { wWin = wWin w2 + 1 }
           2 -> w2 { wLose = wLose w2 + 1 }
           3 -> w2 { wDraw = wDraw w2 + 1 }
           _ -> w2

step :: World -> World
step w0
  | not (wRunning w0) = w0 { wFrame = wFrame w0 + 1 }
  | otherwise =
      let w = w0 { wFrame = wFrame w0 + 1 }
          w1 = if wFrame w `mod` (if wFast w then 2 else 14) == 0 then gameTick w else w
          nSteps = if wFast w1 then 60 else 4 :: Int
          go 0 t = pure t
          go i t = if tDone t /= "" then pure t else trialStep (wSens w1) t >>= go (i - 1)
          (tr, g) = runWith (wRng w1) (go nSteps (wTrial w1))
          w2 = w1 { wTrial = tr, wRng = g }
      in if tDone tr /= ""
           then let wt = tWait tr + 1
                in if wt > (if wFast w2 then 2 else 40)
                     then let ok = tDone tr == "ok"
                              (tr', g') = runWith (wRng w2) newTrial
                          in w2 { wN = wN w2 + 1, wSteps = wSteps w2 + tK tr, wOk = wOk w2 + (if ok then 1 else 0)
                                , wRecent = pushCap 40 ok (wRecent w2), wTrial = tr', wRng = g' }
                     else w2 { wTrial = tr { tWait = wt } }
           else w2

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Moravec's paradox: using the body is harder than using the head"
      ("Space pause   F fast " ++ (if wFast w then "ON" else "OFF") ++ "   Up/Down sensor noise " ++ fmtN (wSens w) 1 ++ " cm   R reset counts")
  -- ---- 左：三目並べ
  , note "Tic-tac-toe: AI (X) looks ahead, O is random" 40 (by - 14) ink 16
  , Color (col ink) (Pictures (concat [ [lineW 3 (bx + i2f k * cs, by) (bx + i2f k * cs, by + 3 * cs), lineW 3 (bx, by + i2f k * cs) (bx + 3 * cs, by + i2f k * cs)] | k <- [1, 2 :: Int] ]))
  , Pictures [ let cx = bx + i2f (i `mod` 3) * cs + cs / 2
                   cy = by + i2f (i `div` 3) * cs + cs / 2
                   r = cs * 0.3
               in case cellOf (wBoard w) i of
                    1 -> Color (col orng) (Pictures [lineW 6 (cx - r, cy - r) (cx + r, cy + r), lineW 6 (cx - r, cy + r) (cx + r, cy - r)])
                    2 -> Color (col steel) (ringAt cx cy (2 * r) 5)
                    _ -> Blank
             | i <- [0 .. 8] ]
  , note (case wOver w of { 1 -> "AI wins"; 2 -> "AI loses"; 3 -> "Draw"; _ -> if wTurn w == 1 then "AI is thinking..." else "Opponent's turn" })
         bx (by + 3 * cs + 28) (if wOver w /= 0 then orng else dimc) 15
  , note ("Positions read for this move: " ++ show (wLastNodes w)) bx (by + 3 * cs + 54) ink 14
  , note "The rules are fully known: no misperception, no slipping." 40 (by + 3 * cs + 86) dimc 14
  , note "So reading every future is enough. It never loses." 40 (by + 3 * cs + 106) dimc 14
  -- ---- 右：押す仕事
  , note "Push it into the goal: new shape/friction each try" ax (ay - 14) ink 16
  , Color (rgba255 250 248 244 255) (rectTL ax ay asz asz), Color (col linec) (frameTL 1 ax ay asz asz)
  , Color (colA 60 teal) (circleAt (sx (fst goalP)) (sy (snd goalP)) (f2 goalR * 2 * s))
  , Color (col teal) (ringAt (sx (fst goalP)) (sy (snd goalP)) (f2 goalR * 2 * s) 2)
  , Color (colA 140 dimc) (polyline 1.5 [ (sx x, sy y) | (x, y) <- tPath tr ])
  , Color (col (if tDone tr == "ok" then teal else if tDone tr /= "" then crim else gold))
          (Pictures [ Polygon [(sx (ox o), sy (oy o)), a, b] | (a, b) <- zip wsS (drop 1 wsS ++ take 1 wsS) ])
  , Color (col ink) (polyline 1.5 (wsS ++ take 2 wsS))
  , Color (col steel) (ringAt (sx (tOx tr)) (sy (tOy tr)) 10 1.5)   -- センサが見た位置
  , Color (col orng) (circleAt (sx (ux' (tPu tr))) (sy (uy' (tPu tr))) (f2 (ur (tPu tr)) * 2 * s))
  , note ("floor mu = " ++ fmtN (tMu tr) 2 ++ "   blue ring = sensed position   "
          ++ (if tDone tr /= "" then (if tDone tr == "ok" then "Success!" else "Failed: " ++ tDone tr) else fmtN (i2d (tK tr) * pushDt) 1 ++ " s"))
         ax (ay + asz + 24) (if tDone tr == "ok" then teal else if tDone tr /= "" then crim else dimc) 14
  -- ---- 下：くらべる表
  , panelBox 30 ty (envW env - 60) 112
  , Pictures [ note h (colX i) (ty + 26) dimc 14 | (i, h) <- zip [0 ..] ["", "compute per move / per try", "success", "so far"] ]
  , note "Tic-tac-toe (head)" (colX 0) (ty + 56) orng 16
  , note ("avg " ++ show (if wMoves w > 0 then jsRound (i2d (wNodes w) / i2d (wMoves w)) else 0) ++ " positions read (full tree " ++ show (wFull w) ++ ")") (colX 1) (ty + 56) ink 14
  , note (if games > 0 then fmtN (100 * i2d (wWin w + wDraw w) / i2d games) 0 ++ " %" else "-") (colX 2) (ty + 56) ink 18
  , note (show games ++ " games: " ++ show (wWin w) ++ " W, " ++ show (wDraw w) ++ " D, " ++ show (wLose w) ++ " L") (colX 3) (ty + 56) ink 14
  , note "Push into goal (body)" (colX 0) (ty + 90) steel 16
  , note ("avg " ++ show (if wN w > 0 then jsRound (i2d (wSteps w) / i2d (wN w)) else 0) ++ " physics steps (contact, friction)") (colX 1) (ty + 90) ink 14
  , note (if wN w > 0 then fmtN (100 * i2d (wOk w) / i2d (wN w)) 0 ++ " %" else "-") (colX 2) (ty + 90) ink 18
  , note (show (wN w) ++ " tries: " ++ show (wOk w) ++ " ok, " ++ show (wN w - wOk w) ++ " failed") (colX 3) (ty + 90) ink 14
  , Pictures [ Color (col (if ok then teal else crim)) (rectTL (colX 3 + i2f i * 7) (ty + 98) 5 8) | (i, ok) <- zip [0 :: Int ..] (wRecent w) ]
  , note "Games: every rule is known. Pushing and grasping: hidden friction and shapes, every time." 30 (ty + 140) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    half = envW env / 2
    cs = min 90 ((envH env - 330) / 3)
    bx = half / 2 - cs * 1.5
    by = 130
    asz = min (half - 80) (envH env - 330)
    ax = half + 40
    ay = 130
    s = asz / 100
    tr = wTrial w
    o = tO tr
    sx x = ax + f2 x * s
    sy y = ay + f2 y * s
    wsS = [ (sx x, sy y) | (x, y) <- worldVerts o ]
    ty = max (by + 3 * cs + 60) (ay + asz + 50)
    games = wWin w + wDraw w + wLose w
    colX :: Int -> Float
    colX i = 30 + ((envW env - 60) * at' [40, 330, 790, 960] i 0) / 1220

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRunning = not (wRunning w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wSens = min 3 (wSens w + 0.5) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wSens = max 0 (wSens w - 0.5) }
  EventKey (Char c) Down _ _
    | c == 'f' || c == 'F' -> w { wFast = not (wFast w) }
    | c == 'r' || c == 'R' -> resetAll w
  _ -> w

-- ---------- やってみよう ----------
-- 1. F で早送りして 50 回ずつためそう。センサのノイズを 0 にすると成功の割合は？ 3 cm では？
-- 2. bestMove の minimax の True（αβ 枝刈り）を False にすると、読む局面の数は何倍になる？（それでも一瞬で終わる）
-- 3. goalR（的の半径）を 2 にすると？ 人間なら的が小さくても、ゆっくり押せば入れられる
-- 4. 失敗した試行の軌跡を見て、何が起きたか（回りすぎ・押しすぎ・見まちがい）を言葉にしよう

-- ---- 自己テスト
fullTree :: Int
fullTree = snd (minimax (0, 0) 1 (-2) 2 False)

selfTest :: [(String, Bool)]
selfTest =
  [ ("三目並べの空の盤の値 = 0（両者が最善なら引き分け）：全部読んでも αβ でも同じ", vFull == 0 && vAB == 0)
  , ("αβ 枝刈りは読む局面を減らす：" ++ show nFull ++ " → " ++ show nAB ++ "（1/10 未満）", nAB * 10 < nFull)
  , ("でたらめな 30 の局面で、αβ の値 = 全部読んだ値", okSame)
  , ("多角形の道具：2×2 の正方形は 面積 4・重心 (0, 0)・慣性モーメント 8/3", near pA 4 1e-12 && near pcx 0 1e-12 && near pcy 0 1e-12 && near pI (8 / 3) 1e-12)
  , ("床の摩擦ですべる物は v²/(2μg) = " ++ fmtN dExact 3 ++ " cm で止まる（2% 以内）", abs (ox sqEnd - 50 - dExact) / dExact < 0.02)
  , ("摩擦 0・接触なし：速度と回転はそのまま（運動量の保存）", ovx fr == 12 && ovy fr == -5 && oom fr == 0.3)
  , ("正方形の真ん中をまっすぐ押すと、回らずに前へ進む", abs (oom sq2) < 1e-12 && abs (oth sq2) < 1e-12 && ox sq2 > 60) ]
  where
    (vFull, nFull) = minimax (0, 0) 1 (-2) 2 False
    (vAB, nAB) = minimax (0, 0) 1 (-2) 2 True
    okSame = withSeed 720 (and <$> replicateR 30 randomPos)
    randomPos = do
      moves <- rndInt 1 5
      let go m bb who | m >= moves || winnerOf bb /= 0 = pure (bb, who)
                      | otherwise = do let free = freeCells bb
                                       k <- rndInt 0 (length free - 1)
                                       go (m + 1) (place bb (at' free k 0) who) (3 - who)
      (bb, who) <- go (0 :: Int) (0, 0) 1
      pure (fst (minimax bb who (-2) 2 True) == fst (minimax bb who (-2) 2 False))
    (pA, pcx, pcy, pI) = polyProps [(-1, -1), (1, -1), (1, 1), (-1, 1)]
    sqVs = [(-3, -3), (3, -3), (3, 3), (-3, 3)]
    sq = Obj sqVs 50 50 0 200 0 0 1 6 4.25
    far = Pusher (-100) (-100) 1 0 0
    slide !k o = if k >= (2400 :: Int) || (ovx o == 0 && ovy o == 0) then o else slide (k + 1) (pushStep o far 0.5 0.5 981)
    sqEnd = slide 0 sq
    dExact = (200 * 200) / (2 * 0.5 * 981)
    fr = iterate (\o -> pushStep o far 0 0 981) (Obj sqVs 50 50 0 12 (-5) 0.3 1 6 4.25) !! 100
    sq2 = fst (iterate (\(o, pu) -> let pu' = pu { ux' = ux' pu + uvx pu * pushDt } in (pushStep o pu' 0.5 0.5 981, pu')) (Obj sqVs 50 50 0 0 0 0 1 6 4.25, Pusher 45 50 2.5 20 0) !! 240)

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
