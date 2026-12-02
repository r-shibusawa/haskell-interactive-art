-- ============================================
-- 80-01 安全フィルタ（制御バリア関数）─ ロボットへの命令を、障害物にぶつからない範囲に「最小限だけ」直す。
-- ロボットは向きをもつ二輪車（ユニサイクル）。体の少し前の点 p（黄色い点）を動かす速度 u を命令にすると、ふつうの式で扱える。
-- 障害物ごとに h = |p − c|² − R²（外にいれば正）。条件「ḣ + α·h ≥ 0」= 「2(p − c)·u ≥ −α·h」を満たす u のうち、
-- もとの命令 u₀ にいちばん近いものを選ぶ（2 次計画。制約 1 本なら閉じた式、何本でも 2 次元なので総当たりで正確に解ける）
-- 制約つき最適化そのもの（KKT 条件・ペナルティ法と障壁法）はシリーズ 49 の 10・11 へ
-- 操作：マウス 目標（クリックで手動、A で自動の 8 の字）/ ↑↓ α（どこまで近づいてよいか）/ N マウスの位置に障害物を足す / C 障害物を元に戻す
--       F フィルタ あり ⇔ なし / R ロボットを最初の位置へ
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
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

alphas :: [Double]
alphas = [0.5, 1, 2, 4, 8]                    -- ★ α の候補（大きいほど障害物のぎりぎりまで速く近づく）

look, bodyR, umax, kp1, wmax :: Double
look = 0.3                                    -- ★ 前の点までの長さ L（m）
bodyR = 0.25                                  -- ★ ロボットの体の半径（m）
umax = 1.5                                    -- ★ 命令の速さの上限（m/s）
kp1 = 1.6                                     -- ★ 目標へ寄せる強さ
wmax = 4                                      -- ★ 回る速さの上限（rad/s）

aw, ah :: Double
aw = 10                                       -- 部屋の大きさ（m）
ah = 6.25

pxm, ox, oy :: Float
pxm = 72                                      -- 画面での置き場所
ox = 30
oy = 110

type Obs = (Double, Double, Double)           -- 障害物 (x, y, 半径)

obs0 :: [Obs]
obs0 = [(3.2, 2.2, 0.6), (6.6, 3.9, 0.7), (5.0, 3.1, 0.35)]   -- ★ 最初の障害物

data Rob = Rob { rX, rY, rTh :: !Double }

-- 1 コマの結果：もとの命令、直した命令、制約、ぶつかったか
data StepR = StepR { sU0, sU :: !V2, sCons :: [Con], sHit :: !Bool }

-- 制約に h（|p − c|² − R²）もつける
data ConH = ConH { chCon :: !Con, chH :: !Double }

data World = World
  { wObs   :: [Obs]
  , wRob   :: !Rob
  , wAIdx  :: !Int
  , wFilt  :: !Bool
  , wAuto  :: !Bool
  , wTgt   :: !V2
  , wTAuto :: !Double
  , wHist  :: Seq.Seq (Double, Double)        -- (すき間, 直した大きさ)
  , wHits  :: !Int
  , wLast  :: StepR
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-01 CBF safety filter" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetRobot (World obs0 rob0 2 True True (8, 3) 0 Seq.empty 0 (StepR (0, 0) (0, 0) [] False) [])

rob0 :: Rob
rob0 = Rob 1.0 3.1 0

resetRobot :: World -> World
resetRobot w = w { wRob = rob0, wHist = Seq.empty, wHits = 0, wTAuto = 0 }

lookPt :: Rob -> V2
lookPt r = (rX r + look * cos (rTh r), rY r + look * sin (rTh r))

-- 障害物ごとの制約 a·u ≥ b（a = 2(p − c)、b = −α h）。R は体と前の点の分だけ太らせる
consFor :: V2 -> [Obs] -> Double -> [ConH]
consFor (px, py) obs al =
  [ ConH (Con (2 * dx, 2 * dy) (negate al * h)) h
  | (ox', oy', orr) <- obs, let rr = orr + bodyR + look, let dx = px - ox', let dy = py - oy', let h = dx * dx + dy * dy - rr * rr ]

-- もとの命令：目標へまっすぐ（速さに上限）
nominalU :: V2 -> V2 -> V2
nominalU (px, py) (tx', ty') =
  let u0 = kp1 * (tx' - px)
      u1 = kp1 * (ty' - py)
      s = hypot u0 u1
  in if s > umax then (u0 * (umax / s), u1 * (umax / s)) else (u0, u1)

-- 安全フィルタ：制約を満たす中で u0 にいちばん近い u
safeU :: V2 -> [Con] -> V2
safeU u0 cons = case cons of
  [c] -> projHalf u0 (cA c) (cB c)
  _ -> fromMaybe0 (projPolyQP u0 cons)
  where fromMaybe0 = maybe (0, 0) id

-- 8 の字
autoTarget :: Double -> V2
autoTarget t = (5 + 3.6 * sin (t * 0.25), 3.1 + 1.9 * sin (t * 0.5))

-- 前の点の速度 u → 二輪車の前進の速さ v と回る速さ ω
uniStep :: Rob -> V2 -> Double -> Rob
uniStep r (u0, u1) dt =
  let c = cos (rTh r)
      s = sin (rTh r)
      v = c * u0 + s * u1
      w = clampv ((negate s * u0 + c * u1) / look) (negate wmax) wmax
      th1 = rTh r + w * dt
      th2 = if th1 > pi then th1 - 2 * pi else th1
      th3 = if th2 < negate pi then th2 + 2 * pi else th2
  in Rob (clampv (rX r + v * c * dt) 0 aw) (clampv (rY r + v * s * dt) 0 ah) th3

clearance :: Rob -> [Obs] -> Double
clearance r obs = foldl' (\m (ox', oy', orr) -> minN m (hypot (rX r - ox') (rY r - oy') - orr - bodyR)) (1 / 0) obs

-- 1 コマ。フィルタなしでぶつかったら、そこで止まる
simStep :: Rob -> V2 -> Bool -> [Obs] -> Double -> Double -> (Rob, StepR)
simStep r t useF obs al dt =
  let p = lookPt r
      cons = map chCon (consFor p obs al)
      u0 = nominalU p t
      u = if useF then safeU u0 cons else u0
      r1 = uniStep r u dt
      hit = clearance r1 obs < 0
  in (if hit then r else r1, StepR u0 u cons hit)

inRoom :: (Float, Float) -> Bool
inRoom (mx, my) = mx > ox && mx < ox + f2 aw * pxm && my > oy && my < oy + f2 ah * pxm

toRoom :: (Float, Float) -> V2
toRoom (mx, my) = (realToFrac ((mx - ox) / pxm), ah - realToFrac ((my - oy) / pxm))

step :: Env -> World -> World
step env w0 =
  let al = at' alphas (wAIdx w0) 2
      m = mouseP env
      (ta, tg) = if wAuto w0 then let t = wTAuto w0 + 1 / 60 in (t, autoTarget t)
                 else (wTAuto w0, if inRoom m && envDown env then toRoom m else wTgt w0)
      (r1, st) = simStep (wRob w0) tg (wFilt w0) (wObs w0) al (1 / 60)
      corr = hypot (fst (sU st) - fst (sU0 st)) (snd (sU st) - snd (sU0 st))
      h0 = wHist w0 Seq.|> (clearance r1 (wObs w0), corr)
      h1 = if Seq.length h0 > 600 then Seq.drop 1 h0 else h0
  in w0 { wTAuto = ta, wTgt = tg, wRob = r1, wLast = st, wHits = wHits w0 + (if sHit st then 1 else 0), wHist = h1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Safety filter (control barrier function): fix the command as little as needed to avoid hitting"
      "Mouse target (click = manual, A = automatic figure 8)   Up/Down alpha   N add obstacle   C reset obstacles   F filter on / off   R robot to start"
  -- ---- 部屋
  , panelBox ox oy (f2 aw * pxm) (f2 ah * pxm)
  , Pictures [ Pictures
      [ hazardRect (sx o0 - f2 orr * pxm) (sy o1 - f2 orr * pxm) (f2 orr * 2 * pxm) (f2 orr * 2 * pxm) (col amb) 12 True
      , Color (col amb) (ringAt (sx o0) (sy o1) (f2 orr * 2 * pxm) 3)
      , Color (colA 110 amb) (Pictures [ Line [cpt o0 o1 rr k, cpt o0 o1 rr (k + 1)] | k <- [0, 2 .. 46 :: Int], let rr = orr + bodyR + look ]) ]
    | (o0, o1, orr) <- wObs w ]
  , Color (col sky) (Pictures [lineW 2 (tx' - 9, ty') (tx' + 9, ty'), lineW 2 (tx', ty' - 9) (tx', ty' + 9), ringAt tx' ty' 14 2])
  , Color (col bgc) (circleAt (sx (rX r)) (sy (rY r)) (f2 bodyR * 2 * pxm + 4))
  , Color (colA 230 ink) (circleAt (sx (rX r)) (sy (rY r)) (f2 bodyR * 2 * pxm))
  , Color (col bgc) (lineW 3 (sx (rX r), sy (rY r)) (px, py))
  , Color (col amb) (circleAt px py 9)
  , Color (col amb) (Pictures [dashLine 3 px py (fst e0) (snd e0) 7 5, arrowLine 3 (fst e0 - (fst e0 - px) * 0.01) (snd e0 - (snd e0 - py) * 0.01) (fst e0) (snd e0) 11])
  , Color (col grn) (arrowLine 4 px py (px + f2 (fst (sU st)) * k) (py - f2 (snd (sU st)) * k) 12)
  , legend (ox + 12) (oy + f2 ah * pxm + 24) [(amb, "original command u0 (dashed)", True), (grn, "command after the safety filter u (solid)", False), (amb, "obstacle (stripes) and the circle the front point must not enter (thin dots)", True)]
  -- ---- 右の数字とグラフ
  , panelBox rx 110 460 200
  , note ("alpha = " ++ jsNum al ++ "    filter " ++ (if wFilt w then "ON" else "OFF (stops if it hits)")) (rx + 16) 140 ink 16
  , note ("size of the fix |u - u0| = " ++ fmtN corr 3 ++ " m/s") (rx + 16) 170 ink 15
  , note ("active constraints (equal) = " ++ show act ++ " / " ++ show (length (wObs w))) (rx + 16) 196 ink 15
  , note ("gap to the nearest obstacle = " ++ fmtN (clearance r (wObs w)) 3 ++ " m") (rx + 16) 222 ink 15
  , note ("hits = " ++ show (wHits w)) (rx + 16) 248 (if wHits w > 0 then coral else ink) 15
  , note "constraint: 2(p - c).u >= -alpha.h  (h = |p - c|^2 - R^2)" (rx + 16) 284 amb 14
  , plotAxes g "last 10 s" "gap [m]: below 0 = hitting" [] [0, 1, 2]
  , drawCurve g [ clampv a 0 2 | (a, _) <- hist ] grn 2
  , plotAxes g2 "last 10 s" "size of the fix |u - u0| [m/s]" [] [0, 1.5, 3]
  , drawCurve g2 (map snd hist) amb 2
  , note "small alpha: slows early; large alpha: goes close fast" rx 738 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    al = at' alphas (wAIdx w) 2
    r = wRob w
    st = wLast w
    sx x = ox + f2 x * pxm
    sy y = oy + f2 (ah - y) * pxm
    cpt o0 o1 rr kk = let a = i2d kk / 48 * 2 * pi in (sx (o0 + rr * cos a), sy (o1 + rr * sin a))
    (tx', ty') = (sx (fst (wTgt w)), sy (snd (wTgt w)))
    (pxd, pyd) = lookPt r
    px = sx pxd
    py = sy pyd
    k = 0.9 * pxm
    e0 = (px + f2 (fst (sU0 st)) * k, py - f2 (snd (sU0 st)) * k)
    rx = 790
    corr = hypot (fst (sU st) - fst (sU0 st)) (snd (sU st) - snd (sU0 st))
    act = length [ () | c <- sCons st, abs (dotV (cA c) (sU st) - cB c) < 1e-7 && wFilt w && corr > 1e-9 ]
    hist = toList (wHist w)
    g = G (rx + 40) 360 420 150 0 600 0 2
    g2 = G (rx + 40) 560 420 120 0 600 0 3

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let m = toP5 env pos in pure (if inRoom m then w { wAuto = False, wTgt = toRoom m } else w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wAIdx = min (length alphas - 1) (wAIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wAIdx = max 0 (wAIdx w - 1) }
  EventKey (Char ch) Down _ _
    | ch == 'a' || ch == 'A' -> pure w { wAuto = not (wAuto w) }
    | ch == 'f' || ch == 'F' -> pure w { wFilt = not (wFilt w) }
    | ch == 'c' || ch == 'C' -> pure w { wObs = obs0 }
    | ch == 'r' || ch == 'R' -> pure (resetRobot w)
    | (ch == 'n' || ch == 'N') && length (wObs w) < 7 ->
        let (mx, my) = mouseP env
            x = clampv (realToFrac ((mx - ox) / pxm)) 0.5 (aw - 0.5)
            y = clampv (ah - realToFrac ((my - oy) / pxm)) 0.5 (ah - 0.5)
            r = wRob w
        in pure (if hypot (x - rX r) (y - rY r) > 1.4 then w { wObs = wObs w ++ [(x, y, 0.4)] } else w)   -- ロボットの真上には置かない
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. F でフィルタを切ると、8 の字の途中でぶつかって止まる。入れると、どこでどれだけ命令が直される？
-- 2. α を 0.5 と 8 でくらべよう。障害物のそばを通るときの速さと、すき間のグラフはどう変わる？
-- 3. N で障害物を足して、2 つの障害物のあいだのせまい所を通らせよう。効いている制約が 2 本になるのはどんなとき？
-- 4. ★ look（前の点までの長さ）を 0.1 にすると、どうして急に回るようになる？

-- ---- 自己テスト
-- 総当たり：−3〜3 の 0.01 刻みの格子で、条件を満たす中のいちばん近い点までの距離
bruteForce :: [Con] -> V2 -> Double
bruteForce cons (a0, a1) = foldl' minN (1 / 0)
  [ hypot (u0 - a0) (u1 - a1) | i <- [-300 .. 300 :: Int], j <- [-300 .. 300 :: Int]
  , let u0 = i2d i / 100, let u1 = i2d j / 100, all (\q -> dotV (cA q) (u0, u1) >= cB q) cons ]

selfTest :: [(String, Bool)]
selfTest =
  let far = map chCon (consFor (0, 0) [(5, 0, 0.5)] 2)
      u0 = (-1, 0.3)
      uf = safeU u0 far
      one = map chCon (consFor (1.5, 0.1) [(3, 0, 0.6)] 2)
      un = (1.5, 0)
      u1 = safeU un one
      c = headOr (Con (0, 0) 0) one
      d1 = hypot (fst u1 - fst un) (snd u1 - snd un)
      b1 = bruteForce one un
      many = map chCon (consFor (5, 3.1) [(6.2, 3.95, 0.3), (6.2, 2.25, 0.3), (3.4, 3.1, 0.5)] 1)
      um = (1.5, 0)
      u2 = maybe (0 / 0, 0 / 0) id (projPolyQP um many)
      d2 = hypot (fst u2 - fst um) (snd u2 - snd um)
      b2 = bruteForce many um
      nAct = length [ () | q <- many, abs (dotV (cA q) u2 - cB q) < 1e-9 ]
      qOne = projPolyQP un one
      -- 点ロボット
      (_, hmin) = foldl' (\(p, hm) kk ->
                    let cs = consFor p obs0 4
                        (ua, ub) = safeU (nominalU p (autoTarget (i2d kk / 60))) (map chCon cs)
                        p' = (fst p + ua / 60, snd p + ub / 60)
                    in (p', foldl' (\m q -> minN m (chH q)) hm (consFor p' obs0 4))) ((0.5, 3.1), 1 / 0) [0 .. 899 :: Int]
      -- 二輪車
      (_, _, cmin, hitN, hitF) = foldl' (\(r, rn, cm, hn, hf) kk ->
                    let t = autoTarget (i2d kk / 60)
                        (r', sf) = simStep r t True obs0 2 (1 / 60)
                        cm' = minN cm (clearance r' obs0)
                        (rn', sn) = simStep rn t False obs0 2 (1 / 60)
                    in (r', rn', cm', hn + (if sHit sn then 1 else 0 :: Int), hf + (if sHit sf then 1 else 0 :: Int))) (rob0, rob0, 1 / 0, 0, 0) [0 .. 899 :: Int]
  in [ ("制約が効いていないとき（遠い・離れる向き）、フィルタの出力 = もとの命令", fst uf == fst u0 && snd uf == snd u0)
     , ("効いているとき：ḣ + α·h = 2(p − c)·u + α·h ≥ 0（1e-9 まで）、しかも等号", dotV (cA c) u1 - cB c >= -1e-9 && abs (dotV (cA c) u1 - cB c) < 1e-9)
     , ("1 本の制約：閉じた式の直し方は、格子の総当たりより小さく、差は格子の目（0.0142）以内（最小のノルム）", d1 <= b1 + 1e-12 && b1 - d1 <= 0.0142)
     , ("3 本の制約（すき間を通る）：出力はどの制約も満たし（1e-9）、2 本が等号", all (\q -> dotV (cA q) u2 - cB q >= -1e-9) many && nAct == 2)
     , ("3 本の制約：組を全部ためした答え = 格子の総当たりの最小（格子の目以内）", d2 <= b2 + 1e-12 && b2 - d2 <= 0.0142)
     , ("制約 1 本では、閉じた式 = 組を全部ためす方法", maybe False (\q -> near (fst q) (fst u1) 1e-12 && near (snd q) (snd u1) 1e-12) qOne)
     , ("点ロボット（p を直接 u で動かす）を 900 コマ：h はずっと 0 以上（h は 2 次式なのでコマ送りでも保証される）", hmin >= 0)
     , ("二輪車で 8 の字を 15 秒：フィルタありは体が障害物に重ならない、なしはぶつかる", hitF == 0 && cmin >= 0 && hitN > 0) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 小さな 2 次計画：u0 にいちばん近い、半平面 a·u ≥ b（いくつか）の共通部分の点
data Con = Con { cA :: !V2, cB :: !Double }   -- 制約 a·u ≥ b

dotV :: V2 -> V2 -> Double
dotV (a0, a1) (b0, b1) = a0 * b0 + a1 * b1

-- 1 本だけ：閉じた式。はみ出した分だけ a の向きに戻す
projHalf :: V2 -> V2 -> Double -> V2
projHalf u a b =
  let s = dotV a u
      aa = dotV a a
      t = (b - s) / aa
  in if s >= b || aa < 1e-15 then u else (fst u + t * fst a, snd u + t * snd a)

-- 何本でも：2 次元なので「等号になる制約の組（0・1・2 本）」を全部ためし、条件を満たす中でいちばん近いもの
-- 条件を満たす点がなければ Nothing
projPolyQP :: V2 -> [Con] -> Maybe V2
projPolyQP u0@(ux, uy) cons = fst (foldl' consider (Nothing, 1 / 0) cands)
  where
    feas u = all (\c -> dotV (cA c) u >= cB c - 1e-10 * (1 + abs (cB c))) cons
    consider (best, bd) u@(x, y) =
      if not (isFin x && isFin y && feas u) then (best, bd)
      else let d = (x - ux) ** 2 + (y - uy) ** 2 in if d < bd - 1e-15 then (Just u, d) else (best, bd)
    ones = [ (ux + t * fst (cA c), uy + t * snd (cA c)) | c <- cons, let aa = dotV (cA c) (cA c), aa > 1e-15, let t = (cB c - dotV (cA c) u0) / aa ]
    pairs = [ ((cB ci * b1 - a1 * cB cj) / det, (a0 * cB cj - cB ci * b0) / det)
            | (i, ci) <- zip [0 :: Int ..] cons, (j, cj) <- zip [0 ..] cons, j > i
            , let (a0, a1) = cA ci, let (b0, b1) = cA cj, let det = a0 * b1 - a1 * b0, abs det > 1e-12 ]
    cands = u0 : ones ++ pairs

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
