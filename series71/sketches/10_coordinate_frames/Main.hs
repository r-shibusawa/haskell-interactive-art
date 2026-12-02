-- ============================================
-- 71-10 座標系の木 ─ 世界・ロボットの体・カメラ・手先の座標系を、同次変換の行列でつなぐ（上から見た 2D）
-- T = [[cos θ, −sin θ, x], [sin θ, cos θ, y], [0, 0, 1]]。カメラが見た物の位置 p_C を世界の位置に直すには p_W = T_WB · T_BC · p_C
-- 掛ける順番をまちがえる（T_BC · T_WB）と、ちがう場所になる。手でつかむには、物を手先の座標系で見る：p_H = (T_WB · T_BH)⁻¹ · p_W
-- 操作：↑↓ 前進・後退 / ← → 回る / Q E カメラの首を振る / ドラッグ 物を動かす / W 掛ける順番をまちがえる / R はじめから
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

camOff, handOff :: (Double, Double)
camOff = (44, 0)                              -- ★ ロボットの体から見たカメラの取りつけ位置（px）
handOff = (-14, 40)                           -- ★ 手先の取りつけ位置

fov, camRange :: Double
fov = 0.65                                    -- ★ カメラの視野（半分の角度、rad）
camRange = 360                                -- ★ 見える距離

data Robo = Robo { rx, ry, rth :: !Double }

data World = World
  { wRobo    :: !Robo
  , wPan     :: !Double                       -- カメラの首の角度
  , wPanHeld :: !Double                       -- Q −1 / E +1 / はなすと 0
  , wHandAng :: !Double
  , wObj     :: !(Double, Double)             -- 世界での物の位置
  , wWrong   :: !Bool                         -- 掛ける順番をまちがえる
  , wDrag    :: !Bool
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-10 Coordinate frames" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World (Robo 220 230 0.2) 0.3 0 0 (520, 260) False False 0 [])

restart :: World -> World
restart w = w { wRobo = Robo 220 230 0.2, wPan = 0.3, wObj = (520, 260), wWrong = False }

-- ★ 座標系の木：世界 W → 体 B → カメラ C / 手先 H
tWB :: Robo -> Mat
tWB r = se2 (rx r) (ry r) (rth r)

tBC :: Double -> Mat
tBC pan = se2 (fst camOff) (snd camOff) pan

tBH :: Double -> Mat
tBH ha = se2 (fst handOff) (snd handOff) ha

-- カメラの座標系での物の位置と、視野に入っているか
camSees :: Robo -> Double -> (Double, Double) -> ([Double], Bool)
camSees r pan (x, y) =
  let pC = applyT (rigidInv (matMul (tWB r) (tBC pan))) [x, y]
      px = at' pC 0 0
      py = at' pC 1 0
      ang = atan2 py px
  in (pC, px > 0 && abs ang < fov && hypot px py < camRange)

se3 :: Mat -> [Double] -> Mat
se3 rm t = [ take 3 (at' rm i []) ++ [at' t i 0] | i <- [0, 1, 2] ] ++ [[0, 0, 0, 1]]

-- 3D の回転行列（ロドリゲスの式）
rotAxis :: [Double] -> Double -> Mat
rotAxis ax th =
  let n0 = hypotJs ax
      n = if n0 == 0 || isNaN n0 then 1 else n0
      (x, y, z) = (at' ax 0 0 / n, at' ax 1 0 / n, at' ax 2 0 / n)
      c = cos th
      s = sin th
      cc = 1 - c
  in [ [c + x * x * cc, x * y * cc - z * s, x * z * cc + y * s]
     , [y * x * cc + z * s, c + y * y * cc, y * z * cc - x * s]
     , [z * x * cc - y * s, z * y * cc + x * s, c + z * z * cc] ]

-- 世界の広さ（左下が原点）
arena :: Env -> (Float, Float, (Float, Float))
arena env = let aw = min (envW env * 0.55) 720
                ah = envH env - 150
            in (aw, ah, (40, 110 + ah))

step :: Env -> World -> World
step env w0 =
  let fr = wFrame w0 + 1
      r0 = wRobo w0
      dn k = isDown env (SpecialKey k)
      r1 = if dn KeyUp then r0 { rx = rx r0 + 2 * cos (rth r0), ry = ry r0 + 2 * sin (rth r0) } else r0
      r2 = if dn KeyDown then r1 { rx = rx r1 - 2 * cos (rth r1), ry = ry r1 - 2 * sin (rth r1) } else r1
      r3 = if dn KeyLeft then r2 { rth = rth r2 - 0.03 } else r2
      r4 = if dn KeyRight then r3 { rth = rth r3 + 0.03 } else r3
      (aw, ah, _) = arena env
      r5 = r4 { rx = clampv (rx r4) 20 (realToFrac aw - 20), ry = clampv (ry r4) 20 (realToFrac ah - 20) }
  in w0 { wFrame = fr, wHandAng = 0.6 * sin (i2d fr * 0.02), wRobo = r5, wPan = clampv (wPan w0 + 0.03 * wPanHeld w0) (-1.4) 1.4 }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Coordinate frame tree: where in the world is what the camera sees?"
      ("Up/Down forward/back   Left/Right turn   Q E pan the camera   Drag move the object   W multiply order "
       ++ (if wWrong w then "WRONG (T_BC . T_WB)" else "right (T_WB . T_BC)") ++ "   R restart")
  , Color (rgba255 250 248 244 255) (rectTL ox (oy - ah) aw ah)
  -- 視野
  , Color (colA (if vis then 45 else 22) steel) (Polygon (s cp : [ s (fst cp + camRange * cos a, snd cp + camRange * sin a) | k <- [-10 .. 10 :: Int], let a = a0 + (i2d k / 10) * fov ]))
  , drawAxes (eyeM 3) "W world" ink 60 (6, 18), drawAxes wb "B body" orng 40 (-30, 30)
  , drawAxes wc "C camera" steel 34 (8, 26), drawAxes wh "H hand" plum 30 (-50, -8)
  , let (bx', by') = s (rx r, ry r) in Color (col orng) (ringAt bx' by' 80 2)
  , Color (col gold) (circleAt oqx oqy 22), note "obj" (oqx + 14) (oqy - 10) ink 14
  , if vis   -- カメラの数字から世界の位置を作り直す
      then let back = if wWrong w then applyT (matMul (tBC (wPan w)) wb) pC else applyT wc pC
               (qx, qy) = s (at' back 0 0, at' back 1 0)
               cc = if wWrong w then crim else teal
           in Pictures [ Color (col cc) (ringAt qx qy 34 3)
                       , Color (colA 150 steel) (dashedPath 1 4 4 [s cp, (oqx, oqy)])
                       , note (if wWrong w then "rebuilt with the wrong order  x" else "rebuilt position  OK") (qx + 20) (qy + 24) cc 14 ]
      else Blank
  -- ---- 右：行列と数字
  , drawTree px 112
  , drawMat "T_WB (body pose)" wb px 270 orng, drawMat "T_BC (camera mount)" (tBC (wPan w)) (px + 220) 270 steel
  , drawMat "T_WC = T_WB . T_BC" wc px 390 ink
  , drawMat (if wWrong w then "T_BC . T_WB (wrong!)" else "T_BC . T_WB (reversed)") (matMul (tBC (wPan w)) wb) (px + 220) 390 (if wWrong w then crim else dimc)
  , note ("Camera sees p_C = " ++ (if vis then "(" ++ fmtN (at' pC 0 0) 1 ++ ", " ++ fmtN (at' pC 1 0) 1 ++ ")" else "not visible (outside the view)")) px ty steel 15
  , note ("True world position p_W = (" ++ fmtN (fst (wObj w)) 1 ++ ", " ++ fmtN (snd (wObj w)) 1 ++ ")") px (ty + 26) ink 15
  , note "Hand sees p_H = (T_WB T_BH)^-1 p_W" px (ty + 52) plum 15
  , note ("               = (" ++ fmtN (at' hp 0 0) 1 ++ ", " ++ fmtN (at' hp 1 0) 1 ++ ")") px (ty + 72) plum 15
  , note "Inverse of a rigid transform: transpose R and" px (ty + 102) dimc 14
  , note "make the shift -R^T t (rigidInv)" px (ty + 120) dimc 14
  , note "Move the body: p_W stays, p_C and p_H change" px (ty + 144) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    (aw, ah, (ox, oy)) = arena env
    s (x, y) = (ox + f2 x, oy - f2 y)
    r = wRobo w
    wb = tWB r
    wc = matMul wb (tBC (wPan w))
    wh = matMul wb (tBH (wHandAng w))
    (pC, vis) = camSees r (wPan w) (wObj w)
    cpL = applyT wc [0, 0]
    cp = (at' cpL 0 0, at' cpL 1 0)
    a0 = atan2 (at' (at' wc 1 []) 0 0) (at' (at' wc 0 []) 0 0)
    (oqx, oqy) = s (wObj w)
    px = ox + aw + 40
    ty = 520
    hp = applyT (rigidInv wh) [fst (wObj w), snd (wObj w)]
    -- 座標系の x 軸（太）と y 軸（細）
    drawAxes m name c len (dx, dy) =
      let pt v = let q = applyT m v in s (at' q 0 0, at' q 1 0)
          o = pt [0, 0]
      in Pictures [ arrowLine 3 (col c) o (pt [len, 0]) 9, arrowLine 1.5 (col c) o (pt [0, len]) 7
                  , note name (fst o + dx) (snd o + dy) c 14 ]

drawMat :: String -> Mat -> Float -> Float -> RGB -> Picture
drawMat title m x y c = Pictures
  ( note title x y c 14
  : [ Pictures [ panelBox (x + i2f j * 64) (y + 10 + i2f i * 26) 60 22
               , note (fmtN (at' (at' m i []) j 0) (if j == 2 && i < 2 then 0 else 2)) (x + i2f j * 64 + 8) (y + 26 + i2f i * 26) ink 14 ]
    | i <- [0 .. 2 :: Int], j <- [0 .. 2 :: Int] ] )

drawTree :: Float -> Float -> Picture
drawTree x y0 = Pictures
  [ note "Frame tree (arrow = the child seen from its parent)" x y0 ink 14
  , arrowLine 1.5 (col dimc) (x + 70, y + 30) (x + 145, y + 30) 7, arrowLine 1.5 (col dimc) (x + 200, y + 25) (x + 295, y + 12) 7
  , arrowLine 1.5 (col dimc) (x + 200, y + 35) (x + 295, y + 58) 7, arrowLine 1.5 (col dimc) (x + 380, y + 10) (x + 435, y + 10) 7
  , note "T_WB" (x + 90) (y + 22) dimc 14, note "T_BC" (x + 222) (y + 4) dimc 14, note "T_BH" (x + 222) (y + 66) dimc 14, note "sees" (x + 384) y dimc 14
  , Pictures [ note t nx (ny + 5) c 14 | (t, nx, ny, c) <- [("W world", x + 10, y + 30, ink), ("B body", x + 150, y + 30, orng), ("C camera", x + 300, y + 10, steel), ("H hand", x + 300, y + 60, plum), ("obj", x + 440, y + 10, gold)] ] ]
  where y = y0 + 24

-- 点線の折れ線（線 dl、すき間 gl）
dashedPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashedPath sw dl gl pts = Pictures (go 0 pts)
  where
    per = dl + gl
    go _ [] = []
    go _ [_] = []
    go ph ((x1, y1) : rest@((x2, y2) : _)) =
      let l = hyp (x2 - x1) (y2 - y1)
          ux = if l > 0 then (x2 - x1) / l else 0
          uy = if l > 0 then (y2 - y1) / l else 0
          pieces = [ lineW sw (x1 + ux * s, y1 + uy * s) (x1 + ux * e, y1 + uy * e)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let s = max 0 s0
                   , let e = min l (s0 + dl)
                   , e > s ]
          ph' = let v = ph + l in v - per * i2f (floor (v / per) :: Int)
      in pieces ++ go ph' rest

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (_, _, (ox, oy)) = arena env
        qx = ox + f2 (fst (wObj w))
        qy = oy - f2 (snd (wObj w))
    in w { wDrag = hyp (mx - qx) (my - qy) < 30 }
  EventMotion pos | wDrag w ->
    let (mx, my) = toP5 env pos
        (_, _, (ox, oy)) = arena env
    in w { wObj = (clampv (realToFrac (mx - ox)) 0 2000, clampv (realToFrac (oy - my)) 0 2000) }
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = False }
  EventKey (Char c) Up _ _
    | c `elem` "qQeE" -> w { wPanHeld = 0 }
  EventKey (Char c) Down _ _
    | c == 'w' || c == 'W' -> w { wWrong = not (wWrong w) }
    | c == 'q' || c == 'Q' -> w { wPanHeld = -1 }
    | c == 'e' || c == 'E' -> w { wPanHeld = 1 }
    | c == 'r' || c == 'R' -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 物をカメラの視野に入れて、体を動かそう。p_C は変わるのに、作り直した位置（緑の輪）は物の上から動かない
-- 2. W で順番をまちがえると、赤い輪はどこへ行く？ 体が原点にいて回っていないときだけ、たまたま合うのはなぜ？
-- 3. camOff を (44, 0) から (0, 40) に変えると、何が変わる？（カメラの取りつけ位置の「校正」）
-- 4. 手先から見た物 p_H が (0, 0) に近づくように体を動かしてみよう（つかむ準備）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 710 $ do
  checks <- replicateR 30 $ do
    u1 <- rnd; u2 <- rnd; u3 <- rnd
    let a = se2 (400 * u1 - 200) (400 * u2 - 200) (6 * u3 - 3)
    n1 <- randn; n2 <- randn; n3 <- randn
    u4 <- rnd
    let r3 = rotAxis [n1, n2, n3] (6 * u4 - 3)
    t1 <- randn; t2 <- randn; t3 <- randn
    let b = se3 r3 [t1, t2, t3]
    pure ( not (maxAbsDiffM (matMul (rigidInv a) a) (eyeM 3) > 1e-12 || maxAbsDiffM (matMul a (rigidInv a)) (eyeM 3) > 1e-12)
         , not (maxAbsDiffM (matMul (rigidInv b) b) (eyeM 4) > 1e-12)
         , not (orthoErr r3 > 1e-12 || abs (det3 r3 - 1) > 1e-12) )
  okRT <- fmap and $ replicateR 20 $ do
    u1 <- rnd; u2 <- rnd; u3 <- rnd
    let r = Robo (600 * u1) (400 * u2) (6 * u3 - 3)
    u4 <- rnd
    let pan = 2 * u4 - 1
    v1 <- rnd; v2 <- rnd
    let pw = (600 * v1, 400 * v2)
        pc = fst (camSees r pan pw)
        back = applyT (matMul (tWB r) (tBC pan)) pc
    pure (not (hypot (at' back 0 0 - fst pw) (at' back 1 0 - snd pw) > 1e-9))
  let okI2 = and [ x | (x, _, _) <- checks ]
      okI3 = and [ x | (_, x, _) <- checks ]
      okR = and [ x | (_, _, x) <- checks ]
      ma = se2 100 0 (pi / 2)
      mb = se2 50 0 0
      ab = matMul ma mb
      ba = matMul mb ma
      e m i j = at' (at' m i []) j 0
      r3 = rotAxis [1, 2, 3] 0.8
      t3 = [1, -2, 0.5]
      p3 = [0.3, 0.7, -1.1]
      lhs = applyT (se3 r3 t3) p3
      rhs = zipWith (+) (matVec r3 p3) t3
      rz = rotAxis [0, 0, 1] 0.001
      acc = foldl' (\m _ -> let m' = matMul m rz in sum (map sum m') `seq` m') (eyeM 3) [1 .. 1000 :: Int]
  pure
    [ ("2D の同次変換：T⁻¹·T = T·T⁻¹ = I（30 個）", okI2)
    , ("3D の同次変換（4×4）：T⁻¹·T = I（30 個）", okI3)
    , ("回転行列は RᵀR = I、det R = 1", okR)
    , ("掛ける順番で答えが変わる：A·B の位置 (" ++ fmtN (e ab 0 2) 0 ++ ", " ++ fmtN (e ab 1 2) 0 ++ ") ≠ B·A の位置 (" ++ fmtN (e ba 0 2) 0 ++ ", " ++ fmtN (e ba 1 2) 0 ++ ")"
      , near (e ab 0 2) 100 1e-12 && near (e ab 1 2) 50 1e-12 && near (e ba 0 2) 150 1e-12 && near (e ba 1 2) 0 1e-12)
    , ("世界 → カメラ → 世界 で同じ位置にもどる（20 回）", okRT)
    , ("3D：T · p = R p + t", maxAbsDiffV lhs rhs < 1e-12)
    , ("0.001 rad の回転を 1000 回かけると 1 rad の回転（誤差 < 1e-9）、回転のまま", maxAbsDiffM acc (rotAxis [0, 0, 1] 1) < 1e-9 && orthoErr acc < 1e-12) ]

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

-- ---- 行列の道具（行列 = 行のリスト）。同次変換 T = [[R, t], [0, 1]]
type Mat = [[Double]]

eyeM :: Int -> Mat
eyeM n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = let bt = transposeM b in [ [ foldl' (+) 0 (zipWith (*) r c) | c <- bt ] | r <- a ]

matVec :: Mat -> [Double] -> [Double]
matVec a v = [ foldl' (+) 0 (zipWith (*) r v) | r <- a ]

transposeM :: Mat -> Mat
transposeM a = case a of
  [] -> []
  (r0 : _) -> [ [ at' r j 0 | r <- a ] | j <- [0 .. length r0 - 1] ]

det3 :: Mat -> Double
det3 m = let e i j = at' (at' m i []) j 0
         in e 0 0 * (e 1 1 * e 2 2 - e 1 2 * e 2 1) - e 0 1 * (e 1 0 * e 2 2 - e 1 2 * e 2 0) + e 0 2 * (e 1 0 * e 2 1 - e 1 1 * e 2 0)

-- 2 つの行列のいちばん大きなずれ（NaN が混じれば NaN）
maxAbsDiffM :: Mat -> Mat -> Double
maxAbsDiffM a b = foldl' maxN 0 (zipWith maxAbsDiffV a b)

maxAbsDiffV :: [Double] -> [Double] -> Double
maxAbsDiffV a b = foldl' (\d (x, y) -> maxN d (abs (x - y))) 0 (zip a b)

orthoErr :: Mat -> Double                     -- |RᵀR − I| の最大
orthoErr m = maxAbsDiffM (matMul (transposeM m) m) (eyeM (length m))

se2 :: Double -> Double -> Double -> Mat       -- 2D の同次変換（回転 th、平行移動 (x, y)）
se2 x y th = let c = cos th; s = sin th in [[c, -s, x], [s, c, y], [0, 0, 1]]

-- 剛体の同次変換の逆：[[Rᵀ, −Rᵀ t], [0, 1]]（2D でも 3D でも）
rigidInv :: Mat -> Mat
rigidInv m =
  let n = length m - 1
      e i j = at' (at' m i []) j 0
      row i = [ e j i | j <- [0 .. n - 1] ] ++ [foldl' (\acc j -> acc - e j i * e j n) 0 [0 .. n - 1]]
  in [ row i | i <- [0 .. n - 1] ] ++ [replicate n 0 ++ [1]]

applyT :: Mat -> [Double] -> [Double]         -- 点 p に同次変換をかける
applyT m p = take (length p) (matVec m (p ++ [1]))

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
