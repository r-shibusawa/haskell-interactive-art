-- ============================================
-- 72-11 意味つきの 3D 地図 ─ 点群の各点に「床・壁・台の面・物」の名前（ラベル）を付け、小さな立方体（ボクセル）にまとめる
--   ① 法線（05 と同じ PCA）と高さで、点ごとに簡単な規則でラベルを付ける
--      床 = 法線が上向きで高さ ≈ 0　台の面 = 法線が上向きで高い所　壁 = 法線が上向きでなく、同じ柱（x, z）に高さ 1.2 m を超える点がある　物 = それ以外
--   ② 1 辺 v のボクセルに分け、中の点のラベルの多数決でボクセルの色を決める
--   ③ 「物」のボクセルのつながりを数えると、「どこに何があるか」の一覧になる。ロボットはこの地図で「机の上のコップ」を探せる
-- 操作：← → ボクセルの大きさ / P 点 ⇄ ボクセル / R 物を並べ直す / ドラッグ 回す / スペース 自動で回る
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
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
import qualified Data.Set as S
labelNames :: [String]
labelNames = ["Floor", "Wall", "Table top", "Object"]   -- 床・壁・台の面・物

labCols :: [RGB]
labCols = [(110, 118, 135), (90, 180, 245), (250, 196, 84), (226, 72, 176)]

labCol :: Int -> RGB
labCol k = at' labCols k ink

y0 :: Double
y0 = -0.04                                    -- ボクセルの高さの基準（床のすぐ下。床がボクセルの境目にならないように）

-- 物（台の上か床の上の箱）
data Obj = Obj { obX, obZ, obY0, obS, obH :: !Double }

-- 部屋：点、点の本当のラベル（作るときの種類）、物
data Room = Room { rmPts :: V.Vector P3, rmSrc :: U.Vector Int, rmObjs :: [Obj], rmNrm :: V.Vector P3, rmLabs :: U.Vector Int }

-- ボクセル：番号 (ix, iy, iz)、ラベルごとの点の数、点の数、多数決のラベル
data Vox = Vox { vxI, vxJ, vxK :: !Int, vxCnt :: [Int], vxN :: !Int, vxLab :: !Int }

-- 作りかけの部屋：点・本当のラベル・物・近くの点さがしの表、計算ずみの法線、次の番号
data Pending = Pending { pdPts :: V.Vector P3, pdSrc :: [Int], pdObjs :: [Obj], pdHash :: Hash, pdNrm :: [V.Vector P3], pdNext :: !Int }

-- 描く面（画面の 4 点、奥行き、色）
data Face = Face [(Float, Float)] !Float !RGB

data World = World
  { wVox     :: !Double                       -- ★ ボクセルの 1 辺（m）
  , wShowVox :: !Bool
  , wSpin    :: !Bool
  , wSeed    :: !Int
  , wYaw, wPitch :: !Double
  , wDrag    :: Maybe (Float, Float, Double, Double)
  , wRoom    :: Room
  , wVoxels  :: [Vox]
  , wComps   :: [[Vox]]
  , wScene   :: Picture                       -- 描いておいた 3D の図（向きが変わったときだけ作り直す）
  , wDirty   :: !Bool
  , wPending :: Maybe Pending                 -- 作りかけの新しい部屋（法線を少しずつ計算する）
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "72-11 Semantic voxel map" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (refresh env (advance (if wSpin w then w { wYaw = wYaw w + 0.006, wDirty = True } else w)))
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = revox (World 0.15 True False 2 (-0.75) 0.6 Nothing room2 [] [] Blank True Nothing [])

room2 :: Room                                 -- 種 2 の部屋（自己テストでも使う）
room2 = buildRoom 2

-- ★ 部屋の点群：床・2 枚の壁・台（机の天板だけ。脚は省略）と、台の上や床の上の物
tx0, tx1, tz0, tz1, tH :: Double
tx0 = -0.2
tx1 = 1.0
tz0 = -0.25
tz1 = 0.75
tH = 0.7

makeRoom :: Int -> ([P3], [Int], [Obj])
makeRoom sd = withSeed sd $ do
  let put p lab = do
        a <- randn
        b <- randn
        c <- randn
        pure [(P3 (px3 p + 0.004 * a) (py3 p + 0.004 * b) (pz3 p + 0.004 * c), lab)]
  objs <- mapM (\k -> do
                  let onTable = k < 2
                  x <- if onTable then rndIn (tx0 + 0.2) (tx1 - 0.2) else rndIn (-1.4) (-0.5)
                  z <- if onTable then pure (if k /= 0 then 0.52 else -0.02) else rndIn (-0.8) 0.6
                  s <- rndIn 0.08 0.14
                  h <- rndIn 0.15 0.35
                  pure (Obj x z (if onTable then tH else 0) s h)) [0 .. 2 :: Int]
  let outside p o = max (abs (px3 p - obX o)) (abs (pz3 p - obZ o)) > obS o
  fl <- mapM (\_ -> do
                x <- rndIn (-2) 2
                z <- rndIn (-1.5) 1.5
                let p = P3 x 0 z
                if not (x > tx0 && x < tx1 && z > tz0 && z < tz1) && all (\o -> obY0 o > 0 || outside p o) objs then put p 0 else pure []) [1 .. 3000 :: Int]
  wl <- mapM (\_ -> do { y <- rndIn 0 2.4; z <- rndIn (-1.5) 1.5; put (P3 (-2) y z) 1 }) [1 .. 1100 :: Int]   -- 左の壁
  wb <- mapM (\_ -> do { x <- rndIn (-2) 2; y <- rndIn 0 2.4; put (P3 x y 1.5) 1 }) [1 .. 1300 :: Int]      -- 奥の壁
  tb <- mapM (\_ -> do
                x <- rndIn tx0 tx1
                z <- rndIn tz0 tz1
                let p = P3 x tH z
                if all (\o -> obY0 o == 0 || outside p o) objs then put p 2 else pure []) [1 .. 500 :: Int]
  ob <- mapM (\o -> mapM (\_ -> do
                f <- floorI . (* 5) <$> rnd
                a <- (\u -> (2 * u - 1) * obS o) <$> rnd
                b <- (* obH o) <$> rnd
                p <- case f of
                  0 -> (\u -> P3 (obX o + a) (obY0 o + obH o) (obZ o + (2 * u - 1) * obS o)) <$> rnd
                  1 -> pure (P3 (obX o + obS o) (obY0 o + b) (obZ o + a))
                  2 -> pure (P3 (obX o - obS o) (obY0 o + b) (obZ o + a))
                  3 -> pure (P3 (obX o + a) (obY0 o + b) (obZ o + obS o))
                  _ -> pure (P3 (obX o + a) (obY0 o + b) (obZ o - obS o))
                put p 3) [1 .. 220 :: Int]) objs
  let all' = concat (concat [fl, wl, wb, tb] ++ concat ob)
  pure (map fst all', map snd all', objs)

buildRoom :: Int -> Room
buildRoom sd =
  let (ps, src, objs) = makeRoom sd
      pv = V.fromList ps
      nrm = estimateNormals pv (buildHash pv 0.12) 12 (P3 0.5 1.5 (-3))
  in Room pv (U.fromList src) objs nrm (labelPoints pv nrm)

-- ★ 点ごとのラベル（規則）
labelPoints :: V.Vector P3 -> V.Vector P3 -> U.Vector Int
labelPoints pts nrm =
  let key2 p = (floorI (px3 p / 0.2), floorI (pz3 p / 0.2))
      colTop = V.foldl' (\m p -> M.insertWith (\new old -> max old new) (key2 p) (max 0 (py3 p)) m) M.empty pts
      one p n = let up = abs (py3 n) in
        if up > 0.85 then (if py3 p < 0.05 then 0 else 2)
        else if M.findWithDefault 0 (key2 p) colTop > 1.2 then 1     -- 横向き・ななめで、同じ柱に高い点がある → 壁
        else 3
  in U.convert (V.zipWith one pts nrm)

-- ★ ボクセルにまとめる：キー = (floor(x/v), floor((y − y0)/v), floor(z/v))、ラベルは多数決（同じ数なら番号の小さいラベル）
voxelize :: V.Vector P3 -> U.Vector Int -> Double -> [Vox]
voxelize pts labs v =
  let key p = (floorI (px3 p / v), floorI ((py3 p - y0) / v), floorI (pz3 p / v))
      add m (i, p) = let lab = labs U.! i
                         one = [ if k == lab then 1 else 0 | k <- [0 .. 3] ]
                     in M.insertWith (\_ (o, c, n) -> (o, zipWith (+) c one, n + 1)) (key p) (i, one, 1 :: Int) m
      m = foldl' add M.empty (zip [0 ..] (V.toList pts))
      firstSeen = sortBy (\(_, (a, _, _)) (_, (b, _, _)) -> compare a b) (M.toList m)   -- 最初に入った順（p5.js 版の Map と同じ順）
  in [ Vox ix iy iz c n (argMaxI c) | ((ix, iy, iz), (_, c, n)) <- firstSeen ]

argMaxI :: [Int] -> Int
argMaxI = argMax . map i2d

-- 「物」のボクセルの 26 近傍のつながり（床すれすれの小さなかたまりは雑音として無視）
objectComponents :: Double -> [Vox] -> [[Vox]]
objectComponents v vox =
  let objs = V.fromList (filter ((== 3) . vxLab) vox)
      idx = M.fromList [ ((vxI e, vxJ e, vxK e), i) | (i, e) <- zip [0 ..] (V.toList objs) ]
      grow seen [] mem = (seen, reverse mem)
      grow seen (i : st) mem =
        let e = objs V.! i
            nb = [ j | a <- [-1 .. 1], b <- [-1 .. 1], c <- [-1 .. 1], Just j <- [M.lookup (vxI e + a, vxJ e + b, vxK e + c) idx] ]
            (seen', st') = foldl' (\(sn, stk) j -> if S.member j sn then (sn, stk) else (S.insert j sn, j : stk)) (seen, st) nb
        in grow seen' st' (e : mem)
      go seen s acc
        | s >= V.length objs = reverse acc
        | S.member s seen = go seen (s + 1) acc
        | otherwise = let (seen', mem) = grow (S.insert s seen) [s] [] in go seen' (s + 1) (mem : acc)
      topOf c = maxOr 0 [ y0 + i2d (vxJ e + 1) * v | e <- c ]
  in filter (\c -> length c >= 2 && topOf c > 0.2) (go S.empty 0 [])

-- 新しい部屋を作りはじめる（法線の計算は重いので、1 フレームに chunk 個ずつ）
chunk :: Int
chunk = 1200

startRoom :: World -> World
startRoom w = let (ps, src, objs) = makeRoom (wSeed w)
                  pv = V.fromList ps
              in w { wPending = Just (Pending pv src objs (buildHash pv 0.12) [] 0) }

advance :: World -> World
advance w = case wPending w of
  Nothing -> w
  Just pd ->
    let pts = pdPts pd
        n = V.length pts
        i1 = min n (pdNext pd + chunk)
        part = normalsRange pts (pdHash pd) 12 (P3 0.5 1.5 (-3)) (pdNext pd) i1
        pd' = pd { pdNrm = pdNrm pd ++ [part], pdNext = i1 }
    in if i1 < n then part `seq` w { wPending = Just pd' }
       else let nrm = V.concat (pdNrm pd')
            in revox w { wPending = Nothing, wRoom = Room pts (U.fromList (pdSrc pd)) (pdObjs pd) nrm (labelPoints pts nrm) }

-- estimateNormals（道具）と同じ計算を、番号 i0〜i1−1 の点だけ
normalsRange :: V.Vector P3 -> Hash -> Int -> P3 -> Int -> Int -> V.Vector P3
normalsRange pts hs kn eye i0 i1 = let v = V.map one (V.slice i0 (i1 - i0) pts) in V.foldl' (\_ x -> x `seq` ()) () v `seq` v
  where
    one p =
      let cand = map snd (take kn (sortBy (\x y -> compare (fst x) (fst y)) [ (vLen (vSub (pts V.! i) p), i) | i <- nearby hs p (hsCell hs) ]))
          (nv, _, _) = pcaNormal (map (pts V.!) cand)
      in if length cand < 3 then P3 0 1 0 else if vDot nv (vSub eye p) < 0 then vMul nv (-1) else nv

revox :: World -> World
revox w = let vs = voxelize (rmPts (wRoom w)) (rmLabs (wRoom w)) (wVox w)
          in w { wVoxels = vs, wComps = objectComponents (wVox w) vs, wDirty = True }

-- ---- 描く
viewOf :: Env -> World -> View
viewOf env w = makeView (wYaw w) (wPitch w) 6.5 (realToFrac (min (envW env) (envH env))) (realToFrac (envW env) * 0.38) (realToFrac (envH env) * 0.58) (P3 0 0.8 0)

refresh :: Env -> World -> World
refresh env w = if wDirty w then let pic = renderScene (viewOf env w) w in pic `seq` w { wScene = pic, wDirty = False } else w

renderScene :: View -> World -> Picture
renderScene vw w
  | not (wShowVox w) =
      let room = wRoom w
          order = depthSort (\(_, _, d, _) -> negate d) [ (x, y, d, rmLabs room U.! i) | (i, p) <- zip [0 ..] (V.toList (rmPts room)), Just (x, y, d) <- [viewPt vw p] ]
      in Pictures [ Color (col (labCol l)) (circleAt x y 3.5) | (x, y, _, l) <- order ]
  | otherwise =
      let v = wVox w
          eye = vAdd (vMul (mRow (vwRot vw) 2) (negate (vwDist vw))) (vwTg vw)   -- 視点の位置
          occ = S.fromList [ (vxI e, vxJ e, vxK e) | e <- wVoxels w ]
          comp ax (P3 a b c) = case ax of { 0 -> a; 1 -> b; _ -> c }
          addAx ax d (P3 a b c) = case ax of { 0 -> P3 (a + d) b c; 1 -> P3 a (b + d) c; _ -> P3 a b (c + d) }
          faces = concat
            [ [ Face [ (x, y) | Just (x, y, _) <- q ] ((d0 + d2) / 2) (let (r, g, b) = labCol (vxLab e) in (r * sh, g * sh, b * sh))
              | ax <- [0 .. 2 :: Int]                -- 見えている側の 3 面だけ
              , let sg = if comp ax eye > comp ax cen then 1 else 0
              , let nbr = case ax of { 0 -> (vxI e + (if sg == 1 then 1 else -1), vxJ e, vxK e); 1 -> (vxI e, vxJ e + (if sg == 1 then 1 else -1), vxK e); _ -> (vxI e, vxJ e, vxK e + (if sg == 1 then 1 else -1)) }
              , not (S.member nbr occ)              -- となりのボクセルにかくれる面は描かない
              , let quadPts = [ addAx ((ax + 2) `mod` 3) (b * v) (addAx ((ax + 1) `mod` 3) (a * v) (addAx ax (sg * v) lo)) | (a, b) <- [(0, 0), (1, 0), (1, 1), (0, 1)] ]
              , let q = map (viewPt vw) quadPts
              , all (maybe False (const True)) q
              , let dOf mq = maybe 0 (\(_, _, d) -> d) mq
              , let d0 = dOf (at' q 0 Nothing)
              , let d2 = dOf (at' q 2 Nothing)
              , let sh = if ax == 1 then 1 else if ax == 0 then 0.78 else 0.62 ]
            | e <- wVoxels w
            , let lo = P3 (i2d (vxI e) * v) (y0 + i2d (vxJ e) * v) (i2d (vxK e) * v)
            , let cen = vAdd lo (P3 (v / 2) (v / 2) (v / 2)) ]
          sorted = depthSort (\(Face _ z _) -> negate z) faces
          edges = length faces < 3500           -- 面がとても多いとき（ボクセル 10 cm）は、描く数を減らすためにふちの線を省く
      in Pictures [ if edges then Pictures [Color (col c) (Polygon q), Color (rgba255 0 0 0 90) (Line (q ++ take 1 q))] else Color (col c) (Polygon q)
                  | Face q _ c <- sorted ]

draw :: Env -> World -> Picture
draw env w = view env
  [ wScene w
  , hudTitle env "Semantic 3D map: label points -> vote in voxels -> what is where"
      ("Left/Right voxel " ++ show (jsRound (wVox w * 100)) ++ " cm   P " ++ (if wShowVox w then "voxels" else "points") ++ "   R rearrange objects   drag to rotate   Space auto spin " ++ (if wSpin w then "ON" else "OFF"))
  -- ---- 右：一覧
  , Pictures [ Pictures [ Color (col (labCol k)) (rectTL rx (ry + i2f k * 24 - 11) 16 14), note (nm ++ "   voxels " ++ show (at' cnt k 0)) (rx + 24) (ry + i2f k * 24) ink 14 ]
             | (k, nm) <- zip [0 ..] labelNames ]
  , note "Objects (connected 'object' voxels)" rx (ry + 116) ink 15
  , Pictures [ Pictures [ note (show (k + 1) ++ ". x = " ++ fmtN (mx / n) 2 ++ "  z = " ++ fmtN (mz / n) 2) rx (ry + 142 + i2f k * 40) mag 14
                        , note ("   height " ++ fmtN bot 2 ++ "-" ++ fmtN top 2 ++ " m" ++ (if bot > 0.5 then " (on the table)" else "")) rx (ry + 160 + i2f k * 40) mag 14 ]
             | (k, c) <- zip [0 :: Int ..] (take 8 (wComps w))
             , let n = i2d (length c)
             , let mx = sumOf [ (i2d (vxI e) + 0.5) * wVox w | e <- c ]
             , let mz = sumOf [ (i2d (vxK e) + 0.5) * wVox w | e <- c ]
             , let top = foldl' max 0 [ y0 + i2d (vxJ e + 1) * wVox w | e <- c ]
             , let bot = max 0 (minOr 0 [ y0 + i2d (vxJ e) * wVox w | e <- c ]) ]
  , note (show (V.length (rmPts (wRoom w))) ++ " points -> " ++ show (length (wVoxels w)) ++ " voxels") rx ty dimc 14
  , note "Bigger voxels make a lighter map, but" rx (ty + 24) dimc 14
  , note "small objects melt into floor and table" rx (ty + 44) dimc 14
  , note "Real maps get labels from a trained classifier" rx (ty + 74) dimc 14
  , case wPending w of
      Just pd -> note ("Building a new room: normals " ++ show (pdNext pd) ++ " / " ++ show (V.length (pdPts pd))) 30 (envH env - 20) amb 14
      Nothing -> Blank
  , drawSelfTest env (wTest w) ]
  where
    rx = envW env * 0.7
    ry = 120
    cnt = foldl' (\c e -> modifyAt (vxLab e) (+ 1) c) [0, 0, 0, 0 :: Int] (wVoxels w)
    ty = ry + 160 + i2f (min 8 (length (wComps w))) * 40 + 20

-- ---- 操作
event :: Env -> Event -> World -> IO World
event env ev w = pure $ refresh env $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> let (mx, my) = toP5 env pos in w { wDrag = Just (mx, my, wYaw w, wPitch w) }
  EventMotion pos -> case wDrag w of
    Just (x0, yy0, yw0, pt0) -> let (mx, my) = toP5 env pos
                                in w { wYaw = yw0 + realToFrac (mx - x0) * 0.008, wPitch = clampv (pt0 + realToFrac (my - yy0) * 0.006) 0.05 1.45, wDirty = True }
    Nothing -> w
  EventKey (MouseButton LeftButton) Up _ _ -> w { wDrag = Nothing }
  EventKey (SpecialKey KeyRight) Down _ _ -> revox w { wVox = min 0.4 (i2d (jsRound ((wVox w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> revox w { wVox = max 0.1 (i2d (jsRound ((wVox w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wSpin = not (wSpin w) }
  EventKey (Char c) Down _ _
    | c `elem` "pP" -> w { wShowVox = not (wShowVox w), wDirty = True }
    | c `elem` "rR" -> startRoom w { wSeed = wSeed w + 1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. ボクセルを 40 cm にすると、台の上の物は一覧に残る？
-- 2. P で点にもどして、ラベルをまちがえている点をさがそう（物と床のさかい目など）
-- 3. 壁の規則の「1.2 m」を 0.5 m にすると、何が壁になってしまう？
-- 4. 一覧に「台の上」と出る物だけをロボットの目標にするには？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの点もちょうど 1 つのボクセルに入る（数の合計 = 点の数 " ++ show np ++ "）", sum (map vxN vox) == np)
  , ("点はキーの立方体（はば v）の中にある", inside)
  , ("点のラベルの当たり：床 " ++ show (jsRound (acc 0 * 100)) ++ "%、壁 " ++ show (jsRound (acc 1 * 100)) ++ "%、台の面 " ++ show (jsRound (acc 2 * 100)) ++ "%（どれも > 85%）", all (\l -> acc l > 0.85) [0, 1, 2])
  , ("多数決：1 つのボクセルに 物 2 点・床 1 点 → 物", case one of { [e] -> vxLab e == 3 && at' (vxCnt e) 3 0 == 2; _ -> False })
  , ("物のつながり：台の上に置いた 2 つの物が「台の上」の物として見つかる（" ++ show onTop ++ " 個）", onTop >= 2)
  , ("平らな床の法線はどれも (0, 1, 0)（1e-9）", V.all (\n -> abs (py3 n - 1) < 1e-9) fn) ]
  where
    r = room2
    np = V.length (rmPts r)
    labs = rmLabs r
    vox = voxelize (rmPts r) labs 0.15
    inside = V.all (\p -> let ix = floorI (px3 p / 0.15); iy = floorI ((py3 p - y0) / 0.15); iz = floorI (pz3 p / 0.15)
                          in px3 p >= i2d ix * 0.15 && px3 p < i2d (ix + 1) * 0.15 && py3 p >= y0 + i2d iy * 0.15 && py3 p < y0 + i2d (iy + 1) * 0.15
                             && pz3 p >= i2d iz * 0.15 && pz3 p < i2d (iz + 1) * 0.15) (rmPts r)
    acc l = let pairs = [ lb | (s, lb) <- zip (U.toList (rmSrc r)) (U.toList labs), s == l ]
            in i2d (length (filter (== l) pairs)) / max 1 (i2d (length pairs))
    one = voxelize (V.fromList [P3 0.01 0.01 0.01, P3 0.02 0.03 0.04, P3 0.05 0.02 0.01]) (U.fromList [3, 3, 0]) 0.15
    onTop = length (filter (\c -> y0 + i2d (minOr 0 (map vxJ c)) * 0.15 > 0.5) (objectComponents 0.15 vox))
    flat = V.fromList (withSeed 720 (replicateR 200 (do { x <- rndIn (-1) 1; z <- rndIn (-1) 1; pure (P3 x 0 z) })))
    fn = estimateNormals flat (buildHash flat 0.12) 12 (P3 0 2 0)

-- ==================================================
-- ここから下は「空間知覚の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（点群の夜：黒い夜空に、LiDAR の緑と深さのマゼンタ）
type RGB = (Float, Float, Float)

bgc, ink, lid, mag, sky, amb, vio, coral, dimc, panelc, linec, errc :: RGB
bgc = (10, 12, 17)                            -- 背景（ほぼ黒）
ink = (236, 240, 245)                         -- 文字（白）
lid = (70, 236, 140)                          -- LiDAR の緑
mag = (226, 72, 176)                          -- 深さのマゼンタ
sky = (90, 180, 245)
amb = (250, 196, 84)
vio = (160, 132, 245)
coral = (250, 120, 100)
dimc = (140, 148, 162)
panelc = (24, 28, 37)
linec = (58, 66, 82)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- ★ 深さの色：近い = マゼンタ → 紫 → 青 → 遠い = 緑（u = 0〜1）
depthStops :: [RGB]
depthStops = [(255, 80, 190), (170, 90, 245), (70, 150, 245), (50, 210, 190), (90, 240, 120)]

depthCol :: Double -> RGB
depthCol u0 =
  let n = length depthStops
      u = clampv u0 0 1 * i2d (n - 1)
      i = min (n - 2) (floorI u)
  in mixCol (at' depthStops i bgc) (at' depthStops (i + 1) bgc) (f2 (u - i2d i))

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

rndIn :: Double -> Double -> R Double         -- a〜b の小数
rndIn a b = do u <- rnd; pure (a + (b - a) * u)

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

-- ---- 3 次元のベクトルと回転（P3 = 点・ベクトル、M3 = 3×3 の行列で、行 3 本）
data P3 = P3 !Double !Double !Double deriving (Eq, Show)
data M3 = M3 !P3 !P3 !P3 deriving (Eq, Show)

px3, py3, pz3 :: P3 -> Double
px3 (P3 a _ _) = a
py3 (P3 _ b _) = b
pz3 (P3 _ _ c) = c

vAdd, vSub, vCross :: P3 -> P3 -> P3
vAdd (P3 a b c) (P3 d e f) = P3 (a + d) (b + e) (c + f)
vSub (P3 a b c) (P3 d e f) = P3 (a - d) (b - e) (c - f)
vCross (P3 a0 a1 a2) (P3 b0 b1 b2) = P3 (a1 * b2 - a2 * b1) (a2 * b0 - a0 * b2) (a0 * b1 - a1 * b0)

vMul :: P3 -> Double -> P3
vMul (P3 a b c) s = P3 (a * s) (b * s) (c * s)

vDot :: P3 -> P3 -> Double
vDot (P3 a b c) (P3 d e f) = a * d + b * e + c * f

vLen :: P3 -> Double
vLen (P3 a b c) = hypotJs [a, b, c]

vUnit :: P3 -> P3                             -- 長さ 1 に（長さ 0 ならそのまま）
vUnit p@(P3 a b c) = let l0 = vLen p
                         l = if l0 == 0 || isNaN l0 then 1 else l0
                     in P3 (a / l) (b / l) (c / l)

p3List :: P3 -> [Double]
p3List (P3 a b c) = [a, b, c]

-- 行列の i 行 j 列
mAt :: M3 -> Int -> Int -> Double
mAt (M3 r0 r1 r2) i j = let r = case i of { 0 -> r0; 1 -> r1; _ -> r2 } in case j of { 0 -> px3 r; 1 -> py3 r; _ -> pz3 r }

mFromF :: (Int -> Int -> Double) -> M3
mFromF f = M3 (P3 (f 0 0) (f 0 1) (f 0 2)) (P3 (f 1 0) (f 1 1) (f 1 2)) (P3 (f 2 0) (f 2 1) (f 2 2))

mMul :: M3 -> M3 -> M3
mMul a b = mFromF (\i j -> mAt a i 0 * mAt b 0 j + mAt a i 1 * mAt b 1 j + mAt a i 2 * mAt b 2 j)

mVec :: M3 -> P3 -> P3
mVec (M3 r0 r1 r2) v = P3 (vDot r0 v) (vDot r1 v) (vDot r2 v)

mTr :: M3 -> M3
mTr a = mFromF (\i j -> mAt a j i)

mRow :: M3 -> Int -> P3
mRow (M3 r0 r1 r2) i = case i of { 0 -> r0; 1 -> r1; _ -> r2 }

mDet :: M3 -> Double
mDet a = let e = mAt a
         in e 0 0 * (e 1 1 * e 2 2 - e 1 2 * e 2 1) - e 0 1 * (e 1 0 * e 2 2 - e 1 2 * e 2 0) + e 0 2 * (e 1 0 * e 2 1 - e 1 1 * e 2 0)

rotXm, rotYm, rotZm :: Double -> M3
rotXm a = let c = cos a; s = sin a in M3 (P3 1 0 0) (P3 0 c (-s)) (P3 0 s c)
rotYm a = let c = cos a; s = sin a in M3 (P3 c 0 s) (P3 0 1 0) (P3 (-s) 0 c)
rotZm a = let c = cos a; s = sin a in M3 (P3 c (-s) 0) (P3 s c 0) (P3 0 0 1)

eye3 :: M3
eye3 = M3 (P3 1 0 0) (P3 0 1 0) (P3 0 0 1)

orthoErr :: M3 -> Double                      -- RᵀR と単位行列のずれ（回転なら 0）
orthoErr a = let p = mMul (mTr a) a
             in foldl' maxN 0 [ abs (mAt p i j - (if i == j then 1 else 0)) | i <- [0 .. 2], j <- [0 .. 2] ]

-- ---- 見るための視点（ライブラリの V3・project を使う透視投影）。世界は y が上。yaw = 左右に回す、pitch = 見下ろす角度
-- 画面の点 = (cx, cy) + f · (x, y) / 奥行き。project d は「奥行き d − z」で割るので、z = 距離 − 奥行き を渡す
data View = View { vwRot :: !M3, vwDist, vwF, vwCx, vwCy :: !Double, vwTg :: !P3 }

makeView :: Double -> Double -> Double -> Double -> Double -> Double -> P3 -> View
makeView yaw pitch dist f cx cy tg = View (mMul (rotXm (negate pitch)) (rotYm yaw)) dist f cx cy tg

-- 視点のカメラ座標（x 右、y 下、z = 奥行き）
viewCam :: View -> P3 -> P3
viewCam vw p = let P3 a b c = mVec (vwRot vw) (vSub p (vwTg vw)) in P3 a (negate b) (c + vwDist vw)

-- カメラ座標 → 画面の (x, y)（ライブラリの project で割る）
viewScreen :: View -> P3 -> (Float, Float)
viewScreen vw (P3 a b depth) =
  let d = f2 (vwDist vw)
      (sx, sy) = project d (V3 (f2 a) (f2 b) (d - f2 depth))
      k = f2 (vwF vw / vwDist vw)
  in (f2 (vwCx vw) + k * sx, f2 (vwCy vw) + k * sy)

-- 視点から nearZ より近いものは描かない（project は奥行き 1 未満を 1 として割るので、そこで切る）
nearZ :: Double
nearZ = 1

-- 画面の (x, y, 奥行き)。視点の後ろ（近すぎる）なら Nothing。奥から描くには depthSort (negate 奥行き)
viewPt :: View -> P3 -> Maybe (Float, Float, Float)
viewPt vw p = let c = viewCam vw p
                  (x, y) = viewScreen vw c
              in if pz3 c < nearZ then Nothing else Just (x, y, f2 (pz3 c))

-- 線分（太さ w）。視点の手前で切る
viewLine :: View -> Float -> P3 -> P3 -> Picture
viewLine vw w a b =
  let ca = viewCam vw a
      cb = viewCam vw b
      nz = nearZ
      cut p q = let u = (nz - pz3 p) / (pz3 q - pz3 p) in P3 (px3 p + (px3 q - px3 p) * u) (py3 p + (py3 q - py3 p) * u) nz
  in if pz3 ca < nz && pz3 cb < nz then Blank
     else let ca' = if pz3 ca < nz then cut ca cb else ca
              cb' = if pz3 cb < nz then cut cb ca else cb
          in lineW w (viewScreen vw ca') (viewScreen vw cb')

-- ---- 小さな線形代数（連立方程式、対称行列の固有値（ヤコビ法）、2×2 の特異値分解、2 次元のカブシュ法）
-- A x = b をガウスの消去法（部分ピボット）で。解けなければ Nothing
solveLin :: [[Double]] -> [Double] -> Maybe [Double]
solveLin a b = runST $ do
  let n = length b
      w = n + 1
  m <- U.thaw (U.fromList (concat [ take n (r ++ repeat 0) ++ [bi] | (r, bi) <- zip a b ]))
  let rd r k = UM.read m (r * w + k)
      elim c
        | c >= n = pure True
        | otherwise = do
            let pick p r = if r >= n then pure p else do
                  vr <- rd r c
                  vp <- rd p c
                  pick (if abs vr > abs vp then r else p) (r + 1)
            p <- pick c (c + 1)
            vp <- rd p c
            if abs vp < 1e-14 || isNaN vp then pure False else do
              forM_ [0 .. n] $ \k -> do { x <- rd c k; y <- rd p k; UM.write m (c * w + k) y; UM.write m (p * w + k) x }
              forM_ [c + 1 .. n - 1] $ \r -> do
                mrc <- rd r c
                mcc <- rd c c
                let f = mrc / mcc
                when (f /= 0) $ forM_ [c .. n] $ \k -> do { mck <- rd c k; mrk <- rd r k; UM.write m (r * w + k) (mrk - f * mck) }
              elim (c + 1)
  ok <- elim 0
  if not ok then pure Nothing else do
    x <- UM.replicate n 0
    forM_ [n - 1, n - 2 .. 0] $ \r -> do
      s0 <- rd r n
      let go !s k = if k >= n then pure s else do { mrk <- rd r k; xk <- UM.read x k; go (s - mrk * xk) (k + 1) }
      s <- go s0 (r + 1)
      mrr <- rd r r
      UM.write x r (s / mrr)
    Just . U.toList <$> U.freeze x

-- 対称行列 → (固有値 大きい順, 固有ベクトル vecs !! k = k 番目)
jacobiEig :: [[Double]] -> ([Double], [[Double]])
jacobiEig s = runST $ do
  let n = length s
  a <- U.thaw (U.fromList (concat s))
  v <- U.thaw (U.fromList [ if i == j then 1 else 0 | i <- [0 .. n - 1], j <- [0 .. n - 1] ])
  let ix i j = i * n + j
      rot mat i j = UM.read mat (ix i j)
      sweep k = when (k < (60 :: Int)) $ do
        off <- foldl' (\acc (i, j) -> do { o <- acc; x <- rot a i j; pure (o + x * x) }) (pure 0) [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
        if off < 1e-30 then pure () else do
          forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] $ \(p, q) -> do
            apq <- rot a p q
            if abs apq < 1e-300 then pure () else do
              app <- rot a p p
              aqq <- rot a q q
              let th = (aqq - app) / (2 * apq)
                  sg = if th == 0 || isNaN th then 1 else signum th
                  tt = sg / (abs th + sqrt (th * th + 1))
                  c = 1 / sqrt (tt * tt + 1)
                  sn = tt * c
              forM_ [0 .. n - 1] $ \kk -> do { akp <- rot a kk p; akq <- rot a kk q; UM.write a (ix kk p) (c * akp - sn * akq); UM.write a (ix kk q) (sn * akp + c * akq) }
              forM_ [0 .. n - 1] $ \kk -> do { apk <- rot a p kk; aqk <- rot a q kk; UM.write a (ix p kk) (c * apk - sn * aqk); UM.write a (ix q kk) (sn * apk + c * aqk) }
              forM_ [0 .. n - 1] $ \kk -> do { vkp <- rot v kk p; vkq <- rot v kk q; UM.write v (ix kk p) (c * vkp - sn * vkq); UM.write v (ix kk q) (sn * vkp + c * vkq) }
          sweep (k + 1)
  sweep 0
  af <- U.freeze a
  vf <- U.freeze v
  let dg i = af U.! ix i i
      idx = sortBy (\i j -> compare (dg j) (dg i)) [0 .. n - 1]
  pure (map dg idx, [ [ vf U.! ix r i | r <- [0 .. n - 1] ] | i <- idx ])

-- 点の集まりの共分散 → いちばん小さい固有値の向き = 法線（PCA）。(法線, 平均, 固有値 大きい順)
pcaNormal :: [P3] -> (P3, P3, [Double])
pcaNormal pts =
  let m = vMul (foldl' vAdd (P3 0 0 0) pts) (1 / max 1 (i2d (length pts)))
      cov = foldl' (\c p -> let d = p3List (vSub p m) in zipWith (\row di -> zipWith (\cij dj -> cij + di * dj) row d) c d) (replicate 3 [0, 0, 0]) pts
      (vals, vecs) = jacobiEig cov
      nv = case at' vecs 2 [] of { [a, b, c] -> P3 a b c; _ -> P3 0 1 0 }
  in (nv, m, vals)

-- 2×2 行列 [[a, b], [c, d]] = U Σ Vᵀ（U・V は回転か鏡映、σ1 ≥ σ2 ≥ 0）。行列は (m00, m01, m10, m11)
type M2 = (Double, Double, Double, Double)

svd2 :: Double -> Double -> Double -> Double -> (M2, (Double, Double), M2)
svd2 a b c d =
  let e = (a + d) / 2
      f = (a - d) / 2
      g = (c + b) / 2
      h = (c - b) / 2
      q = hypot e h
      r = hypot f g
      a1 = atan2 g f
      a2 = atan2 h e
      th = (a2 - a1) / 2
      ph = (a2 + a1) / 2
      s2 = q - r
      u = (cos ph, negate (sin ph), sin ph, cos ph)
      v@(v00, v01, v10, v11) = (cos th, sin th, negate (sin th), cos th)   -- M = Rot(φ) Σ Rot(θ) → V = Rot(θ)ᵀ
  in if s2 < 0 then (u, (q + r, negate s2), (v00, negate v01, v10, negate v11))   -- 鏡映を V に入れて σ2 を正に
     else (u, (q + r, s2), v)

-- ★ カブシュ法（2 次元）：対応する点の組 P !! i → Q !! i を重ねる回転 R と平行移動 t（二乗誤差が最小、閉じた式）
-- 戻り値 (R, t, 角度)
kabsch2 :: [(Double, Double)] -> [(Double, Double)] -> (M2, (Double, Double), Double)
kabsch2 ps qs =
  let n = i2d (length ps)
      (pcx, pcy, qcx, qcy) = foldl' (\(a, b, c, d) ((x, y), (u, v)) -> (a + x / n, b + y / n, c + u / n, d + v / n)) (0, 0, 0, 0) (zip ps qs)
      (h0, h1, h2, h3) = foldl' (\(a, b, c, d) ((x, y), (u, v)) ->      -- H = Σ (p − p の平均)(q − q の平均)ᵀ
                                   let px = x - pcx; py = y - pcy; qx = u - qcx; qy = v - qcy
                                   in (a + px * qx, b + px * qy, c + py * qx, d + py * qy)) (0, 0, 0, 0) (zip ps qs)
      ((u00, u01, u10, u11), _, (v00, v01, v10, v11)) = svd2 h0 h1 h2 h3
      dU = u00 * u11 - u01 * u10
      dV = v00 * v11 - v01 * v10
      s = if dU * dV < 0 then -1 else 1                -- 鏡映にならないように
      rm i j = let vi0 = if i == 0 then v00 else v10   -- R = V diag(1, s) Uᵀ
                   vi1 = if i == 0 then v01 else v11
                   uj0 = if j == 0 then u00 else u10
                   uj1 = if j == 0 then u01 else u11
               in vi0 * uj0 + s * vi1 * uj1
      r@(r00, r01, r10, r11) = (rm 0 0, rm 0 1, rm 1 0, rm 1 1)
      t = (qcx - (r00 * pcx + r01 * pcy), qcy - (r10 * pcx + r11 * pcy))
  in (r, t, atan2 r10 r00)

wrapAng :: Double -> Double                   -- −π〜π に
wrapAng a0 = let a = jsMod (a0 + pi) (2 * pi)
                 a' = if a < 0 then a + 2 * pi else a
             in a' - pi

-- ---- 近くの点をさがす道具（升目に分けたハッシュ）と、PCA による法線
data Hash = Hash { hsMap :: M.Map (Int, Int, Int) [Int], hsCell :: !Double }

cellOf :: Double -> P3 -> (Int, Int, Int)
cellOf c (P3 x y z) = (floorI (x / c), floorI (y / c), floorI (z / c))

buildHash :: V.Vector P3 -> Double -> Hash
buildHash pts cell = Hash (M.map reverse (V.ifoldl' (\h i p -> M.insertWith (++) (cellOf cell p) [i] h) M.empty pts)) cell

-- 半径 rad のまわりの升目に入っている点の番号（候補）
nearby :: Hash -> P3 -> Double -> [Int]
nearby hs p rad =
  let c = hsCell hs
      n = ceilI (rad / c)
      (ix, iy, iz) = cellOf c p
  in concat [ M.findWithDefault [] (ix + a, iy + b, iz + d) (hsMap hs) | a <- [-n .. n], b <- [-n .. n], d <- [-n .. n] ]

-- ★ 法線：近くの kn 個の点の PCA → いちばん小さい固有値の向き。センサのいる側（eye）を向くように向きをそろえる
estimateNormals :: V.Vector P3 -> Hash -> Int -> P3 -> V.Vector P3
estimateNormals pts hs kn eye = V.map one pts
  where
    one p =
      let cand = map snd (take kn (sortBy (\x y -> compare (fst x) (fst y)) [ (vLen (vSub (pts V.! i) p), i) | i <- nearby hs p (hsCell hs) ]))
          (nv, _, _) = pcaNormal (map (pts V.!) cand)
      in if length cand < 3 then P3 0 1 0 else if vDot nv (vSub eye p) < 0 then vMul nv (-1) else nv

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col lid else col errc)
