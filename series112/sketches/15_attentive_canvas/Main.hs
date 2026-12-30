-- ============================================
-- 15 ふるまいで描く ─ カーソルの速さ・ためらい・ねらいの跡を、絵の具にする。ブロックのまとめの自由制作。
-- 速く動く = 細い水色の線　ゆっくり = 太い墨　立ち止まる = 朱の輪が広がる　ねらいに着く = 花火の線
-- はじめは合成の利用者が、なめらかな動き（躍度最小）と小さな直しで、花の形の点を順に指す。マウスを動かすと、あなたの動きで描く。
-- 動きは 1/120 秒ごとの点に直してから使うので、画面のコマの速さによらない。
-- 記録はこの画面の中だけで使い、保存も送信もしない。手の動きから、気持ちや性格を読みとることもしない。
-- マウス 描く　← → 対称の数　↑↓ 絵の具の量　Z 色　C 消す　N 別の利用者　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM, forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

tick', slowV, stillT :: Double
tick' = 1 / 120                               -- 動きを区切る時間 [秒]
slowV = 90                                    -- ★ この速さ [点/秒] より遅いと「ためらい」
stillT = 0.16                                 -- ★ この時間 [秒] 続くと輪が出る

inks :: [(RGB, RGB, RGB)]                     -- ★ [速い, ゆっくり, ためらい]
inks = [((34, 116, 146), (46, 51, 59), (217, 72, 41)), ((198, 150, 58), (96, 60, 110), (217, 72, 41)), ((120, 190, 205), (30, 118, 88), (198, 150, 58))]

wideOf :: Double -> Double                    -- 速さ → 線の太さ（速いほど細い。模型）
wideOf v = 0.5 + 5.5 / (1 + (v / 300) ** 1.3)

-- ---- 合成の利用者：点から点へ、1 回目は少しずれて着き、小さく直す。ときどき、手前でためらう
data Seg = Seg { t0S, t1S, x0S, y0S, x1S, y1S, bendS :: !Double, hitS :: !Bool }

data Kind = Move | Rest | Fix deriving Eq

data Hand = Hand { segs :: !(V.Vector Seg), endT :: !Double }

data At = At !Double !Double !Double          -- いまの x, y, t

handNew :: Int -> Int -> Hand
handNew sd n = withSeed (1215 + sd * 37) (do
  r0 <- fmap (\u -> 0.5 + 0.35 * u) rnd
  k <- fmap (+ 2) (rndInt 4)
  let loop i s@(At x y t) acc
        | i >= n = pure (Hand (V.fromList (concat (reverse acc))) t)
        | otherwise = do
            let { a = i2d i * 2.399963; r = (0.25 + 0.85 * (i2d (i `mod` 24) / 24)) * (1 - 0.35 * r0 * cos (i2d k * a) ^ (2 :: Int)); tx = r * cos a; ty = r * sin a; d = hypot (tx - x) (ty - y); miss = 0.08 * d }
            w <- fmap (\u -> 0.05 + 0.05 * u) rnd
            h <- rnd
            let tm = 0.12 + 0.17 * logBase 2 (d / w + 1)
            (s1, g1) <- if h < 0.3 then do
                u <- fmap (\q -> 0.55 + 0.25 * q) rnd
                (sa, ga) <- go s (x + (tx - x) * u) (y + (ty - y) * u) (tm * 0.8) Move
                p <- fmap (\q -> 0.3 + 0.5 * q) rnd
                let At xa ya _ = sa
                (sb, gb) <- go sa xa ya p Rest
                pure (sb, [ga, gb])
              else pure (s, [])
            e1 <- randn
            e2 <- randn
            (s2, g2) <- go s1 (tx + miss * e1) (ty + miss * e2) tm Move
            (s3, g3) <- go s2 tx ty 0.18 Fix
            (s4, g4) <- go s3 tx ty 0.06 Rest
            loop (i + 1) s4 ((g1 ++ [g2, g3 { hitS = True }, g4]) : acc)
  loop 0 (At 0 0 0) [])
  where
    go (At x y t) tx ty d kind = do
      !b <- if kind == Move then do { q <- rnd; m <- rnd; pure (0.32 * (if q < 0.8 then 1 else -1) * m) } else pure 0
      let !t' = t + d
      pure (At tx ty t', Seg t t' x y tx ty b False)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

handAt :: Hand -> Double -> (Double, Double, Int)     -- 時刻 t の場所と、何番目の動きか（二分探索）
handAt h t' = case segs h V.!? a of
  Nothing -> (0, 0, 0)
  Just s -> let { u = minJerk ((t - t0S s) / (t1S s - t0S s)); q = bendS s * 4 * u * (1 - u); dx = x1S s - x0S s; dy = y1S s - y0S s } in (x0S s + dx * u - dy * q, y0S s + dy * u + dx * q, a)
  where
    t = clampv t' 0 (endT h)
    a = find 0 (V.length (segs h) - 1)
    find lo hi | lo < hi = let m = (lo + hi) `div` 2 in if t1S (segs h V.! m) < t then find (m + 1) hi else find lo m
               | otherwise = lo

-- ---- 動きを、速さ・ためらい・長さに直す（1 点ずつ受けとる）
data Feel = Feel { hasF :: !Bool, xF, yF, vF, stillF, lenF :: !Double, restsF :: !Int }

feel0 :: Feel
feel0 = Feel False 0 0 0 0 0 0

feelStep :: Feel -> Double -> Double -> (Feel, Bool)  -- → (新しい記録, いま、ためらいが始まったか)
feelStep f x y
  | not (hasF f) = (f { hasF = True, xF = x, yF = y }, False)
  | otherwise = (f { xF = x, yF = y, vF = v, stillF = s, lenF = lenF f + d, restsF = restsF f + (if rest then 1 else 0) }, rest)
  where
    d = hypot (x - xF f) (y - yF f)
    v = vF f + (1 - exp (-tick' / 0.03)) * (d / tick' - vF f)
    s = if v < slowV then stillF f + tick' else 0
    rest = stillF f < stillT && s >= stillT

-- ---- 絵の具をためる紙：画面と同じ大きさ。160×160 点のタイルに分け、描いたタイルだけを画像に作り直す
tileN :: Int
tileN = 160

data Sheet = Sheet { colsS, rowsS :: !Int, paint :: !(M.IOVector Float), tiles :: !(IM.IntMap (BitmapData, B.ByteString)) }   -- paint = 1 点に赤緑青と濃さの 4 つ（色は濃さをかけた値）

newSheet :: Int -> Int -> IO Sheet
newSheet c r = do { p <- M.replicate (c * r * tileN * tileN * 4) 0; pure (Sheet c r p IM.empty) }

cover :: Double -> Double -> Double -> Double -- 幅 1 の点が、lo〜hi の帯にかかる割合
cover lo hi t = max 0 (min (t + 0.5) hi - max (t - 0.5) lo)

-- 四角い範囲の点に、かかる割合 f をかけて色をのせる。描いたタイルの番号を足して返す
dab :: Sheet -> RGB -> Double -> (Double, Double, Double, Double) -> (Double -> Double -> Double) -> IM.IntMap () -> IO (IM.IntMap ())
dab sh (cr, cg, cb) alpha (xa, ya, xb, yb) f dirty
  | x1 < x0 || y1 < y0 = pure dirty
  | otherwise = do
      forM_ [y0 .. y1] $ \j -> forM_ [x0 .. x1] $ \i -> do
        let a = realToFrac (clampv (f (i2d i + 0.5) (i2d j + 0.5)) 0 1 * alpha / 255) :: Float
        when (a > 0) $ do
          let { (tx, px) = i `quotRem` tileN; (ty, py) = j `quotRem` tileN; o = (((ty * colsS sh + tx) * tileN + py) * tileN + px) * 4; put q c = M.read (paint sh) (o + q) >>= \old -> M.write (paint sh) (o + q) (c * a + old * (1 - a)) }
          put 0 cr >> put 1 cg >> put 2 cb >> put 3 1
      pure (foldl' (\m k -> IM.insert k () m) dirty [ ty * colsS sh + tx | ty <- [y0 `div` tileN .. y1 `div` tileN], tx <- [x0 `div` tileN .. x1 `div` tileN] ])
  where
    (x0, x1) = (max 0 (floorI xa), min (colsS sh * tileN - 1) (floorI xb))
    (y0, y1) = (max 0 (floorI ya), min (rowsS sh * tileN - 1) (floorI yb))

stroke :: Sheet -> RGB -> Double -> Double -> Bool -> (Double, Double) -> (Double, Double) -> IM.IntMap () -> IO (IM.IntMap ())
stroke sh c alpha wt rounded (ax, ay) (bx, by) = dab sh c alpha (min ax bx - h - 1, min ay by - h - 1, max ax bx + h + 1, max ay by + h + 1) f
  where
    h = wt / 2
    d = max 1e-9 (hypot (bx - ax) (by - ay))
    (ux, uy) = ((bx - ax) / d, (by - ay) / d)
    f x y = let { s = (x - ax) * ux + (y - ay) * uy; q = (y - ay) * ux - (x - ax) * uy } in
      if rounded then cover (-h) h (let e = s - clampv s 0 d in if e == 0 then q else hypot e q) else cover (-h) h q * cover 0 d s

ringOn :: Sheet -> RGB -> Double -> Double -> Double -> (Double, Double) -> IM.IntMap () -> IO (IM.IntMap ())
ringOn sh c alpha wt diam (x, y) = dab sh c alpha (x - r - 2, y - r - 2, x + r + 2, y + r + 2) (\u v -> cover (r - wt / 2) (r + wt / 2) (hypot (u - x) (v - y)))
  where r = diam / 2

bake :: Sheet -> IM.IntMap () -> IO Sheet     -- 描いたタイルを画像にする
bake sh dirty = do
  new <- forM (IM.keys dirty) $ \k -> do
    px <- U.freeze (M.slice (k * n) n (paint sh))
    let { !bs = BI.unsafeCreate n (\ptr -> forM_ [0, 4 .. n - 4] (\o -> do
            let { a = px `U.unsafeIndex` (o + 3); b8 v = fromIntegral (max 0 (min 255 (truncate (v + 0.5) :: Int))) :: Word8 }
            if a <= 0 then forM_ [0 .. 3] (\q -> pokeByteOff ptr (o + q) (0 :: Word8)) else do
              forM_ [0 .. 2] (\q -> pokeByteOff ptr (o + q) (b8 (px `U.unsafeIndex` (o + q) / a)))
              pokeByteOff ptr (o + 3) (b8 (a * 255))))
        ; !bd = bitmapDataOfByteString tileN tileN (BitmapFormat TopToBottom PxRGBA) bs False }
    pure (k, (bd, bs))
  pure sh { tiles = foldl' (\m (k, v) -> IM.insert k v m) (tiles sh) new }
  where n = tileN * tileN * 4

data World = World { sheet :: !(Maybe Sheet), fold, ink', seed, rests, hits :: !Int, rich, clock, left, len :: !Double, feel :: !Feel, hand :: Hand, lastM :: !(Maybe (Double, Double)), logV :: ![Double], wipe, auto :: !Bool }

start15 :: World
start15 = clear (World Nothing 6 0 1 0 0 1 0 0 0 feel0 (Hand V.empty 0) Nothing [] True True)

clear :: World -> World                       -- 紙を新しくして、合成の利用者も、はじめから
clear w = w { wipe = True, feel = feel0, hand = handNew (seed w) 260, clock = 0, left = 0, lastM = Nothing, logV = [], rests = 0, hits = 0, len = 0 }

main :: IO ()
main = runSketch (sketch "112-15 Drawing with behaviour" start15)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \env dt w -> step env (frameDt dt) w
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "attentive_canvas" env (scene env w) >> pure w
      k -> pure (onKey k w) }

middle :: Env -> (Double, Double, Double)     -- 円の中心と半径
middle env = (f2d (envW env) * 0.5, f2d (envH env) * 0.54, min (f2d (envW env) * 0.62) (f2d (envH env)) * 0.405)

step :: Env -> Double -> World -> IO World
step env dt w0 = do
  let { (c, r) = (max 1 (ceiling (envW env / i2f tileN)), max 1 (ceiling (envH env / i2f tileN))); fits = maybe False (\s -> colsS s == c && rowsS s == r) (sheet w0) }
  sh <- case sheet w0 of
    Just s | fits -> if wipe w0 then M.set (paint s) 0 >> pure s { tiles = IM.empty } else pure s
    _ -> newSheet c r
  let { w1 = (if fits then w0 else clear w0) { sheet = Just sh, wipe = False }; m = let (a, b) = mouseXY env (envMouse env) in (f2d a, f2d b)
      ; moved = maybe False (/= m) (lastM w1) && snd m > 80
      ; w2 = if moved && auto w1 then w1 { auto = False, feel = feel0 } else w1
      ; from = fromMaybe m (lastM w2); all' = left w2 + dt; n = min 14 (floorI (all' / tick')); rest = all' - i2d n * tick' }
  (w3, dirty) <- marks sh n n from m w2 { left = if rest > 0.1 then 0 else rest } IM.empty
  sh' <- if IM.null dirty then pure sh else bake sh dirty
  let w4 = w3 { sheet = Just sh', lastM = if n > 0 then Just m else lastM w3 }
  pure (if auto w4 && clock w4 > 75 then let s = seed w4 + 1 in clear w4 { seed = s, fold = at' [6, 1, 8, 4] (s `mod` 4) 6, ink' = s `mod` 3 } else w4)
  where
    (cx, cy, r0) = middle env
    marks _ _ 0 _ _ w d = pure (w, d)
    marks sh n k from@(fx, fy) m@(mx, my) w d = do
      let { t1 = clock w + tick' * 1.5; (_, _, a0) = handAt (hand w) (clock w); (ax, ay, a1) = handAt (hand w) t1; i = i2d (n - k + 1) / i2d n
          ; (x, y, hit, w') | auto w = (cx + ax * r0, cy + ay * r0, a1 /= a0 && maybe False hitS (segs (hand w) V.!? a0), w { clock = t1 })
                            | otherwise = (fx + (mx - fx) * i, fy + (my - fy) * i, False, w) }
      (w2, d2) <- mark sh (cx, cy) x y hit w' d
      marks sh n (k - 1 :: Int) from m w2 d2

mark :: Sheet -> (Double, Double) -> Double -> Double -> Bool -> World -> IM.IntMap () -> IO (World, IM.IntMap ())     -- 1 点ぶんの絵の具をのせる
mark sh (cx, cy) x y hit w dirty
  | not (hasF (feel w)) = pure (w', dirty)
  | otherwise = do
      d <- go (0 :: Int) dirty
      pure (w' { logV = take 240 (v : logV w) }, d)
  where
    (px, py) = (xF (feel w), yF (feel w))
    (f, rest) = feelStep (feel w) x y
    v = vF f
    !w' = w { feel = f, rests = rests w + (if rest then 1 else 0), hits = hits w + (if hit then 1 else 0), len = lenF f }
    (fast, slow, still) = at' inks (ink' w) (aoi, ink, shu)
    t = clampv (v / 1100) 0 1
    c = mixCol slow fast (sqrt t)
    soft = v < 250
    go k d0
      | k >= fold w = pure d0
      | otherwise = do
          let { a = i2d k * 2 * pi / i2d (fold w); (co, si) = (cos a, sin a); turn (p, q) = (cx + (p - cx) * co - (q - cy) * si, cy + (p - cx) * si + (q - cy) * co); b@(bx, by) = turn (x, y) }
          d1 <- if px /= x || py /= y then stroke sh c (70 + 60 * (1 - t)) (wideOf v * rich w) soft (turn (px, py)) b d0 else pure d0
          d2 <- if rest then foldlM' (\d j -> ringOn sh still (150 - 30 * j) 1.6 (9 * j * rich w + 4) b d) d1 [1, 2, 3, 4] else pure d1
          d3 <- if hit then foldlM' (\d j -> let { e = i2d j * pi / 6 + a; r2 = 9 + i2d (j `mod` 3) * 5 * rich w; q s = (bx + s * cos e, by + s * sin e) } in stroke sh still 170 1.3 soft (q 5) (q r2) d) d2 [0 .. 11 :: Int] else pure d2
          go (k + 1) d3
    foldlM' _ s [] = pure s
    foldlM' g s (q : qs) = g s q >>= \ !s' -> foldlM' g s' qs

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w), feel = feel0, lastM = Nothing }
  Ch 'r' -> start15 { sheet = sheet w }
  Ch 'z' -> w { ink' = (ink' w + 1) `mod` 3 }
  Ch 'c' -> clear w
  Ch 'n' -> clear w { seed = seed w + 1 }
  ArrL -> w { fold = max 1 (fold w - 1) }
  ArrR -> w { fold = min 12 (fold w + 1) }
  ArrU -> w { rich = min 3 (toFixed 1 (rich w + 0.2)) }
  ArrD -> w { rich = max 0.2 (toFixed 1 (rich w - 0.2)) }
  _ -> w

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env ]
  ++ [ Translate (i2f ((k `mod` colsS s) * tileN + tileN `div` 2)) (i2f ((k `div` colsS s) * tileN + tileN `div` 2)) (Scale 1 (-1) (Bitmap (rememberBitmap bd bs))) | Just s <- [sheet w], not (wipe w), (k, (bd, bs)) <- IM.toList (tiles s) ]
  ++ [ ringAt 90 1 (120, 190, 208) cx cy (r * 2.02) ]
  ++ [ seg 90 1 (120, 190, 208) (cx + r1 * cos a) (cy + r1 * sin a) (cx + r2 * cos a) (cy + r2 * sin a) | i <- [0 .. 71 :: Int], let { a = i2f i * pi / 36; r1 = r * 1.01; r2 = r1 + (if i `mod` 6 /= 0 then 6 else 13) } ]
  ++ [ ringAt 200 2 still (d2f (xF f)) (d2f (yF f)) (20 + 60 * d2f (min 1 (stillF f))) | hasF f, stillF f > 0.05 ]
  ++ [ cursorIcon (d2f (xF f)) (d2f (yF f)) 22 ink False | hasF f, auto w ]
  ++ [ hudTitle env "Drawing with behaviour" "mouse draw   LEFT RIGHT symmetry   UP DOWN paint   Z colours   C clear   N new user   A auto   R restart   S save", record env w, autoBadge env (auto w), drawSelfTest env ])
  where
    (cx', cy', r') = middle env
    (cx, cy, r) = (d2f cx', d2f cy', d2f r')
    f = feel w
    (_, _, still) = at' inks (ink' w) (aoi, ink, shu)

record :: Env -> World -> Picture             -- 左下：速さの記録と、数
record env w = Pictures
  [ roundA 237 panelc 12 x y wd h, frameR 1 linec 12 x y wd h, say (if auto w then "moves of a synthetic user" else "your own moves, right now") (x + 14) (y + 22) ink 14 L
  , roundA 255 (240, 246, 248) 4 (gx g) (gy g) (gw g) (gh g), dashSeg 255 1 still (gx g) (gY g slowV) (gx g + gw g) (gY g slowV), lineP 2 fast [ (gX g (i2d i), gY g (min 2200 v)) | (i, v) <- ixs (reverse (logV w)) ]
  , sayFit "speed (under dashes: pausing)" (x + 14) (y + 112) dimc 14 L (wd - 28), say ("pauses " ++ show (rests w) ++ "   arrivals " ++ show (hits w)) (x + 14) (y + 136) ink 14 L
  , sayFit ("symmetry " ++ show (fold w) ++ "  paint " ++ fmtN (rich w) 1 ++ "  path " ++ fmtN (len w / 1000) 1 ++ "k") (x + 14) (y + 160) ink 14 L (wd - 28) ]
  where
    (wd, h, x, y) = (280, 176, 24, envH env - h - 40)
    (fast, _, still) = at' inks (ink' w) (aoi, ink, shu)
    g = G { gx = x + 14, gy = y + 34, gw = wd - 28, gh = 58, gx0 = 0, gx1 = 239, gy0 = 0, gy1 = 2200 }

-- ---------- やってみよう ----------
-- 1. マウスを速く、ゆっくり、止めて。それぞれ、どんな跡になる？
-- 2. ためらいの多い絵と、少ない絵を 1 枚ずつ作ろう。どちらが好き？
-- 3. この記録から「迷いやすい人だ」と決めつけてはいけないのは、なぜ？
-- 4. ★ wideOf を変えて、速いほど太い線にしてみよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("一定の速さ 500 で動くと、速さは 500、長さは 1000、ためらいは 0", let a = run (\t -> (300 * t, 400 * t)) 2 in near (vF a) 500 1e-6 && near (lenF a) 1000 1e-6 && restsF (run (\t -> (100 + 500 * t, 0)) 2) <= 1)
  , ("止まっていると、長さは 0、ためらいは 1 回だけ数える", let b = run (const (7, 7)) 1 in lenF b == 0 && restsF b == 1)
  , ("途中で 0.6 秒止まると、ためらいが 1 回ふえる", restsF (run (\t -> (if t < 1 then 600 * t else if t < 1.6 then 600 else 600 + 600 * (t - 1.6), 0)) 2.6) == restsF (run (\t -> (600 * t, 0)) 2.6) + 1)
  , ("なめらかな動きの最高の速さは、平均の 1.875 倍", near (maxOf [ (minJerk (u + 1e-4) - minJerk (u - 1e-4)) / 2e-4 | i <- [1 .. 99 :: Int], let u = i2d i / 100 ]) 1.875 1e-4)
  , ("合成の動きは、とぎれず、いつも円の中にいる", maxOf (zipWith (\(a, b, _) (c, d, _) -> hypot (a - c) (b - d)) ps (drop 1 ps)) < 0.09 && V.all (\s -> hypot (x1S s) (y1S s) < 1.35) (segs h4))
  , ("同じ種なら同じ動き、別の種なら別の動き", hashOf h4 == hashOf (handNew 4 60) && hashOf h4 /= hashOf (handNew 5 60))
  , ("速いほど、線は細い", let r = map wideOf [0, 100, 400, 1000, 3000] in and (zipWith (>) r (drop 1 r)) && wideOf 1e9 > 0.5)
  , ("向きや場所を変えても、長さと速さは同じ", let { a = run (\t -> (500 * cos (3 * t), 500 * sin (3 * t))) 1.5; b = run (\t -> (500 * sin (3 * t) + 40, 500 * cos (3 * t) - 9)) 1.5 } in near (lenF a) (lenF b) 1e-6 && near (vF a) (vF b) 1e-6) ]
  where
    run f t = foldl' (\s i -> fst (uncurry (feelStep s) (f (i2d i * tick')))) feel0 [0 .. jsRound (t / tick')]
    h4 = handNew 4 60
    ps = map (handAt h4) (takeWhile (< endT h4 + tick') (iterate (+ tick') 0))
    hashOf h = intHash (map x1S (V.toList (segs h)))

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

intHash :: [Double] -> Word32                 -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

cursorIcon :: Float -> Float -> Float -> RGB -> Bool -> Picture    -- 矢印のカーソル。(x, y) = 先。down = 押している
cursorIcon x y s c down = Pictures (
  [ ringAt 255 2.5 shu x y (s * 1.5) | down ]
  ++ [ Color (col c) (Pictures [ Polygon (map pt [i, j, k]) | (i, j, k) <- [((0, 0), (0, 1), n1), ((0, 0), n1, n2), ((0, 0), n2, (0.72, 0.7)), (n1, (0.42, 1.16), (0.58, 1.08)), (n1, (0.58, 1.08), n2)] ])
     , lineP 1.6 shiro (map pt [(0, 0), (0, 1), n1, (0.42, 1.16), (0.58, 1.08), n2, (0.72, 0.7), (0, 0)]) ])
  where { pt (a, b) = (x + a * s, y + b * s); n1 = (0.24, 0.78); n2 = (0.41, 0.71) }

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
