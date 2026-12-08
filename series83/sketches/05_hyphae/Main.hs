-- ============================================
-- 83-05 菌糸のように伸びる ─ 糸の先端は、少しずつ向きをゆらしながら進む。ときどき枝分かれして、新しい先端が生まれる。
-- 先端の前に、ほかの糸（自分の糸の古い部分もふくむ）があったら、そこで止まる。シャーレ（円）の外にも出ない。
-- 糸の点は空間ハッシュに入れておき、先端のまわりだけを調べる（数千本の糸でも速い）（集団で道を作る粘菌のシミュレーションはシリーズ 3 の 15 へ）
-- 操作：クリック 胞子を置く / ↑↓ 枝分かれの確率 / ← → 曲がりやすさ / N 新しい種 / R 最初から / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pbs, bends :: [Double]
pbs = [0.015, 0.035, 0.07]                    -- ★ 1 歩ごとに枝分かれする確率の候補
bends = [0.04, 0.12, 0.3]                     -- ★ 1 歩ごとに向きがゆれる大きさの候補（ラジアン）

v5, colR :: Double
v5 = 2                                        -- ★ 1 歩の長さ
colR = 4.5                                    -- ★ ぶつかる距離

cap5, selfK :: Int
cap5 = 40000                                  -- ★ 糸の点の上限
selfK = 6                                     -- 自分の糸の、直前の selfK 歩の点にはぶつからない

bufK :: Double
bufK = 2.5                                    -- 描いた糸をためておく画像の 1 マス（ピクセル）

-- 糸の点（位置、どの糸か、その糸の何番目か）
data P = P { ptX, ptY :: !Double, ptOwner, ptSeq :: !Int }

-- 糸（親の糸、分かれた場所、点の数、何代目か）
data Th = Th { thParent :: !Int, thOx, thOy :: !Double, thN, thGen :: !Int }

-- 伸びている先端（糸の番号、位置、向き）
data Tip = Tip { tpT :: !Int, tpX, tpY, tpA :: !Double }

data Hy = Hy
  { hyCx, hyCy, hyR    :: !Double
  , hyRng              :: !Rng
  , hyPb, hyBend       :: !Double
  , hyCap              :: !Int
  , hyPts              :: !(IM.IntMap P)
  , hyNP               :: !Int
  , hyTh               :: !(IM.IntMap Th)
  , hyTips             :: [Tip]
  , hyH                :: !SHash
  , hyStops            :: [(Int, Double, Double, Int)]   -- 止まった先端（糸, x, y, ぶつかった点。ふちなら −1）。新しい順
  , hyNHit, hyNRim     :: !Int
  , hyDone             :: !Bool }

-- 描いた糸をためておく画像（bw × bw、0 = なし、g + 1 = g 代目の糸）
data Buf = Buf { bfX0, bfY0 :: !Double, bfW :: !Int, bfV :: !(U.Vector Int) }

data World = World
  { wPb, wBend, wSeed :: !Int
  , wHy   :: !Hy
  , wBuf  :: !Buf
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-05 Hyphae" (restart 1280 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (envW env) (envH env) world0 { wTest = rs })
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 1 (makeHy 0 0 1 1 0 0 1) (Buf 0 0 1 (U.replicate 1 0)) []

makeHy :: Double -> Double -> Double -> Int -> Double -> Double -> Int -> Hy
makeHy cx cy r sd pb bend cap = Hy cx cy r (rngOf sd) pb bend cap IM.empty 0 IM.empty [] (makeHash colR) [] 0 0 False

newThread :: Hy -> Double -> Double -> Double -> Int -> (Hy, Tip)
newThread st x y a parent =
  let t = IM.size (hyTh st)
      gen = if parent < 0 then 0 else maybe 0 ((+ 1) . thGen) (IM.lookup parent (hyTh st))
  in (st { hyTh = IM.insert t (Th parent x y 0 gen) (hyTh st) }, Tip t x y a)

addPoint :: Hy -> Int -> Double -> Double -> Hy
addPoint st t x y =
  let i = hyNP st
      th = hyTh st IM.! t
  in st { hyPts = IM.insert i (P x y t (thN th)) (hyPts st), hyNP = i + 1
        , hyTh = IM.insert t th { thN = thN th + 1 } (hyTh st), hyH = hashAdd x y i (hyH st) }

-- 胞子：その場所から 3 方向に糸が出る
spore :: Double -> Double -> Hy -> Hy
spore x y st0 =
  let (u, g) = rndOf (hyRng st0)
      a0 = u * 2 * pi
      one st k = let (st1, tp) = newThread st x y (a0 + (i2d k * 2 * pi) / 3) (-1)
                 in addPoint st1 { hyTips = hyTips st1 ++ [tp] } (tpT tp) x y
  in foldl' one st0 { hyRng = g } [0 .. 2 :: Int]

-- 糸 t の先端 (x, y) にとって、点 j は「ぶつかる相手」か（nT = 糸 t のいまの点の数）
blocks :: IM.IntMap Th -> Int -> Int -> P -> Bool
blocks ths nT t pj
  | o == t = nT - ptSeq pj > selfK                                                                -- 自分の糸：直前の数歩は除く
  | o == thParent tt && hypot (ptX pj - thOx tt) (ptY pj - thOy tt) < 3 * colR = False           -- 分かれたところの親の糸
  | thParent to == t && hypot (ptX pj - thOx to) (ptY pj - thOy to) < 3 * colR = False           -- 分かれたところの子の糸
  | thParent to < 0 && thParent tt < 0 && hypot (ptX pj - thOx tt) (ptY pj - thOy tt) < 3 * colR
      && thOx tt == thOx to && thOy tt == thOy to = False                                         -- 同じ胞子から出た糸どうし
  | otherwise = True
  where o = ptOwner pj
        tt = ths IM.! t
        to = ths IM.! o

-- 全部の先端を 1 歩ずつ進める → (状態, 描く線 [(x0, y0, x1, y1, 何代目)])
hyStep :: Hy -> (Hy, [(Double, Double, Double, Double, Int)])
hyStep st0
  | hyDone st0 = (st0, [])
  | otherwise =
      let go st [] next segs = (st, reverse next, segs)
          go st (tp : rest) next segs =
            let (u, g1) = rndOf (hyRng st)
                a = tpA tp + (u * 2 - 1) * hyBend st
                x = tpX tp + v5 * cos a
                y = tpY tp + v5 * sin a
                t = tpT tp
                th = hyTh st IM.! t
                st1 = st { hyRng = g1 }
                look hit j = if hit >= 0 then hit else
                               let pj = hyPts st1 IM.! j
                               in if hypot (ptX pj - x) (ptY pj - y) < colR && blocks (hyTh st1) (thN th) t pj then j else hit
                hit = hashFold (hyH st1) x y colR look (-1)
            in if hypot (x - hyCx st) (y - hyCy st) > hyR st
                 then go st1 { hyStops = (t, x, y, -1) : hyStops st1, hyNRim = hyNRim st1 + 1 } rest next segs     -- シャーレのふち
               else if hit >= 0
                 then go st1 { hyStops = (t, x, y, hit) : hyStops st1, hyNHit = hyNHit st1 + 1 } rest next segs   -- ほかの糸にぶつかった → 止まる
               else
                 let seg = (tpX tp, tpY tp, x, y, thGen th)
                     tp' = tp { tpX = x, tpY = y, tpA = a }
                     st2 = addPoint st1 t x y
                     (v, g2) = rndOf (hyRng st2)
                     (st3, next') =
                       if v < hyPb st2 then                                                    -- 枝分かれ：左か右へ 0.5〜0.9 ラジアン
                         let (w1, g3) = rndOf g2
                             (w2, g4) = rndOf g3
                             s = if w1 < 0.5 then -1 else 1
                             (st4, nt) = newThread st2 { hyRng = g4 } x y (a + s * (0.5 + 0.4 * w2)) t
                         in (st4, nt : tp' : next)
                       else (st2 { hyRng = g2 }, tp' : next)
                 in if hyNP st3 >= hyCap st3 then (st3, reverse next', seg : segs) else go st3 rest next' (seg : segs)
          (stE, tips, segsR) = go st0 (hyTips st0) [] []
      in (stE { hyTips = tips, hyDone = hyNP stE >= hyCap stE || null tips }, reverse segsR)   -- ★ 止まる：点の上限か、全部の先端が止まった

restart :: Float -> Float -> World -> World
restart width height w =
  let r = min (realToFrac height - 150) (realToFrac width - 470) / 2
      h0 = makeHy (40 + r) (105 + r) r (wSeed w) (at' pbs (wPb w) 0.035) (at' bends (wBend w) 0.12) cap5
      sp st _ = let (u, g1) = rndOf (hyRng st)
                    (v, g2) = rndOf g1
                    a = u * 2 * pi
                    rr = r * 0.6 * sqrt v
                in spore (hyCx st + rr * cos a) (hyCy st + rr * sin a) st { hyRng = g2 }
      hy = foldl' sp h0 [1 .. 5 :: Int]
      bw = ceiling ((2 * r + 8) / bufK)
  in w { wHy = hy, wBuf = Buf (40 + r - (2 * r + 8) / 2) (105 + r - (2 * r + 8) / 2) bw (U.replicate (bw * bw) 0) }

-- 線を画像に描きこむ（線の上を半マスずつたどって、そのマスに印をつける）
paintSegs :: Buf -> [(Double, Double, Double, Double, Int)] -> Buf
paintSegs b [] = b
paintSegs b segs =
  let bw = bfW b
      cells = [ (j * bw + i, g + 1) | (x0, y0, x1, y1, g) <- segs
              , let m = max 1 (ceiling (hypot (x1 - x0) (y1 - y0) / (bufK * 0.5))) :: Int
              , s <- [0 .. m], let t = i2d s / i2d m
              , let i = floorI ((x0 + (x1 - x0) * t - bfX0 b) / bufK), let j = floorI ((y0 + (y1 - y0) * t - bfY0 b) / bufK)
              , i >= 0, j >= 0, i < bw, j < bw ]
  in b { bfV = U.unsafeUpd (bfV b) cells }

step :: World -> World
step w =
  let (h1, s1) = hyStep (wHy w)
      (h2, s2) = hyStep h1
  in w { wHy = h2, wBuf = paintSegs (wBuf w) (s1 ++ s2) }

segCol :: Int -> RGB
segCol g
  | g == 0 = ink
  | g < 3 = mixCol ink coral (i2d g / 3)
  | otherwise = mixCol coral ochre (min 1 (i2d (g - 3) / 6))

draw :: Env -> World -> Picture
draw env w =
  let hy = wHy w
      b = wBuf w
      bw = bfW b
      cols = V.generate 64 segCol
      inDish i j = hypot (bfX0 b + (i2d i + 0.5) * bufK - hyCx hy) (bfY0 b + (i2d j + 0.5) * bufK - hyCy hy) <= hyR hy
      img = pixPic bw bw (\i j -> let v = U.unsafeIndex (bfV b) (j * bw + i)
                                  in if v > 0 then cols V.! min 63 (v - 1) else if inDish i j then panelc else bgc)
      side = i2f bw * f2 bufK
      rx = envW env - 390
      ls =
        [ ("Tips " ++ show (length (hyTips hy)) ++ "   threads " ++ show (IM.size (hyTh hy)), leaf, 16)
        , ("Points " ++ show (hyNP hy) ++ " / " ++ show cap5 ++ (if hyDone hy then " (stopped)" else ""), ink, 15)
        , ("Stopped tips: " ++ show (hyNHit hy) ++ " hit, " ++ show (hyNRim hy) ++ " at rim", ink, 15)
        , ("Branch chance " ++ jsNum (at' pbs (wPb w) 0) ++ " / step", coral, 15)
        , ("Bend +-" ++ jsNum (at' bends (wBend w) 0) ++ " rad / step", coral, 15)
        , ("Hit dist " ++ jsNum colR ++ "  step " ++ jsNum v5 ++ "  seed " ++ show (wSeed w), dimc, 14)
        , ("Colour: brown first, ochre late", dimc, 14)
        , ("Green dots = growing tips", dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Hyphae: wander, branch, and stop when hitting another thread" "Click place a spore   Up/Down branch chance   Left/Right bendiness   N new seed   R restart   S save image"
       , placePix (f2 (bfX0 b)) (f2 (bfY0 b)) side side bw bw img
       , Color (col linec) (ringAt (f2 (hyCx hy)) (f2 (hyCy hy)) (2 * f2 (hyR hy) + 4) 2)
       , Color (col leaf) (Pictures [ circleAt (f2 (tpX tp)) (f2 (tpY tp)) 4 | tp <- hyTips hy ])
       , panelBox rx 105 360 300
       , Pictures [ note s (rx + 16) (137 + i2f i * 32) c z | (i, (s, c, z)) <- zip [0 :: Int ..] ls ]
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        x = realToFrac mx
        y = realToFrac my
        hy = wHy w
    in pure (if hypot (x - hyCx hy) (y - hyCy hy) < hyR hy * 0.95 && hyNP hy < cap5 then w { wHy = (spore x y hy) { hyDone = False } } else w)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (re w { wPb = min (length pbs - 1) (wPb w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (re w { wPb = max 0 (wPb w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (re w { wBend = min (length bends - 1) (wBend w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (re w { wBend = max 0 (wBend w - 1) })
  EventKey (Char ch) Down _ _
    | ch `elem` "nN" -> pure (re w { wSeed = wSeed w + 1 })
    | ch `elem` "rR" -> pure (re w)
    | ch `elem` "sS" -> do { saveSvg "hyphae" env (draw env w); pure w }
  _ -> pure w
  where re = restart (envW env) (envH env)

-- ---------- やってみよう ----------
-- 1. 曲がりやすさを最大にすると、糸はくるくる回って、すぐに自分にぶつかる
-- 2. 枝分かれの確率を上げると、すき間がすぐに埋まり、細かい網の目になる
-- 3. 胞子を 1 つだけ置いて、シャーレ全体に広がるまでの様子を見よう
-- 4. ぶつかったときに止まるのではなく、ときどき乗りこえる規則にすると？（hyStep を書きかえる）

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let run sd = let go s = if hyDone s then s else go (fst (hyStep s))
               in go (spore 120 260 (spore 200 200 (makeHy 200 200 190 sd 0.02 0.12 4000)))
      hsh s = foldl' (\h p -> hashInts (hashInts (hashInts h (q6 (ptX p))) (q6 (ptY p))) (ptOwner p)) hashStart (IM.elems (hyPts s))
      a = run 5
      b = run 5
      c = run 6
      pts = V.fromList (IM.elems (hyPts a))
      n = V.length pts
      hits = [ (x, y, j) | (_, x, y, j) <- hyStops a, j >= 0 ]
      okStop = and [ hypot (ptX (pts V.! j) - x) (ptY (pts V.! j) - y) < colR | (x, y, j) <- hits ]
      nHit = length hits
      -- 総当たり：どの点も、置いたときに「ぶつかる相手」の点が近くになかった
      okGap = and [ not (hypot (ptX pj - ptX pi') (ptY pj - ptY pi') < colR && blocks (hyTh a) (ptSeq pi') (ptOwner pi') pj)
                  | i <- [0 .. n - 1], let pi' = pts V.! i, ptSeq pi' /= 0, j <- [0 .. i - 1], let pj = pts V.! j ]
      okIn = all (\p -> hypot (ptX p - 200) (ptY p - 200) <= 190 + 1e-9) (V.toList pts)
  in [ ("同じ種 → 同じ糸（座標を 1e-6 に丸めたハッシュ）、ちがう種 → ちがう糸", hsh a == hsh b && hsh a /= hsh c && hyNP a > 500)
     , ("ぶつかって止まった先端は、どれも ぶつかる距離 " ++ jsNum colR ++ " の中に相手の点があった（" ++ show nHit ++ " 回）", okStop && nHit >= 10)
     , ("総当たり：どの糸の点も、置いた時点で、ぶつかる相手の点から " ++ jsNum colR ++ " 以上はなれていた（空間ハッシュの見落としなし）", okGap)
     , ("糸はシャーレ（半径 190 の円）の外に出ない", okIn)
     , ("止まる：全部の先端が止まるか、点の上限で終わる（無限に続かない）", hyDone a && hyNP a <= 4000 && IM.size (hyTh a) > 10) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 空間ハッシュ：平面を一辺 cs のマスに分けて、点の番号をマスごとに覚える。近くの点だけを調べれば済む（全部の組を調べない）
data SHash = SHash { shCs :: !Double, shM :: !(IM.IntMap [Int]) }

makeHash :: Double -> SHash
makeHash cs = SHash cs IM.empty

hashKey :: Int -> Int -> Int
hashKey ix iy = (ix + 32768) * 65536 + (iy + 32768)

-- 番号 i の点 (x, y) を入れる（同じマスの中は入れた順）
hashAdd :: Double -> Double -> Int -> SHash -> SHash
hashAdd x y i (SHash cs m) = SHash cs (IM.insertWith (\new old -> old ++ new) (hashKey (floorI (x / cs)) (floorI (y / cs))) [i] m)

-- 点を 0, 1, 2, … の順に全部入れたハッシュ
hashBuild :: Double -> U.Vector Double -> U.Vector Double -> SHash
hashBuild cs xs ys =
  let n = U.length xs
      ins m i = IM.insertWith (++) (hashKey (floorI (U.unsafeIndex xs i / cs)) (floorI (U.unsafeIndex ys i / cs))) [i] m
  in SHash cs (foldl' ins IM.empty [n - 1, n - 2 .. 0])

-- (x, y) から r 以内かもしれない点の番号を、p5.js 版と同じ順に左たたみ込み（距離は呼ぶ側で確かめる）
hashFold :: SHash -> Double -> Double -> Double -> (b -> Int -> b) -> b -> b
hashFold (SHash cs m) x y r f z0 =
  let x0 = floorI ((x - r) / cs)
      x1 = floorI ((x + r) / cs)
      y0 = floorI ((y - r) / cs)
      y1 = floorI ((y + r) / cs)
      goX !z ix | ix > x1 = z
                | otherwise = goX (goY z ix y0) (ix + 1)
      goY !z ix iy | iy > y1 = z
                   | otherwise = goY (case IM.lookup (hashKey ix iy) m of
                                        Nothing -> z
                                        Just ids -> foldl' f z ids) ix (iy + 1)
  in goX z0 x0

-- r 以内でいちばん近い点 →（番号, 距離）。なければ (−1, ∞)。同じ距離なら小さい番号
nearestIn :: SHash -> (Int -> Double) -> (Int -> Double) -> Double -> Double -> Double -> (Int, Double)
nearestIn h xOf yOf x y r =
  let step (!best, !bd) i = let d = hypot (xOf i - x) (yOf i - y)
                            in if d <= bd && (best < 0 || d < bd || i < best) then (i, d) else (best, bd)
      (b, dd) = hashFold h x y r step (-1, r)
  in if b < 0 then (-1, 1 / 0) else (b, dd)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
