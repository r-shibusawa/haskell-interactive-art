-- ============================================
-- 08 興奮が広がる ─ 心筋のシートをマス目にして、興奮がとなりへ次々に伝わる「波」を見る。
-- 1 マスの状態は 2 つの数：u = 興奮の強さ、v = 回復の変数（フィッツヒュー–南雲型の 2 変数モデル。式は道具の「興奮する膜の格子」）。
-- 興奮したマスはしばらく v が大きく、次の刺激に応えない（不応期）。だから波は後ろへもどらず、ぶつかった 2 つの波は消える。
-- 計算：前進オイラー法、dt = 0.2、マスの幅 1、5 点のラプラシアン（どれも模型の単位）。反応と拡散の模様はシリーズ 3 でも扱った
-- 操作：クリック 刺激　O 障害物を描く／やめる（ドラッグ）　P 左から平らな波　C 波を消す　X 障害物を消す　1 すきまのある壁　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.&.))
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nX, nY, stepsPerFrame, colA8, colB8, probeX, probeY :: Int
nX = 176                                      -- ★ マスの数（横）
nY = 120                                      -- ★ マスの数（縦）
stepsPerFrame = 6                             -- ★ 1 フレームに進めるステップ数
colA8 = 10                                    -- 速さを測る 2 つの列
colB8 = 50
probeX = 130                                  -- u と v を記録するマス（◎）
probeY = 60

px, ox, oy :: Float
px = 5                                        -- 1 マスを何ピクセルで描くか
ox = 30                                       -- シートの左上
oy = 112

data World = World
  { wM      :: !Exc
  , wPaused, wDraw, wAuto :: !Bool
  , wQuiet  :: !Int
  , wTa, wTb :: !Int                          -- 波が A・B の列に来たステップ（まだなら −1）
  , wSpeed  :: !(Maybe Double)
  , wTrU, wTrV :: !Sig                        -- ◎ のマスの記録
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = launch (World (slitWall (excNew nX nY)) False False True 0 (-1) (-1) Nothing U.empty U.empty selfTest)

main :: IO ()
main = runSketch (sketch "97-08 Excitable sheet" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

slitWall :: Exc -> Exc                        -- 70 列目に、まん中にすきまのある壁
slitWall m = excClear True (\i j -> i >= 70 && i < 73 && abs (j - nY `div` 2) > 7) m { eBlk = U.map (const False) (eBlk m) }

launch :: World -> World
launch w = w { wM = excPlaneStart (wM w), wTa = -1, wTb = -1 }

step :: Env -> World -> World
step env w0 = autoWave (paint (if wPaused w0 then w0 else foldl' one w0 [0 .. stepsPerFrame - 1]))
  where
    one w s =
      let m = excStep (wM w)
          reached i = any (\j -> excU m i j > 0.5) [0 .. nY - 1]
          ta = if wTa w < 0 && reached colA8 then eN m else wTa w
          hitB = ta >= 0 && wTb w < 0 && reached colB8
          tb = if hitB then eN m else wTb w
          record v tr = let t = U.snoc tr (outAt v (probeY * nX + probeX)) in U.drop (U.length t - 500) t
          w1 = w { wM = m, wTa = ta, wTb = tb, wSpeed = if hitB then Just (i2d (colB8 - colA8) / (i2d (tb - ta) * excDt)) else wSpeed w }
      in if s `mod` 3 == 0 then w1 { wTrU = record (eU m) (wTrU w), wTrV = record (eV m) (wTrV w) } else w1
    paint w = if envDown env && wDraw w then w { wM = paintAt (mouseP env) (wM w) } else w
    -- 何も起きていない時間がつづいたら、自動で次の波（何か操作したら自動はやめる）
    autoWave w | not (wAuto w) || wPaused w = w
               | excCount (wM w) > 0 = w { wQuiet = 0 }
               | wQuiet w >= 150 = (launch w) { wQuiet = 0 }
               | otherwise = w { wQuiet = wQuiet w + 1 }

cellAt :: (Float, Float) -> Maybe (Int, Int)  -- 画面の場所 → マス（シートの外なら Nothing）
cellAt (x, y) = let { i = floor ((x - ox) / px); j = floor ((y - oy) / px) } in if i >= 0 && i < nX && j >= 0 && j < nY then Just (i, j) else Nothing

paintAt :: (Float, Float) -> Exc -> Exc       -- まわり半径 2 マスを障害物にする
paintAt p m = case cellAt p of
  Just (ci, cj) -> excClear True (\i j -> abs (i - ci) <= 2 && abs (j - cj) <= 2) m
  Nothing -> m

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Excitation spreads: the wave never turns back"
  "click: stimulate   O draw obstacles on/off (drag)   P plane wave from the left   C clear waves   X clear obstacles   1 wall with a gap   space pause/run   S save (SVG)"
  [ excPaint ox oy px m
  , Color (col linec) (frameTL 1 ox oy (i2f nX * px) (i2f nY * px))
  -- 速さを測る列と、記録するマス
  , Pictures [ Pictures [seg ambc 2 (x, oy - 8) (x, oy - 1), note nm (x + 6) (oy - 2) ambc 14] | (c, nm) <- [(colA8, "A"), (colB8, "B")], let x = cx c ]
  , ringAt ink (cx probeX) (oy + (i2f probeY + 0.5) * px) 12 1.5
  , ringAt ink (cx probeX) (oy + (i2f probeY + 0.5) * px) 4 1.5
  , note (if wDraw w then "obstacle mode: drag to draw cells that carry no current (O to stop)" else "click to stimulate. Blue-violet cells were just excited: no wave starts there") ox (oy + i2f nY * px + 22) (if wDraw w then ambc else dimc) 14
  -- 右：色の意味と数値
  , note "colours" x0 128 ink 14
  , Pictures [ Pictures [Color (col c) (rectTL x0 y 16 14), Color (col linec) (frameTL 1 x0 y 16 14), note s (x0 + 26) (y + 12) dimc 14]
             | (k, (c, s)) <- zip [0 ..] [((255, 98, 98), "excited (u large)"), ((74, 62, 182), "refractory (v large)"), ((12, 18, 32), "resting"), ((78, 88, 104), "obstacle (no current)")], let y = 140 + 22 * i2f k ]
  , note ("time t = " ++ fmtN (i2d (eN m) * excDt) 0 ++ " (" ++ show (eN m) ++ " steps)") x0 256 ink 14
  , note ("excited cells: " ++ show cnt) x0 278 ink 14
  -- ◎ のマスの u と v
  , plotAxes g "time -> (right = now)" "u (red), 5v (violet) at ring" [] [0, 0.5, 1]
  , drawCurve g (wTrU w) redc 2 i2d
  , drawCurve g (U.map (* 5) (wTrV w)) vioc 2 i2d
  -- 速さ
  , note "speed from A to B (P: again)" x0 520 ink 14
  , note (maybe "measuring ..." (\v -> fmtN v 3 ++ " cells / time unit") (wSpeed w)) x0 542 ambc 15
  , notes x0 564 18 dimc ["on a strip " ++ fmtN (xrC1 excMeasure) 3 ++ ", excited " ++ fmtN (xrApd excMeasure) 1]
  , notes x0 594 18 dimc ["Rough scale: if excitation lasts", "250 ms and the speed is 0.5 m/s,"]
  , note ("time 1 = " ++ fmtN tu 1 ++ " ms, cell = " ++ fmtN (0.5 * tu / xrC1 excMeasure) 1 ++ " mm") x0 630 ink 14
  , notes x0 648 18 dimc ["(an assumption; not the size or", "shape of a real heart)"]
  , if cnt == 0 && not (wAuto w) then note "all quiet: press P or click" x0 700 ambc 14 else Blank ]
  where
    m = wM w
    cnt = excCount m
    cx c = ox + (i2f c + 0.5) * px
    x0 = 935
    g = G (x0 + 35) 322 270 130 0 500 (-0.15) 1.1
    tu = 250 / xrApd excMeasure

event :: Env -> Event -> World -> IO World
event env ev w
  | Just p <- clickAt env ev = pure $! case cellAt p of
      Nothing -> w
      Just (ci, cj) -> w { wAuto = False, wM = if wDraw w then paintAt p (wM w) else excStim ci cj 3 (wM w) }
  | otherwise = case keyDown ev of
      Nothing -> pure w
      Just (KC 's') -> saveSvg "excitable_sheet" env (draw env w) >> pure w
      Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
      Just k -> pure $! key k w { wAuto = False }
  where
    key k v = case k of
      KC 'p' -> launch v
      KC 'o' -> v { wDraw = not (wDraw v) }
      KC 'c' -> v { wM = excClear False (\_ _ -> True) (wM v) }
      KC 'x' -> v { wM = (wM v) { eBlk = U.map (const False) (eBlk (wM v)) } }
      KC '1' -> v { wM = slitWall (wM v) }
      _ -> v

-- ---------- やってみよう ----------
-- 1. 波が通りすぎた直後（青むらさき）と、じゅうぶん後（暗い紺）をクリックしよう。波が出るのはどちら？
-- 2. 2 か所を同時に近いタイミングでクリックすると、2 つの波がぶつかる。ぶつかった波はどうなる？ 水面の波とどこがちがう？
-- 3. O で障害物を描いて、波の通り道を細くしよう。すきまを 1〜2 マスにすると、波は通れる？
-- 4. ★ excEps（道具の中）を 0.01 から 0.02 にすると、不応期の長さと波の速さはどう変わる？

-- ---- 自己テスト（小さな帯とシートで）
selfTest :: [(String, Bool)]
selfTest =
  [ ("平らな波の速さは一定（2 区間 " ++ fmtN (xrC1 r) 3 ++ " と " ++ fmtN (xrC2 r) 3 ++ " マス/時間、差 5% 以内）", xrOk r && xrC1 r > 0.05 && abs (xrC1 r - xrC2 r) < 0.05 * xrC1 r)
  , ("安定の条件：D·dt/dx² = " ++ fmtN (excD * excDt) 2 ++ " ≤ 0.2", excD * excDt <= 0.2 + 1e-12 && excD > 0)
  , ("不応期のところ（波の後ろ 5 マス、v = " ++ fmtN (outAt (eV med) sx) 2 ++ "）を刺激しても波は出ない。静止したところへの同じ刺激では出る", back > 20 && not (reachesLeft med) && reachesLeft (excNew 160 4))
  , ("刺激がなければ、ずっと静止のまま（400 ステップ後も全部 0）", let q = excSteps 400 (excNew 40 6) in U.all (== 0) (eU q) && U.all (== 0) (eV q))
  , ("ふさいだ壁の向こうへは波が伝わらない。6 マスのすきまがあれば伝わる", not (passes False) && passes True)
  , ("どこも同じ値なら、どこも同じまま（流れなしの境界：最大 − 最小 < 1e-12）", hi - lo < 1e-12 && hi /= 0.3)
  , ("まん中の刺激から広がる波は、縦と横を入れかえても同じ（差 < 1e-12、興奮 " ++ show (excCount sq) ++ " マス）", maxL [ abs (excU sq i j - excU sq j i) | i <- [0 .. 40], j <- [0 .. 40] ] < 1e-12 && excCount sq > 50)
  , ("同じ刺激なら同じ結果（1e-6 に丸めたハッシュが一致）、刺激の場所を変えるとちがう", hashOf sq == hashOf (blob 20) && hashOf sq /= hashOf (blob 12)) ]
  where
    r = excMeasure
    med = xrMed r
    -- 不応期：波の後ろ 5 マス（v がまだ大きい）を刺激 → 後ろ向きの波は出ない。同じ刺激を静止した帯に入れると波が出る
    back = headOr (-1) [ i | i <- [119, 118 .. 0], excU med i 0 < 0.5 ]
    sx = back - 5
    seen from f m0 n = snd (excRun n (\m (k, h) -> (m, (k + 1, h || (k > (from :: Int) && f m)))) m0 (0, False))
    reachesLeft m = snd (seen 30 (\q -> excU q 2 0 > 0.5) (foldl' (\q j -> excStim sx j 2 q) m [0 .. 3]) 1500)
    -- 障害物：帯を全部ふさぐ壁は波を止める。すきまがあれば通る
    passes gap = snd (seen (-1) (\q -> excU q 90 6 > 0.5) (excPlaneStart (excClear True (\i j -> i == 50 && not (gap && j >= 3 && j < 9)) (excNew 100 12))) 2200)
    un = eU (excSteps 50 (let m = excNew 20 14 in m { eU = U.map (const 0.3) (eU m) }))
    (lo, hi) = (U.minimum un, U.maximum un)
    blob c = excSteps 150 (excStim c 20 3 (excNew 41 41))
    sq = blob 20
    hashOf m = valHash (U.toList (eU m))

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

-- ---- 興奮する膜の格子（フィッツヒュー–南雲型の 2 変数モデル）
-- du/dt = D·∇²u + u(1 − u)(u − a) − v　　dv/dt = ε·(b·u − v)
-- u = 興奮の強さ（0 = 静止、1 = 興奮）、v = 回復の変数（v が大きいあいだは次の興奮が起きない = 不応期）
-- 前進オイラー法、きざみ dt = 0.2（固定）、マスの幅 dx = 1、5 点のラプラシアン。ふちと障害物は「電気が流れ出ない」境界
-- 安定の条件 D·dt/dx² ≤ 0.25 に対して 0.1 で使う。時間も長さもこの模型の単位（本物の ms や mm ではない）
excA, excB, excEps, excD, excDt :: Double
excA = 0.1                                    -- ★ 興奮のしきい値
excB = 0.5
excEps = 0.01                                 -- ★ 回復の遅さ
excD = 0.5                                    -- ★ となりへの伝わりやすさ
excDt = 0.2

data Exc = Exc { eNx, eNy, eN :: !Int, eU, eV :: !Sig, eBlk :: !(U.Vector Bool) }   -- 大きさ、進めた回数、u、v、障害物

excNew :: Int -> Int -> Exc
excNew nx ny = Exc nx ny 0 z z (U.replicate (nx * ny) False) where z = U.replicate (nx * ny) 0

excStep :: Exc -> Exc                         -- 全部のマスを dt だけ進める
excStep m = m { eN = eN m + 1, eU = u2, eV = v2 }
  where
    nx = eNx m
    ny = eNy m
    u = eU m
    v = eV m
    blk = eBlk m
    at1 = U.unsafeIndex u
    open k = not (U.unsafeIndex blk k)
    v2 = U.izipWith (\k c vk -> if open k then vk + excDt * excEps * (excB * c - vk) else vk) u v
    u2 = U.create $ do
      w <- M.unsafeNew (nx * ny)
      let goY !j | j >= ny = pure ()
                 | otherwise = goX j 0 >> goY (j + 1)
          goX !j !i
            | i >= nx = pure ()
            | otherwise = do
                let k = j * nx + i
                    c = at1 k                 -- となりが壁・障害物なら、自分と同じ値とみなす（流れなし）
                    lf = if i > 0 && open (k - 1) then at1 (k - 1) else c
                    rt = if i < nx - 1 && open (k + 1) then at1 (k + 1) else c
                    up = if j > 0 && open (k - nx) then at1 (k - nx) else c
                    dn = if j < ny - 1 && open (k + nx) then at1 (k + nx) else c
                M.unsafeWrite w k (if open k then c + excDt * (excD * (lf + rt + up + dn - 4 * c) + c * (1 - c) * (c - excA) - U.unsafeIndex v k) else 0)
                goX j (i + 1)
      goY 0
      pure w

-- 1 ステップごとに見はりながら n 回進める：f は進めたあとのシートと状態から、次の (シート, 状態) を作る
excRun :: Int -> (Exc -> s -> (Exc, s)) -> Exc -> s -> (Exc, s)
excRun n f m0 s0 = go n m0 s0
  where go k !m !s = if k <= 0 then (m, s) else let (m', s') = f (excStep m) s in go (k - 1) m' s'

excSteps :: Int -> Exc -> Exc                 -- n 回進めるだけ
excSteps n m = fst (excRun n (,) m ())

excU :: Exc -> Int -> Int -> Double           -- (i 列, j 行) の u
excU m i j = outAt (eU m) (j * eNx m + i)

-- 条件に合うマス（障害物でないところ）の u を 1 にする
excSet :: (Int -> Int -> Bool) -> Exc -> Exc
excSet p m = m { eU = U.imap (\k c -> let (j, i) = k `quotRem` eNx m in if p i j && not (U.unsafeIndex (eBlk m) k) then 1 else c) (eU m) }

excStim :: Int -> Int -> Int -> Exc -> Exc    -- (ci, cj) を中心に半径 rad マスを興奮させる（刺激）
excStim ci cj rad = excSet (\i j -> (i - ci) * (i - ci) + (j - cj) * (j - cj) <= rad * rad)

excPlaneStart :: Exc -> Exc                   -- 左のふち 3 列を刺激 → 平らな波
excPlaneStart = excSet (\i _ -> i < 3)

-- 条件に合うマスを静止にもどす。wall = True ならそこを障害物にもする
excClear :: Bool -> (Int -> Int -> Bool) -> Exc -> Exc
excClear wall p m = m { eU = zero (eU m), eV = zero (eV m), eBlk = if wall then U.imap (\k b -> b || hit k) (eBlk m) else eBlk m }
  where hit k = let (j, i) = k `quotRem` eNx m in p i j
        zero = U.imap (\k x -> if hit k then 0 else x)

excCount :: Exc -> Int                        -- 興奮しているマスの数（u > 0.5）
excCount m = U.foldl' (\c x -> if x > 0.5 then c + 1 else c) 0 (eU m)

data ExcRef = ExcRef { xrOk :: !Bool, xrC1, xrC2, xrApd :: !Double, xrMed :: !Exc }

-- 細長い帯で平らな波を走らせて測る：速さ（2 区間）と、興奮がつづく時間。xrMed = 波の先頭が 120 列目に来た瞬間の状態
excMeasure :: ExcRef
excMeasure = go (6000 :: Int) (excPlaneStart (excNew 160 4)) (-1, -1, -1) (-1) (-1)
  where
    go k m (t0, t1, t2) !on !apd
      | k <= 0 || t2 >= 0 = if t2 < 0 || apd < 0 then ExcRef False 0 0 0 m
                            else ExcRef True (40 / (i2d (t1 - t0) * excDt)) (40 / (i2d (t2 - t1) * excDt)) apd m
      | otherwise =
          let m' = excStep m
              hit q t = if t < 0 && excU m' q 0 > 0.5 then eN m' else t :: Int
              !a = hit 40 t0
              !b = hit 80 t1
              !c = hit 120 t2
              on' = hit 80 on
              apd' = if on' >= 0 && apd < 0 && excU m' 80 0 < 0.5 then i2d (eN m' - on') * excDt else apd
          in go (k - 1) m' (a, b, c) on' apd'

-- 状態を画像に：興奮 = 赤、不応期（v が大きい）= 青むらさき、静止 = 暗い紺、障害物 = 灰色。左上が (x, y)、1 マス = px ピクセル
excPaint :: Float -> Float -> Float -> Exc -> Picture
excPaint x y px m = Translate (x + i2f (eNx m) * px / 2) (y + i2f (eNy m) * px / 2) (Scale 1 (-1) (pixelImage (eNx m) (eNy m) px cellC))
  where
    cellC i j =
      let k = j * eNx m + i
          uc = clampv (U.unsafeIndex (eU m) k) 0 1
          vn = clampv (U.unsafeIndex (eV m) k / 0.14) 0 1 * (1 - uc)
          b8 v = fromIntegral (max 0 (min 255 (floor (v + 0.5 :: Double) :: Int))) :: Word8
      in if U.unsafeIndex (eBlk m) k then (78, 88, 104)
         else (b8 (12 + 243 * uc + 62 * vn), b8 (18 + 80 * uc + 44 * vn), b8 (32 + 66 * uc + 150 * vn))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

toP5 :: Env -> (Float, Float) -> (Float, Float)           -- gloss の座標 → p5.js の mouseX, mouseY
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

clickAt :: Env -> Event -> Maybe (Float, Float)           -- 左クリックされたイベントなら、その場所
clickAt env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (toP5 env p)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

ringAt :: RGB -> Float -> Float -> Float -> Float -> Picture          -- 直径 d、太さ wt の輪
ringAt c x y d wt = Color (col c) (Translate x y (ring (max 0 d / 2) wt))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

-- ---- 自己テストの道具
-- 数の列を 1e-6 に丸めて作る整数のハッシュ（同じ種 → 同じ値、を確かめる）
valHash :: [Double] -> Word32
valHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\a k -> (a `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
