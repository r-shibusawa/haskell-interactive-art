-- ============================================
-- 09 回りつづける波 ─ 平らな波の下半分を消すと、切れた端が不応期の終わったところへ回りこみ、渦（リエントリー）になる。
-- 渦は外からの刺激がなくても、自分で自分を追いかけて回りつづける（頻拍や細動のしくみを単純にした模型）。
-- シート全体を一度に興奮させると（強い電気ショックの模型）、全部が同時に不応期に入り、興奮の行き先がなくなって止まる。
-- 08 と同じフィッツヒュー–南雲型の 2 変数モデル：前進オイラー法、dt = 0.2、マスの幅 1、5 点のラプラシアン（模型の単位）
-- 操作：P 左から平らな波　C 下半分を消す（波を切る）　D 全体を一度に興奮させる（除細動の考え方の模型）　R はじめから（自動）　クリック 刺激　スペース 止める　S 画面を保存（SVG）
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

nX, nY, stepsPerFrame, probeX, probeY :: Int
nX = 176                                      -- ★ マスの数（横）
nY = 120                                      -- ★ マスの数（縦）
stepsPerFrame = 8                             -- ★ 1 フレームに進めるステップ数
probeX = 44                                   -- 回った回数を数えるマス（◎）
probeY = 30

px, ox, oy :: Float
px = 5                                        -- 1 マスを何ピクセルで描くか
ox = 30                                       -- シートの左上
oy = 112

data World = World
  { wM      :: !Exc
  , wPaused, wAuto, wCut :: !Bool             -- 止めているか、自動の実演か、波を切ったか
  , wQuiet  :: !Int                           -- 静かなフレームの数
  , wShock  :: !(Maybe Int)                   -- 全体を興奮させたステップ
  , wTurns  :: !Int                           -- 渦が回った回数
  , wPrev   :: !Bool
  , wLastUp :: !(Maybe Int)
  , wPeriod :: !(Maybe Double)
  , wFrac   :: !Sig                           -- 興奮しているマスの割合 [%]
  , wMsg    :: [String]
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = restart (World (excNew nX nY) False True False 0 Nothing 0 False Nothing Nothing U.empty [] selfTest)

restart :: World -> World
restart w = resetCount w { wM = excPlaneStart (excNew nX nY), wAuto = True, wCut = False, wMsg = ["a plane wave runs from the left"] }

resetCount :: World -> World
resetCount w = w { wTurns = 0, wPrev = False, wLastUp = Nothing, wPeriod = Nothing }

cutLower, shockAll :: Exc -> Exc
cutLower m = excClear False (\_ j -> j >= eNy m `div` 2) m       -- 下半分を静止にもどす
shockAll = excSet (\_ _ -> True)                                 -- 全部のマスを一度に興奮させる

main :: IO ()
main = runSketch (sketch "97-09 Reentry spiral" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ _ w -> pure (if wPaused w then w else finish (foldl' one w [1 .. stepsPerFrame]))
  , skDraw  = draw
  , skEvent = event }

one :: World -> Int -> World
one w0 _
  | up && not (wPrev w) && wCut w && Just n /= wShock w =        -- ◎ のマスが興奮に変わった回数 = 渦が回った回数
      w { wPrev = up, wTurns = wTurns w + 1, wLastUp = Just n, wPeriod = maybe (wPeriod w) (\q -> Just (i2d (n - q) * excDt)) (wLastUp w) }
  | otherwise = w { wPrev = up }
  where
    m = excStep (wM w0)
    w | wAuto w0 && not (wCut w0) && excU m (nX `div` 2) (nY `div` 2) > 0.5 =
          resetCount w0 { wM = cutLower m, wCut = True, wMsg = ["lower half of the wave erased:", "the broken end curls around"] }
      | otherwise = w0 { wM = m }
    n = eN (wM w)
    up = excU (wM w) probeX probeY > 0.5

finish :: World -> World
finish w
  | wAuto w && quiet > 360 = restart w1       -- 自動のときは、静かになって 6 秒ほどでやり直す
  | quiet == 1 = w1 { wMsg = maybe ["the wave reached the edge and ended"] (const ["after the shock, all excitation ended"]) (wShock w) }
  | otherwise = w1
  where
    m = wM w
    quiet = if U.all (<= 0.05) (eU m) then wQuiet w + 1 else 0
    fr = U.snoc (wFrac w) (100 * i2d (excCount m) / i2d (nX * nY))
    w1 = w { wQuiet = quiet, wFrac = U.drop (U.length fr - 600) fr }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Reentry: a broken wave curls into a spiral that keeps turning (model)"
  "P plane wave   C erase the lower half (cut the wave)   D excite everything at once (idea of defibrillation, model)   R from the start   click: stimulate   space pause/run   S save (SVG)"
  [ excPaint ox oy px m
  , Color (col linec) (frameTL 1 ox oy (i2f nX * px) (i2f nY * px))
  , ringAt ink cx cy 12 1.5
  , ringAt ink cx cy 4 1.5
  , note "red = excited, blue-violet = refractory, dark = resting. The wave end keeps entering recovered tissue" ox (oy + i2f nY * px + 22) dimc 14
  , note "what happens now" x0 128 ink 14
  , notes x0 150 19 ambc (wMsg w)
  , note ("time t = " ++ fmtN (i2d (eN m) * excDt) 0 ++ " (" ++ show (eN m) ++ " steps)") x0 208 ink 14
  , note ("excited cells: " ++ show (excCount m)) x0 230 ink 14
  , note ("waves past the ring: " ++ show (wTurns w)) x0 262 cyanc 15
  , note ("time per turn: " ++ maybe "-" (\t -> fmtN t 0 ++ " (model units)") (wPeriod w)) x0 284 cyanc 14
  , maybe Blank (\t -> notes x0 304 17 dimc ["about " ++ fmtN (t * 250 / xrApd excMeasure / 1000) 1 ++ " s if one excitation", "is taken as 250 ms"]) (wPeriod w)
  , plotAxes g "time -> (right = now)" "excited part of the sheet [%]" [] [0, 50, 100]
  , drawCurve g (wFrac w) redc 2 i2d
  , notes x0 566 19 dimc ["The spiral needs no more stimulus.", "D: everything is excited at once,", "then refractory at once: the wave", "has nowhere to go (graph jumps to", "100 %, then falls to 0)."]
  , notes x0 670 19 (if wAuto w then dimc else ambc) (if wAuto w then ["auto: starts again when quiet"] else ["manual: P wave, C cut, D stop"])
  , notes x0 694 18 dimc ["Not a picture of how real treatment", "works or how well."] ]
  where
    m = wM w
    cx = ox + (i2f probeX + 0.5) * px
    cy = oy + (i2f probeY + 0.5) * px
    x0 = 925
    g = G (x0 + 40) 362 280 144 0 600 0 100

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (x, y) <- clickAt env ev =
      let { i = floor ((x - ox) / px); j = floor ((y - oy) / px) }
      in pure $! if i >= 0 && i < nX && j >= 0 && j < nY then w { wM = excStim i j 3 m, wAuto = False } else w
  | otherwise = case keyDown ev of
      Just (KC 'p') -> pure w { wM = excPlaneStart m, wAuto = False, wShock = Nothing, wMsg = ["a plane wave from the left;", "press C when it is in the middle"] }
      Just (KC 'c') -> pure (resetCount w { wM = cutLower m, wCut = True, wAuto = False, wShock = Nothing, wMsg = ["lower half of the wave erased"] })
      Just (KC 'd') -> pure w { wM = shockAll m, wShock = Just (eN m), wMsg = ["whole sheet excited at once (model)"] }
      Just (KC 'r') -> pure (restart w { wShock = Nothing })
      Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
      Just (KC 's') -> saveSvg "reentry_spiral" env (draw env w) >> pure w
      _ -> pure w
  where m = wM w

-- ---------- やってみよう ----------
-- 1. R ではじめから見よう。波を切った端は、どちら向きに曲がっていく？ なぜ切らない波は渦にならない？
-- 2. 渦が回っているとき D を押そう。グラフはどう動く？ そのあと P を押すと、波はふつうに進む？
-- 3. D のかわりに、渦の近くを 1 か所だけクリックして止められる？ 何回かタイミングを変えて試そう
-- 4. P → C のタイミングを変えよう（波が左のふちを出てすぐ／右のふちの近く）。渦ができないのはどんなとき？
-- 5. ★ excEps（道具の中）を 0.02 にすると、渦の 1 周の時間と大きさはどう変わる？

-- ---- 自己テスト（64 × 64 の小さなシートで）
selfTest :: [(String, Bool)]
selfTest =
  [ ("切った波は渦になって回りつづける（3600 ステップで ◎ が " ++ show (length ups) ++ " 回興奮、最後も興奮 " ++ show (excCount m) ++ " マス）", cut && length ups >= 3 && excCount m > 20)
  , ("1 周の時間はほぼ一定（" ++ fmtN (i2d p1 * excDt) 0 ++ " と " ++ fmtN (i2d p2 * excDt) 0 ++ "、差 10% 以内）", length ups >= 3 && p1 > 100 && i2d (abs (p1 - p2)) < 0.1 * i2d p1)
  , ("全体を一度に興奮させると（" ++ show (n * n) ++ " マス全部）、" ++ show dead ++ " ステップで興奮が 0 になり、そのあと 1200 ステップも静か", excCount shocked == n * n && dead > 0 && still && excCount rest2 == 0)
  , ("切らない平らな波は右のふちで消える（途中は興奮 " ++ show (excCount mid) ++ " マス、2000 ステップ後は 0）", excCount mid > 100 && excCount m2 == 0)
  , ("止まったあと、じゅうぶん待てば平らな波はまた右まで伝わる", snd (excRun 1200 (\q h -> (q, h || excU q 56 32 > 0.5)) (excPlaneStart (excSteps 1500 rest2)) False))
  , ("同じ手順なら同じ結果（1e-6 に丸めたハッシュが一致）。切らない場合とはちがう", hashOf m == hashOf m3 && ups == ups3 && hashOf m2 /= hashOf m) ]
  where
    n = 64
    start = excPlaneStart (excNew n n)
    -- 切った波 → 渦：◎ が外からの刺激なしで 3 回以上、興奮しなおす
    spiral () = excRun 3600 watch start (False, False, [])
    watch q0 (c, prev, us) =
      let now = not c && excU q0 32 32 > 0.5
          q = if now then cutLower q0 else q0
          c' = c || now
          up = excU q 16 16 > 0.5
      in (q, (c', up, if up && not prev && c' then eN q : us else us))
    (m, (cut, _, upsR)) = spiral ()
    (m3, (_, _, ups3R)) = spiral ()
    ups = reverse upsR
    ups3 = reverse ups3R
    p1 = at' ups 1 0 - at' ups 0 0
    p2 = at' ups 2 0 - at' ups 1 0
    -- 全体を一度に興奮 → 止まる。そのまま静かなまま
    shocked = shockAll m
    (rest1, (_, dead)) = excRun 800 (\q (k, d) -> (q, (k + 1, if d < 0 && excCount q == 0 then k else d))) shocked (1, -1 :: Int)
    (rest2, (_, still)) = excRun 1200 (\q (k, ok) -> (q, (k + 1 :: Int, ok && (k `mod` 100 /= 0 || excCount q == 0)))) rest1 (0, True)
    mid = excSteps 401 start
    m2 = excSteps 1599 mid
    hashOf q = valHash (U.toList (eU q))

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

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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
