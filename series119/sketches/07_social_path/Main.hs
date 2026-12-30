-- ============================================
-- 07 遠回りの礼儀 ─ いちばん短い道は、立ち話の輪のまん中を通る道かもしれない。不快さの地図を「歩くと高くつく場所」として足すと、少し遠回りの道が選ばれる。
-- 費用 = 道の長さ + 重み × 通った所の不快さ。重み 0 なら最短の道。重みを上げるほど、長くなり、不快さはへる。どこがちょうどよいかは、人が決めること。
-- 道は、格子の上の A*（見積もりは、まっすぐな長さ）で、いちばん安いものを見つける。しくみはシリーズ 21 の 07 で。不快さの地図は、この教材で決めた模型。
-- ← → 遠回りの重み　立ち話の輪をドラッグ　クリック 行き先　N 別の広場　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nX, nY :: Int                                 -- 16 m × 11 m の広場
nX = 64
nY = 44

cellS :: Double
cellS = 0.25

ladder :: [Double]                            -- 自動でくらべる重み
ladder = [0, 0.5, 1, 2, 4, 8, 16]

-- ---- 広場：立ち話の輪と、ベンチ・花だん。輪の人は、まん中を向く
data Grp = Grp { ox, oy :: !Double, num :: !Int, spin :: !Double, wear :: !Int, rad :: !Double }

data Field = Field { dis :: !(U.Vector Double), shut :: !(U.Vector Bool) }

walls :: [(Double, Double, Double, Double)]
walls = [(2.2, 1.2, 1.8, 0.75), (13, 2, 0.75, 1.8), (7, 9.6, 2.4, 0.6)]

makePlaza :: Int -> [Grp]
makePlaza seed = withSeed (seed * 37) (mapM one [(5, 5.2), (8.4, 6.4), (11.6, 4.7), (8.2, 2.3), (5, 8.8), (12.2, 8.8)])
  where one (cx, cy) = do { n <- fmap (+ 2) (rndInt 3); a <- rnd; b <- rnd; t <- rnd; c <- rndInt 8; pure (Grp (cx + 0.7 * (a - 0.5)) (cy + 0.7 * (b - 0.5)) n (t * 6) c (0.62 + 0.05 * i2d n)) }

folkOf :: Grp -> [(Double, Double, Double)]
folkOf g = [ (ox g + rad g * cos a, oy g + rad g * sin a, a + pi) | i <- [0 .. num g - 1], let a = spin g + i2d i / i2d (num g) * 2 * pi ]

makeField :: [Grp] -> Field                   -- 不快さ：1 人ずつのたまご形 + 輪のまん中。人の体と家具は通れない
makeField gs = Field (U.generate (nX * nY) (value . centre)) (U.generate (nX * nY) (closed . centre))
  where
    ps = concatMap folkOf gs
    value (x, y) = sumOf [ discomfort a b t 1.6 x y | (a, b, t) <- ps ] + sumOf [ exp (-0.5 * d * d) | g <- gs, let d = hyp (ox g - x) (oy g - y) / (rad g * 0.9) ]
    closed (x, y) = or [ hyp (a - x) (b - y) < 0.42 | (a, b, _) <- ps ] || or [ x > a - 0.3 && x < a + w + 0.3 && y > b - 0.3 && y < b + h + 0.3 | (a, b, w, h) <- walls ]

centre :: Int -> P2                           -- ますの番号 → まん中の場所（m）
centre c = let (y, x) = c `divMod` nX in ((i2d x + 0.5) * cellS, (i2d y + 0.5) * cellS)

idx :: P2 -> Int                              -- 場所 → ますの番号
idx (x, y) = clampI (floorI (y / cellS)) 0 (nY - 1) * nX + clampI (floorI (x / cellS)) 0 (nX - 1)

data Route = Route { wayR :: Way, bad :: !Double, pts :: [P2] }     -- bad = 道にそって足した不快さ

go :: Field -> P2 -> P2 -> Double -> Maybe Route               -- 重み gain の道
go m a b gain = fmap (\r -> Route r (along (wP r)) (map centre (wP r))) (gridPath nX nY cellS (U.map (* gain) (dis m)) (shut m U.// [(idx a, False), (idx b, False)]) (idx a) (idx b) True)
  where along p = sumOf [ cellS * (if u `mod` nX /= v `mod` nX && u `div` nX /= v `div` nX then sqrt 2 else 1) * (dis m U.! u + dis m U.! v) / 2 | (u, v) <- zip p (drop 1 p) ]

data World = World { gain :: !Double, seedN :: !Int, plaza :: [Grp], field :: !Field, trip :: !(Maybe Route), goal :: !P2, clock, ride :: !Double, curve :: [Maybe Route], held :: !Int, auto :: !Bool }

start07 :: World                              -- held：0 なし、1 つまみ、10 + i 立ち話の輪 i
start07 = fresh (World 0 1 [] (makeField []) Nothing (0, 0) 0 0 [] 0 True)

from0 :: P2
from0 = (1, 5.4)

fresh, remap', route :: World -> World
fresh w = remap' w { plaza = makePlaza (seedN w), goal = (15, 5.6) }
remap' w = route w { field = makeField (plaza w), curve = [] }
route w = w { trip = go (field w) from0 (goal w) (gain w), ride = 0 }

main :: IO ()
main = runSketch (sketch "119-07 A polite detour" start07)
  { skBack = col conc
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "social-path" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = case trip w1 of
    Just r | ride w1 > wLen (wayR r) + 1.8 -> if not (auto w1) then route w1 else
               let { k = (maybe (-1) id (elemIndex (gain w1) ladder) + 2) `mod` length ladder; w2 = w1 { gain = at' ladder k 0 } }
               in if k < 2 then remap' w2 { seedN = seedN w2 + 1, plaza = makePlaza (seedN w2 + 1) } else route w2
    Nothing | ride w1 > 3 -> (if auto w1 then fresh w1 { seedN = seedN w1 + 1 } else w1) { ride = 0 }
    _ -> w1
  where
    k0 = length (curve w0)
    !next = if k0 < length ladder then [go (field w0) from0 (goal w0) (at' ladder k0 0)] else []
    w1 = w0 { clock = clock w0 + dt, ride = ride w0 + dt * 1.7, curve = curve w0 ++ next }

parkBox, sideBox :: Env -> Box
parkBox env = (30, 82, min (envW env * 0.66) (h * 16 / 11), h) where h = envH env - 130
sideBox env = let (x, y, w, h) = parkBox env in (x + w + 18, y, envW env - w - 78, h)

gainKnob :: Env -> Knob
gainKnob env = let (x, y, w, h) = sideBox env in Knob (x + 20) (y + 58 + h * 0.4 + 94) (w - 40) 0 16

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = if knobHit (gainKnob env) p then drag p m { held = 1 } else if inBox p (parkBox env) then press p else w
  | releaseOf ev = w { held = 0 }
  | motionOf ev = drag (mouseP env) w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start07
      ArrR -> route m { gain = min 16 (gain w + (if gain w >= 4 then 2 else 0.5)) }
      ArrL -> route m { gain = max 0 (gain w - (if gain w > 4 then 2 else 0.5)) }
      Ch 'n' -> fresh m { seedN = seedN w + 1 }
      _ -> w
  where
    m = w { auto = False }
    v = fitView (parkBox env) 16 11
    press p = let { x = unX v (fst p); y = unY v (snd p); g = (clampv x 0.3 15.7, clampv y 0.3 10.7) } in
      case [ i | (i, q) <- ixs (plaza w), hyp (ox q - x) (oy q - y) < 1 ] of
        (i : _) -> m { held = 10 + i }
        [] -> if shut (field w) U.! idx g then m else route m { goal = g, curve = [] }
    drag p u
      | held u == 1 = (route u { gain = i2d (jsRound (knobValue (gainKnob env) p * 2)) / 2 }) { ride = ride u }
      | held u >= 10 = (remap' u { plaza = modifyAt (held u - 10) (\g -> g { ox = clampv (unX v (fst p)) 1 15, oy = clampv (unY v (snd p)) 1 10 }) (plaza u) }) { ride = ride u }
      | otherwise = u

scene :: Env -> World -> Picture
scene env w = view env
  [ asaBg env
  , hudTitle env "A polite detour" "LEFT RIGHT weight of the detour   drag a talking group   click: destination   N another plaza   A auto   R restart   S save"
  , park (parkBox env) w, side env w
  , note env "The map of discomfort is a model. No calculation decides how large the weight should be"
  , autoBadge env (auto w), drawSelfTest env ]

park :: Box -> World -> Picture
park b@(x, y, w, _) s = Pictures
  [ clipB b 10 (
      [ floorTiles b v, heatMap (mX v 0, mY v 0, mL v 16, mL v 11) nX nY (\i j -> heatCol (0.62 * dis (field s) U.! (j * nX + i))) ]
      ++ [ benchTop v a c p q | (a, c, p, q) <- walls ] ++ [ treeTop v 0.8 0.9 0.8, treeTop v 15.1 10.1 0.9, treeTop v 0.9 10 0.7 ]
      ++ [ line' 150 3 dimc r | Just (Just r) <- [listToMaybe (curve s)] ] ++ [ line' 255 6 orng r | Just r <- [trip s] ]
      ++ [ personTop v a c t (fukuOf (wear g + i * 3)) Nothing | g <- plaza s, (i, (a, c, t)) <- ixs (folkOf g) ]
      ++ [ ringAt 255 3 orng (mX v (fst (goal s))) (mY v (snd (goal s))) (mL v (0.6 + 0.1 * sin (clock s * 4))) ]
      ++ [ robotTop v ax ay (if ride s < wLen (wayR r) - 0.5 then atan2 (zy - ay) (zx - ax) else at0) | Just r <- [trip s], let { (ax, ay, at0) = alongPts (pts r) (ride s); (zx, zy, _) = alongPts (pts r) (ride s + 0.5) } ])
  , case trip s of
      Nothing -> sayTag b "no way to the destination" (x + w / 2) (y + 60) badc
      Just r | dis (field s) U.! idx (ax, ay) > 0.6 && ride s < wLen (wayR r) -> sayTag b "disturbing the talk" (mX v ax) (mY v ay - mL v 0.36) umed
        where (ax, ay, _) = alongPts (pts r) (ride s)
      _ -> Blank ]
  where
    v = fitView b 16 11
    line' a wt c r = linePA a wt c [ (mX v p, mY v q) | (p, q) <- pts r ]

side :: Env -> World -> Picture
side env s = Pictures (
  [ sheet x y w h "Trade-off of length and discomfort"
  , plotAxes g "length of the way (m)" "total discomfort on the way" (takeWhile (<= x1) [ i2d (ceiling x0 + 2 * i) | i <- [0 .. ceiling ((x1 - x0) / 2) :: Int] ]) [0, top / 2, top]
  , linePA 255 1.5 dimc [ (gX g (wLen (wayR r)), gY g (bad r)) | r <- ls ] ]
  ++ dots Nothing (zip ladder (curve s))
  ++ [ dotA 255 orng (gX g (wLen (wayR r))) (gY g (bad r)) 15 | Just r <- [trip s], gain s `notElem` ladder ]
  ++ [ say "number at a dot = weight" (x + 16) (yk - 38) dimc 14 L, drawKnob kn (held s == 1) (gain s) "weight of the detour" (fmtN (gain s) 1) ]
  ++ concat [ [ say "way now" (x + 16) yy ink 14 L, say (fmtN (wLen (wayR r)) 1 ++ " m") (x + w - 16) yy ornd 15 R ]
              ++ concat [ [ say "more than the shortest" (x + 16) (yy + 25) ink 14 L, say ("+ " ++ fmtN (wLen (wayR r) - wLen (wayR a)) 1 ++ " m") (x + w - 16) (yy + 25) ink 15 R
                          , say "discomfort" (x + 16) (yy + 50) ink 14 L, say (fmtN (bad a) 1 ++ " -> " ++ fmtN (bad r) 1) (x + w - 16) (yy + 50) umed 15 R ] | Just (Just a) <- [listToMaybe (curve s)] ] | Just r <- [trip s] ]
  ++ [ sayBox "grey = the shortest way. Lower right: longer but quieter ways. Every dot is the cheapest way for its weight." (x + 16) (yy + 78) (w - 32) dimc | h > 590 ])
  where
    (x, y, w, h) = sideBox env
    ls = [ r | Just r <- curve s ]
    xs = [ wLen (wayR r) | r <- ls ]
    x0 = if null xs then 13 else i2d (floorI (minOf xs)) - 0.5
    x1 = if null xs then 20 else i2d (ceiling (maxOf xs + 0.5) :: Int)
    top = max 1 (i2d (ceiling (maxOf (0 : map bad ls) * 1.1) :: Int))
    g = G (x + 44) (y + 58) (w - 64) (h * 0.4) x0 x1 0 top
    kn = gainKnob env
    yk = ky kn
    yy = yk + 38
    dots _ [] = []
    dots past ((_, Nothing) : r) = dots past r
    dots past ((l, Just q) : r) =
      let { a = gX g (wLen (wayR q)); b = gY g (bad q); on = l == gain s; far = maybe True (\(c, d) -> sqrt ((a - c) ^ (2 :: Int) + (b - d) ^ (2 :: Int)) > 20) past }
      in dotA 255 (if on then orng else sora) a b (if on then 15 else 9) : [ say (if l == 0.5 then "0.5" else fmtN l 0) (a + 9) (b - 8) ink 14 L | far ] ++ dots (if far then Just (a, b) else past) r

-- ---------- やってみよう ----------
-- 1. 重み 0 の道は、どの輪のまん中を通る？
-- 2. ← → で、「これくらいなら遠回りしてよい」と思う重みを決めよう。となりの人と同じ？
-- 3. 輪をドラッグして、どう置いても横切るしかない広場を作れる？
-- 4. ロボットが急いでいるとき、重みを下げてよい？ だれが決める？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの重みでも道が見つかり、通れないますを通らない", length allR == length ladder && and [ not (shut m U.! c) | r <- allR, c <- drop 1 (reverse (drop 1 (reverse (wP (wayR r))))) ])
  , ("A* の費用は、見積もりなしで全部調べた答え（ダイクストラ法）と同じ", and [ case (find' g True, find' g False) of { (Just u, Just v) -> near (wCost u) (wCost v) 1e-9 && wSeen u <= wSeen v; _ -> False } | g <- [0, 2, 8] ])
  , ("何もない広場では、格子でいちばん短い長さになる", maybe False (\r -> near (wLen (wayR r)) (cellS * (32 - 12 + 12 * sqrt 2)) 1e-9) (go (Field (U.replicate (nX * nY) 0) (U.replicate (nX * nY) False)) (1, 1) (9, 4) 0))
  , ("重みを上げると、長さはへらず、不快さはふえない", and (zipWith (\p r -> wLen (wayR r) >= wLen (wayR p) - 1e-9 && bad r <= bad p + 1e-9) allR (drop 1 allR)))
  , ("この広場では、重み 4 で不快さが半分より小さくなる", case (take 1 allR, take 1 (drop 4 allR)) of { ([a], [r]) -> bad r < 0.5 * bad a && wLen (wayR r) > wLen (wayR a); _ -> False })
  , ("費用 = 長さ + 重み × 不快さ", length allR == length ladder && and [ near (wCost (wayR r)) (wLen (wayR r) + g * bad r) 1e-6 | (g, r) <- zip ladder allR ])
  , ("同じ広場なら同じ道", fmap (wP . wayR) (go (makeField (makePlaza 1)) a0 b0 4) == fmap (wP . wayR) (listToMaybe (drop 4 allR))) ]
  where
    m = makeField (makePlaza 1)
    (a0, b0) = (from0, (15, 5.6))
    allR = mapMaybe (go m a0 b0) ladder
    find' g h = gridPath nX nY cellS (U.map (* g) (dis m)) (shut m) (idx a0) (idx b0) h

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（朝の駅前：うすいコンクリート、洗った空、だいだいのロボット、街路樹）
type RGB = (Float, Float, Float)

conc, skyw, panelc, ink, dimc, linec, orng, ornd, leaf, leafd, sora, sorad, ume, umed, yama, okc, badc :: RGB
conc = (230, 230, 224)                        -- 広場の床
skyw = (196, 222, 240)                        -- 朝の空
panelc = (252, 252, 249)                      -- 白い板
ink = (38, 50, 66)                            -- 文字
dimc = (88, 98, 108)                          -- 小さい文字
linec = (207, 211, 208)
orng = (238, 110, 30)                         -- ロボットのだいだいと、文字用のこいだいだい
ornd = (178, 72, 8)
leaf = (92, 150, 90)
leafd = (48, 104, 58)
sora = (66, 128, 182)
sorad = (36, 92, 148)
ume = (198, 74, 112)
umed = (160, 40, 80)
yama = (230, 176, 50)
okc = (30, 108, 66)
badc = (180, 32, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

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

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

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

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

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

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, cardBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = Pictures [roundA 255 (244, 246, 244) 6 x y w h, Color (col linec) (poly (roundPts 6 x y w h))]
cardBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 朝の広場：左上から空の色がうすくかかる（ふつうの大きさのときは 1 回だけ作って使いまわす）
asaBg :: Env -> Picture
asaBg env = if envW env == 1280 && envH env == 800 then asa1280 else asaOf (envW env) (envH env)

asa1280 :: Picture
asa1280 = asaOf 1280 800

asaOf :: Float -> Float -> Picture
asaOf w h = gradPoly 72 (0, 0) (w * 0.5, h * 0.8) (\t -> col (mixCol skyw conc t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（駅の案内板のように）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 orng 38 31 18, dotA 255 panelc 38 31 8, say t 56 39 ink 20 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then ornd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い板（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (60, 80, 100) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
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

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 sora (kx k) (ky k) x (ky k), dotA 255 (if hold then orng else sora) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe (reverse [ i | (i, k) <- ixs ks, knobHit k p ])
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 広場を上から見る：(oX, oY) = 広場の原点が画面のどこか、oK = 1 m が何ピクセルか
data View = View { oX, oY, oK :: !Double }

mX, mY :: View -> Double -> Float             -- 広場（m）→ 画面
mX v x = d2f (oX v + x * oK v)
mY v y = d2f (oY v + y * oK v)

unX, unY :: View -> Float -> Double           -- 画面 → 広場（m）
unX v sx = (f2d sx - oX v) / oK v
unY v sy = (f2d sy - oY v) / oK v

mL :: View -> Double -> Float                 -- 長さ（m）→ ピクセル
mL v r = d2f (r * oK v)

fitView :: Box -> Double -> Double -> View    -- 広さ wm × hm メートルを、窓にちょうど入れる
fitView (x, y, w, h) wm hm = View (f2d x + (f2d w - wm * k) / 2) (f2d y + (f2d h - hm * k) / 2) k
  where k = min (f2d w / wm) (f2d h / hm)

clipB :: Box -> Float -> [Picture] -> Picture -- 絵を、窓の中だけに
clipB (x, y, w, h) r = clipBox x y w h r

floorTiles :: Box -> View -> Picture          -- 1 m ごとの敷石
floorTiles = floorTilesC (238, 238, 232)

floorTilesC :: RGB -> Box -> View -> Picture
floorTilesC c (x, y, w, h) v = Pictures (
  boxA 255 c x y w h
  : [ ln [(p, y), (p, y + h)] | i <- [ceiling (unX v x) .. ceiling (unX v (x + w)) - 1 :: Int], let p = mX v (i2d i) ]
  ++ [ ln [(x, p), (x + w, p)] | j <- [ceiling (unY v y) .. ceiling (unY v (y + h)) - 1 :: Int], let p = mY v (i2d j) ])
  where ln = Color (colA 41 (120, 130, 135)) . Line

-- ---- 絵の道具：人・ロボット・木（上から見た形）。th = 向き（ラジアン）
fukuOf :: Int -> RGB                          -- 服の色（色に意味はない）
fukuOf i = at' [(92, 126, 160), (150, 120, 160), (196, 150, 96), (108, 150, 134), (172, 108, 104), (120, 128, 140), (206, 180, 110), (88, 110, 118)] (i `mod` 8) ink

dropShade :: View -> Double -> Double -> Double -> Picture     -- 朝の長い影
dropShade v x y r = Color (colA 43 (52, 76, 108)) (Polygon ([ (a + q * cos t, b + q * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ] ++ [ (a + dx + q * cos t, b + dy + q * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ]))
  where { a = mX v x; b = mY v y; q = mL v (r * 0.85); dx = mL v (r * 2.6); dy = mL v (r * 1.7); th = atan2 dy dx }

personTop :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture    -- 人：足・肩・頭。明るい三角が前。最後は歩みの位相
personTop v x y th c gait = Pictures [dropShade v x y 0.17, personBody v x y th c gait]

personBody :: View -> Double -> Double -> Double -> RGB -> Maybe Double -> Picture   -- 影なし
personBody v x y th c gait = turnAt (mX v x) (mY v y) th (
  concat [ [ell 255 foot q (-0.09 * k) (0.24 * k) (0.1 * k), ell 255 foot (-q) (0.09 * k) (0.24 * k) (0.1 * k)] | Just g <- [gait], let q = d2f (sin g) * 0.13 * k ]
  ++ [ ell 255 c 0 0 (0.27 * k) (0.5 * k), ell 255 (74, 62, 58) (0.01 * k) 0 (0.23 * k) (0.22 * k), polyA 255 (255, 240, 214) [(0.2 * k, 0), (0.09 * k, -0.06 * k), (0.09 * k, 0.06 * k)] ])
  where { k = d2f (oK v); foot = (70, 76, 86) }

robotTop :: View -> Double -> Double -> Double -> Picture      -- ロボット：まるい体と、前の 2 つの灯り
robotTop v x y th = robotLit v x y th 1 1

robotLit :: View -> Double -> Double -> Double -> Double -> Double -> Picture        -- 灯りの明るさ 0〜1 と、大きさの倍率つき
robotLit v x y th lit sz = Pictures [ dropShade v x y (0.24 * sz), turnAt (mX v x) (mY v y) th
  [ roundA 255 (60, 66, 76) (0.05 * k) (-0.14 * k) (-0.31 * k) (0.28 * k) (0.62 * k), dotA 255 orng 0 0 (0.56 * k), dotA 255 (255, 246, 232) (-0.03 * k) 0 (0.36 * k)
  , roundA 255 ink (0.05 * k) (0.06 * k) (-0.15 * k) (0.12 * k) (0.3 * k), dotA 255 eye (0.12 * k) (-0.075 * k) (0.07 * k), dotA 255 eye (0.12 * k) (0.075 * k) (0.07 * k) ] ]
  where { k = d2f (oK v * sz); eye = mixCol (120, 160, 170) (150, 240, 255) lit }

treeTop :: View -> Double -> Double -> Double -> Picture       -- 街路樹
treeTop v x y r = Pictures (dropShade v x y (r * 0.6)
  : [ ell 225 (mixCol leaf (if odd i then (150, 188, 110) else leafd) 0.35) (mX v (x + q * cos a)) (mY v (y + q * sin a)) (mL v (r * 1.05)) (mL v r)
    | i <- [0 .. 8 :: Int], let { a = i2d i * 2.4 + x * 3; q = r * (0.25 + 0.5 * jsRem (i2d i * 0.37 + y) 1) } ])

benchTop :: View -> Double -> Double -> Double -> Double -> Picture
benchTop v x y w h = Pictures [ roundA 40 (52, 76, 108) 4 (a + 5) (b + 4) p q, roundA 255 (188, 152, 108) 4 a b p q, if w > h then ln a (b + q / 2) (a + p) (b + q / 2) else ln (a + p / 2) b (a + p / 2) (b + q) ]
  where { a = mX v x; b = mY v y; p = mL v w; q = mL v h; ln = seg 255 1 (150, 116, 78) }

sayTag :: Box -> String -> Float -> Float -> RGB -> Picture    -- ふきだしの札。(x, y) = 下のまん中。窓からはみ出さないように寄せる
sayTag (bx, _, bw, _) s x y c = Pictures [ roundA 255 panelc 12 (cx - w / 2) (y - 30) w 24, polyA 255 panelc [(cx - 5, y - 7), (cx + 5, y - 7), (cx, y)], say s cx (y - 13) c 14 C ]
  where { w = textW s 14 + 18; cx = max (bx + w / 2 + 3) (min (bx + bw - w / 2 - 3) x) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture      -- 矢印（太さ、先の大きさ）
arrowTo x1 y1 x2 y2 c wt s0
  | l < 1 = Blank
  | otherwise = Pictures [ seg 255 (max 1.3 wt) c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), polyA 255 c [(x2, y2), (x2 - ux * s - uy * s * 0.5, y2 - uy * s + ux * s * 0.5), (x2 - ux * s + uy * s * 0.5, y2 - uy * s - ux * s * 0.5)] ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }

dashRing :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture              -- 点線の円（透明度、太さ、色、中心、直径）
dashRing a wt c x y d = dashArc a wt c x y d 0 (2 * pi)

dashArc :: Float -> Float -> RGB -> Float -> Float -> Float -> Double -> Double -> Picture
dashArc a wt c x y d t0 t1 = Pictures [ linePA a wt c [ (x + d / 2 * d2f (cos t), y + d / 2 * d2f (sin t)) | q <- [0, 0.27, 0.55 :: Double], let t = t0 + (i2d i + q) * h ] | i <- [0 .. n - 1] ]
  where { n = max 3 (min 90 (jsRound (f2d d / 2 * abs (t1 - t0) / 12))); h = (t1 - t0) / i2d n }
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where d = jsRem (a - b) (2 * pi)

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)

-- 割った余り。符号は割られる数にそろう（p5.js の % と同じ。C の fmod を使う）
foreign import ccall unsafe "math.h fmod" cFmod :: Double -> Double -> Double

jsRem :: Double -> Double -> Double
jsRem = cFmod
-- ---- 地図の色ぬり：窓を nx × ny のますに分けて計算し、なめらかに引きのばす。色は (赤, 緑, 青, こさ 0〜255)
heatMap :: Box -> Int -> Int -> (Int -> Int -> (Double, Double, Double, Double)) -> Picture
heatMap (x, y, w, h) nx ny colAt = bs `seq` Translate (x + w / 2) (y + h / 2) (Scale (w / i2f px) (negate h / i2f py) (Bitmap (rememberBitmap (bitmapDataOfByteString px py (BitmapFormat TopToBottom PxRGBA) bs False) bs)))
  where
    shrink = max 3 (sqrt (w * h / 48000))     -- 1 画素の大きさ（ぜんぶで 5 万画素まで）
    px = max nx (floor (w / shrink)) :: Int
    py = max ny (floor (h / shrink)) :: Int
    cells = U.fromListN (nx * ny * 4) (concat [ [f r * a, f g * a, f b * a, a] | j <- [0 .. ny - 1], i <- [0 .. nx - 1], let { (r, g, b, a0) = colAt i j; a = f a0; f = d2f } ]) :: U.Vector Float
    axis n m = U.generate m (\p -> let { u = max 0 (min (i2f n - 1) ((i2f p + 0.5) * i2f n / i2f m - 0.5)); k = min (max 0 (n - 2)) (floor u) } in (k, u - i2f k)) :: U.Vector (Int, Float)
    (ax, ay) = (axis nx px, axis ny py)
    bs = BI.unsafeCreate (px * py * 4) (\ptr -> forM_ [0 .. py - 1] (\q -> do
      let { (j, v) = ay U.! q; j2 = min (ny - 1) (j + 1) }
      forM_ [0 .. px - 1] (\p -> do
        let { (i, u) = ax U.! p; i2 = min (nx - 1) (i + 1)
            ; g c = (1 - v) * ((1 - u) * U.unsafeIndex cells ((j * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j * nx + i2) * 4 + c)) + v * ((1 - u) * U.unsafeIndex cells ((j2 * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j2 * nx + i2) * 4 + c))
            ; !a = g 3; o = (q * px + p) * 4
            ; put c z = pokeByteOff ptr (o + c) (fromIntegral (max 0 (min 255 (truncate (z + 0.5) :: Int))) :: Word8) }
        if a <= 0.4 then put 0 0 >> put 1 0 >> put 2 0 >> put 3 0 else put 0 (g 0 / a) >> put 1 (g 1 / a) >> put 2 (g 2 / a) >> put 3 a)))
-- ---- 不快さの地図（この教材で決めた模型）：人の前だけ ff 倍に長い、たまご形の山。人の場所で 1、遠くで 0
sig0 :: Double                                -- ★ 横と後ろの広がり（m）
sig0 = 0.55

discomfort :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 人の場所、向き、前の長さ、しらべる場所
discomfort px py th ff x y = exp (-0.5 * (u * u / (su * su) + w * w / (sig0 * sig0)))
  where { dx = x - px; dy = y - py; c = cos th; s = sin th; u = dx * c + dy * s; w = dy * c - dx * s; su = if u > 0 then sig0 * ff else sig0 }

heatCol :: Double -> (Double, Double, Double, Double)          -- 不快さ 0〜1 の色（うすい桃 → 梅）
heatCol u0 = if u < 0.5 then (244 - 20 * u, 190 - 90 * u, 150 + 10 * u, 300 * u) else (244 - 60 * u, 178 - 130 * (u - 0.1), 160 - 40 * u, 130 + 80 * u)
  where u = clampv u0 0 1
-- ---- 格子の上の、費用がいちばん小さい道（A*。useH = False ならダイクストラ法と同じ）
data Way = Way { wP :: [Int], wCost, wLen, wSum :: !Double, wSeen :: !Int }        -- ますの番号の列、費用、長さ、上のせ費用の合計、しらべた数

gridPath :: Int -> Int -> Double -> U.Vector Double -> U.Vector Bool -> Int -> Int -> Bool -> Maybe Way
gridPath nx ny cell extra shut si gi useH   -- cell = ます目の幅（m）、extra = そのますの 1 m あたりの上のせ費用、shut = 通れない
  | gCost == 1 / 0 = Nothing
  | otherwise = Just (Way path gCost (sumOf (map fst legs)) (sumOf (map snd legs)) seen)
  where
    n = nx * ny
    (gy', gx') = gi `divMod` nx
    est i = if not useH then 0 else let { (y, x) = i `divMod` nx; a = i2d (abs (x - gx')); b = i2d (abs (y - gy')) } in cell * (max a b + (sqrt 2 - 1) * min a b)   -- 8 方向の格子での、まっすぐな長さ（多く見積もらない）
    (gCost, from, seen) = runST (do
      gs <- M.replicate n (1 / 0)
      fr <- M.replicate n (-1 :: Int)
      done <- M.replicate n False
      hf <- M.replicate (8 * n + 8) (0 :: Double)     -- 費用の小さい順に取り出す山（ヒープ）：費用と番号
      hi <- M.replicate (8 * n + 8) (0 :: Int)
      let swap a b = M.unsafeSwap hf a b >> M.unsafeSwap hi a b
          push m f i = M.unsafeWrite hf m f >> M.unsafeWrite hi m i >> up m
          up i = when (i > 0) (do { let { p = (i - 1) `div` 2 }; a <- M.unsafeRead hf p; b <- M.unsafeRead hf i; unless (a <= b) (swap p i >> up p) })
          down m i = do
            let { a = 2 * i + 1; b = a + 1; less p q = if p < m then (<) <$> M.unsafeRead hf p <*> M.unsafeRead hf q else pure False }
            l <- less a i
            let k1 = if l then a else i
            r <- less b k1
            let k2 = if r then b else k1
            unless (k2 == i) (swap i k2 >> down m k2)
          go !m !cnt
            | m == 0 = pure cnt
            | otherwise = do
                i <- M.unsafeRead hi 0
                swap 0 (m - 1)
                down (m - 1) 0
                d <- M.unsafeRead done i
                if d then go (m - 1) cnt else do
                  M.unsafeWrite done i True
                  if i == gi then pure (cnt + 1) else do
                    g0 <- M.unsafeRead gs i
                    m' <- foldM (relax i g0) (m - 1) around
                    go m' (cnt + 1)
          relax i g0 m (dx, dy)
            | bx < 0 || by < 0 || bx >= nx || by >= ny || U.unsafeIndex shut j || (diag && (U.unsafeIndex shut (y * nx + bx) || U.unsafeIndex shut (by * nx + x))) = pure m
            | otherwise = do
                d <- M.unsafeRead done j
                old <- M.unsafeRead gs j
                let c = g0 + cell * (if diag then sqrt 2 else 1) * (1 + (U.unsafeIndex extra i + U.unsafeIndex extra j) / 2)
                if d || c >= old then pure m else M.unsafeWrite gs j c >> M.unsafeWrite fr j i >> push m (c + est j) j >> pure (m + 1)
            where { (y, x) = i `divMod` nx; bx = x + dx; by = y + dy; j = by * nx + bx; diag = dx /= 0 && dy /= 0 }
      M.write gs si 0
      push 0 (est si) si
      cnt <- go 1 (0 :: Int)
      g <- M.read gs gi
      f <- U.freeze fr
      pure (g, f, cnt))
    around = [ (dx, dy) | dy <- [-1, 0, 1], dx <- [-1, 0, 1], dx /= 0 || dy /= 0 ]
    path = reverse (takeWhile (>= 0) (iterate (\i -> if i < 0 then -1 else from U.! i) gi))
    legs = [ (l, l * (extra U.! a + extra U.! b) / 2) | (a, b) <- zip path (drop 1 path), let l = cell * (if a `mod` nx /= b `mod` nx && a `div` nx /= b `div` nx then sqrt 2 else 1) ]
type P2 = (Double, Double)

alongPts :: [P2] -> Double -> (Double, Double, Double)         -- 折れ線にそって s 進んだ所（場所と向き）
alongPts pts s0 = case pts of
  [] -> (0, 0, 0)
  [(x, y)] -> (x, y, 0)
  _ -> go (zip pts (drop 1 pts)) s0
  where
    go ((((ax, ay)), (bx, by)) : r) s
      | s <= l || null r = let u = if l > 0 then clampv (s / l) 0 1 else 1 in (ax + (bx - ax) * u, ay + (by - ay) * u, atan2 (by - ay) (bx - ax))
      | otherwise = go r (s - l)
      where l = hyp (bx - ax) (by - ay)
    go [] _ = (0, 0, 0)

lenPts :: [P2] -> Double                      -- 折れ線の長さ
lenPts pts = sumOf (zipWith (\(ax, ay) (bx, by) -> hyp (bx - ax) (by - ay)) pts (drop 1 pts))
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
