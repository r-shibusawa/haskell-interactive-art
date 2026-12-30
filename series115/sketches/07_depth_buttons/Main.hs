-- ============================================
-- 07 空中のボタン ─ 空中に浮かぶボタンには、カチッという手ごたえがない。指の深さだけで「押した」を決めると、ふるえのせいで何度も押したことになる。
-- 工夫：押したと決める深さ（オン）と、もどったと決める深さ（オフ）を分ける（ヒステリシス）。すき間が、ふるえの幅（いちばん上から下まで）より大きければ、ふるえだけで 2 回押したことにはならない。
-- すき間を広げすぎると、浅くもどってすぐ押す「連打」が 1 回に数えられてしまう。
-- 指の動きは合成：押すつもり 24 回（うち連打 4 組）と、かすっただけ 6 回。深さやふるえは、この教材で決めた数。
-- ← → オンの深さ　↑↓ すき間　J ふるえ　N 別の指　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hz :: Double
hz = 90                                       -- 深さをはかる回数 [回/秒]

pressN, grazeN :: Int
pressN = 24                                   -- 押すつもりの回数（連打 4 組をふくむ）
grazeN = 6                                    -- かすっただけの回数

type Sig = U.Vector Double
data Want = Want { wFrom, wTo :: !Int, wOk :: !Bool }           -- 押すつもり（かすっただけなら False）の時間
data Score = Score { good, twice, missed, wrong :: !Int }       -- 正しく 1 回・2 回以上・のがした・かすっただけで反応

fingerOf :: Int -> Double -> (Sig, [Want])    -- 合成の指：深さ z [mm]（0 = ボタンの面、＋ = 押しこんだ深さ）と、押すつもりの時間
fingerOf sd jit = withSeed (700 + sd) $ do
  order <- shuffle (replicate 16 'p' ++ replicate 4 'd' ++ replicate grazeN 'g')
  plans <- mapM plan order
  let { (chunks, _, _, wants) = foldl' add ([], 0, -18, []) (concat plans ++ [Rest]); z = U.concat (reverse chunks) }
  js <- rndVec (U.length z)
  pure (U.zipWith (\v u -> v + (u - 0.5) * jit) z js, reverse wants)      -- ふるえは −jit/2 〜 +jit/2（上から下までの幅が jit）
  where
    shuffle xs = go (length xs - 1) (V.fromList xs)
      where go i v | i <= 0 = pure (V.toList v)
                   | otherwise = do { j <- rndInt (i + 1); go (i - 1) (V.update v (V.fromList [(i, v V.! j), (j, v V.! i)])) }
    plan o = case o of
      'p' -> do { d <- rndRange 18 34; t <- rndRange 0.1 0.35; pure [Rest, Push d (-18) t True] }
      'g' -> do { d <- rndRange 3 10; pure [Rest, Push d (-18) 0.12 False] }
      _ -> do { d <- rndRange 24 34; b <- rndRange 3 5.5; e <- rndRange 24 34; pure [Rest, Push d b 0.12 True, Push e (-18) 0.12 True] }
    add (cs, n, lastZ, ws) p = case p of
      Rest -> let c = U.replicate (length (takeWhile (\i -> i2d i < hz * 0.35) [0 :: Int ..])) (-18) in (c : cs, n + U.length c, -18, ws)
      Push d back t ok ->
        let n1 = jsRound (hz * 0.24)
            n2 = jsRound (hz * t)
            c = U.concat [ U.generate n1 (\i -> lastZ + (d - lastZ) * smooth01 (i2d (i + 1) / i2d n1)), U.generate n2 (\i -> d + 0.6 * sin (i2d i * 0.2)), U.generate n1 (\i -> d + (back - d) * smooth01 (i2d (i + 1) / i2d n1)) ]
        in (c : cs, n + U.length c, U.last c, Want n (n + U.length c) ok : ws)

data Part = Rest | Push !Double !Double !Double !Bool            -- 休む／押す（深さ、もどる深さ、止まる秒数、押すつもりか）

fires :: Sig -> Double -> Double -> [Int]     -- オン以上で「押した」、オフより浅くなったら「もどった」
fires z on off = reverse (snd (U.ifoldl' one (False, []) z))
  where one (!down, o) i v | not down && v >= on = (True, i : o)
                           | down && v < off = (False, o)
                           | otherwise = (down, o)

score :: [Want] -> [Int] -> Score
score ws ev = foldl' one (Score 0 0 0 0) ws
  where one r q = let n = length [ () | i <- ev, i >= wFrom q, i < wTo q ] in
          if not (wOk q) then (if n > 0 then r { wrong = wrong r + 1 } else r) else if n == 0 then r { missed = missed r + 1 } else if n == 1 then r { good = good r + 1 } else r { twice = twice r + 1 }

data World = World { onD, gap, jitW :: !Double, seed :: !Int, sig :: !Sig, wants :: ![Want], evs :: ![Int], cur :: !Score, sweep :: ![Score], tm, clock :: !Double, auto :: !Bool }

start07 :: World
start07 = make07 (World 16 0 6 1 U.empty [] [] (Score 0 0 0 0) [] 0 0 True)

make07, judge07 :: World -> World
make07 w = let (z, ws) = fingerOf (seed w) (jitW w) in judge07 w { sig = z, wants = ws }
judge07 w = w { evs = e, cur = score (wants w) e, sweep = [ score (wants w) (fires (sig w) (onD w) (onD w - g)) | g <- [0 .. 16] ] }
  where e = fires (sig w) (onD w) (onD w - gap w)

main :: IO ()
main = runSketch (sketch "115-07 A button in the air" start07)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | not (auto w) = w
  | a == b = w { clock = c }
  | otherwise = let (o, g, j) = at' [(16, 0, 6), (16, 7, 6), (16, 13, 6), (8, 7, 6), (16, 7, 12), (16, 0, 0)] (b `mod` 6) (16, 0, 6) in make07 w { clock = c, onD = o, gap = g, jitW = j }
  where w = w0 { tm = tm w0 + dt }
        c = clock w + dt
        (a, b) = (floorI (clock w / 7), floorI (c / 7))

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case keyOf ev of
  Ch 's' -> saveSvg "depth_buttons" env (scene env w) >> pure w
  Ch 'a' -> pure w { auto = not (auto w) }
  Ch 'r' -> pure start07
  ArrL -> pure (judge07 m { onD = max 4 (onD w - 1) })
  ArrR -> pure (judge07 m { onD = min 30 (onD w + 1) })
  ArrU -> pure (judge07 m { gap = min 16 (gap w + 1) })
  ArrD -> pure (judge07 m { gap = max 0 (gap w - 1) })
  Ch 'j' -> pure (make07 m { jitW = at' [0, 3, 6, 9, 12] ((fromMaybe (-1) (elemIndex (jitW w) [0, 3, 6, 9, 12]) + 1) `mod` 5) 6 })
  Ch 'n' -> pure (make07 m { seed = seed w + 1 })
  _ -> pure w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "A button in the air" ("LEFT RIGHT on-depth " ++ n0 (onD wd) ++ " mm   UP DOWN gap " ++ n0 (gap wd) ++ " mm   J tremor " ++ n0 (jitW wd) ++ " mm   N another finger   A auto   R restart   S save")
  -- ---- 左上：横から見た、空中のボタンと指
  , clipBox x y w h 16 ([ glassHouse x y w h 0.78, softDot bx by (h * 0.5) (if down then glass else dusk) (if down then 0.75 else 0.3), boxA 90 dusk bx (by - h * 0.27) (d2f (onD wd) * mm) (h * 0.54) ]
      ++ [ boxA 110 moss offX (by - h * 0.27) (d2f (gap wd) * mm) (h * 0.54) | gap wd > 0 ]
      ++ [ ell 120 (if down then glass else dusk) bx by 26 (h * 0.54), ellL 255 4 (if down then glass else ink) bx by 26 (h * 0.54), seg 255 2.5 badc onX (by - h * 0.3) onX (by + h * 0.3), say "on" onX (by - h * 0.33) badc 14 C ]
      ++ (if gap wd > 0 then [ seg 255 2.5 moss offX (by - h * 0.3) offX (by + h * 0.3), say "off" offX (by + h * 0.36 + 3) ink 14 C ] else [])
      ++ [ capSeg 255 26 skin (fx - 14) by (fx - 92) (by + 10), capSeg 255 56 skin (fx - 150) (by + 26) (fx - 300) (by + 60), capSeg 255 22 skin (fx - 110) (by + 34) (fx - 70) (by + 48), ell 255 (255, 224, 200) (fx - 8) (by - 2) 14 16 ]
      ++ [ ringAt (255 * (1 - 2 * d2f since)) 4 glass bx by (h * (0.4 + d2f since)) | since < 0.5 ] ++ [ potPlant (x + w * 0.9) (y + h * 0.95) (h * 0.6) (hitN `mod` 3) 0 ])
  , frameP x y w h
  , tag (x + 14) (y + 12) 330 (if down then glass else ink) ("depth " ++ n0 zn ++ " mm   " ++ (if down then "pressed" else "released") ++ "   count " ++ show hitN)
  -- ---- 左下：深さの記録（いまの前後 4 秒）
  , plotAxes g "time [s] (white line = now)" "finger depth [mm] (lower = deeper)" [-3, -2, -1, 0, 1] [-20, 0, 20, 40]
  , clipBox (gx g) (gy g) (gw g) (gh g) 6 (
      [ boxA 60 (if wOk q then moss else badc) a (gy g) (gX g (secs (wTo q)) - a) (gh g) | q <- wants wd, i2d (wTo q) > j0, i2d (wFrom q) < j1, let a = gX g (secs (wFrom q)) ]
      ++ [ lineP 1.8 ink [ (gX g (secs i), gY g (sig wd U.! i)) | i <- [max 0 (ceiling j0) .. min n (ceiling j1) - 1] ]
         , seg 255 2 badc (gx g) (gY g (onD wd)) (gx g + gw g) (gY g (onD wd)), seg 255 2 moss (gx g) (gY g (onD wd - gap wd)) (gx g + gw g) (gY g (onD wd - gap wd)) ]
      ++ [ dotA 255 glass (gX g (secs e)) (gY g (sig wd U.! e)) 12 | e <- evs wd, i2d e > j0, i2d e < j1 ] ++ [ seg 255 1.5 (255, 255, 255) (gX g 0) (gy g) (gX g 0) (gy g + gh g) ])
  , sayFit "green = means to press   red = only brushes   dot = reaction" (x + 40) (envH env - 14) dimc 14 L (w - 40)
  -- ---- 右：結果と、すき間を変えたときの成績
  , sayFit "24 real presses and 6 light brushes" rx yy ink 16 L rw ]
  ++ concat [ [say s rx r dimc 14 L, say (show v ++ " / " ++ show m) (rx + rw) r ink 15 R, hbar rx (r + 8) rw 9 (i2d v / i2d m) c]
            | (i, (s, v, m, c)) <- ixs [("exactly once", good (cur wd), 24, moss), ("twice or more", twice (cur wd), 24, badc), ("no reaction", missed (cur wd), 24, dusk), ("reacted to a brush", wrong (cur wd), 6, terra)], let r = yy + 32 + i2f i * 40 ]
  ++ [ plotAxes g2 "gap [mm]" "presses (out of 24)" [0, 4, 8, 12, 16] [0, 12, 24] ]
  ++ [ drawCurve g2 c 3 [ (i2d i, i2d (f s)) | (i, s) <- ixs (sweep wd) ] | (f, c) <- kinds ]
  ++ [ dashSeg 255 1.5 glass (gX g2 (jitW wd)) (gy g2) (gX g2 (jitW wd)) (gy g2 + gh g2), say "tremor" (gX g2 (jitW wd) + 6) (gy g2 + gh g2 / 2) glass 14 L ]
  ++ [ dotA 255 c (gX g2 (gap wd)) (gY g2 (i2d (f (cur wd)))) 11 | (f, c) <- kinds ]
  ++ [ sayBox talk rx (envH env - 62) rw (if good (cur wd) >= 22 && wrong (cur wd) <= 1 then moss else terra), autoBadge env (auto wd), drawSelfTest env ])
  where
    n0 v = fmtN v 0
    n = U.length (sig wd)
    i0 = floorI (tm wd * hz) `mod` max 1 n
    zn = fromMaybe 0 (sig wd U.!? i0)
    (onZ, offZ) = (onD wd, onD wd - gap wd)
    down = U.foldl' (\d v -> if not d && v >= onZ then True else if d && v < offZ then False else d) False (U.slice (max 0 (i0 - 200)) (min n (i0 + 1) - max 0 (i0 - 200)) (sig wd))
    hitN = length (filter (<= i0) (evs wd))
    since = foldl' min 9 [ i2d (i0 - e) / hz | e <- evs wd, e <= i0 ]
    (x, y, w, h) = (40, 88, envW env * 0.5, (envH env - 130) * 0.52)
    bx = x + w * 0.42
    mm = w * 0.34 / 40
    by = y + h * 0.5
    onX = bx + d2f (onD wd) * mm
    offX = bx + d2f offZ * mm
    fx = bx + d2f zn * mm
    g = G (x + 40) (y + h + 44) (w - 40) (envH env - (y + h + 44) - 78) (-3) 1.6 42 (-22)
    secs i = i2d (i - i0) / hz
    (j0, j1) = (i2d i0 - 3 * hz, i2d i0 + 1.6 * hz)
    rx = x + w + 48
    rw = envW env - rx - 40
    yy = 108
    g2 = G (rx + 24) (yy + 226) (rw - 24) (max 90 (envH env - yy - 226 - 116)) 0 16 0 24
    kinds = [(good, moss), (twice, badc), (missed, dusk)]
    talk | twice (cur wd) > 0 = "The tremor makes some presses count twice or more. Widen the gap."
         | missed (cur wd) > 2 = "Fast double presses are missed. The gap is too wide."
         | wrong (cur wd) > 1 = "It reacts to a light brush. The on-depth is too shallow."
         | otherwise = "The gap is wider than the tremor, and double presses are counted."

-- ---------- やってみよう ----------
-- 1. すき間 0 で「twice or more」は何回？ 1 mm ずつ広げて、0 回になる所をさがそう。ふるえの幅とくらべると？
-- 2. すき間を 16 mm まで広げよう。どんな押し方をのがしている？（左下の図を見る）
-- 3. オンを浅くすると、かすっただけで反応する。深くすると？
-- 4. ★ 手ごたえのかわりに、押した瞬間に何を返す？（光・音・ボタンの動き。いま光っているのはどこ？）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("すき間がふるえの幅（上から下まで）より大きければ、1 回の押しで 2 回反応しない（60 通り）", all (\(a, _) -> a <= 1) tries && length tries == 60)
  , ("すき間 0 では、同じ指で 2 回以上反応することがよくある", length (filter (\(_, b) -> b > 1) tries) > 20)
  , ("ふるえがなければ、すき間 0 でも 24 回とも 1 回ずつ。かすっただけでは反応しない", good s0 == 24 && twice s0 == 0 && missed s0 == 0 && wrong s0 == 0)
  , ("ふるえ 6 mm：すき間 0 では 2 回以上が出て、7 mm なら 24 回とも正しい", twice (r 0) >= 3 && good (r 7) == 24 && twice (r 7) == 0)
  , ("すき間が広すぎると、連打の 2 回目をのがす（4 組）", missed (r 16) == 4 && good (r 16) == 20)
  , ("結果の合計は、いつも 24 回", and [ good c + twice c + missed c == pressN && wrong c <= grazeN | c <- map r [0, 4, 9, 16] ] && length (filter wOk ws) == 24 && length ws == 30)
  , ("指の深さとしきい値を同じだけずらしても、反応は同じ", fires (U.map (+ 5) z) 21 14 == fires z 16 9) ]
  where
    tries = withSeed 77 (replicateR 60 (do
      on <- rndRange 5 25
      jit <- rndRange 1 10
      k <- rndRange 1.001 1.6
      e <- rndRange (-jit) jit
      us <- rndVec 400
      let { top = on + e * 0.6; v = U.imap (\i u -> min top (-20 + i2d i * 0.25) + (u - 0.5) * jit) us }
      pure (length (fires v on (on - jit * k)), length (fires v on on))))
    (z0, ws0) = fingerOf 3 0
    s0 = score ws0 (fires z0 16 16)
    (z, ws) = fingerOf 3 6
    r g = score ws (fires z 16 (16 - g))

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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
-- ---- 絵の道具：温室・鉢植え・人・手
glassHouse :: Float -> Float -> Float -> Float -> Float -> Picture       -- 夕空、遠くの木、温室の骨組み、床（fl = 床の高さ 0〜1）
glassHouse x y w h fl = Pictures (
  [ gradBox x y w (gy - y) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.72) (y + h * fl * 0.72) (h * 0.5) (255, 220, 150) 0.75 ]
  ++ [ under c gy [ (x + w * u, gy - h * d2f (0.2 - 0.055 * q + 0.05 * sin (v * (6 + 5 * q) + q * 2) + 0.02 * sin (v * 41 + q))) | i <- [0 .. 50 :: Int], let { u = i2f i / 50; v = f2d u } ]
     | (q, c) <- [(0, (150, 112, 134)), (1, (104, 92, 104)), (2, (70, 82, 74))] ]
  ++ [ houseBars x y w h fl ]
  ++ [ seg 60 1 (255, 236, 190) (bar i + 3) y (bar i + 3) gy | i <- [0 .. 6] ]
  ++ [ gradBox x gy w (y + h - gy) (142, 92, 78) (82, 58, 72) ]
  ++ [ seg 90 1.5 (60, 44, 60) x yy (x + w) yy | i <- [1 .. 5], let yy = gy + (y + h - gy) * i * i / 36 ]
  ++ [ seg 90 1.5 (60, 44, 60) (x + w / 2 + i * w * 0.07) gy (x + w / 2 + i * w * 0.2) (y + h) | i <- [-8 .. 8] ])
  where gy = y + h * fl
        bar i = x + w * i / 6

houseBars :: Float -> Float -> Float -> Float -> Float -> Picture        -- 温室の骨組みだけ
houseBars x y w h fl = Pictures (seg 255 3 c x (y + h * fl * 0.42) (x + w) (y + h * fl * 0.42) : [ seg 255 4 c (x + w * i / 6) y (x + w * i / 6) (y + h * fl) | i <- [0 .. 6] ])
  where c = (66, 54, 74)

potPlant :: Float -> Float -> Float -> Int -> Double -> Picture          -- 鉢植え。(x, y) = 鉢の底のまん中、s = 高さ。kind 0 = 広い葉、1 = 細い葉、2 = 花
potPlant x y s kind sway = Pictures (ell 70 (20, 14, 30) x y (pw * 1.3) (s * 0.07) : concatMap leaf [0 .. 6]
  ++ [ polyA 255 terra [(x - pw / 2, ty), (x + pw / 2, ty), (x + pw * 0.36, y), (x - pw * 0.36, y)]
     , roundA 255 (mixCol terra (255, 220, 180) 0.25) (s * 0.015) (x - pw * 0.56) (ty - s * 0.03) (pw * 1.12) (s * 0.075)
     , polyA 60 (90, 40, 40) [(x + pw * 0.1, ty + s * 0.045), (x + pw / 2, ty + s * 0.045), (x + pw * 0.36, y), (x + pw * 0.12, y)] ])
  where
    pw = s * 0.36
    ty = y - s * 0.3
    leaf i =
      let u = (i2d i - 3) / 3
          a = u * 0.95 + sway * (1 - 0.4 * abs u)
          len = s * d2f (0.68 - 0.16 * abs u + 0.05 * sin (i2d i * 2.7))
          (tx, tt) = (x + d2f (sin a) * len, ty - d2f (cos a) * len)
          c = mixCol moss (if odd (i :: Int) then (92, 140, 96) else (196, 206, 116)) 0.4
      in [ lineP (max 1.5 (s * 0.014)) (mixCol moss (40, 60, 50) 0.4) (bez (if s < 100 then 5 else 9) (x, ty) (x, ty - len * 0.3) (x + d2f (sin (a * 0.4)) * len * 0.55, ty - len * 0.55) (tx, tt))
         , turnAt tx tt a [ if kind == 1 then ell 255 c 0 (s * 0.1) (s * 0.055) (s * 0.36) else ell 255 c 0 (s * 0.05) (s * 0.15) (s * 0.25) ] ]
         ++ (if kind == 2 then flower tx tt s (if odd i then glass else terra) else [])

flower :: Float -> Float -> Float -> RGB -> [Picture]                    -- 5 枚の花びら
flower x y s c = [ dotA 255 c (x + d2f (cos (k * 1.257)) * s * 0.04) (y + d2f (sin (k * 1.257)) * s * 0.04) (s * 0.055) | k <- [0 .. 4] ] ++ [ dotA 255 (255, 246, 214) x y (s * 0.04) ]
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
