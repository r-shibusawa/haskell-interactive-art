-- ============================================
-- 12 もののたてる音 ─ ドアやボタンの音を「だんだん消える振動」の和で作り、高さと減衰で「しっかり」「安っぽい」の印象を変える。
-- 音 = Σ aₖ·e^(−t/τₖ)·sin(2π·fₖ·t)、τₖ = τ·√(f₁/fₖ)（高い成分ほど早く消える）。カチャつき = 少しおくれて来る、小さな高い音。
-- 印象は、この教材で決めた模型：低く、短く消え、カチャつかないほど「しっかり」。高く、余韻が長く、カチャつくほど「安っぽい」。
-- ← → 高さ　↑↓ 余韻の長さ　C カチャつき　1〜3 もの　スペース・クリック 鳴らす（地図の上なら場所をえらぶ）　A 自動　R はじめから　Q 音　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label, rose)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

fsN :: Double
fsN = 22050

data Obj = Obj { oName :: String, ratios, amps :: [Double], of1, oTau :: !Double }

objs :: [Obj]                                 -- ★ もの：名前、成分の高さの比、成分の強さ、はじめの f₁、はじめの τ
objs =
  [ Obj "door" [1, 1.62, 2.43, 3.35, 4.7] [1, 0.7, 0.5, 0.3, 0.2] 110 0.05, Obj "button" [1, 2.76, 5.4] [1, 0.5, 0.22] 900 0.018, Obj "jar lid" [1, 1.5, 2.2, 2.9, 4.1] [1, 0.8, 0.7, 0.5, 0.35] 520 0.12 ]

objAt :: Int -> Obj
objAt i = at' objs i (Obj "" [1] [1] 110 0.05)

fLo, fHi, tLo, tHi :: Double
fLo = 60
fHi = 2400
tLo = 0.01
tHi = 0.5

synth :: Obj -> Double -> Double -> Double -> Sig    -- 設計図 → 波（長さは余韻の 7 倍か 0.25 秒の長いほう）
synth o f1 tau rat = U.generate n (\i -> let t = i2d i / fsN in sumOf [ a * exp (-t / tk) * sin (2 * pi * f * t) | (f, tk, a) <- ms, t <= tk * 12 ] + sumOf [ let q = i2d (i - i0) / fsN in 0.35 * rat * exp (-q / 0.008) * sin (2 * pi * f * q) | (i0, f) <- rattle, i >= i0, i2d i < i2d i0 + 0.05 * fsN ])
  where
    n = ceiling (fsN * min 1.6 (max 0.25 (7 * tau)))
    tot = sumOf (amps o)
    ms = [ (f1 * r, tau * sqrt (1 / r), a / tot) | (r, a) <- zip (ratios o) (amps o), f1 * r < 9000 ]
    rattle = if rat > 0 then withSeed 1200 (mapM (\q -> do { u <- rnd; v <- rnd; pure (floorI ((0.035 + 0.028 * i2d q + 0.01 * u) * fsN), 2600 + 1800 * v) }) [0 .. 2 :: Int]) else []

decayOf :: Sig -> Double -> Double            -- 波から余韻の時間 τ をはかる：1 周期ごとの最大値の対数に直線をあてはめる
decayOf x f1 = if length ps < 3 || p >= 0 then 0 else -(q / p)
  where
    per = max 4 (jsRound (fsN / f1))
    ps = go 0 0
    go i mx | i + per > U.length x || m < mx' * 0.02 = []
            | otherwise = ((i2d i + i2d per / 2) / fsN, log m) : go (i + per) mx'
      where { m = U.foldl' (\a v -> max a (abs v)) 0 (U.slice i per x); mx' = max mx m }
    (a0, b0) = (meanOf (map fst ps), meanOf (map snd ps))
    p = sumOf [ (t - a0) * (y - b0) | (t, y) <- ps ]
    q = sumOf [ (t - a0) * (t - a0) | (t, _) <- ps ]

feel :: Double -> Double -> Double -> (Double, Double)   -- ★ 模型：(しっかり, 安っぽい)（0〜1）
feel f1 tau rat = (clampv (0.5 + 0.34 * lo - 0.22 * dr - 0.3 * rat) 0 1, clampv (0.42 - 0.3 * lo + 0.2 * dr + 0.34 * rat) 0 1)
  where { lo = clampv (negate (logBase 2 (f1 / 380)) / 2.66) (-1) 1; dr = clampv (logBase 2 (tau / 0.07) / 2.83) (-1) 1 }

people :: [(Double, Double)]                  -- 30 人の、答えのばらつき
people = withSeed 1254 (replicateR 30 (do { a <- randn; b <- randn; pure (0.1 * a, 0.1 * b) }))

data World = World
  { com :: !Com, obj :: !Int, f1N, tauN, ratN :: !Double, wave :: Sig, decN :: Double, bars :: [(Double, Double)]
  , hit, tNext :: !Double, nAuto :: !Int }

main :: IO ()
main = runSketch (sketch "107-12 Product sound" (startW com0 0))
  { skBack = col hall
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (map fst (bars (startW com0 0)))) >> pure (startW com0 0)
  , skStep = \env dt w -> runW com w (step env (f2d dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "product_sound" env (scene env w) >> pure w
      k -> runW com w (onEvent env ev k w) }

startW :: Com -> Double -> World
startW c now = strike now (choose 0 (World c { cAuto = True } 0 110 0.05 0 U.empty 0 [] 0 0 0))

choose :: Int -> World -> World
choose i w = w { obj = i, f1N = of1 (objAt i), tauN = oTau (objAt i), ratN = 0 }

strike :: Double -> World -> World            -- 打つ：波を作り、余韻をはかり、波の絵の線（24 点ごとの最小と最大）を用意する
strike now w = w { wave = x, decN = decayOf x (f1N w), hit = now, tNext = now + 2.1, bars = [ (U.minimum s, U.maximum s) | i <- [0, 24 .. n - 1], let s = U.slice i (min 24 (n - i)) x ] }
  where { x = synth (objAt (obj w)) (f1N w) (tauN w) (ratN w); n = min (U.length x) (floorI (0.6 * fsN)) }

sound :: World -> (World, [Snd])
sound w = (w, [Buf (wave w) fsN 0.8 0])

step :: Env -> Double -> World -> (World, [Snd])
step env _ w
  | cAuto (com w) && now > tNext w =
      let { n = nAuto w + 1; k = n `mod` 5; i = (n `div` 5) `mod` 3; o = objAt i
          ; w1 = if k == 0 then choose i w else w { f1N = clampv (of1 o * at' [1, 1, 3.2, 3.2, 0.7] k 1) fLo fHi, tauN = clampv (oTau o * at' [1, 4, 1, 4, 0.7] k 1) tLo tHi, ratN = if k == 3 then 1 else 0 } }
      in sound (strike now w1 { nAuto = n })
  | otherwise = (w, [])
  where now = nowS env

mapRect :: Env -> (Float, Float, Float, Float)
mapRect env = let x = envW env * 0.54 in (x, 118, envW env - x - 40, envH env * 0.36)

mapPic :: Picture                             -- 高さ × 余韻 の地図（1 回だけ作る）
mapPic = pixelImage 240 144 1 (\x y ->
  let { (a, b) = feel (fLo * (fHi / fLo) ** (i2d x / 239)) (tHi * (tLo / tHi) ** (i2d y / 143)) 0; (r, g, u) = mixCol (mixCol (58, 34, 70) brass a) (226, 110, 140) (clampv ((b - 0.4) * 1.3) 0 1) } in (round r, round g, round u))

scene :: Env -> World -> Picture
scene env w = view env (
  [ hallBg env
  , hudTitle env "Product sound: solid or cheap?" "LEFT RIGHT pitch   UP DOWN ring   C rattle   1 door  2 button  3 jar lid   SPACE or click: strike   A auto   R restart   Q sound   S save"
  , thing (obj w) (envW env * 0.25) (envH env * 0.385) (min (envW env * 0.17) (envH env * 0.25)) t (tauN w) (f1N w) c
  -- ---- 左下：波（余韻の形）
  , plotAxes g "time [s]" "The wave and the outline of the ring" [0, 0.2, 0.4, 0.6] [] ]
  ++ [ Color (colA 210 c) (Pictures [ Line [(x, gY g a), (x, gY g b)] | (i, (a, b)) <- ixs (bars w), let x = gX g (i2d (i * 24) / fsN) ])
     , linePA 170 1.5 ink [ (gX g q, gY g (0.72 * exp (-q / tauN w))) | q <- range' 0 0.6 0.01 ] ]
  ++ [ lineP 1.5 rose [(px, gy g), (px, gy g + gh g)] | t < 0.96, let px = gX g (t / 1.6) ]
  -- ---- 右上：高さ × 余韻 の地図
  ++ [ Translate (mx + mw / 2) (my + mh / 2) (Scale (mw / 240) (negate mh / 144) mapPic), frameR 2 linec 4 mx my mw mh
     , say "long ring (up)" (mx + 14) (my + 24) hall 14 L, say "high ->" (mx + mw - 14) (my + mh - 14) hall 14 R, say "solid" (xAt 95) (yAt 0.02) hall 20 C, say "cheap" (xAt 1500) (yAt 0.25) hall 20 C ]
  ++ [ say (fmtN f 0 ++ " Hz") (xAt f) (my + mh + 19) dimc 14 C | f <- [100, 300, 1000] ] ++ [ say (fmtN (q * 1000) 0 ++ " ms") (mx - 8) (yAt q + 5) dimc 14 R | q <- [0.02, 0.1, 0.4] ]
  ++ [ Pictures [ringAt 180 1.5 hall x y 14, say (oName o) (x + 12) (y + 5) hall 14 L] | o <- objs, let { x = xAt (of1 o); y = yAt (oTau o) } ]
  ++ [ glowDot (xAt (f1N w)) (yAt (tauN w)) 9 ink 80, say "Model of this sketch (brass = solid, rose = cheap)" mx (my - 10) dimc 14 L ]
  -- ---- 右下：印象の棒と、30 人の合成の評価
  ++ [ Pictures ([ say nm mx yy ink 16 L, hbar bx (yy - 13) bw 16 q cc, say (fmtN q 2) (mx + mw) yy ink 15 R ] ++ [ dotA 150 dimc (bx + bw * d2f (clampv (q + p) 0 1)) (yy + 18 + d2f (r * 40 - 6 * i2d (truncate (r * 40 / 6) :: Int))) 5 | (p, r) <- es ])
     | (nm, q, cc, yy, es) <- [("feels solid", fst v, brass, y, people), ("sounds cheap", snd v, rose, y + 58, [ (b, a) | (a, b) <- people ])], let { bx = mx + 140; bw = mw - 200 } ]
  ++ [ sayFit (oName (objAt (obj w)) ++ "    pitch f1 = " ++ fmtN (f1N w) 0 ++ " Hz    ring tau = " ++ fmtN (tauN w * 1000) 0 ++ " ms    rattle: " ++ (if ratN w > 0 then "yes" else "no")) mx (y + 126) ink 15 L mw
     , say ("ring measured from the wave: " ++ fmtN (decN w * 1000) 0 ++ " ms (all parts together)") mx (y + 151) dimc 14 L
     , sayBox "Small dots = 30 raters (synthetic ratings). What feels solid or cheap changes with the object, the place and the person. For some things a light sound fits better." mx (y + 180) mw dimc
     , soundBadge env (com w), autoBadge env (com w), drawSelfTest env ])
  where
    t = nowS env - hit w
    v = feel (f1N w) (tauN w) (ratN w)
    c = mixCol brass rose (clampv (snd v - fst v + 0.5) 0 1)
    g = G { gx = 50, gy = envH env * 0.74, gw = envW env * 0.44, gh = envH env * 0.16, gx0 = 0, gx1 = 0.6, gy0 = -0.8, gy1 = 0.8 }
    (mx, my, mw, mh) = mapRect env
    xAt f = mx + mw * d2f (log (f / fLo) / log (fHi / fLo))
    yAt q = my + mh * d2f (1 - log (q / tLo) / log (tHi / tLo))
    y = my + mh + 62

-- もの：打った瞬間から、余韻の長さに合わせて波紋がひろがり、ゆれが消えていく（スローモーション）
thing :: Int -> Float -> Float -> Float -> Double -> Double -> Double -> RGB -> Picture
thing o cx cy r t tau f1 c = Pictures (
  [ ringAt (150 * e * (1 - i2f k * 0.17)) (3 - i2f k * 0.4) c cx cy (2 * q) | k <- [0 .. 4 :: Int], let { s = d2f t * 0.7 - i2f k * 0.1; q = r * (1.05 + s) }, s > 0, cy - q > 78 ]
  ++ body ++ [ say (oName (objAt o)) cx (cy + r * 1.2) ink 20 C ])
  where
    e = d2f (exp (negate t / max 0.25 (tau * 5)))
    wob = 5 * e * d2f (sin (t * (9 + 3 * logBase 2 (f1 / 60))))
    halo rr x y w h = [ roundA ((0.25 + 0.6 * e) * 34) c (rr + d) (x - d) (y - d) (w + 2 * d) (h + 2 * d) | k <- [4, 3, 2, 1 :: Int], let d = i2f k * (4 + 7 * e) ]
    body
      | o == 0 = let { w = r * 1.05; h = r * 1.9; x = cx - w / 2 + wob } in
          halo 10 x (cy - h / 2) w h ++ [ gradBox True 255 (109, 59, 76) 255 (163, 92, 96) 10 x (cy - h / 2) w h ]
          ++ [ linePA 140 4 (40, 18, 32) (closed (roundPts 8 (cx - w * 0.36 + wob) (cy + q * h) (w * 0.72) (h * 0.37))) | q <- [-0.43, 0.06] ] ++ [ dotA 255 (240, 205, 134) (cx + w * 0.38 + wob) (cy + h * 0.015) 22 ]
      | o == 1 = let { w = r * 1.3; d = 16 * d2f (exp (negate t / 0.12)) } in
          halo 34 (cx - w * 0.62) (cy - w * 0.52) (w * 1.24) (w * 1.16) ++ [ roundA 255 (60, 37, 70) 34 (cx - w * 0.62) (cy - w * 0.52) (w * 1.24) (w * 1.16), roundA 255 (138, 90, 52) 28 (cx - w * 0.42) (cy - w * 0.34 + 14) (w * 0.84) (w * 0.78)
          , gradBox False 255 (246, 217, 153) 255 (207, 154, 82) 28 (cx - w * 0.42) (cy - w * 0.4 + d) (w * 0.84) (w * 0.78)
          , linePA 255 7 mark [ (cx + w * 0.17 * cos a, cy + d - 2 + w * 0.17 * sin a) | k <- [0 .. 32 :: Int], let a = -0.9 + (pi + 1.8) * i2f k / 32 ], linePA 255 7 mark [(cx, cy - w * 0.21 + d), (cx, cy - w * 0.05 + d)] ]
      | otherwise = let { w = r * 0.95; lift = 26 * d2f (exp (negate t / 0.1)) } in
          halo 30 (cx - w * 0.55) (cy - r * 0.5) (w * 1.1) (r * 1.4) ++ [ gradBox True 153 mist 56 mist 30 (cx - w * 0.55) (cy - r * 0.5) (w * 1.1) (r * 1.4), roundA 191 (224, 150, 110) 24 (cx - w * 0.5) (cy + r * 0.02) w (r * 0.83)
          , Translate cx (cy - r * 0.62 - lift) (Rotate (negate wob * 0.012 * 180 / pi) (gradBox True 255 (199, 144, 72) 255 (243, 211, 145) 8 (-w * 0.52) (-r * 0.13) (w * 1.04) (r * 0.28))) ]
    mark = (110, 66, 56)
    closed ps = ps ++ take 1 ps

-- 角のまるい四角を、色の変化で塗る（よこ向きなら True）。細い帯に分け、角のところは円にそって短くする
gradBox :: Bool -> Float -> RGB -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture
gradBox hor a1 c1 a2 c2 r x y w h = Pictures [ Color (colA (a1 + (a2 - a1) * m) (mixCol c1 c2 (f2d m))) (Polygon (map place [(u, inset u), (v, inset v), (v, q - inset v), (u, q - inset u)])) | (u, v) <- zip us (drop 1 us), let m = (u + v) / 2 / p ]
  where
    (p, q) = if hor then (w, h) else (h, w)
    us = [ r * i2f k / 5 | k <- [0 .. 4 :: Int] ] ++ [ r + (p - 2 * r) * i2f k / 16 | k <- [0 .. 16 :: Int] ] ++ [ p - r + r * i2f k / 5 | k <- [1 .. 5 :: Int] ]
    inset u = let d = min u (p - u) in if d >= r then 0 else r - sqrt (max 0 (r * r - (r - d) * (r - d)))
    place (u, v) = if hor then (x + u, y + v) else (x + v, y + u)

onEvent :: Env -> Event -> Btn -> World -> (World, [Snd])
onEvent env ev k w = case k of
  Ch 'q' -> (w { com = toggleSound c }, [])
  Ch 'a' -> (w { com = c { cAuto = not (cAuto c) } }, [])
  Ch 'r' -> sound (startW c now)
  Ch 'c' -> go manual { ratN = 1 - ratN w }
  ArrR -> go manual { f1N = clampv (f1N w * 1.15) fLo fHi }
  ArrL -> go manual { f1N = clampv (f1N w / 1.15) fLo fHi }
  ArrU -> go manual { tauN = clampv (tauN w * 1.2) tLo tHi }
  ArrD -> go manual { tauN = clampv (tauN w / 1.2) tLo tHi }
  Spc -> go manual
  _ | d >= 1 && d <= 3 -> go (choose (d - 1) manual)
  _ -> case clickOf env ev of
    Just (px, py) ->
      let { (mx, my, mw, mh) = mapRect env; w1 = w { com = firstClick c } }
      in go (if px > mx && px < mx + mw && py > my && py < my + mh then w1 { com = (com w1) { cAuto = False }, f1N = fLo * (fHi / fLo) ** f2d ((px - mx) / mw), tauN = tLo * (tHi / tLo) ** (1 - f2d ((py - my) / mh)) } else w1)
    Nothing -> (w, [])
  where
    c = com w
    d = digitOf k
    now = nowS env
    manual = w { com = c { cAuto = False } }
    go = sound . strike now

-- ---------- やってみよう ----------
-- 1. ドアの高さはそのままで、余韻だけを長くしよう。どんな大きさ・材料のドアに聞こえる？
-- 2. C のカチャつきは、小さな音なのに印象を大きく変える。本物のドアでは、何がカチャつくのだろう
-- 3. ★ objs に「コップ」や「引き出し」を足そう。成分の高さの比を変えると、材料の感じが変わる
-- 4. 「しっかり」が合わないものは？（玩具、非常口、のれん…）合うことばを考えて、feel を書きかえよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("成分 1 つの音からはかった余韻は、設計の 50・200・30・120 ms と ±5 % で一致（" ++ joinWith "、" [ fmtN (d * 1000) 0 | (d, _) <- ds ] ++ "）", and [ abs (d / q - 1) <= 0.05 | (d, q) <- ds ])
  , ("ドアの音は、あとになるほど小さい（はじめの 50 ms > 次の 50 ms > その次）", en 0 0.05 > en 0.05 0.1 && en 0.05 0.1 > en 0.1 0.15 && en 0 0.05 > 1)
  , ("高い成分ほど早く消える（2.25 倍の高さなら、余韻は 1/1.5）", near (decayOf (synth (Obj "" [2.25] [1] 0 0) 200 0.09 0) 450) 0.06 0.003 && near (decayOf (synth one 200 0.09 0) 200) 0.09 0.0045)
  , ("模型：高くする・余韻をのばすと「しっかり」は上がらず、「安っぽい」は下がらない", and [ fst b <= fst a + 1e-12 && snd b >= snd a - 1e-12 | i <- [0 .. 11 :: Int], let { f = 80 * 1.25 ^ i; a = feel f 0.08 0 }, b <- [feel (f * 1.25) 0.08 0, feel f 0.12 0] ])
  , ("カチャつきと高さは、どちらも「しっかり」を 0.2 以上下げる", let r0 = fst (feel 200 0.05 0) in r0 - fst (feel 200 0.05 1) > 0.2 && r0 - fst (feel 1600 0.05 0) > 0.2)
  , ("波の大きさは 1.4 以下で、カチャつきは 0.035 秒より後にだけ足される", U.maximum (U.map abs q1) < 1.4 && U.maximum (U.zipWith (\a b -> abs (a - b)) q1 q0) > 0.1 && U.take m q1 == U.take m q0) ]
  where
    one = Obj "" [1] [1] 0 0
    ds = [ (decayOf (synth one f q 0) f, q) | (f, q) <- [(200, 0.05), (200, 0.2), (900, 0.03), (440, 0.12)] ]
    x = synth (objAt 0) 110 0.05 0
    en a b = let { i = floorI (a * fsN); j = ceiling (b * fsN) } in U.sum (U.map (\v -> v * v) (U.slice i (j - i) x))
    q1 = synth (objAt 2) 520 0.12 1
    q0 = synth (objAt 2) 520 0.12 0
    m = floorI (0.034 * fsN)

-- ==================================================
-- ここから下は「音の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜のホール：なすび色の暗がり、真ちゅう、ばら色、うすい霧の色）
type RGB = (Float, Float, Float)

hall, ink, brass, rose, mist, plum, okc, badc, dimc, panelc, linec :: RGB
hall = (22, 13, 27)                           -- 背景（なすび色の暗がり）
ink = (246, 237, 226)                         -- 文字（オフホワイト）
brass = (224, 180, 100)
rose = (236, 126, 152)
mist = (160, 194, 214)
plum = (150, 104, 172)
okc = (150, 212, 172)
badc = (255, 96, 96)
dimc = (180, 164, 184)
panelc = (36, 23, 43)
linec = (84, 62, 92)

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

lastN :: Int -> [a] -> [a]                    -- うしろの n 個
lastN n xs = drop (length xs - n) xs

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

-- 舞台のあかりのような、まるくやわらかい背景
hallBg :: Env -> Picture
hallBg env = if envW env == 1280 && envH env == 800 then bg1280 else glowBg (envW env) (envH env)

bg1280 :: Picture                             -- ふつうの大きさのときは 1 回だけ作って使いまわす
bg1280 = glowBg 1280 800

glowBg :: Float -> Float -> Picture
glowBg w h = Translate (w / 2) (h * 1.05) (Pictures [ Color (col (tone ((i2d k + 0.5) / 48))) (disc (r1 * i2f (k + 1) / 48)) | k <- [47, 46 .. 0 :: Int] ])
  where r1 = max w h * 0.85
        tone t = if t < 0.5 then mixCol hall (at2 (t * 2)) (0.42 - 0.17 * t * 2) else mixCol hall (62, 32, 66) (0.25 * (2 - 2 * t))
        at2 = mixCol (112, 52, 86) (62, 32, 66)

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ sayFit t 30 38 ink 21 L (envW env - 60), sayFit s 30 64 dimc 14 L (envW env - 60) ]

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (colA 215 panelc) (Polygon ps), Color (col linec) (poly ps)]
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

glowDot :: Float -> Float -> Float -> RGB -> Float -> Picture           -- ぼんやり光る点（半径 r、光の強さ a）
glowDot x y r c a = Pictures ([ dotA (a / k) c x y (r * (2 + k * 1.1)) | k <- [3, 2, 1] ] ++ [dotA 255 c x y (2 * r)])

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

-- 上の線 ps（左から右）と、下の線 y = yb のあいだを、上 ya から下 yb への色の変化で塗る（n 段の横じま）
gradFill :: Int -> (Double -> Color) -> Float -> Float -> [(Float, Float)] -> Picture
gradFill n tone ya yb ps = Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (Pictures (band (ya + dh * i2f k) (ya + dh * i2f (k + 1)))) | k <- [0 .. n - 1] ]
  where
    dh = (yb - ya) / i2f n
    band t b = go Nothing (zip ps (drop 1 ps))
      where
        up v = if v < t then t else if v > b then b else v
        flush run = case run of { Just (x0, x1) -> [Polygon [(x0, t), (x1, t), (x1, b), (x0, b)]]; Nothing -> [] }
        go run [] = flush run
        go run (((x1, y1), (x2, y2)) : r)
          | u1 <= t && u2 <= t = go (case run of { Just (x0, _) -> Just (x0, x2); Nothing -> Just (x1, x2) }) r
          | u1 >= b && u2 >= b = flush run ++ go Nothing r
          | otherwise = flush run ++ Polygon [(x1, u1), (x2, u2), (x2, b), (x1, b)] : go Nothing r
          where { u1 = up y1; u2 = up y2 }

-- 円 (cx, cy, r) の中の、中心から外への色の変化（n 枚の輪）
radial :: Int -> (Double -> Color) -> Float -> Float -> Float -> Picture
radial n tone cx cy r = Translate cx cy (Pictures [ Color (tone ((i2d k + 0.5) / i2d n)) (let w = r / i2f n in ThickCircle (w * (i2f k + 0.5)) w) | k <- [0 .. n - 1] ])

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed, cQuit :: !Bool }     -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False False

firstClick :: Com -> Com                      -- 最初のクリックで音が入る
firstClick c = if cUsed c then c else c { cOn = True, cUsed = True }

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c), cUsed = True }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else if cUsed c then "Sound: off (Q: on)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then brass else dimc) 14 L

autoBadge :: Env -> Com -> Picture
autoBadge env c = say (if cAuto c then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if cAuto c then rose else dimc) 14 R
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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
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
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
-- Buf 波・標本化周波数・音量・何秒後か　　Tone 成分・何秒後か・長さ・立ち上がり・音量
-- Bank 成分・いまの時刻・長さ・音量：鳴りつづける音の 1 かけら（かけらを順に鳴らす）　　Loop 波・標本化周波数・いまの時刻・長さ・音量：くり返す波の 1 かけら
data Snd = Buf Sig Double Double Double
         | Tone [(Double, Double)] Double Double Double Double
         | Bank [(Double, Double)] Double Double Double
         | Loop Sig Double Double Double Double

master :: Double                              -- ★ 全体の音量（0.1 以下にしておく）
master = 0.08

fadeC :: Double                               -- 鳴りつづける音のかけらの、はじめと終わりの、なめらかな部分 [秒]
fadeC = 0.06

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

-- 音が入っているときだけ鳴らす（自動テスト中は何もしない）。1 回に渡された音は、時刻のずれもふくめて 1 つの波にまぜてから鳴らす
playAll :: Com -> [Snd] -> IO ()
playAll c ss = unless (isTestMode || not (cOn c) || null ss) (playMix ss)

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

runW :: (w -> Com) -> w -> (w, [Snd]) -> IO w  -- 新しい世界と、鳴らす音の一覧を受け取って、音を鳴らす
runW com old (w, ss) = w `seq` (wakeSound (com old) (com w) >> playAll (com w) ss >> pure w)

playMix :: [Snd] -> IO ()
playMix ss = do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.01 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        r <- try (BL.writeFile path (BB.toLazyByteString (mixWav ss))) :: IO (Either SomeException ())
        case r of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.01 Sine)
  pure ()

mixWav :: [Snd] -> BB.Builder                 -- まぜる（標本化周波数は、はじめの音のものにそろえる。ちがうときは近い点を使う）
mixWav ss = case map render ss of
  [] -> mempty
  rs@((_, fs, _, _) : _) ->
    let ones = [ (U.length x, x, r / fs, vol, floorI (late * fs)) | (x, r, vol, late) <- rs ]
        n = foldl' max 0 [ d + floorI (i2d l / st) | (l, _, st, _, d) <- ones ]
        get l x st i = let j = if st == 1 then i else floorI (i2d i * st) in if j >= 0 && j < l then U.unsafeIndex x j else 0
        y = U.generate n (\i -> sumOf [ vol * get l x st (i - d) | (l, x, st, vol, d) <- ones ])
        top = U.foldl' (\a v -> max a (abs v)) 1.2 y     -- 大きくなりすぎるときは、割れないように全体を小さくする
    in wavOf (U.map (* (1.2 / top)) y) fs

render :: Snd -> (Sig, Double, Double, Double)   -- (波, 標本化周波数, 音量, 何秒後か)
render s = case s of
  Buf x fs vol late -> (x, fs, min 0.8 vol, late)
  Tone ps late dur atk vol ->                 -- atk 秒で立ち上がり、ゆっくり半分へ、最後は 0 へ
    let n = floorI (22050 * (dur * 1.4 + 0.1))
        tot = sumOf (map snd ps)
        t1 = max atk (dur * 0.8)
        body t = if t < atk then t / atk else 0.5 + 0.5 * exp ((atk - t) / (dur * 0.3))
        env t = if t < t1 then body t else body t1 * exp ((t1 - t) / (dur * 0.06 + 0.01))
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
    in (U.generate n (\i -> env (i2d i / 22050) * mixAt qs (i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, late)
  Bank ps now len vol ->
    let n = floorI (22050 * (len + fadeC))
        tot = sumOf (map snd ps)
        qs = U.fromList [ (2 * pi * f / 22050, a / tot) | (f, a) <- ps, f <= 9000 ]
        i0 = i2d (floorI (now * 22050))       -- 時刻にそろえた位相なので、うなりの続きが次のかけらにつながる
    in (U.generate n (\i -> seam n 22050 i * mixAt qs (i0 + i2d i)), 22050, if tot > 0 then min 0.6 vol else 0, 0)
  Loop x fs now len vol ->
    let { n = floorI (fs * (len + fadeC)); m = max 1 (U.length x); i0 = floorI (now * fs) } in (U.generate n (\i -> if U.null x then 0 else seam n fs i * x U.! ((i0 + i) `mod` m)), fs, min 0.8 vol, 0)
  where
    mixAt qs i = U.foldl' (\q (w, a) -> q + a * sin (w * i)) 0 qs
    seam n fs i = clampv (min (i2d i) (i2d (n - 1 - i)) / (fadeC * fs)) 0 1

wavOf :: Sig -> Double -> BB.Builder          -- 16 ビット・モノラルの WAV
wavOf x fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 1, w32 rate, w32 (rate * 2), BB.word16LE 2, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\v r -> BB.int16LE (fromIntegral (jsRound (32000 * soft (v * master)))) <> r) mempty x ]
  where
    rate = floorI fs
    bytes = 2 * U.length x
    w32 = BB.word32LE . fromIntegral
    soft v = clampv v (-0.1) 0.1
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
