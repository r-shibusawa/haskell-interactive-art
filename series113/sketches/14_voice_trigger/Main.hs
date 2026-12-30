-- ============================================
-- 14 声の入り口 ─ 音の「大きさ」と「長さ」だけで、話し始めを見つける。境目 θ より大きい音が、D ミリ秒つづいたら、ガラスの戸が開く。
-- 戸を閉める音や机をたたく音は、大きいが短い。D を長くすると、まちがいはへる。長くしすぎると、声の途切れで取りのがす。
-- 右の図は ROC 曲線：θ を動かしたときの「まちがって開く割合」と「声で開く割合」。はじめは合成の音の大きさ。M でマイク（録音・送信・ことばの聞きとりはしない）。
-- マイクは、M を押すまで開かない。もう 1 度 M で使うのをやめるが、装置そのものは、窓を閉じるまで入ったままになる。
-- ← → 境目 θ　↑ ↓ 長さ D　Z まわりの音：静か／にぎやか　N 別の合成の音　M マイク 使う／使わない　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', sortBy)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rate, holdS, backDb :: Double
rate = 100                                    -- 1 秒に 100 回、大きさ（デシベル）を見る
holdS = 0.35                                  -- 閉じるまで待つ秒
backDb = 6                                    -- 閉じるときは境目より 6 デシベル下（ばたつきを防ぐ）

floors :: [Double]                            -- ★ まわりの音の大きさ（静か・にぎやか）。声や物音の大きさも、この教材で決めた数
floors = [-52, -38]

data Clip = Clip { kindOf :: !Int, dbs :: !(U.Vector Double) }   -- 種類：0 = 何もなし、1 = 物音（大きいが短い）、2 = 声（ゆれながら続く）

makeClips :: Int -> Int -> Int -> [Clip]      -- 合成の音の大きさ
makeClips seed n busy = withSeed (1400 + seed) (mapM one [0 .. n - 1])
  where
    f = at' floors busy (-52)
    one i = do
      let kind = if odd i then 2 else if i `mod` 4 /= 0 then 0 else 1 :: Int
      (_, back) <- foldM (\(slow, out) _ -> do { a <- randn; b <- randn; let { s = 0.93 * slow + 0.9 * a; v = f + s + 1.2 * b }; v `seq` pure (s, v : out) }) (0, []) [1 .. 160 :: Int]
      ups <- case kind of
        1 -> do
          m <- fmap (+ 1) (rndInt 3)
          fmap concat (replicateR m (do { s <- fmap (+ 15) (rndInt 120); l <- fmap (+ 3) (rndInt 13); v <- fmap (\z -> -20 + 6 * z) randn; pure [ (s + k, v - i2d k * 1.2) | k <- [0 .. l - 1] ] }))
        2 -> do
          s <- fmap (+ 20) (rndInt 40)
          l <- fmap (+ 60) (rndInt 50)
          v <- fmap (\z -> -28 + 7 * z) randn
          p <- fmap (* 6.28) rnd
          r <- fmap (\u -> 0.2 + 0.1 * u) rnd
          mapM (\k -> fmap (\z -> (s + k, v + 5 * sin (i2d k * r + p) - 3 + 1.5 * z - (if k < 4 then 8 - 2 * i2d k else 0))) randn) [0 .. l - 1]
        _ -> pure []
      pure (Clip kind (U.accum addDb (U.fromList (reverse back)) [ u | u@(k, _) <- ups, k >= 0, k < 160 ]))
    addDb a v = 10 * logBase 10 (10 ** (a / 10) + 10 ** (v / 10))   -- 音の強さどうしを足す

-- ---- 戸のしくみ：境目より大きい音が need 続いたら開く。境目 − 6 より小さい音が holdS 続いたら閉じる
data Gate = Gate { isOpen :: !Bool, up, down :: !Int }

gate0 :: Gate
gate0 = Gate False 0 0

stepGate :: Double -> Int -> Gate -> Double -> (Gate, Int)   -- 境目、続ける回数 → 新しい戸と、出来事（1 = 開いた、−1 = 閉じた）
stepGate th nd g db
  | not (isOpen g) = let u = if db > th then up g + 1 else 0 in if u >= max 1 nd then (Gate True u 0, 1) else (g { up = u }, 0)
  | otherwise = let d = if db < th - backDb then down g + 1 else 0 in if i2d d >= holdS * rate then (Gate False 0 d, -1) else (g { down = d }, 0)

scoreOf :: Int -> U.Vector Double -> Double   -- 1 つの音の点数：「続けて nd 回の中で、いちばん小さい音」の、最大。θ がこれより小さければ、戸は開く
scoreOf nd db = foldl' max (-1e9) [ U.minimum (U.slice i w db) | i <- [0 .. U.length db - w] ]
  where w = max 1 nd

data Roc = Roc { scores :: ![(Double, Bool)], curve :: ![(Double, Double)], auc :: !Double }   -- 点数と「声か」、曲線、下の面積

rocOf :: Int -> [Clip] -> Roc
rocOf nd cl = Roc s pts (sumOf (zipWith (\(a, b) (c, d) -> (c - a) * (d + b) / 2) pts (drop 1 pts)))
  where
    s = [ (scoreOf nd (dbs c), kindOf c == 2) | c <- cl ]
    (np, nn) = (i2d (max 1 (length (filter snd s))), i2d (max 1 (length (filter (not . snd) s))))
    pts = (0, 0) : go 0 0 (sortBy (comparing (negate . fst)) s)
    go _ _ [] = []
    go fp tp o@((v, _) : _) = let { (a, b) = span ((== v) . fst) o; tp' = tp + length (filter snd a); fp' = fp + length (filter (not . snd) a) } in (i2d fp' / nn, i2d tp' / np) : go fp' tp' b

rateAt :: [(Double, Bool)] -> Double -> (Double, Double)   -- 境目 th での（まちがって開く割合, 声で開く割合）
rateAt s th = (share (not . snd), share snd)
  where share f = let q = filter f s in i2d (length (filter ((> th) . fst) q)) / i2d (max 1 (length q))

dbOf :: U.Vector Double -> Double             -- 波 → 大きさ（デシベル、いっぱいの振れが 0 の側）
dbOf b = max (-90) (10 * logBase 10 (U.sum (U.map (\v -> v * v) b) / i2d (max 1 (U.length b)) + 1e-12))

data World = World
  { mic :: !(Maybe Mic), useMic, live :: !Bool, theta :: !Double, need, busy, seed :: !Int, clips :: ![Clip], rocs :: !((Int, Int, Int), (Roc, Roc)), tape :: !(V.Vector (Double, Int))
  , gate :: !Gate, lev :: ![(Double, Bool, Int)], evs :: ![Int], acc, tm, clock, openA :: !Double, pos :: !Int, auto :: !Bool }   -- lev（大きさ, 開いているか, 種類）と evs は新しい順

start14 :: Maybe Mic -> World
start14 m = renew (World m False False (-34) 120 0 1 [] ((0, 0, 0), (r0, r0)) V.empty gate0 [] [] 0 0 0 0 0 True)
  where r0 = Roc [] [] 0

renew :: World -> World
renew w = reroc w { clips = cl, tape = V.fromList (concat [ [ (v, kindOf c) | v <- U.toList (dbs c) ] | i <- [0 .. 11], Just c <- [listToMaybe (drop ((i * 5 + 1) `mod` length cl) cl)] ]), gate = gate0, lev = [], evs = [], openA = 0, tm = 0, acc = 0, pos = 0 }
  where cl = makeClips (seed w) 120 (busy w)

needN :: World -> Int                         -- D を、100 分の 1 秒の数に
needN w = jsRound (i2d (need w) * rate / 1000)

reroc :: World -> World                       -- 曲線の計算（音か D が変わったときだけ）
reroc w = if fst (rocs w) == key then w else w { rocs = (key, (rocOf 0 (clips w), rocOf (needN w) (clips w))) }
  where key = (seed w, busy w + 1, needN w)

main :: IO ()
main = runSketch (sketch "113-14 The gate for a voice" (start14 Nothing))
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure (start14 Nothing)
  , skStep = \_ dt w -> do
      got <- case mic w of                    -- 使うときだけ、マイクの 512 点を受け取る（大きさに直したら捨てる）
        Just m | useMic w -> do { ok <- micLive m; if ok then fmap (Just . dbOf . U.fromList . map f2d) (micSamples m) else pure Nothing }
        _ -> pure Nothing
      pure (step got (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "voice-trigger" env (scene env w) >> pure w
      Ch 'm' | isTestMode -> pure w           -- 自動テストでは、マイクを開かない
             | useMic w -> pure (quiet w { useMic = False, live = False, auto = False })
             | otherwise -> do { m <- maybe startMic pure (mic w); pure w { mic = Just m, useMic = True, auto = False } }
      k -> pure (onKey k w) }

quiet :: World -> World
quiet w = w { lev = [], evs = [], gate = gate0 }

step :: Maybe Double -> Double -> World -> World
step got dt w0 = let w = ticks w2 in w { openA = openA w + ((if isOpen (gate w) then 1 else 0) - openA w) * ease dt 0.09 }
  where
    w1 = (if isJust got && not (live w0) then quiet else id) w0 { live = isJust got, clock = clock w0 + dt, acc = acc w0 + dt }
    w2 | auto w1 && not (live w1) = reroc w1 { need = at' [120, 0, 120, 300] (floorI (clock w1 / 9) `mod` 4) 120 }
       | otherwise = w1
    ticks w | acc w < 1 / rate = w
            | otherwise = ticks (tick w { acc = acc w - 1 / rate, tm = tm w + 1 / rate })
    tick w =
      let { (db, kind) = case got of { Just v -> (v, -1); _ -> fromMaybe (-60, 0) (tape w V.!? pos w) }; (g, e) = stepGate (theta w) (needN w) (gate w) db; l = take 420 ((db, isOpen g, kind) : lev w) }
      in length l `seq` w { pos = if isJust got then pos w else (pos w + 1) `mod` max 1 (V.length (tape w)), gate = g, lev = l, evs = if e == 1 then take 5 (kind : evs w) else evs w }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14 (mic w)
  Ch 'z' -> renew m { busy = 1 - busy w }
  Ch 'n' -> renew m { seed = seed w + 1 }
  ArrL -> m { theta = max (-66) (theta w - 2) }
  ArrR -> m { theta = min (-8) (theta w + 2) }
  ArrU -> reroc m { need = min 500 (need w + 20) }
  ArrD -> reroc m { need = max 0 (need w - 20) }
  _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "The gate for a voice" "LEFT RIGHT threshold   UP DOWN length D   Z sound around   N other sounds   M microphone   A auto   R restart   S save"
  , boardBox x y wd h (
      [ clipBox x y wd h 16 [softDot (gx' + (x + wd - gx') * 0.5) (y + hh * 0.55) 210 lemon (0.06 + 0.8 * openA w)] ]
      ++ [ boxA (if on then 240 else 190) (if on then lemon else if m > theta w then (244, 160, 108) else (130, 186, 186)) bx (yOf m) (bw * 3 - 1) (y + hh - yOf m) | (i, q@((_, on, _) : _)) <- ixs (chunks (reverse (lev w))), let { m = maxOf [ d | (d, _, _) <- q ]; bx = gx' - 40 - i2f (n - 3 * i) * bw } ]
      ++ [ dashA 220 2 (255, 255, 255) 7 6 [(x + 20, ty), (gx' - 20, ty)], roundA 190 (6, 40, 48) 6 (x + 20) (ty - 27) 156 22, say ("threshold " ++ fmtN (theta w) 0 ++ " dB") (x + 28) (ty - 11) pale 14 L
         , sayFit ("level of the sound (4 s)     " ++ src) (x + 24) (y + 32) (if live w then lemon else pale) 15 L (gx' - x - 44)
      -- ---- ガラスの戸
         , roundA 200 (4, 26, 32) 10 (gx' - 6) (dy - 10) (dw * 2 + 24) (dh + 20) ]
      ++ [ seg 255 4 (mixCol (40, 90, 96) lemon (openA w)) (cx + cos a * r) (cy + sin a * r) (cx + cos a * (r + 10 + 22 * o)) (cy + sin a * (r + 10 + 22 * o)) | k <- [0 .. 8], let { a = i2f k / 9 * 2 * pi + d2f (fmod (tm w * 0.4) (2 * pi)); r = 22 + 26 * o } ]
      ++ [ dotA 255 (mixCol (60, 110, 116) (255, 244, 170) (openA w)) cx cy 34, clipBox gx' dy (dw * 2 + 12) dh 6 (concat
             [ [ roundA 120 (206, 232, 228) 4 px dy (dw + 6) dh, roundA 60 (255, 255, 255) 4 (px + dw * 0.18) (dy + 8) (dw * 0.14) (dh - 16), frameR 3 (200, 222, 218) 4 (px + 2) (dy + 2) (dw + 2) (dh - 4), seg 255 6 copper hx (cy - 22) hx (cy + 22) ]
             | (px, hx) <- [ (gx' - sl, gx' - sl + dw - 8), (gx' + dw + 6 + sl, gx' + dw + 20 + sl) ] ])
         , say (if isOpen (gate w) then "open: ready to listen" else "closed") cx (dy + dh + 30) (if isOpen (gate w) then lemon else pale) 17 C
         , say "time over the threshold" (x + 24) py pale 14 L, hbar (x + 24) (py + 12) pw 14 (if isOpen (gate w) then 1 else i2d (up (gate w)) / i2d (max 1 (needN w))) (if isOpen (gate w) then lemon else (244, 160, 108)), say ("opens at " ++ show (need w) ++ " ms") (x + 24 + pw) py pale 14 R
         , sayFit (if live w then "The sound is thrown away as soon as its level is computed" else "now playing: " ++ at' ["nothing (only the sound around)", "a noise (loud but short)", "a voice (goes on, wavering)"] kindN "") (x + 24) ky (if kindN == 2 || live w then lemon else pale) 15 L (wd - 48)
         , say "why the gate opened lately" (x + 24) (ky + 38) pale 14 L ]
      ++ [ Pictures [roundA 255 (if q == 2 || q < 0 then (70, 140, 132) else copper) 9 bx (ky + 50) 96 32, sayFit (if q < 0 then "microphone" else at' ["surroundings", "noise", "voice"] q "") (bx + 48) (ky + 71) panelc 14 C 88] | (i, q) <- ixs (reverse (evs w)), let bx = x + 24 + i2f i * 104 ]
      ++ [ say "opened by a voice = success, by anything else = a mistake" (x + 24) (y + h - 18) pale 14 L ])
  , sayFit ("threshold " ++ fmtN (theta w) 0 ++ " dB     D = " ++ show (need w) ++ " ms") rx 114 copper 18 L rw, sayFit ("around: " ++ at' ["quiet", "noisy"] (busy w) "" ++ " (Z)   120 synthetic sounds") rx 138 dimc 14 L rw ]
  ++ [ Pictures [putSide rx rw yy ink 14 s ink 15 (fmtN (v * 100) 0 ++ " %"), hbar rx (yy + 8) rw 10 v c] | (i, (s, v, c)) <- ixs [("opened by a voice", snd a0, okc), ("opened though it was not a voice", fst a0, badc)], let yy = 170 + 42 * i2f i ]
  ++ [ plotAxes g "opened though not a voice" "opened by a voice" [0, 0.5, 1] [0, 0.5, 1], seg 255 2 linec (gx g) (gy g + gh g) (gx g + gw g) (gy g), drawCurve g skyb 2.5 (curve plain), drawCurve g copper 4 (curve long)
     , dotA 255 (255, 255, 255) (gX g (fst a0)) (gY g (snd a0)) 20, dotA 255 copper (gX g (fst a0)) (gY g (snd a0)) 15
     , legend rx (gy g + gh g + 54) [(skyb, "length ignored: area under the curve " ++ fmtN (auc plain) 2), (copper, "D = " ++ show (need w) ++ " ms: area under the curve " ++ fmtN (auc long) 2)]
     , sayBox "Always show how much is being listened to. When it is not used, keep it closed at the gate." rx (gy g + gh g + 114) rw dimc, autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    gx' = x + wd * 0.66
    hh = h * 0.6
    yOf d = y + 60 + (hh - 70) * (1 - d2f (clampv ((d + 70) / 65) 0 1))
    ty = yOf (theta w)
    n = length (lev w)
    bw = (gx' - x - 60) / 420
    chunks q = case splitAt 3 q of { ([], _) -> []; (a, b) -> a : chunks b }
    kindN = case lev w of { ((_, _, k) : _) -> clampI k 0 2; _ -> 0 }
    src | live w = "microphone (level only, not recorded)"
        | useMic w = "waiting for the microphone (synthetic until then)"
        | otherwise = "synthetic sound"
    o = d2f (openA w)
    dw = (x + wd - gx' - 36) / 2
    (dy, dh) = (y + 40, hh - 40)
    (cx, cy) = (gx' + dw + 6, dy + dh * 0.52)
    sl = dw * 0.92 * o
    (py, pw) = (y + hh + 34, gx' - x - 60)
    ky = py + 62
    (plain, long) = snd (rocs w)
    a0 = rateAt (scores long) (theta w)
    gs = min (rw - 44) (envH env * 0.36)
    g = G (rx + 36) 276 gs gs 0 1 0 1

-- ---------- やってみよう ----------
-- 1. D を 0 にすると、物音でも開く。何ミリ秒にすると、物音では開かず、声では開く？
-- 2. Z でにぎやかにすると、丸（いまの θ）はどこへ動く？ θ をどう直す？
-- 3. M でマイク（まわりの人にひとこと）。手をたたく・ささやく・ふつうに話す。どれで開く？ 息や指の音でも開くなら、だれが、どんなときに便利？
-- 4. ★ 開きっぱなしで困る場面と、開かなくて困る場面を 1 つずつ考えよう。声が出しにくい人には、別の入り口も用意したい

-- ---- 自己テスト（合成の音だけを使う。マイクは使わない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("ROC 曲線は (0,0) から (1,1) へ、下がることなく進む", and [ and (zipWith (\(a, b) (c, d) -> c >= a && d >= b) (curve r) (drop 1 (curve r))) && any (\(a, b) -> near a 1 1e-9 && near b 1 1e-9) (take 1 (reverse (curve r))) | r <- rs ])
  , ("曲線の下の面積 = 声の点数が、声でない音より高い組の割合（同点は半分）", and [ near (auc r) (rankOf (scores r)) 1e-12 | r <- rs ])
  , ("長さ（120 ミリ秒）も見ると、大きさだけより、面積が大きい", area 2 > area 0 + 0.1 && area 2 > 0.8)
  , ("点数が θ より大きいことと、実際に戸が開くことは、いつも同じ", and [ (1 `elem` run th d (U.toList (dbs c))) == (scoreOf d (dbs c) > th) | th <- [-45, -34, -25], d <- [1, 6, 12], c <- take 80 cl ])
  , ("θ を上げると、声で開く割合も、まちがって開く割合も、ふえない", let ts = [ rateAt (scores r) th | r <- drop 2 rs, th <- [-60, -50 .. -10] ] in and (zipWith (\(a, b) (c, d) -> c <= a && d <= b) ts (drop 1 ts)))
  , ("ずっと大きい音なら、始まりから、ちょうど 12 回（120 ミリ秒）めに開く", elemIndex 1 (run (-34) 12 (replicate 20 (-60) ++ replicate 80 (-20))) == Just 31)
  , ("大きさの計算：振れ 0.5 の波は 10·log10(0.125) = −9.03 デシベル", near (dbOf (U.generate 1000 (\i -> 0.5 * sin (2 * pi * 10 * i2d i / 1000)))) (-9.03) 0.01)
  , ("境目の近くでふらついても、戸はばたつかない（開くのは 1 回だけ）", length (filter (/= 0) (run (-34) 1 [ -34 + (if odd i then 2 else -3) | i <- [0 .. 299 :: Int] ])) == 1) ]
  where
    cl = makeClips 9 200 0
    rs = [ rocOf d cl | d <- [0, 6, 12] ]
    area i = maybe 0 auc (listToMaybe (drop i rs))
    run th d = go gate0 where { go _ [] = []; go g (v : r) = let (g', e) = stepGate th d g v in e : go g' r }
    rankOf s = let ps = [ if a > b then 1 else if a == b then 0.5 else 0 | (a, True) <- s, (b, False) <- s ] in sumOf ps / i2d (length ps)

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
