-- ============================================
-- 15 影であそぶ部屋 📷 ─ 動きのあった「場所」と「量」だけで、障子の影絵が応える。草は近くの動きになびき、鳥は飛び立ち、静かになるともどってくる。
-- 使うのは、画面を 16 × 12 マスに分けた、明るさの変わり方だけ。人の形・顔・だれなのかは調べない。映像は画面に出さず、保存も送信もしない。
-- はじめは合成の動き（ただよう光の玉）で動く。C を押したときだけカメラを使い（ffmpeg が必要）、使えなければ合成の動きのまま続ける。
-- 一度つけたカメラは、窓を閉じるまで動きつづける（もう一度 C や R を押すと、映像を使うのをやめる）。
-- 草は、もとにもどろうとするばね：θ″ = −ω²·θ − c·θ′ + 動き。RK4、刻み 1/60 秒。
-- C カメラ　マウス 動かした所が動きになる　↑↓ 応えやすさ　N 別の動き　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString as B
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gridW, gridH, camPxW, camPxH :: Int           -- マスの数と、受け取るカメラの画素の数
gridW = 16
gridH = 12
camPxW = 160
camPxH = 120

readS, softC, om0, damp, dtS :: Double
readS = 1 / 15                                -- 明るさをくらべる間隔 [秒]
softC = 0.03                                  -- ★ これより小さい変わり方は、カメラのざらつきとみなして 0 にする
om0 = 5                                       -- ★ 草のばねの速さ [1/秒]
damp = 1.6                                    -- ★ ゆれのおさまりやすさ
dtS = 1 / 60                                  -- 計算の刻み [秒]

blocks :: [String]
blocks = ["behaviour", "input", "screens", "body, space", "measure", "everyone", "with AI"]

type Cells = U.Vector Double

cellX, cellY :: Int -> Double                 -- マスのまん中（0〜1）
cellX i = (i2d (i `mod` gridW) + 0.5) / i2d gridW
cellY i = (i2d (i `div` gridW) + 0.5) / i2d gridH

noCells :: Cells
noCells = U.replicate (gridW * gridH) 0

camGrid :: B.ByteString -> Maybe Cells        -- カメラの色 → 16 × 12 の明るさ（0〜1）。1 マスを 16 点の平均で
camGrid f
  | B.length f < 3 * camPxW * camPxH = Nothing
  | otherwise = Just (U.generate (gridW * gridH) (\i -> let (y, x) = i `divMod` gridW in
      sumOf [ i2d (fromIntegral (B.index f (3 * (spot y (q `div` 4) camPxH gridH * camPxW + spot x (q `mod` 4) camPxW gridW) + j))) | q <- [0 .. 15 :: Int], j <- [0, 1, 2] ] / 12240))
  where spot a h n m = max 0 (min (n - 1) (floorI ((i2d a + (0.5 + i2d h) / 4) * i2d n / i2d m)))

ball :: Double -> Int -> Int -> Maybe P2      -- 合成の動き：ただよう 2 つの光の玉。ときどき休む
ball t seed k = if fmod (t + i2d k * 5 + i2d seed * 2) 13 < 9 then Just (0.5 + 0.42 * sin a, 0.52 + 0.3 * sin (a * 1.7 + i2d k)) else Nothing
  where a = t * (0.5 + 0.13 * i2d k) + i2d seed * 1.9 + i2d k * 2.4

lightAt :: Double -> Int -> Cells               -- 合成の明るさ
lightAt t seed = U.generate (gridW * gridH) (\i -> foldl' (\s (bx, by) -> let d = hyp (cellX i - bx) ((cellY i - by) * 0.75) in s + 0.6 * exp ((-d * d) / 0.008)) 0.3 bs)
  where bs = [ b | k <- [0, 1], Just b <- [ball t seed k] ]

change :: Cells -> Cells -> Double -> Cells   -- マスごとの動き（0〜1）
change a b s = U.zipWith (\p q -> let d = abs (p - q) in if d > softC then clampv ((d - softC) * 6 * s) 0 1 else 0) a b

centre :: Cells -> Maybe (Double, Double, Double)            -- 動きのまん中と量
centre c = if s > 0.05 then Just (x / s, y / s, clampv (s / 12) 0 1) else Nothing
  where (s, x, y) = U.ifoldl' (\(!p, !q, !r) i v -> (p + v, q + v * cellX i, r + v * cellY i)) (0, 0, 0) c

nearBy :: Cells -> Double -> Double -> Double -> Double      -- (x, y) の近くの動き
nearBy c x y r = U.ifoldl' (\s i v -> if v > 0 then (let d = hyp (cellX i - x) (cellY i - y) in if d < r then s + v * (1 - d / r) else s) else s) 0 c

push :: Cells -> Double -> Double             -- 草を押す力：動きから遠ざかる向き
push c x = clampv (U.ifoldl' (\s i v -> let d = cellX i - x in if v > 0 && abs d < 0.16 then s - v * signum d * sin (pi * abs d / 0.16) else s) 0 c) (-4) 4

data Blade = Blade { gX0, gLen, gOm, gA, gV, gF :: !Double, gK :: !Int }           -- 草：場所、長さ、ばねの速さ、傾き、傾く速さ、力、種類

blade :: (Double, Double) -> Double -> Double -> Double -> (Double, Double)        -- 草 1 本の 1 歩：（傾き, 傾く速さ）
blade (a, v) f om h = case rk4 (\_ q -> case q of { [p, r] -> [r, -om * om * p - damp * r + f]; _ -> q }) [a, v] 0 h of { [p, r] -> (p, r); _ -> (a, v) }

data Bird = Bird { bHx, bHy, bX, bY, bVx, bVy, bUp, bPh, bD :: !Double }           -- 枝の上の場所、いまの場所、速さ、飛んでいる残り時間、個性、向き

fly :: Double -> Double -> Bird -> Bird       -- 鳥：近くで動きがあると飛び立ち、静かになると枝へもどる（刻み h の半陰的オイラー法）
fly nr h b = b { bUp = up, bVx = vx, bVy = vy, bX = bX b + h * vx, bY = bY b + h * vy, bD = if abs vx > 0.03 then signum vx else bD b }
  where
    up = if nr > 0.5 then 2.6 else max 0 (bUp b - h)
    (tx, ty, k) = if up > 0 then (0.5 + 0.44 * sin (bPh b + up * 1.3), 0.1 + 0.05 * sin (bPh b * 2 + up), 5) else (bHx b, bHy b, 3.2)
    vx = bVx b + h * (k * (tx - bX b) - 2.6 * bVx b)
    vy = bVy b + h * (k * (ty - bY b) - 2.6 * bVy b)

data World = World
  { tm, acc, simA :: !Double, old :: !(Maybe Cells), cells, glow :: !Cells, amt :: !Double, spot15 :: !(Maybe (Double, Double, Double)), sens :: !Double, seed :: !Int     -- old：前の明るさ、cells：いまの動き、glow：ゆっくり消える動き、amt：動きの量、sens：応えやすさ
  , grass :: ![Blade], birds :: ![Bird], mouse :: !(Maybe (Double, Double, Double, Double)), bloom :: !Double
  , cam :: !(Maybe Camera), camUse, live, auto :: !Bool }                         -- カメラ（はじめて C を押したときに開く）、使うか、映像が来ているか

start15 :: World
start15 = World 0 0 0 Nothing noCells noCells 0 Nothing 1 1 gs bs Nothing 0 Nothing False False True
  where
    (gs, bs) = withSeed 1515 (do
      g <- mapM (\i -> do { a <- rnd; b <- rnd; k <- rndInt 4; o <- rnd; pure (Blade ((i2d i + 0.2 + 0.6 * a) / 74) (0.2 + 0.3 * b) (om0 * (0.8 + 0.4 * o)) 0 0 0 k) }) [0 .. 73 :: Int]
      b <- mapM (\i -> do { p <- rnd; d <- rnd; let { hx = 0.16 + 0.112 * i2d i; hy = 0.3 + 0.035 * sin (i2d i * 1.9) }; pure (Bird hx hy hx hy 0 0 0 (p * 6) (if d < 0.5 then -1 else 1)) }) [0 .. 6 :: Int]
      pure (g, b))

main :: IO ()
main = runSketch (sketch "115-15 A room to play with shadows" start15)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> step (frameDt dt) w
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> IO World
step dt w0
  | acc w1 < readS = pure (flow dt w1)
  | otherwise = do
      g <- case cam w1 of
        Just c | camUse w1 -> camLive c >>= \ok -> if ok then camGrid <$> cameraFrame c else pure Nothing
        _ -> pure Nothing
      pure (flow dt (look g w1 { acc = min (acc w1 - readS) readS }))
  where w1 = w0 { tm = tm w0 + dt, acc = acc w0 + dt }

look :: Maybe Cells -> World -> World         -- 前の明るさとくらべて、マスごとの動きを出す
look got w = w { live = isLive, old = Just g, cells = c, spot15 = centre c, mouse = m }
  where
    isLive = maybe False (const True) got
    g = fromMaybe (lightAt (tm w) (seed w)) got
    prev = if isLive /= live w then Nothing else old w
    c0 = maybe noCells (\o -> change o g (sens w)) prev
    (c, m) = case mouse w of
      Just (x, y, dx, dy) | not isLive && not (auto w) ->
        let v = min 1 (hyp dx dy * 14 * sens w) in (U.generate (gridW * gridH) (\i -> v * max 0 (1 - hyp (cellX i - x) (cellY i - y) / 0.13)), Just (x, y, 0, 0))
      q -> (c0, q)

flow :: Double -> World -> World              -- 光・草・鳥の動き
flow dt w = w { glow = gl, amt = am, bloom = bloom w + (1 - exp (-dt / 6)) * (clampv (1 - 1.6 * am) 0 1 - bloom w), simA = if left' > dtS then 0 else left', grass = gs, birds = bs }
  where
    kUp = 1 - exp (-dt / 0.08)
    kDn = 1 - exp (-dt / 0.7)
    gl = U.zipWith (\g c -> g + (if c > g then kUp else kDn) * (c - g)) (glow w) (cells w)
    am = amt w + (1 - exp (-dt / 0.8)) * (maybe 0 (\(_, _, a) -> a) (spot15 w) - amt w)
    (left', n) = count (simA w + dt) (0 :: Int)
    count a k = if a >= dtS && k < 5 then count (a - dtS) (k + 1) else (a, k)
    gs = if n == 0 then grass w else [ let { f = 9 * push gl (gX0 q) + 0.7 * sin (tm w * 0.9 + gX0 q * 7); (a, v) = foldl' (\s _ -> blade s f (gOm q) dtS) (gA q, gV q) [1 .. n] } in q { gA = a, gV = v, gF = f } | q <- grass w ]
    bs = [ foldl' (\q _ -> fly (nearBy gl (bX q) (bY q) 0.2) dtS q) b [1 .. n] | b <- birds w ]

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion p | envFrame env > 5 && not (camUse w) ->
    let { (a, b) = mouseXY env p; x = f2d (a / envW env); y = clampv (f2d ((b - 78) / (envH env - 78))) 0 1 }
    in pure w { auto = False, mouse = Just (maybe (x, y, 0, 0) (\(ox, oy, dx, dy) -> (x, y, dx + x - ox, dy + y - oy)) (mouse w)) }
  _ -> case keyOf ev of
    Ch 's' -> saveSvg "shadow_play" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start15 { cam = cam w }
    Ch 'c' | camUse w -> pure w { camUse = False, live = False, old = Nothing }
           | otherwise -> do
               c <- maybe (startCamera camPxW camPxH) pure (cam w)
               pure w { cam = Just c, camUse = True, old = Nothing }
    ArrU -> pure w { sens = min 3 (i2d (jsRound (sens w * 10 + 2)) / 10) }
    ArrD -> pure w { sens = max 0 (i2d (jsRound (sens w * 10 - 2)) / 10) }
    Ch 'n' -> pure w { seed = seed w + 1, old = Nothing }
    _ -> pure w

scene :: Env -> World -> Picture
scene env wd = view env (
  room env wd
  ++ [ boxA 255 (mixCol night (222, 128, 92) 0.06) 0 0 ww 78, say "A room to play with shadows" 30 36 ink 23 L
     , sayFit ("C camera " ++ (if camUse wd then "on (press: off)" else "off") ++ "   mouse: make motion   UP DOWN how easily it answers " ++ fmtN (sens wd) 1 ++ "   N other motion   A auto   R restart   S save") 30 62 dimc 14 L (ww - 60)
  -- ---- 右下：使っている数だけを、かくさず見せる
     , roundA 238 panelc 14 px py pw ph, sayFit (if live wd then "motion from the camera (16 x 12)" else if auto wd || noMouse then "synthetic motion (16 x 12)" else "motion of the mouse (16 x 12)") (px + 14) (py + 24) ink 14 L (pw - 28) ]
  ++ [ boxA 255 (mixCol (40, 34, 54) glass v) (px + 14 + i2f (i `mod` gridW) * 8) (py + 36 + i2f (i `div` gridW) * 8) 7 7 | (i, v) <- ixs (U.toList (cells wd)) ]
  ++ [ ringAt 255 2.5 badc (px + 14 + d2f sx * 128) (py + 36 + d2f sy * 96) 12 | Just (sx, sy, _) <- [spot15 wd] ]
  ++ [ say "used" tx (py + 50) okc 14 L, sayFit "place and amount" tx (py + 69) ink 14 L tw, say "not used" tx (py + 94) badc 14 L, sayFit "face, shape, name" tx (py + 113) ink 14 L tw, sayFit "video is not shown" tx (py + 133) dimc 14 L tw
     , say "motion" (px + 14) (py + 160) dimc 14 L, hbar (px + 84) (py + 150) (pw - 100) 11 (amt wd) glass
     , sayFit (if camUse wd && not (live wd) then "waiting for the camera (needs ffmpeg)" else if amt wd > 0.18 then "grass bends, birds fly up" else if bloom wd > 0.7 then "it is quiet, so the flowers opened" else "it is getting quieter") (px + 14) (py + 192) ink 14 L (pw - 28) ]
  ++ [ Pictures [roundA 240 (if on then terra else panelc) 13 (30 + i2f i * bw + 3) by (bw - 6) 26, sayFit (show (112 + i) ++ " " ++ s) (30 + i2f i * bw + bw / 2) (by + 18) (if on then night else ink) 14 C (bw - 16)] | (i, s) <- ixs blocks, let on = i == 3 ]
  ++ [ autoBadge env (auto wd), drawSelfTest env ])
  where
    (ww, hh) = (envW env, envH env)
    noMouse = maybe True (const False) (mouse wd)
    (pw, ph) = (306, 214)
    (px, py) = (ww - pw - 34, hh - ph - 78)
    tx = px + 156
    tw = pw - 170
    bw = (ww - 60) / 7
    by = hh - 62

room :: Env -> World -> [Picture]             -- 夕方の障子と、影絵の草・木・鳥
room env wd =
  [ gradBox 0 y0 ww h (252, 206, 138) (222, 128, 92), softDot (ww * 0.66) (y0 + h * 0.34) (h * 0.62) (255, 244, 206) 0.95, dotA 255 (255, 236, 190) (ww * 0.66) (y0 + h * 0.34) (h * 0.2) ]
  ++ [ dotA (255 * 0.09 * d2f v) (255, 252, 226) (d2f (cellX i) * ww) (y0 + d2f (cellY i) * h * 0.92) (h * 0.26 * q) | (i, v) <- ixs (U.toList (glow wd)), v > 0.02, q <- [1, 0.8, 0.6, 0.4, 0.2] ]
  ++ [ polyA 128 (150, 88, 86) [(x1, y1), (x2, y2), (x2, fl), (x1, fl)] | (( x1, y1), (x2, y2)) <- zip hills (drop 1 hills) ]
  ++ [ lineP (h * 0.022) ik branch, capSeg 255 (h * 0.05) ik (ww * 0.02) fl (ww * 0.025) (y0 + h * 0.44) ]
  ++ concat [ seg 255 3 ik bx by (bx + 26) (by + up * 40) : [ ell 255 ik (bx + 8 + k * 8) (by + up * (12 + k * 11)) 24 11 | k <- [0 .. 3] ]
            | i <- [0 .. 8 :: Int], let { u = 0.08 + i2f i * 0.1; bx = ww * u; by = y0 + h * (0.42 - 0.03 * sin (u * 6)); up = if odd i then 1 else -1 } ]
  ++ [ dotA 255 ik bx by (h * 0.022) | (bx, by) <- branch ]
  ++ map birdPic (birds wd) ++ concatMap bladePic (grass wd)
  ++ [ boxA 255 ik 0 (fl - 3) ww (hh - fl + 3) ]
  ++ [ seg 255 9 fr (ww * i / 4) y0 (ww * i / 4) fl | i <- [0 .. 4] ] ++ [ seg 255 3 fr (ww * i2f i / 12) y0 (ww * i2f i / 12) fl | i <- [1 .. 11 :: Int], i `mod` 3 /= 0 ] ++ [ seg 255 3 fr 0 q ww q | i <- [1 .. 4], let q = y0 + (fl - y0) * i / 5 ]
  where
    (ww, hh, y0) = (envW env, envH env, 78)
    h = hh - 78
    fl = y0 + h * 0.88
    ik = (48, 34, 52)
    fr = mixCol ik night 0.4
    hills = [ (ww * u, y0 + h * (0.62 - 0.07 * sin (u * 7) - 0.03 * sin (u * 23))) | i <- [0 .. 50 :: Int], let u = i2f i / 50 ]
    branch = bez 40 (ww * 0.02, y0 + h * 0.5) (ww * 0.2, y0 + h * 0.3) (ww * 0.5, y0 + h * 0.42) (ww * 0.98, y0 + h * 0.31)
    birdPic b =
      let s = h * 0.03
          f = if hyp (bVx b) (bVy b) > 0.05 then d2f (sin (tm wd * 11 + bPh b)) else 0
      in Translate (d2f (bX b) * ww) (y0 + d2f (bY b) * h) (Scale (d2f (bD b)) 1 (Pictures (
           [ ell 255 ik 0 0 (s * 2) (s * 1.25), dotA 255 ik (s * 0.95) (-s * 0.55) (s * 0.95), polyA 255 ik [(s * 1.35, -s * 0.7), (s * 1.95, -s * 0.5), (s * 1.35, -s * 0.35)], polyA 255 ik [(-s * 0.7, 0), (-s * 2, -s * 0.2), (-s * 1.8, s * 0.35)] ]
           ++ (if f /= 0 then [ polyA 255 ik [(-s * 0.6, -s * 0.2), (s * 0.4, -s * 0.2), (-s * 0.4, -s * 0.2 - 1.7 * s * f)], polyA 255 ik [(-s * 0.5, -s * 0.1), (s * 0.5, -s * 0.1), (s * 0.2, -s * 0.1 - 1.4 * s * f)] ] else []))))
    bladePic q =
      let a = d2f (clampv (gA q) (-1.2) 1.2)
          l = d2f (gLen q) * h * 0.95
          x = d2f (gX0 q) * ww
          (tx, ty) = (x + sin a * l, fl - cos a * l)
          r = h * 0.03
      in lineP 3.5 ik (bez 10 (x, fl) (x, fl - l * 0.4) (x + sin (a * 0.5) * l * 0.7, fl - cos (a * 0.5) * l * 0.75) (tx, ty))
         : (case gK q of
              0 -> [ turnAt tx ty (f2d a + (k - 2.5) * 0.5 * (0.25 + 0.75 * bloom wd)) [ell 255 ik 0 (-r * 0.7) (r * 0.55) (r * 1.4)] | k <- [0 .. 5] ]
              1 -> [ turnAt tx ty (f2d a) [ell 255 ik 0 0 (h * 0.014) (h * 0.07)] ]
              _ -> [])

-- ---------- やってみよう ----------
-- 1. マウスをゆっくり・すばやく動かそう。鳥が飛び立つのは、どんな動き？ 止まっていると、何が起きる？
-- 2. カメラで試すなら、まわりの人にひとこと言ってから。どこに立てば、草だけを動かせる？
-- 3. ★ softC を 0 にすると、だれもいなくても草がゆれるのはなぜ？
-- 4. 16 × 12 マスの「動き」だけで、何が分からないままになっている？ それは、足りない所？ それとも、よい所？
-- 5. 大きく動けない人も楽しめるように、↑↓ の応えやすさのほかに、どんな工夫ができる？

-- ---- 自己テスト（合成の動きだけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("明るさが同じなら、動きはどのマスも 0。まん中もない", U.all (== 0) (change a a 1) && none (centre noCells))
  , ("動きはいつも 0〜1。応えやすさ 0 なら何も起きない", U.all (\v -> v >= 0 && v <= 1) c && U.any (> 0.1) c && U.all (== 0) (change a b 0))
  , ("カメラのざらつきほどの小さな変わり方は、数えない", U.all (== 0) (change a (U.imap (\i v -> v + (if odd i then 0.012 else -0.012)) a) 3))
  , ("1 マスだけ動けば、動きのまん中はそのマス。草は、動きから遠ざかる向きに押される", case centre one of { Just (x, y, _) -> near x (3.5 / 16) 1e-9 && near y (5.5 / 12) 1e-9 && push one (x + 0.08) > 0.5 && push one (x - 0.08) < -0.5 && push one (x + 0.3) == 0; _ -> False })
  , ("合成の動きは、いつも同じ（ちがう種ならちがう）", and [ lightAt t 2 == lightAt t 2 | t <- [1, 5, 9.3] ] && U.or (U.zipWith (\p q -> abs (p - q) > 0.05) (lightAt 3 1) (lightAt 3 2)))
  , ("草のゆれは、減っていく振動の式と合う（1.5 秒後）", near (fst y90) (0.6 * exp (-g * t90) * (cos (w * t90) + (g / w) * sin (w * t90))) 1e-5)
  , ("鳥は、動きがあると飛び立ち、静かになると枝にもどる", bY hi < 0.2 && near (bX lo) 0.3 0.01 && near (bY lo) 0.3 0.01) ]
  where
    none = maybe True (const False)
    a = lightAt 2 1
    b = lightAt (2 + readS) 1
    c = change a b 1
    one = noCells U.// [(5 * gridW + 3, 1)]
    (y90, t90) = foldl' (\(s, t) _ -> (blade s 0 om0 dtS, t + dtS)) ((0.6, 0), 0) [1 .. 90 :: Int]
    g = damp / 2
    w = sqrt (om0 * om0 - g * g)
    hi = foldl' (\q _ -> fly 1 dtS q) (Bird 0.3 0.3 0.3 0.3 0 0 0 1 1) [1 .. 120 :: Int]
    lo = foldl' (\q _ -> fly 0 dtS q) hi [1 .. 900 :: Int]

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
-- ---- ルンゲ–クッタ法（RK4）の 1 歩。y は数のリスト、f t y が傾き
rk4 :: (Double -> [Double] -> [Double]) -> [Double] -> Double -> Double -> [Double]
rk4 f y t h = r `seq` y'
  where
    ad a b k = zipWith (\u v -> u + v * k) a b
    k1 = f t y
    k2 = f (t + h / 2) (ad y k1 (h / 2))
    k3 = f (t + h / 2) (ad y k2 (h / 2))
    k4 = f (t + h) (ad y k3 h)
    y' = [ v + (h / 6) * (a + 2 * b + 2 * c + d) | (v, (a, b, c, d)) <- zip y (zip4' k1 k2 k3 k4) ]
    r = foldl' (\u v -> v `seq` u) () y'
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []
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
