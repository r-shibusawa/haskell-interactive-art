-- ============================================
-- 00 使える人が変わる場面 ─ 町の案内板を 8 つの場面で使う。まぶしい外、片手がふさがる、音が出せない、細かい字が見えにくい…。
-- 場面ごとに「使えなくなること」があり、それが要る道は通れない。受けとる道と、伝える道が 1 本ずつ残れば使える。
-- 道が 1 本だけの設計は、1 つの場面で行き止まりになる。どの道を足せばよいかは、256 通りの設計を全部調べてさがす。
-- 1〜8 道をつける・はずす　← → 場面　Z X 設計の見本　N おすすめの道を足す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (clearBit, complementBit, popCount, setBit, shiftR, testBit, xor, (.&.), (.|.))
import Data.List (findIndex, foldl')
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

can :: [String]                               -- 場面によって、できなくなること（番号 0〜7）
can = ["seeing fine detail", "seeing", "hearing", "speaking", "precise pressing", "pressing by hand", "using two hands", "feeling by touch"]

-- ★ 道：名前 2 行、要ること、伝える道かどうか（ちがえば受けとる道）
data Way = Way { wName :: !(String, String), wNeeds :: ![Int], wOut :: !Bool }

ways :: [Way]
ways =
  [ Way ("small", "text") [0, 1] False, Way ("large", "text") [1] False, Way ("read", "aloud") [2] False, Way ("felt", "dots") [7] False
  , Way ("small", "buttons") [4, 5] True, Way ("large", "button") [5] True, Way ("pinch", "zoom") [5, 6] True, Way ("by", "voice") [3] True ]

wayName :: Way -> String
wayName v = let (a, b) = wName v in a ++ " " ++ b

-- ★ 場面：名前、使えなくなること、説明
scenes :: [(String, [Int], String)]
scenes =
  [ ("Usual day", [], "every way is open"), ("Glaring sun", [0], "sunlight hides the fine print"), ("One hand is busy", [4, 6], "carrying a bag or a baby"), ("Quiet library", [2, 3], "no sound, no speaking")
  , ("Wearing gloves", [4, 7], "fine movement and touch do not get through"), ("Small print blurs", [0], "today only or always: the way needed is the same"), ("Screen not visible", [0, 1], "using it without looking"), ("Cannot press", [4, 5, 6, 7], "using it by voice, for example") ]

plans :: [(String, Int)]                      -- 設計の見本（ビット i = 道 i）
plans = [("text and buttons only", 17), ("large text and button", 34), ("voice only", 132), ("two of each", 166), ("everything", 255)]

-- ---- 計算：場面 = 使えなくなることの集まり（ビットの列）
lost :: [Int] -> Int
lost = foldl' setBit 0

needs :: U.Vector Int                         -- 道ごとの、要ることの集まり
needs = U.fromList (map (lost . wNeeds) ways)

lostOf :: [Int]                               -- 場面ごとの、使えなくなることの集まり
lostOf = [ lost l | (_, l, _) <- scenes ]

wayOpen :: Int -> Int -> Bool                 -- 要ることが 1 つも欠けていなければ、通れる
wayOpen w l = needs U.! w .&. l == 0

openWays :: Int -> Int -> [Int]
openWays plan l = [ w | w <- [0 .. 7], testBit plan w, wayOpen w l ]

usable :: Int -> Int -> Bool                  -- 受けとる道（0〜3）と伝える道（4〜7）が、1 本ずつ
usable plan l = any (< 4) o && any (>= 4) o
  where o = openWays plan l

works, pairsOk :: Int -> Int
works plan = length (filter (usable plan) lostOf)
pairsOk plan = length [ () | (i, a) <- ixs lostOf, b <- drop (i + 1) lostOf, usable plan (a .|. b) ]   -- 2 つの場面が重なったとき（28 組）

smallest :: [Int]                             -- 全部の場面で使える、いちばん少ない設計
smallest = filter ((== k) . popCount) ok
  where { ok = filter ((== 8) . works) [0 .. 255]; k = foldl' min 8 (map popCount ok) }

advise :: Int -> Maybe Int                    -- 1 本足すなら
advise plan = fst (foldl' one (Nothing, score plan) [ w | w <- [0 .. 7], not (testBit plan w) ])
  where
    score p = works p * 100 + pairsOk p
    one (b, v) w = let u = score (setBit plan w) in if u > v then (Just w, u) else (b, v)

twoStep :: Int -> Maybe Int                   -- 1 本では増えないときは、2 本の組でさがす
twoStep plan
  | isJust a || works plan == 8 = a
  | otherwise = listToMaybe [ i | i <- [0 .. 7], j <- [0 .. 7], works (setBit (setBit plan i) j) > works plan, not (testBit plan i) ]
  where a = advise plan

data World = World { plan0, scn, preset :: !Int, clock :: !Double, auto :: !Bool }

start00 :: World
start00 = World 17 1 0 0 True

main :: IO ()
main = runSketch (sketch "117-00 Situations" start00)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "situations" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | p /= preset w = w' { preset = p, plan0 = snd (at' plans p ("", 17)) }
  | otherwise = w'
  where
    t = clock w + dt
    q = 1 + floorI (t / 2.2)
    p = (q `div` 8) `mod` length plans
    w' = w { clock = t, scn = q `mod` 8 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case (findIndex (inBox p) (map (cellBox env) [0 .. 7]), findIndex (inBox p) (map (rowBox env) [0 .. 7])) of
      (Just c, _) -> m { plan0 = complementBit (plan0 w) c }
      (_, Just r) -> m { scn = r }
      _ -> w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start00
      ArrR -> m { scn = (scn w + 1) `mod` 8 }
      ArrL -> m { scn = (scn w + 7) `mod` 8 }
      Ch 'x' -> choose 1
      Ch 'z' -> choose (length plans - 1)
      Ch 'n' -> m { plan0 = maybe (plan0 w) (setBit (plan0 w)) (twoStep (plan0 w)) }
      _ | digitOf k >= 1 && digitOf k <= 8 -> m { plan0 = complementBit (plan0 w) (digitOf k - 1) }
      _ -> w
  where
    m = w { auto = False }
    choose d = let p = (preset w + d) `mod` length plans in m { preset = p, plan0 = snd (at' plans p ("", 17)) }

-- 右の表の場所
tableOf, cellBox, rowBox :: Env -> Int -> Box
tableOf env _ = let w = envW env * 0.4 in (w + 52, 88, envW env - w - 82, envH env - 134)
cellBox env i = let { (x, y, w, _) = tableOf env 0; cw = (w - 218) / 8 } in (x + 156 + i2f i * cw + 2, y + 60, cw - 4, 46)
rowBox env j = let { (x, y, w, h) = tableOf env 0; rh = min 44 ((h - 280) / 8) } in (x + 8, y + 116 + i2f j * rh, w - 16, rh)

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Situations change who can use it" "1-8 add or remove a way (or click the table)   LEFT RIGHT situation   Z X sample designs   N add the suggested way   A auto   R restart   S save"
  , drawKiosk env w 30 88 (envW env * 0.4) (envH env - 134), drawTable env w
  , note env "The situations are a model made for this sketch. People differ, even in the same situation.", autoBadge env (auto w), drawSelfTest env ]

drawKiosk :: Env -> World -> Float -> Float -> Float -> Float -> Picture     -- 案内板と、使う人
drawKiosk env w x y wd h = Pictures (
  [ sheet x y wd h ("Situation: " ++ name) sora, clipBox gx' gy' gw' gh' 6 picture
  , sayFit why (x + 18) yy ink 15 L (wd - 36), sayFit (if null ls then "nothing is lost" else "lost: " ++ joinWith ", " (map (\i -> at' can i "") ls)) (x + 18) (yy + 26) aka 14 L (wd - 36) ]
  ++ [ Pictures [say s (x + 18) (yy + 60 + i2f k * 32) dimc 14 L, sayFit (if null o then "none left" else show (length o) ++ " left: " ++ joinWith ", " (map (wayName . (ways !!)) o)) (x + 158) (yy + 60 + i2f k * 32) (if null o then badc else okc) 14 L (wd - 176)] | (k, s, o) <- [(0 :: Int, "ways to receive", ins), (1, "ways to tell", outs)] ]
  ++ [ roundA 255 (if ok then mori else aka) 8 (x + 18) (y + h - 62) (wd - 36) 44, markShape (if ok then 0 else 5) (x + 44) (y + h - 40) 10 kami
     , sayFit (if ok then "Usable in this situation" else "Dead end: no way to " ++ (if not (null ins) then "tell" else if not (null outs) then "receive" else "receive or tell")) (x + 66) (y + h - 34) kami 17 L (wd - 100) ])
  where
    s0 = scn w
    (name, ls, why) = at' scenes s0 ("", [], "")
    l = lost ls
    ok = usable (plan0 w) l
    o0 = openWays (plan0 w) l
    (ins, outs) = (filter (< 4) o0, filter (>= 4) o0)
    (gx', gy', gw', gh') = (x + 14, y + 42, wd - 28, h * 0.56)
    yy = gy' + gh' + 28
    fr = i2f (envFrame env)
    sky = at' [(206, 224, 226), (255, 232, 160), (214, 226, 206), (226, 212, 192), (214, 226, 240), (232, 222, 230), (206, 216, 222), (222, 226, 206)] s0 kami
    (bx, by) = (gx' + gw' * 0.72, gy' + gh' * 0.42)
    (px, py, s) = (gx' + gw' * 0.24, gy' + gh' * 0.95, gh' * 0.62)
    (sx, sy) = (gx' + gw' * 0.2, gy' + gh' * 0.2)
    bubble t = [balloon (px - 48) (py - s - 44) 96 34 kami px (py - s * 0.98), say t px (py - s - 22) ink 14 C]
    glove a = ell 255 mori (px + a * s) (py - s * 0.42) (s * 0.14) (s * 0.16)
    picture =
      [ boxA 255 sky gx' gy' gw' gh', boxA 255 (mixCol sky kuri 0.3) gx' (gy' + gh' * 0.84) gw' (gh' * 0.2) ]
      ++ [ Pictures (dotA 255 hima sx sy 70 : [ seg 255 6 hima (sx + 44 * cos a) (sy + 44 * sin a) (sx + 66 * cos a) (sy + 66 * sin a) | k <- [0 .. 11 :: Int], let a = i2f k * pi / 6 + fr * 0.002 ]) | s0 == 1 ]
      ++ [ boxA 255 (mixCol (at' [coral, mori, sora, hima, kuri] ((i * 3 + k) `mod` 5) kuri) kami 0.3) (gx' + 14 + i2f i * 16) (gy' + 74 + i2f k * 74 - hh) 13 hh | s0 == 3, k <- [0 .. 2], i <- [0 .. 10], let hh = i2f (38 + ((i * 7 + k * 5) `mod` 4) * 5) ]
      ++ [ dotA 255 (255, 255, 255) (gx' + wrapF gw' (i2f i * 97 + 20 * sin (fr * 0.01 + i2f i))) (gy' + wrapF (gh' * 0.84) (i2f i * 61 + fr * 0.5)) 5 | s0 == 4, i <- [0 .. 39 :: Int] ]
      ++ [ boxA 255 kuri (bx - 8) by 16 (gh' * 0.48), roundA 255 kuri 8 (gx' + gw' * 0.47) (gy' + gh' * 0.1) (gw' * 0.5) (gh' * 0.52), roundA 255 kami 5 (gx' + gw' * 0.49) (gy' + gh' * 0.13) (gw' * 0.46) (gh' * 0.46)
         , drawPanel (plan0 w) l (gx' + gw' * 0.49) (gy' + gh' * 0.13) (gw' * 0.46) (gh' * 0.46), folk px py s coral 4 1 ]
      ++ (case s0 of
            2 -> [roundA 255 hima 5 (px - s * 0.24) (py - s * 0.6) (s * 0.2) (s * 0.3), dotA 255 kami (px - s * 0.14) (py - s * 0.6) (s * 0.13)]
            4 -> [glove 0.2, glove (-0.2)]
            6 -> [seg 255 5 kami (px + s * 0.17) (py - s * 0.45) (px + s * 0.42) py]
            3 -> bubble "Quiet"
            7 -> bubble "by voice"
            _ -> [])

drawPanel :: Int -> Int -> Float -> Float -> Float -> Float -> Picture       -- 案内板の画面：いまの設計にある道だけが並ぶ
drawPanel plan l x y w h = Pictures (concat [ p | (k, p) <- zip [0 ..] parts, testBit plan k ])
  where
    u = w / 100
    tone k = if wayOpen k l then ink else (196, 188, 178)
    parts =
      [ [ seg 255 1.6 (tone 0) (x + (6 + 7.4 * i2f j) * u) (y + h * 0.4 + i2f i * 11) (x + (6 + 7.4 * i2f j + (if (i + j) `mod` 3 == 0 then 6 else 4.4)) * u) (y + h * 0.4 + i2f i * 11) | i <- [0 .. 2 :: Int], j <- [0 .. 6 :: Int] ]   -- 読めないほど小さな字は、線で表す
      , [ sayFit "Market 9:00" (x + 6 * u) (y + h * 0.28) (tone 1) 24 L (62 * u) ]
      , [ linePA 255 3 (tone 2) (arcPts (x + 78 * u) (y + h * 0.18) d d (-0.9) 0.9) | i <- [0 .. 2 :: Int], let d = (10 + i2f i * 9) * u ]
      , [ dotA 255 (tone 3) (x + 66 * u + i2f i * 5.2 * u) (y + h * 0.4 + i2f j * 5) 3.6 | i <- [0 .. 5 :: Int], j <- [0 .. 5 :: Int], (i * 5 + j * 3 + i * j) `mod` 3 /= 0 ]
      , [ roundA 255 (tone 4) 2 (x + (6 + i2f i * 7) * u) (y + h * 0.88) (4 * u) (4 * u) | i <- [0 .. 3 :: Int] ]
      , [ roundA 255 (if wayOpen 5 l then coral else (206, 198, 188)) 6 (x + 38 * u) (y + h * 0.72) (30 * u) (h * 0.22), say "OK" (x + 53 * u) (y + h * 0.865) (if wayOpen 5 l then ink else dimc) 14 C ]
      , [ arrowTo (x + 82 * u) (y + h * 0.8) (x + 73 * u) (y + h * 0.9) (tone 6) 2, arrowTo (x + 84 * u) (y + h * 0.78) (x + 93 * u) (y + h * 0.68) (tone 6) 2 ]
      , [ roundA 255 (tone 7) (3 * u) (x + 90 * u) (y + h * 0.3) (5 * u) (h * 0.16), boxA 255 (tone 7) (x + 92 * u) (y + h * 0.46) (1.2 * u) (h * 0.1) ] ]

drawTable :: Env -> World -> Picture
drawTable env w = Pictures (
  [ sheet x y wd h ("Design: " ++ (if snd pr == plan then fst pr else "your own choice") ++ " (" ++ show (popCount plan) ++ " ways)") coral
  , say "ways to receive" (nx + cw * 2) (y + 52) sora 14 C, say "ways to tell" (nx + cw * 6) (y + 52) aka 14 C ]
  ++ [ Pictures [roundA 255 (if on then (if wOut v then aka else mixCol sora ink 0.25) else (236, 230, 220)) 5 a b c d, sayFit (show (i + 1) ++ " " ++ fst (wName v)) (a + c / 2) (b + 19) tc 14 C (c - 4), sayFit (snd (wName v)) (a + c / 2) (b + 37) tc 14 C (c - 4)]
     | (i, v) <- ixs ways, let { on = testBit plan i; (a, b, c, d) = cellBox env i; tc = if on then kami else dimc } ]
  ++ concat [ [ if j == scn w then roundA 110 hima 5 a (b + 1) c (rh - 2) else Blank, sayFit name (x + 16) (b + rh / 2 + 5) ink 14 L 138 ]
              ++ [ if not (testBit plan i) then dotA 255 linec cx cy 5 else if wayOpen i l then markShape 0 cx cy 9 (if wOut v then aka else sora) else Pictures [seg 255 2.5 dimc (cx - 7) (cy - 7) (cx + 7) (cy + 7), seg 255 2.5 dimc (cx + 7) (cy - 7) (cx - 7) (cy + 7)]
                 | (i, v) <- ixs ways, let { cx = nx + (i2f i + 0.5) * cw; cy = b + rh / 2 } ]
              ++ [ if usable plan l then say "usable" (x + wd - 14) (b + rh / 2 + 5) okc 14 R else say "x" (x + wd - 16) (b + rh / 2 + 5) badc 18 R ]
            | (j, (name, ls, _)) <- ixs scenes, let { (a, b, c, rh) = rowBox env j; l = lost ls } ]
  ++ [ say "usable situations" (x + 16) by dimc 14 L, hbar (x + 166) (by - 11) (wd - 330) 14 (i2d n / 8) mori, say (show n ++ " / 8") (x + wd - 16) by ink 15 R
     , say "two at once" (x + 16) (by + 28) dimc 14 L, hbar (x + 166) (by + 17) (wd - 330) 14 (i2d m / 28) hima, say (show m ++ " / 28 pairs") (x + wd - 16) (by + 28) ink 15 R
     , sayBox advice (x + 16) (by + 60) (wd - 32) ink ])
  where
    (x, y, wd, h) = tableOf env 0
    plan = plan0 w
    pr = at' plans (preset w) ("", 0)
    nx = x + 156
    cw = (wd - 218) / 8
    by = y + 116 + 8 * min 44 ((h - 280) / 8) + 30
    (n, m) = (works plan, pairsOk plan)
    advice = case twoStep plan of
      Just a -> "One more way to add (N): " ++ wayName (ways !! a) ++ ".  The smallest design that works in every situation has " ++ show (maybe 0 popCount (listToMaybe smallest)) ++ " ways, and there are " ++ show (length smallest) ++ " of them."
      Nothing | n == 8 -> "No dead ends in these 8 situations. When situations overlap, a way can still disappear, so keep a way to ask a person too."
              | otherwise -> "The ways here cannot add any more."

-- ---------- やってみよう ----------
-- 1. 「text and buttons only」から N を何回押すと、8 つの場面で使えるようになる？
-- 2. 4 本だけで、8 つの場面を通れる設計を自分で見つけよう
-- 3. 「Screen not visible」と「Quiet library」が重なったとき、残る道はどれ？
-- 4. ★ scenes に、自分が最近こまった場面を 1 つ足そう（表の行の数 8 も直す）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("256 の設計 × 8 の場面が、1 つずつ数えた答えと合う", and [ usable p l == brute p l | p <- ps, l <- lostOf ])
  , ("道を足して、使えなくなることはない", and [ not (usable p l) || usable (setBit p w) l | p <- ps, w <- [0 .. 7], l <- lostOf ])
  , ("使えなくなることが増えて、使えるようになることはない", and [ not (usable p (a .|. b)) || (usable p a && usable p b) | p <- ps, a <- lostOf, b <- lostOf ])
  , ("受けとる道と伝える道が 1 本ずつの設計は、どれもどこかの場面で行き止まり", and [ works (setBit (setBit 0 a) b) /= 8 | a <- [0 .. 3], b <- [4 .. 7] ])
  , ("いちばん少ない設計は、どの 1 本をはずしても行き止まりができる", all ((> 2) . popCount) smallest && not (null smallest) && and [ not (testBit p w) || works (clearBit p w) < 8 | p <- smallest, w <- [0 .. 7] ])
  , ("全部の道があれば 8 場面で使え、道がなければ 0", works 255 == 8 && works 0 == 0)
  , ("おすすめを足していくと、どの見本からも 8 場面にとどく", all (\p -> works (climb (8 :: Int) p) == 8) [17, 34, 132]) ]
  where
    ps = [0 .. 255]
    brute p l = let { bit' n i = (n `div` 2 ^ i) `mod` 2 == (1 :: Int); good = [ wOut v | (i, v) <- ixs ways, bit' p i, not (any (bit' l) (wNeeds v)) ] } in or good && not (and good)
    climb n p = case twoStep p of { Just a | n > 0 && works p < 8 -> climb (n - 1) (setBit p a); _ -> p }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（町の掲示板：あたたかい灰色、さんご色、深い緑、ひまわり色）
type RGB = (Float, Float, Float)

board, kami, ink, coral, mori, hima, sora, kuri, aka, dimc, linec, okc, badc, panelc :: RGB
board = (226, 220, 209)                       -- 掲示板
kami = (255, 252, 245)                        -- 紙
panelc = kami
ink = (44, 42, 40)                            -- 文字
coral = (224, 98, 76)                         -- さんご
mori = (28, 98, 76)                           -- 深緑
hima = (244, 186, 44)                         -- ひまわり
sora = (62, 114, 168)                         -- 空
kuri = (128, 90, 66)                          -- 栗
aka = (172, 46, 32)                           -- 強い文字
dimc = (88, 82, 76)                           -- 小さい文字
linec = (212, 204, 192)
okc = (18, 96, 62)
badc = (170, 36, 24)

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

-- 掲示板の地：うすい丸・三角・四角の模様（ふつうの大きさのときは 1 回だけ作って使いまわす）
boardBg :: Env -> Picture
boardBg env = if envW env == 1280 && envH env == 800 then board1280 else boardOf (envW env) (envH env)

board1280 :: Picture
board1280 = boardOf 1280 800

boardOf :: Float -> Float -> Picture
boardOf w h = Pictures (boxA 255 board 0 0 w h : [ Translate x y tile | x <- takeWhile (< w) (iterate (+ 120) 0), y <- takeWhile (< h) (iterate (+ 80) 0) ])
  where
    g = colA 26 (120, 100, 76)
    tile = Color g (Pictures [Translate 20 20 (disc 5), Polygon [(56, 56), (65, 56), (65, 65), (56, 65)], Polygon [(100, 14), (106, 25), (94, 25)], Polygon [(20, 54), (26, 60), (20, 66), (14, 60)]])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 coral 0 18 12 28, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 456)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then aka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> RGB -> Picture     -- 1 枚の張り紙（見出しと、画びょうの色）
sheet x y w h ttl pin = Pictures
  [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) w h, roundA 255 kami 6 x y w h
  , dotA 60 (60, 46, 30) (x + w - 16) (y + 17) 12, dotA 255 pin (x + w - 18) (y + 14) 12, dotA 150 (255, 255, 255) (x + w - 20) (y + 12) 4
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L (w - 50) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

phase :: Double -> Double -> Int -> Int       -- 自動デモの番：時刻 t、1 つ per 秒、n 通りをくり返す
phase t per n = floorI (t / per) `mod` n

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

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
-- ---- 形と模様（色だけに頼らないしるし）
markShape :: Int -> Float -> Float -> Float -> RGB -> Picture     -- k = 0 丸　1 四角　2 三角　3 ひし形　4 星　5 十字
markShape k x y r c = Pictures (map (Color (col c)) (markPolys k x y r))

markPolys :: Int -> Float -> Float -> Float -> [Picture]          -- しるしの形（へこんだ形は、へこみのない形に分ける）
markPolys k x y r = case k `mod` 6 of
  0 -> [Translate x y (disc r)]
  1 -> [Polygon (roundPts (r * 0.15) (x - r * 0.88) (y - r * 0.88) (r * 1.76) (r * 1.76))]
  4 -> [ Polygon (map at4 [(0, 0), star (2 * i - 1), star (2 * i), star (2 * i + 1)]) | i <- [0 .. 4] ]
  5 -> [Polygon (map at4 [(-1, -0.36), (1, -0.36), (1, 0.36), (-1, 0.36)]), Polygon (map at4 [(-0.36, -1), (0.36, -1), (0.36, 1), (-0.36, 1)])]
  q -> [Polygon (map at4 (if q == 2 then [(0, -1.1), (1.06, 0.8), (-1.06, 0.8)] else [(0, -1.2), (1.05, 0), (0, 1.2), (-1.05, 0)]))]
  where
    at4 (a, b) = (x + a * r, y + b * r)
    star :: Int -> (Float, Float)
    star i = let { q = if odd i then 0.52 else 1.2; a = i2f i * pi / 5 } in (q * sin a, -q * cos a)

markEdge :: Int -> Float -> Float -> Float -> RGB -> RGB -> Picture  -- ふちどりのある、しるし
markEdge k x y r c edge = Pictures [markShape k x y (r + max 1 (r * 0.16) * (if k `mod` 6 >= 2 then 1.4 else 0.7)) edge, markShape k x y (r - 0.3) c]

ringO :: Float -> Float -> RGB -> Float -> Float -> Picture       -- 中の空いた丸（太さ wt、直径 d）
ringO wt d c x y = ringAt 255 wt c x y d

patBox :: Int -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 模様つきの四角。k = 0 無地　1 ななめ線　2 点　3 横線　4 格子　5 逆のななめ線
patBox k x y w h c = patBoxG k x y w h c (mixCol c kami 0.62)

patBoxG :: Int -> Float -> Float -> Float -> Float -> RGB -> RGB -> Picture   -- 地の色も決める
patBoxG k0 x y w h c ground
  | w <= 0 || h <= 0 = Blank
  | k == 0 = boxA 255 c x y w h
  | otherwise = Pictures [boxA 255 ground x y w h, Color (col c) (Pictures (case k of { 1 -> up; 5 -> down; 4 -> up ++ down; 3 -> rows; _ -> dots }))]
  where
    k = k0 `mod` 6
    e = 2.12                                  -- 太さ 3 のななめ線の、横の半分の幅
    clipP ps = foldl' (flip cutBy) ps [\(a, _) -> a - x, \(a, _) -> x + w - a, \(_, b) -> b - y, \(_, b) -> y + h - b]
    poly' ps = [ Polygon q | let q = clipP ps, length q > 2 ]
    steps = takeWhile (< w + e) (iterate (+ 9) (-h))
    up = concat [ poly' [(x + i - e, y + h), (x + i + e, y + h), (x + i + h + e, y), (x + i + h - e, y)] | i <- steps ]
    down = concat [ poly' [(x + i - e, y), (x + i + e, y), (x + i + h + e, y + h), (x + i + h - e, y + h)] | i <- steps ]
    rows = concat [ poly' [(x, y + j - 1.5), (x + w, y + j - 1.5), (x + w, y + j + 1.5), (x, y + j + 1.5)] | j <- takeWhile (< h) (iterate (+ 8) 4) ]
    dots = concat [ poly' [ (x + i + 2.4 * cos a, y + j + 2.4 * sin a) | q <- [0 .. 7 :: Int], let a = i2f q * pi / 4 ]
                  | (r, j) <- zip [0 :: Int ..] (takeWhile (< h + 4) (iterate (+ 8) 5)), i <- takeWhile (< w + 4) (iterate (+ 10) (if odd r then 9 else 4)) ]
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
-- ---- 絵の道具：人・ふきだし・矢印のしるし
folk :: Float -> Float -> Float -> RGB -> Int -> Float -> Picture     -- 合成の人（顔はかかない）。(x, y) = 足もと、s = 背の高さ、k = 胸のしるしの形、look = 向き（−1〜1）
folk x y s c k look = Pictures
  [ ell 40 (60, 46, 30) x y (s * 0.42) (s * 0.09), leg (-0.11), leg 0.025
  , roundA 255 c (s * 0.1) (x - s * 0.09) (y - s * 0.68) (s * 0.34) (s * 0.44)
  , ell 255 (236, 208, 178) hx (y - s * 0.82) (s * 0.27) (s * 0.29), polyA 255 (mixCol kuri ink 0.5) (arcPts hx (y - s * 0.85) (s * 0.3) (s * 0.28) pi (2 * pi)), markShape k x (y - s * 0.48) (s * 0.075) kami ]
  where { hx = x + look * s * 0.02; leg a = roundA 255 (mixCol c ink 0.45) (s * 0.03) (x + s * a) (y - s * 0.3) (s * 0.085) (s * 0.3) }

balloon :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- ふきだし。(tx, ty) = しっぽの先
balloon x y w h c tx ty = Pictures [polyA 255 c [(x + w * 0.36, y + h - 2), (x + w * 0.5, y + h - 2), (tx, ty)], roundA 255 c 12 x y w h]

handMark :: Float -> Float -> Float -> RGB -> Picture              -- 矢印のしるし（先が (x, y)）
handMark x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[a, b, d], [a, d, g], [a, g, i], [d, e, f, g]])), lineP 1.6 kami (map p [a, b, d, e, f, g, i, a]) ]
  where { p (u, v) = (x + u * s, y + v * s); a = (0, 0); b = (0, 1); d = (0.26, 0.77); e = (0.45, 1.14); f = (0.61, 1.06); g = (0.43, 0.7); i = (0.76, 0.69) }

arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
arrowTo = arrowA 255

arrowA :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture      -- 透明度つきの矢印
arrowA al x1 y1 x2 y2 c sw = Pictures [ seg al sw c x1 y1 (x2 - u * s) (y2 - v * s), polyA al c [(x2, y2), (x2 - u * s - v * s * 0.6, y2 - v * s + u * s * 0.6), (x2 - u * s + v * s * 0.6, y2 - v * s - u * s * 0.6)] ]
  where { d = max 0.001 (dist2 (x1, y1) (x2, y2)); u = (x2 - x1) / d; v = (y2 - y1) / d; s = 5 + sw * 2 }

voiceBars :: Float -> Float -> RGB -> Double -> Picture            -- 声のしるし（5 本の棒がゆれる）。t = 時刻
voiceBars x y c t = Pictures [ roundA 255 c 3 (x + i2f k * 12) (y - a / 2) 6 a | k <- [0 .. 4 :: Int], let a = d2f (5 + 9 * abs (sin (t * 7 + i2d k * 1.3))) ]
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
