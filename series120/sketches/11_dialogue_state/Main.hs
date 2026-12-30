-- ============================================
-- 11 分からないまま話を進める ─ 飲み物の屋台。ロボットは、ときどき聞きちがえる。だから「注文はこれ」と決めつけず、16 通りの注文の全部に、確率（信念）を持っておく。
-- 聞こえるたびに、ベイズの式で確率を直す。聞き返すか、作り始めるか？ いちばんありそうな注文の確率が θ をこえたら作り始め、こえなければ、いちばんわからない所をたずねる。
-- お客さんは合成。聞こえ方のまちがいの割合は、この教材で決めた模型で、ロボットもそれを知っていることにする。どの質問がよいかの計算は 118/08。
-- ← → 作り始める境目 θ　↑↓ さわがしさ　1〜3 自分でたずねる　M 作り始める　N 次のお客さん　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

slots :: [(String, [String])]                 -- 注文の 3 つの項目：飲み物、大きさ、温度
slots = [("drink", ["tea", "cocoa", "lemonade", "milk"]), ("size", ["small", "large"]), ("heat", ["cold", "hot"])]

cupCols :: [RGB]
cupCols = [(150, 180, 104), (150, 98, 74), (244, 222, 110), (250, 246, 236)]

partS :: Double                               -- ★ はじめの注文で、それぞれの項目を言う割合（言わない項目がある）
partS = 0.55

type Goal = [Int]                             -- 1 つの注文：3 つの項目の番号

-- ---- 信念の計算
goals :: [Goal]
goals = [ [d, s, t] | d <- [0 .. 3], s <- [0, 1], t <- [0, 1] ]

valsOf :: Int -> [String]
valsOf k = maybe [] snd (listToMaybe (drop k slots))

sizeOf :: Int -> Int
sizeOf k = if k == 0 then 4 else 2

valName :: Int -> Int -> String
valName k v = at' (valsOf k) v ""

hear :: Int -> Int -> Double -> Rand Int      -- 正しく聞こえるのは 1 − din、あとは別の値に均等に散る
hear slot v din = do { u <- rnd; if u < din then fmap (\i -> (v + 1 + i) `mod` n) (rndInt (n - 1)) else pure v } where n = sizeOf slot

chanceOf :: Int -> Int -> Int -> Double -> Double
chanceOf slot want' got din = if got == want' then 1 - din else din / i2d (sizeOf slot - 1)

learn :: [Double] -> Int -> Int -> Double -> [Double]           -- ベイズの更新
learn b slot got din = let { p = zipWith (\v g -> v * chanceOf slot (at' g slot 0) got din) b goals; !t = sum p } in if t > 0 then [ v / t | v <- p ] else b

slotOf :: [Double] -> Int -> [Double]         -- 項目ごとの確率（ほかの項目について足す）
slotOf b k = [ sum [ p | (p, g) <- zip b goals, at' g k 0 == v ] | v <- [0 .. sizeOf k - 1] ]

bits :: [Double] -> Double
bits p = sum [ negate v * logBase 2 v | v <- p, v > 0 ]

vague :: [Double] -> Int                      -- いちばんわからない項目
vague b = argMax [ bits (slotOf b k) | k <- [0 .. 2] ]

flat16 :: [Double]
flat16 = replicate 16 (1 / 16)

data Call = Call { want :: !Goal, bel :: ![Double], logs :: ![(Bool, String)], served :: !(Maybe Int), fine :: !Bool, sure :: !Double, asks :: !Int, crng :: !Rng }   -- logs：お客さんのことばか、文（新しい順）

newCall :: Double -> Int -> Call              -- 新しいお客さん
newCall din s = c { crng = g }
  where
    (c, g) = runRand act (rngOf (s * 59 + 11))
    act = do
      w <- fmap (\i -> at' goals i [0, 0, 0]) (rndInt 16)
      us <- replicateR 3 rnd
      let { said = [ k | (k, u) <- ixs us, u < partS ]; first = if null said then [2] else said }
      got <- mapM (\k -> fmap ((,) k) (hear k (at' w k 0) din)) first
      pure (Call w (foldl' (\b (k, v) -> learn b k v (max 0.001 din)) flat16 got) [(False, "(heard: " ++ joinWith ", " [ valName k v | (k, v) <- got ] ++ ")"), (True, "\"" ++ joinWith ", " [ valName k (at' w k 0) | k <- first ] ++ ", please\"")] Nothing False 0 0 (rngOf 1))

askSlot :: Double -> Int -> Call -> Call      -- 項目を 1 つたずねて、聞こえた答えで信念を直す
askSlot din k c = c { bel = b, asks = asks c + 1, crng = g, logs = take 12 ([(False, "(heard: " ++ valName k v ++ ")"), (True, "\"" ++ valName k w ++ "\""), (False, maybe "" fst (listToMaybe (drop k slots)) ++ "?")] ++ logs c) }
  where { w = at' (want c) k 0; (v, g) = runRand (hear k w din) (crng c); !b = learn (bel c) k v (max 0.001 din) }

serve :: Call -> Call
serve c = let i = argMax (bel c) in c { served = Just i, fine = at' goals i [] == want c, sure = maxOf (bel c), logs = (False, "Here you are!") : logs c }

autoOne :: Double -> Double -> Call -> Call   -- 境目をこえたら作り、こえなければたずねる
autoOne din th c
  | isJust (served c) = c
  | maxOf (bel c) > th || asks c >= 25 = serve c
  | otherwise = askSlot din (vague (bel c)) c

data Survey = Survey { sTh, sOk, sAsks, sSure :: !Double }

survey :: Double -> Double -> Int -> Survey   -- n 人のお客さんでの、注文どおりの割合、聞き返しの平均、作り始めたときの確率の平均
survey din th n = Survey th (a / i2d n) (b / i2d n) (c / i2d n)
  where
    (a, b, c) = foldl' one (0, 0, 0) [1 .. n]
    one (!p, !q, !r) s = let e = go (newCall din (s + 5000)) in (if fine e then p + 1 else p, q + i2d (asks e), r + sure e)
    go e = if isJust (served e) then e else go (autoOne din th e)

data World = World { theta0, din0 :: !Double, seed :: !Int, call :: !Call, clock :: !Double, many :: ![Survey], score :: !(Int, Int, Int), auto :: !Bool }

start11 :: World
start11 = World 0.8 0.15 1 (newCall 0.15 1) 0 [] (0, 0, 0) True

fresh :: World -> World
fresh w = w { call = newCall (din0 w) (seed w), clock = 0 }

mark :: World -> World                        -- 作り終わったお客さんを数える
mark w = let { (a, b, c) = score w; !a' = a + 1; !b' = if fine (call w) then b + 1 else b; !c' = c + asks (call w) } in w { score = (a', b', c') }

main :: IO ()
main = runSketch (sketch "120-11 Talking while unsure" start11)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "dialogue-state" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0 = case drop (length (many w)) [0.2, 0.35, 0.5, 0.65, 0.8, 0.9, 0.95, 0.98] of { (t : _) -> w { many = many w ++ [survey (din0 w) t 500] }; _ -> w }
  where
    w1 = w0 { clock = clock w0 + dt }
    w | not (auto w1) || clock w1 <= 1.7 = w1
      | isJust (served (call w1)) = let s = seed w1 + 1 in fresh w1 { seed = s, theta0 = if s `mod` 4 == 0 then at' [0.8, 0.95, 0.5] ((s `div` 4) `mod` 3) 0.8 else theta0 w1 }
      | otherwise = let v = w1 { clock = 0, call = autoOne (din0 w1) (theta0 w1) (call w1) } in if isJust (served (call v)) then mark v else v

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start11
  Ch 'm' -> if open then mark m { call = serve (call w), clock = 0 } else m
  Ch 'n' -> fresh m { seed = seed w + 1 }
  ArrR -> m { theta0 = clampv (r2 (theta0 w + 0.05)) 0.1 0.95 }
  ArrL -> m { theta0 = clampv (r2 (theta0 w - 0.05)) 0.1 0.95 }
  ArrU -> fresh m { din0 = clampv (r2 (din0 w + 0.05)) 0 0.5, many = [] }
  ArrD -> fresh m { din0 = clampv (r2 (din0 w - 0.05)) 0 0.5, many = [] }
  _ | digitOf k >= 1 && digitOf k <= 3 -> if open then m { call = askSlot (din0 w) (digitOf k - 1) (call w), clock = 0 } else m { clock = 0 }
    | otherwise -> w
  where { m = w { auto = False }; open = isNothing (served (call w)) }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Talking while unsure" "LEFT RIGHT start line   UP DOWN noise   1-3 ask by yourself   M make it now   N next guest   A auto   R restart   S save"
  , stage (30, 84, wd, hh) w, belief (wd + 46, 84, envW env - wd - 76, hh * 0.56) w, graph (wd + 46, 98 + hh * 0.56, envW env - wd - 76, hh * 0.44 - 14) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = max 440 (envW env * 0.5); hh = envH env - 124 }

cup :: Float -> Float -> Float -> Goal -> Picture     -- 飲み物の絵：色 = 種類、湯気 = 温かい、氷 = 冷たい
cup x y r g = Pictures ([ polyA 255 (at' cupCols (at' g 0 0) kami) qs, lineP 1.5 ink (qs ++ take 1 qs) ] ++ (if at' g 2 0 == 1
    then [ lineP 2 rose (bez 8 (x + i * ww * 0.22, y - hh - 4) (x + i * ww * 0.22 - 5, y - hh - 9) (x + i * ww * 0.22 + 5, y - hh - 13) (x + i * ww * 0.22, y - hh - 18)) | i <- [-1, 1] ]
    else concat [ [ boxA 255 (230, 246, 255) (x + i * ww * 0.2 - r * 0.13) (y - hh * 0.8) (r * 0.26) (r * 0.26), frameR 1 sora 1 (x + i * ww * 0.2 - r * 0.13) (y - hh * 0.8) (r * 0.26) (r * 0.26) ] | i <- [-1, 1] ]))
  where
    k = if at' g 1 0 == 1 then 1 else 0.72
    hh = r * 2 * k
    ww = r * 1.25 * k
    qs = [(x - ww * 0.62, y - hh), (x + ww * 0.62, y - hh), (x + ww * 0.45, y), (x - ww * 0.45, y)]

stage :: Box -> World -> Picture
stage (x, y, w, h) st = Pictures (
  [ theater x y w h ]
  ++ concat [ [ boxA 255 c a (y + h * 0.36) sw (h * 0.06), fanA 255 c (a + sw / 2, y + h * 0.42) (arcPts (a + sw / 2) (y + h * 0.42) sw 18 0 pi) ] | i <- [0 .. 11 :: Int], let { c = if odd i then (252, 240, 220) else (214, 96, 100); a = x + w * 0.52 + i2f i * sw } ]
  ++ [ puppet rx (fy - h * 0.06) s robot0 { look = if end then (-0.4, 0.7) else (-0.8, 0), turn = -0.4, talk = if t < 0.6 then abs (sin (t * 15)) else 0, lamp = maxOf (bel c'), lampCol = mint }
     , roundA 255 (112, 66, 60) 6 (x + w * 0.52) (fy - h * 0.14) (w * 0.4) (h * 0.14), roundA 255 (140, 88, 72) 5 (x + w * 0.5) (fy - h * 0.16) (w * 0.44) (h * 0.03)
     , puppet px fy s person0 { look = (0.8, if end then 0.3 else 0), turn = if end && not (fine c') then 0.6 * sin (t * 9) else 0.4, talk = if t > 0.6 && t < 1.2 && not end then abs (sin (t * 15)) else 0, nod = if end && fine c' then max 0 (sin (t * 7)) else 0 } ]
  -- 話したこと（新しい 8 つ）
  ++ concat [ [ if note then Blank else roundA 255 (if who then (255, 246, 222) else (214, 240, 228)) 10 (if who then x + 56 else x + w - 56 - bw) yy bw (lh - 4), sayFit str (if who then x + 67 else x + w - 67) (yy + lh * 0.62) (if note then (214, 236, 226) else ink) 14 (if who then L else R) (bw - 20) ]
            | (i, (who, str)) <- ixs (reverse (take 8 (logs c'))), let { bw = min (w * 0.5) (textW str 14 + 38); yy = y + 44 + i2f i * lh; note = take 1 str == "(" } ]
  ++ [ ell 235 (255, 252, 243) px (fy - s * 1.24) 92 80, ell 235 (255, 252, 243) (px + 6) (fy - s * 1.05) 14 12, cup px (fy - s * 1.24 + 26) 22 (want c'), say "true order" (px - 52) (fy - s * 1.24 + 5) kami 14 R ]
  ++ concat [ [ cup (x + w * 0.56) (fy - h * 0.165) 24 (at' goals i []), say (if fine c' then "as ordered" else "a different drink") (x + w * 0.5) (fy - h * 0.3) (if fine c' then spot else (255, 170, 170)) 18 C ] | Just i <- [served c'] ])
  where
    s = h * 0.46
    fy = y + h * 0.97
    c' = call st
    t = clock st
    end = isJust (served c')
    px = x + w * 0.27
    rx = x + w * 0.74
    sw = w * 0.4 / 12
    lh = min 30 ((h * 0.3 - 8) / 8)

belief :: Box -> World -> Picture
belief (x, y, w, h) st = Pictures (
  [ sheet x y w h "16 possible orders", say ("highest " ++ pc (maxOf b) ++ "   line " ++ pc (theta0 st)) (x + w - 16) (y + 25) ink 14 R, roundA 255 (248, 240, 228) 5 xx gy' (w - 32) gh' ]
  ++ concat [ [ boxA 255 (if g == want c' then spot else mint) (xx + i2f i * gw' + 2) (gy' + gh' * (1 - d2f v)) (gw' - 4) (max 1.5 (gh' * d2f v)), cup (xx + (i2f i + 0.5) * gw') (gy' + gh' + 44) (min 12 (gw' * 0.42)) g ] | (i, (v, g)) <- ixs (zip b goals) ]
  ++ [ dashSeg 255 1.5 rose xx (gy' + gh' * d2f (1 - theta0 st)) (xx + w - 32) (gy' + gh' * d2f (1 - theta0 st)) ]
  ++ concat [ [ if k == vague b && isNothing (served c') then roundA 255 (255, 240, 206) 6 (xx - 6) (yy - 2) (w - 20) (rh + 4) else Blank, say (show (k + 1) ++ " " ++ nm) xx (yy + rh * 0.68) ink 14 L ]
              ++ concat [ [ roundA 255 (mixCol (240, 230, 218) mint p) 5 cx yy (cw - 4) rh, sayFit (v ++ " " ++ fmtN (p * 100) 0) (cx + cw / 2 - 2) (yy + rh * 0.66) ink 14 C (cw - 8) ] | (j, (v, p)) <- ixs (zip vals (slotOf b k)), let cx = xx + 84 + i2f j * cw ]
            | (k, (nm, vals)) <- ixs slots, let { yy = y1 + i2f k * (y + h - 12 - y1) / 3; cw = (w - 130) / i2f (length vals) } ])
  where
    c' = call st
    b = bel c'
    xx = x + 16
    gw' = (w - 32) / 16
    gh' = h * 0.4
    gy' = y + 44
    y1 = gy' + gh' + 70
    rh = (y + h - 12 - y1) / 3 - 6

graph :: Box -> World -> Picture
graph (x, y, w, h) st = Pictures (
  [ sheet x y w h "", plotAxes g "start line (theta)" "as ordered (500 guests each)" [0, 0.25, 0.5, 0.75, 1] [0, 0.5, 1], drawCurve g linec 2 [(0, 0), (1, 1)], drawCurve g mintd 3 [ (sTh r, sOk r) | r <- ls ], drawCurve g rose 3 [ (sTh r, sAsks r / most) | r <- ls ]
  , seg 255 1.5 spotd (gX g (theta0 st)) (gy g) (gX g (theta0 st)) (gy g + gh g), legend rx (y + 34) [(mintd, "as ordered"), (rose, "questions (1 = " ++ fmtN most 0 ++ ")")]
  , say ("line near " ++ pc (sTh q) ++ ":") rx (y + 86) ink 14 L, say (pc (sOk q) ++ " as ordered") rx (y + 108) mintd 14 L, say (fmtN (sAsks q) 1 ++ " questions") rx (y + 130) rosed 14 L ]
  ++ [ sayBox ("Noise " ++ fmtN (din0 st) 2 ++ ". With honest beliefs, a line at 80 % is right more than 80 % of the time.") rx (y + 156) (x + w - 10 - rx) dimc | h > 210 ])
  where
    ls = many st
    g = G (x + 50) (y + 34) (w * 0.52) (h - 84) 0 1 0 1
    most = max 4 (maxOf (map sAsks ls))
    rx = gx g + gw g + 20
    q = foldl' (\a r -> if abs (sTh r - theta0 st) < abs (sTh a - theta0 st) then r else a) (fromMaybe (Survey 0 0 0 0) (listToMaybe ls)) ls

-- ---------- やってみよう ----------
-- 1. 手動にして、同じ項目を 2 回たずねよう。ちがう答えが聞こえたら、確率はどうなる？
-- 2. さわがしさ（noise）を 0.5 にすると、「大きさ」（size）をたずねても何もわからない。なぜ？（2 つから選ぶとき、半分まちがう）
-- 3. θ を 95 % にすると、聞き返しは何回になる？　お客さんは待てる？
-- 4. ★ partS を 1 にすると（はじめに全部言うお客さん）、聞き返しはどれだけ減る？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("信念の合計は、いつも 1", and [ near (sum b) 1 1e-9 | (_, b, _) <- runs ])
  , ("1 つずつ直した信念 = 全部まとめてベイズの式に入れた答え", and [ let { raw = [ product [ chanceOf k (at' g k 0) v 0.25 | (k, v) <- ev ] | g <- goals ]; t = sum raw } in same b (map (/ t) raw) | (ev, b, _) <- runs ])
  , ("別々の手がかりなら、聞いた順番を変えても同じ", and [ same b (after (reverse ev)) | (ev, b, _) <- runs ])
  , ("聞く前の信念 = 聞いたあとの信念の、平均", and [ same b (foldl' (zipWith (+)) (replicate 16 0) [ map (* p) (learn b k g 0.25) | g <- [0 .. sizeOf k - 1], let p = sum [ v * chanceOf k (at' q k 0) g 0.25 | (v, q) <- zip b goals ] ]) | (_, b, k) <- runs ])
  , ("境目を上げると、注文どおりも、聞き返しもふえる", sOk c > sOk a + 0.05 && sAsks a < sAsks m && sAsks m < sAsks c)
  , ("作り始めたときの確率の平均は、注文どおりの割合と合う（±5 %）", near (sOk m) (sSure m) 0.05 && near (sOk a) (sSure a) 0.06 && sOk m > 0.8)
  , ("聞きちがえが 0 なら、かならず注文どおりで、聞き返しは 2 回まで", let z = survey 0 0.9 100 in sOk z == 1 && sAsks z <= 2)
  , ("2 つから選ぶ項目で半分まちがうなら、聞いても何も変わらない", all (\v -> near v (1 / 16) 1e-12) (learn flat16 1 1 0.5)) ]
  where
    same p q = length p == length q && and (zipWith (\u v -> near u v 1e-9) p q)
    after = foldl' (\b (k, v) -> learn b k v 0.25) flat16
    [a, m, c] = [ survey 0.25 t 600 | t <- [0.5, 0.8, 0.95] ]
    runs = withSeed 71 (replicateR 200 (do { n <- rndInt 5; ev <- replicateR (n + 1) (do { k <- rndInt 3; v <- rndInt (sizeOf k); pure (k, v) }); k <- rndInt 3; pure (ev, after ev, k) }))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
-- ---- 人形（人とロボット）。(x, y) = 足もと、s = 高さ
data Hand = HandL | HandR | NoHand deriving Eq

data Pup = Pup
  { bot :: !Bool                              -- ロボットか
  , look :: !(Double, Double)                 -- 目の向き（−1〜1）
  , turn, nod, talk, lamp :: !Double          -- 首の左右、首の上下（−1〜1）、口、光（0〜1）
  , armL, armR :: !(Double, Double)           -- (上うで, 前うで) の角度（0 = 右、π/2 = 下）
  , lampCol, suit :: !RGB                     -- 光の色、服の色
  , finger :: !Hand                           -- 指を出す手
  , noArms :: !Bool }                         -- うでを描かない

person0, robot0 :: Pup                        -- ふつうに立っている人とロボット
person0 = Pup False (0, 0) 0 0 0 0 (2.2, 1.75) (0.94, 1.39) spot spot NoHand False
robot0 = person0 { bot = True, suit = mint }

limbEnd :: Float -> Float -> (Double, Double) -> Float -> ((Float, Float), (Float, Float))   -- 肩から 2 本の棒：ひじと手の場所
limbEnd x y (a1, a2) len = ((ex, ey), (ex + len * d2f (cos a2), ey + len * d2f (sin a2)))
  where { ex = x + len * d2f (cos a1); ey = y + len * d2f (sin a1) }

limb :: Float -> Float -> (Double, Double) -> Float -> RGB -> Float -> Picture
limb x y a len c sw = Pictures [ capSeg 255 sw c x y ex ey, capSeg 255 sw c ex ey hx hy ]
  where ((ex, ey), (hx, hy)) = limbEnd x y a len

puppet :: Float -> Float -> Float -> Pup -> Picture
puppet x y s o = Translate x y (Pictures (
  el 60 (30, 10, 30) 0 0 0.52 0.07
  : [ arm i | (i, False) <- front ]
  ++ [ pg c [(-0.1, -0.57), (0.1, -0.57), (0.21, -0.03), (-0.21, -0.03)]
     , Pictures [ pg c [(0.21 - 0.084 * i2f k, -0.03), (0.21 - 0.084 * i2f k - 0.042, 0), (0.21 - 0.084 * i2f (k + 1), -0.03)] | k <- [0 .. 4 :: Int] ] ]
  ++ [ el 255 (mixCol c kami 0.75) (i2f i * 0.045) (-0.555) 0.06 0.06 | i <- [-2 .. 2 :: Int] ]
  ++ [ el 255 dk 0 (-0.4) 0.026 0.026, el 255 dk 0 (-0.3) 0.026 0.026 ]
  ++ (if bot o then
        [ bar dk 0.014 hx (hy - 0.15) hx (hy - 0.215), if lamp o > 0 then softDot' hx (hy - 0.23) 0.16 (lampCol o) (0.75 * clampv (lamp o) 0 1) else Blank
        , el 255 (mixCol (120, 96, 116) (lampCol o) (lamp o)) hx (hy - 0.23) 0.055 0.055, bx dk (hx - hw - 0.025) (hy - 0.05) 0.05 0.1, bx dk (hx + hw - 0.025) (hy - 0.05) 0.05 0.1
        , roundA 255 skin (0.09 * s) ((hx - hw) * s) ((hy - 0.155) * s) (hw * 2 * s) (0.31 * s) ]
      else [ el 255 (mixCol c ink 0.62) hx (hy - 0.02) (hw * 2.16) 0.37, el 255 skin (hx + tn * 0.012) (hy + 0.022) (hw * 1.9) 0.305 ])
  ++ concat [ eye (fx + k * 0.075 * (1 - 0.18 * abs tn)) (fy - 0.012) | k <- [-1, 1] ]
  ++ (if bot o then [ bx (mixCol (190, 196, 190) mintd (tk * (1 - abs (i2d k) * 0.2))) (fx + i2f k * 0.024 - 0.008) (fy + 0.07 - t * 0.014 * q) 0.016 (0.024 + t * 0.028 * q) | k <- [-2 .. 2 :: Int], let q = 2 - abs (i2f k) ]
      else [ el 255 rosed fx (fy + 0.092) 0.06 (0.014 + 0.05 * t), el 90 rose (fx - 0.115) (fy + 0.06) 0.05 0.034, el 90 rose (fx + 0.115) (fy + 0.06) 0.05 0.034 ])
  ++ [ arm i | (i, True) <- front ]))
  where
    c = suit o
    dk = mixCol c ink 0.45
    skin = if bot o then (234, 240, 232) else (250, 226, 178)
    tn = d2f (clampv (turn o) (-1) 1)
    nd = d2f (clampv (nod o) (-1) 1)
    tk = clampv (talk o) 0 1
    t = d2f tk
    hw = 0.19
    hy = -0.77 + nd * 0.02
    hx = tn * 0.025
    (fx, fy) = (hx + tn * 0.075, hy + nd * 0.045)
    -- 高さを 1 とした長さで書けるように、s 倍して描く
    el a q px py w h = ell a q (px * s) (py * s) (w * s) (h * s)
    bx q px py w h = boxA 255 q (px * s) (py * s) (w * s) (h * s)
    pg q ps = polyA 255 q [ (px * s, py * s) | (px, py) <- ps ]
    bar q wt x1 y1 x2 y2 = Color (col q) (thickLine (wt * s) (x1 * s, y1 * s) (x2 * s, y2 * s))
    softDot' px py r q a = softDot (px * s) (py * s) (r * s) q a
    front = [ (i, sin (fst a) + sin (snd a) < 0.9) | (i, a) <- [(False, armL o), (True, armR o)], not (noArms o) ]   -- 上げた手は、体より手前に描く
    arm i =
      let a = if i then armR o else armL o
          sx = if i then 0.1 else -0.1
          ((ex, ey), (px, py)) = limbEnd sx (-0.52) a 0.17
          ca = d2f (cos (snd a))
          sa = d2f (sin (snd a))
      in Pictures ([ bar dk 0.052 sx (-0.52) ex ey, bar dk 0.052 ex ey px py, el 255 dk sx (-0.52) 0.052 0.052, el 255 dk ex ey 0.052 0.052, el 255 skin px py 0.085 0.085 ]
         ++ [ g | finger o == (if i then HandR else HandL), g <- [bar skin 0.026 px py (px + 0.085 * ca) (py + 0.085 * sa), el 255 skin (px + 0.085 * ca) (py + 0.085 * sa) 0.026 0.026] ])
    eye ex ey =
      let er = 0.052
          lx = d2f (clampv (fst (look o)) (-1) 1) * er * 0.5
          ly = d2f (clampv (snd (look o)) (-1) 1) * er * 0.5
          b = max 1 (s * 0.008) / s
          wh = (255, 255, 255)
      in [ el 255 dk ex ey (er * 2 + b) (er * 2.1 + b), el 255 wh ex ey (er * 2 - b) (er * 2.1 - b), el 255 ink (ex + lx) (ey + ly) (er * 1.05) (er * 1.05), el 255 wh (ex + lx - er * 0.18) (ey + ly - er * 0.2) (er * 0.3) (er * 0.3) ]

handAt :: Float -> Float -> Float -> Pup -> Bool -> (Float, Float)      -- 手の場所（True = 右の手）
handAt x y s o r = snd (limbEnd (x + (if r then 0.1 else -0.1) * s) (y - s * 0.52) (if r then armR o else armL o) (s * 0.17))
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
