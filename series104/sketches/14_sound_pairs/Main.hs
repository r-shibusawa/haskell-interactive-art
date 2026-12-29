-- ============================================
-- 14 音の一対比較 🔊 ─ 短い音を 2 つ聞いて「どちらが澄んでいる？」。ことばで点をつけにくい音でも、くらべるだけなら答えやすい。
-- 6 つの音は、倍音のずれと雑音をだんだん増やして合成したもの（どれも同じ高さ・同じ長さ・同じ実効値）。「ずれと雑音が少ないほど澄んで聞こえる」は、この教材で決めた模型
-- 絵は、音の波を円に巻きつけたもの。くり返しがそろった音は 1 本の線に重なり、ずれや雑音があると、ほどけて広がる
-- 図をクリック（または 1・2）音を聞く　スペース 2 つ続けて聞く　Q まだ鳴っていない音を取り消す　A 自分も答える（← → で選ぶ）　N 別の評価者　R 最初から　S 画像を保存
-- ★ 音量は小さめから。音は、クリックかキーを押すまで鳴らない
-- 絵と自己テストは、計算した波形そのもの。鳴らす音は、同じ倍音 6 本（同じずれ）を重ねた近い音で、雑音の代わりに、倍音からはずれた弱い音を 2 本足す
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (forM, forM_)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fs, f0, durS :: Double                        -- 標本化周波数、高さ 393.75 Hz、長さ [秒]
fs = 22050
f0 = fs / i2d period
durS = 0.9

period, rounds :: Int                         -- 1 周期の点の数、合成の評価者の人数
period = 56
rounds = 20

murs :: [Double]                              -- ★ 音 i〜he の「にごり」（0 = そろっている、1 = ずれと雑音が多い）
murs = [0.35, 0, 0.8, 0.15, 1, 0.55]

volume :: Double                              -- ★ 音量（0.05 以下にしておく。変えたら、一時フォルダの haskell-art-sound を消すと確実に反映される）
volume = 0.03

names :: [String]                             -- 音の名前（いろはにほへ）
names = ["i", "ro", "ha", "ni", "ho", "he"]

nameOf :: Int -> String
nameOf i = at' names i ""

data World = World
  { res :: Wins, asked :: !Int, clk :: !Double                       -- 合成の評価者の勝ち数、何問めか
  , order14 :: V.Vector (Int, Int, Int)                              -- (左の音, 右の音, 選ばれたほう 0・1)
  , mineOn :: !Bool, mineList :: V.Vector (Int, Int), mineWn :: Wins, mineAt :: !Int, seed :: !Int
  , flash :: !(Double, Double), busy :: !Double, waiting :: [(Int, Int)], heard :: !Bool }   -- 再生中のしるし、鳴り終わるまで、これから鳴らす (左右, 音)

main :: IO ()
main = runSketch (sketch "104-14 Sound pairs" startW)
  { skBack = col washi
  , skStart = \_ -> evaluate (sum (map U.length sounds)) >> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> sound (step (frameDt dt) w)
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = rebuild (World (winZero 6) 0 0 V.empty False V.empty (winZero 6) 0 14 (0, 0) 0 [] False)

rebuild :: World -> World
rebuild w = w { res = winZero 6, asked = 0, clk = 0, order14 = V.fromList (concat o), mineList = V.fromList m, mineWn = winZero 6, mineAt = 0 }
  where (o, m) = withSeed (seed w * 141) (do
          a <- forM [0 .. rounds - 1] (\p -> pairList p >>= mapM (\(i, j) -> fmap (\u -> (i, j, if u < logistic (clearOf i - clearOf j) then 0 else 1)) rnd))
          b <- pairList 1
          pure (a, b))

clearOf :: Int -> Double                      -- 仕込んだ「澄み」（log の強さ）
clearOf i = 1.8 - 3.6 * at' murs i 0

detune :: Rand [Double]                       -- 倍音ごとの、ずれの向きと大きさ
detune = replicateR 6 (do { a <- rnd; b <- rnd; pure ((if a < 0.5 then -1 else 1) * (0.5 + 0.5 * b)) })

partials :: Double -> [Double] -> [(Double, Double)]     -- 倍音 6 本の（大きさ, 周波数）
partials u det = [ (0.62 ^ (h - 1), i2d h * f0 * (1 + (if h > 1 then 0.045 * u * d else 0))) | (h, d) <- zip [1 :: Int ..] det ]

-- 倍音 6 本。u が大きいほど、倍音がばらばらにずれ、雑音がまざる
synth :: Double -> Int -> U.Vector Double
synth u i = U.map (\v -> v * 0.16 / r) o      -- 実効値を 0.16 にそろえる
  where
    n = jsRound (fs * durS)
    (det, noise) = withSeed (1400 + i) (do { d <- detune; z <- rndVec n; pure (d, z) })
    ps = partials u det
    tone t = foldl' (\s (a, f) -> s + a * sin (2 * pi * f * i2d t / fs)) 0 ps
    lp = U.postscanl' (\l z -> l + 0.35 * (2 * z - 1 - l)) 0 noise
    env t = let s = i2d t / fs in max 0 (min 1 (s / 0.03) * min 1 ((durS - s) / 0.15) * exp (-1.2 * s))
    o = U.imap (\t l -> (tone t + 1.1 * u * l) * env t) lp
    r = sqrt (U.foldl' (\s v -> s + v * v) 0 o / i2d n)

sounds :: [U.Vector Double]
sounds = [ synth u i | (i, u) <- ixs murs ]

pairList :: Int -> Rand [(Int, Int)]          -- 15 組。奇数番めの人は左右を逆に、順番は人ごとに変える
pairList p = shuffled [ if odd (i + j + p) then (i, j) else (j, i) | (i, j) <- pairsOf 6 ]

scaleOf :: Wins -> [Double]                   -- ブラッドリー–テリー（どの組にも引き分け 1 回を足して、全勝でも有限に）
scaleOf wn = map log (iterate (btStep w) (replicate 6 1) !! 40)
  where w = V.imap (\i -> U.imap (\j v -> if i == j then 0 else v + 0.5)) wn

-- ---- 絵：波を円に巻く。3 周期で 1 回り、40 回り分を重ねる（直径 1。every 点おき）
knot :: Int -> Float -> Int -> Picture
knot every a i = Color (colA a (mixCol aic shu (at' murs i 0))) (Pictures (map turn [0 .. 39]))
  where
    s = at' sounds i U.empty
    turn r = let { t0 = jsRound (0.05 * fs / i2d period) * period + r * 6 * period; e = exp (-1.2 * i2d t0 / fs) } in Line [ p (t0 + k) e k | k <- [0, every .. 3 * period] ]
    p t e k = let { an = 2 * pi * i2d k / (3 * i2d period) - pi / 2; q = (168 + 150 * clampv (fromMaybe 0 (s U.!? t) / e) (-0.72) 0.72) / 560 } in (d2f (q * cos an), d2f (q * sin an))

bigKnots, smallKnots :: V.Vector Picture
bigKnots = V.generate 6 (knot 1 64)
smallKnots = V.generate 6 (knot 3 26)

knotAt :: V.Vector Picture -> Int -> Float -> Float -> Float -> Picture
knotAt ks i x y s = Translate x y (Scale s s (ks V.! (i `mod` 6)))

nowPair :: World -> Maybe (Int, Int)
nowPair w | mineOn w = mineList w V.!? mineAt w
          | otherwise = fmap (\(a, b, _) -> (a, b)) (order14 w V.!? asked w)

step :: Double -> World -> World
step dt w0
  | not (mineOn w) && asked w < V.length (order14 w) - 1 =
      if clk w + dt > (if asked w < 3 then 1.1 else if asked w < 45 then 0.15 else 0.06)
        then let (a, b, k) = order14 w V.! asked w in w { clk = 0, asked = asked w + 1, res = if k == 1 then winAdd b a 1 (res w) else winAdd a b 1 (res w) }
        else w { clk = clk w + dt }
  | otherwise = w
  where w = let (p, q) = flash w0 in w0 { flash = (max 0 (p - dt), max 0 (q - dt)), busy = max 0 (busy w0 - dt) }

-- 待っている音を、前の音が鳴り終わってから鳴らす（同時に出せるのは 8 本までなので、重ねない）
sound :: World -> IO World
sound w = case waiting w of
  ((side, i) : rest) | busy w <= 0 -> do
    forM_ (voices i) (\(a, f) -> playTone (d2f f) (d2f a) (d2f durS) Sine)
    pure w { waiting = rest, busy = 1.8, heard = True, flash = if side == 0 then (durS, 0) else (0, durS) }
  _ -> pure w

voices :: Int -> [(Double, Double)]           -- 鳴らす音の（音量, 周波数）：倍音 6 本と、はずれた弱い音 2 本。二乗の和をそろえる
voices i = [ (volume * a / r, f) | (a, f) <- vs ]
  where u = at' murs i 0
        vs = [ (0.28 * u, f0 * q + 0.05 * i2d i) | q <- [2.37, 3.61], u > 0 ] ++ partials u (withSeed (1400 + i) detune)   -- 音ごとに高さを少し変え、保存ずみの別の音のファイルと混ざらないようにする
        r = sqrt (sumOf [ a * a | (a, _) <- vs ])

geo :: Env -> (Float, Float, Float, Float)    -- 図の直径、中心の y、左右の中心の x
geo env = (s, 116 + s / 2, 40 + s / 2, 40 + s * 1.5 + 30)
  where s = minimum [330, envW env * 0.26, envH env - 420]

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Comparing sounds in pairs: which one is clearer?   (sound: start with a low volume)"
      ("click a picture (or 1, 2) hear it  SPACE hear both  Q cancel waiting sounds  A " ++ (if me then "stop my answers" else "answer myself (LEFT RIGHT)") ++ "  N other raters  R restart  S save")
  -- ---- 左上：いまの 2 つの音
  , case now of
      Nothing -> note "15 pairs done. See 'your answers' below (A: back)" 40 y ink 17 L
      Just (a, b) -> Pictures [ Pictures [dot c x y (s + wd), dot panelc x y (s - wd), knotAt bigKnots i x y s, note ("sound " ++ nameOf i) x (y + 8) ink 22 C, note (if on then "playing" else if k == 0 then "1: left sound" else "2: right sound") x (y + s / 2 + 24) (if on then kin else dimc) 14 C]
                              | (k, i, x, fl) <- [(0, a, xl, fst (flash w)), (1, b, xr, snd (flash w))], let { on = fl > 0; win = not me && (clk w > 0.5 || asked w > 2) && picked == k; c = if on then kin else if win then shu else linec; wd = if on || win then 6 else 1.5 } ]
  , if me then note (if now == Nothing then "" else "Question " ++ show (mineAt w + 1) ++ " / 15: choose the clearer one with LEFT RIGHT (hear again: 1, 2)") 40 by kin 16 L
    else note ("Synthetic rater " ++ show (asked w `div` 15 + 1) ++ ": question " ++ show (asked w `mod` 15 + 1) ++ " / 15 -> " ++ maybe "" (\(a, b) -> if picked == 1 then "right, " ++ nameOf b else "left, " ++ nameOf a) now) 40 by ink 16 L
  , if heard w then Blank else note "(no sound yet: click a picture to hear only that sound)" 40 (by + 24) dimc 14 L
  -- ---- 右上：勝ち数の表
  , note (if me then "Your answers (row beat column)" else "Wins (row beat column)") (tx - 36) 118 ink 14 L
  , Pictures [ Pictures [note nm (tx + (i2f i + 0.5) * cw) (ty - 8) ink 14 C, note nm (tx - 18) (ty + (i2f i + 0.5) * ch + 5) ink 15 C] | (i, nm) <- ixs names ]
  , Pictures [ Pictures [cell washi (if i == j then linec else mixCol panelc (if r > 0.5 then shu else aic) (abs (r - 0.5) * 1.6)) x yy cw ch, if i == j then Blank else note (fmtN (wn !. (i, j)) 0) (x + cw / 2) (yy + ch / 2 + 5) (if abs (r - 0.5) > 0.3 then panelc else ink) 14 C]
             | i <- [0 .. 5], j <- [0 .. 5], let { t = wn !. (i, j) + wn !. (j, i); r = if t > 0 then wn !. (i, j) / t else 0.5; x = tx + i2f j * cw; yy = ty + i2f i * ch } ]
  -- ---- 下：物差し
  , note ("Scale of clearness (model of 08)" ++ (if me then ": pictures = your answers" else "") ++ "   black triangles: planted values (a model made for this lesson)") 40 (ly - 104) ink 14 L
  , seg 2 ink 90 ly (envW env - 90) ly, note "muddy" 90 (ly + 24) dimc 14 L, note "clear" (envW env - 90) (ly + 24) dimc 14 R
  , Pictures [ triDown ink (xOf (clearOf i)) (ly - 2) 6 10 | i <- [0 .. 5] ]
  , if cnt > 0 then Pictures [ Pictures [knotAt smallKnots i (xOf q) (ly - 48) 72, note (nameOf i) (xOf q) (ly - 43) ink 14 C] | (i, q) <- ixs sc ] else Blank
  , if me then note "It need not match the model: hearing differs by person, ear and speaker" (envW env / 2) (ly + 28) dimc 14 C
    else note ("Correlation with the planted values " ++ fmtN (if cnt > 14 then corrOf sc (map clearOf [0 .. 5]) else 0 / 0) 2) (envW env / 2) (ly + 28) matsu 14 C
  , drawSelfTest env ]
  where
    me = mineOn w
    now = nowPair w
    picked = maybe 0 (\(_, _, k) -> k) (order14 w V.!? asked w)
    (s, y, xl, xr) = geo env
    by = y + s / 2 + 56
    wn = if me then mineWn w else res w
    tx = xr + s / 2 + 90
    ty = 152
    cw = min 64 ((envW env - tx - 40) / 6)
    ch = min 44 ((s + 10) / 7)
    sc = scaleOf wn
    cnt = sumOf (winSum wn)
    ly = envH env - 74
    xOf q = 90 + d2f ((clampv q (-4) 4 + 4) / 8) * (envW env - 180)

-- 聞く：待っている音を入れかえる（鳴っている音が終わったら鳴る）
hear :: [Int] -> World -> World
hear ks w = case nowPair w of
  Just (a, b) -> w { waiting = [ (k, if k == 0 then a else b) | k <- ks ] }
  Nothing -> w

choose :: Int -> World -> World               -- 自分の答え
choose k w = case nowPair w of
  Just (a, b) | mineOn w -> w { mineWn = if k == 0 then winAdd a b 1 (mineWn w) else winAdd b a 1 (mineWn w), mineAt = mineAt w + 1, waiting = [], flash = (0, 0) }
  _ -> w

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just p, _) | dist2 p (xl, y) < s / 2 -> pure (hear [0] w)
              | dist2 p (xr, y) < s / 2 -> pure (hear [1] w)
  (_, Ch '1') -> pure (hear [0] w)
  (_, Ch '2') -> pure (hear [1] w)
  (_, Spc) -> pure (hear [0, 1] w)
  (_, Ch 'q') -> pure w { waiting = [], flash = (0, 0) }
  (_, ArrL) -> pure (choose 0 w)
  (_, ArrR) -> pure (choose 1 w)
  (_, Ch 'a') -> pure (rebuild w { mineOn = not (mineOn w), waiting = [] })
  (_, Ch 'n') -> pure (rebuild w { seed = seed w + 1, waiting = [] })
  (_, Ch 'r') -> pure startW { busy = busy w, heard = heard w }
  (_, Ch 's') -> saveSvg "sound_pairs" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w
  where (s, y, xl, xr) = geo env

-- ---------- やってみよう ----------
-- 1. 図だけを見て、澄んでいそうな音を予想しよう。クリックして聞くと、予想どおり？
-- 2. A で自分も 15 組に答えよう。どの組で、いちばん迷った？
-- 3. 同じ組を、左右を逆にしてもう 1 度聞かれたら、同じ答えになる？ なぜ左右を入れかえて聞く？
-- 4. ★ murs の数を変えて、にごりのちがいを小さくすると、物差しはどうなる？

-- ---- 自己テスト（計算した波形だけを調べる。音は出さない）
selfTest :: [(String, Bool)]
selfTest = withSeed 1414 $ do
  lists <- mapM pairList [0, 1]
  wn <- winSim tr 400 logistic
  let sc = scaleOf wn
      one = scaleOf (foldl' (\w j -> winAdd 0 j 1 w) (winZero 6) [1 .. 5])
      left i = length [ () | l <- lists, (a, _) <- l, a == i ]
  pure
    [ ("6 つの音は、実効値がどれも 0.16、最大でも 1 未満（音割れしない）、始めと終わりは 0", length sounds == 6 && all (\s -> near (sqrt (U.sum (U.map (^ (2 :: Int)) s) / i2d (U.length s))) 0.16 1e-6 && U.maximum (U.map abs s) < 1 && abs (U.head s) < 1e-3 && abs (U.last s) < 5e-3) sounds)
    , ("にごり 0 の音は 3 周期ごとにぴったりくり返し（相関 1）、にごりが最大の音ではくずれる（" ++ fmtN worst 2 ++ "）", at' r (at' od 0 0) 0 > 0.9999 && worst < 0.8 && worst == minimum r)
    , ("1 人に 15 組を 1 回ずつ。2 人合わせると、どの音も左に 5 回・右に 5 回", all (\l -> Set.size (Set.fromList [ (min a b, max a b) | (a, b) <- l ]) == 15) lists && all ((== 5) . left) [0 .. 5])
    , ("どの組も 400 回なら、物差しは仕込んだ値と ±0.35、順番も同じ", and (zipWith (\q t -> near q (t - meanOf tr) 0.35) sc tr) && spearman sc tr > 0.999)
    , ("全勝の音があっても、物差しは有限（引き分け 1 回ぶんの補正）", all isFin one && at' one 0 9 == maximum one && at' one 0 9 < 6)
    , ("同じ種なら同じ音（1e-6 に丸めたハッシュ）、にごりがちがえばちがう音", hash (at' sounds 2 U.empty) == hash (synth (at' murs 2 0) 2) && hash (at' sounds 2 U.empty) /= hash (synth 0.5 2)) ]
  where
    tr = map clearOf [0 .. 5]
    r = [ corrOf (U.toList (U.slice 4000 5000 s)) (U.toList (U.slice (4000 + 3 * period) 5000 s)) | s <- sounds ]
    od = orderBy (\i -> at' murs i 0) [0 .. 5]
    worst = at' r (at' od 5 0) 1
    hash s = intHash [U.toList s]

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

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
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

rankAvg :: [Double] -> [Double]               -- 小さい順の順位 1〜n（同じ値は、順位の平均）
rankAvg a = [ i2d (count (< v)) + (i2d (count (== v)) + 1) / 2 | v <- a ]
  where count p = length (filter p a)

spearman :: [Double] -> [Double] -> Double    -- 順位の相関
spearman a b = corrOf (rankAvg a) (rankAvg b)

centred :: [Double] -> [Double]               -- 平均を 0 にそろえる
centred a = let m = meanOf a in map (subtract m) a

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- 一対比較の道具：wn の i 行 j 列 = i が j に勝った回数
type Wins = V.Vector (U.Vector Double)

winZero :: Int -> Wins
winZero n = V.replicate n (U.replicate n 0)

(!.) :: Wins -> (Int, Int) -> Double
w !. (i, j) = (w V.! i) U.! j

winAdd :: Int -> Int -> Double -> Wins -> Wins    -- i 行 j 列に v を足す
winAdd i j v w = w V.// [(i, (w V.! i) U.// [(j, w !. (i, j) + v)])]

winSum :: Wins -> [Double]                    -- 行ごとの合計
winSum = map U.sum . V.toList

cells :: Int -> [(Int, Int)]                  -- 対角線をのぞいた全部のます
cells n = [ (i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1], i /= j ]

pairsOf :: Int -> [(Int, Int)]                -- i < j の全部の組
pairsOf n = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]

winSim :: [Double] -> Int -> (Double -> Double) -> Rand Wins    -- どの組も m 回ずつ
winSim v m pf = fmap fill' (mapM one (pairsOf n))
  where
    n = length v
    one (i, j) = do { let { p = pf (at' v i 0 - at' v j 0) }; c <- count p m 0; pure ((i, j), c) }
    count p k !c = if k <= 0 then pure c else do { u <- rnd; count p (k - 1) (if u < p then c + 1 else c :: Int) }
    fill' cs = V.generate n (\i -> U.generate n (\j -> i2d (sum [ if (a, b) == (i, j) then c else m - c | ((a, b), c) <- cs, (a, b) == (i, j) || (a, b) == (j, i) ])))

logistic :: Double -> Double
logistic x = 1 / (1 + exp (-x))
-- ブラッドリー–テリーのモデルの対数尤度と、MM 法の 1 回：πi ← （i の勝ち数）÷ Σj（ij の対戦数）/(πi + πj)。そのあと幾何平均を 1 にそろえる
btLogLik :: Wins -> [Double] -> Double
btLogLik wn pw = sumOf [ w * log (p U.! i / (p U.! i + p U.! j)) | (i, j) <- cells (V.length wn), let w = wn !. (i, j), w /= 0 ]
  where p = U.fromList pw

btStep :: Wins -> [Double] -> [Double]
btStep wn pw = map (/ g) o
  where
    n = V.length wn
    p = U.fromList pw
    o = [ if d > 0 then max 1e-12 (w / d) else 1
        | i <- [0 .. n - 1]
        , let w = sumOf [ wn !. (i, j) | j <- [0 .. n - 1], j /= i ]
        , let d = sumOf [ (wn !. (i, j) + wn !. (j, i)) / (p U.! i + p U.! j) | j <- [0 .. n - 1], j /= i ] ]
    g = exp (meanOf (map log o))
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
