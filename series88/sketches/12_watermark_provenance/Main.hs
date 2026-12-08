-- ============================================
-- 12 見えない透かしと来歴 ─ 鍵（数）から ±1 の模様を作り、絵にごく弱く（明るさ ±3 / 255）足す。目では見えない。
-- 検出は相関：絵の細かい成分（となり 4 つの平均との差）と模様を掛けて足し、ばらつきで割った点数 z。正しい鍵なら大きく、ちがう鍵なら 0 のまわり（±2 くらい）。
-- ノイズを足しても、一部を切り抜いても、画素がたくさん残っていれば検出できる。
-- 下は来歴の記録：編集の 1 段ごとに「前の記録のハッシュ + 内容 + 絵のハッシュ」のハッシュを作り、鎖のようにつなぐ。途中を書きかえると、そこで鎖が切れる。
-- ※ ここのハッシュは簡単なおもちゃ（FNV）で、本物の電子署名ではない。本物の来歴の記録（C2PA など）は暗号の署名を使う
-- （記録の内容は p5.js 版と同じ日本語の文字列でハッシュを計算するので、ハッシュの値も p5.js 版と同じ。画面には英語の名前を出す）
-- 操作：↑↓ ノイズの強さ　← → 切り抜き　クリック 記録を書きかえる　T 書きかえたあとハッシュも計算し直す　R 元にもどす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.List (isSuffixOf)

w12, key12 :: Int
w12 = 160                                     -- ★ 絵の大きさ
key12 = 2468                                  -- ★ 正しい鍵

amp12, thr12 :: Double
amp12 = 3                                     -- ★ 透かしの強さ（0〜255 の明るさで）
thr12 = 4                                     -- ★ 検出のしきい値

noises12, crops12 :: [Double]
noises12 = [0, 10, 20, 40]                    -- ★ ノイズの強さ
crops12 = [1, 0.6, 0.35, 0.15]                -- ★ 切り抜いて残す割合（1 辺の長さ）

-- 来歴の記録 1 つ：内容（ハッシュに使う文字列）、絵のハッシュ、前のハッシュ、この記録のハッシュ
data Rec = Rec { rcDesc :: !String, rcIh, rcPrev, rcH :: !String }

-- 点数の記録：正しい鍵、透かしなしの絵、ちがう鍵 20 個
data Scores = Scores { scRight, scPlain :: !Double, scWrong :: ![Double] }

data World = World
  { wArt, wMarked :: !Vec
  , wPats   :: !(V.Vector (U.Vector Int))     -- 0 番 = 正しい鍵の模様、1〜20 番 = ちがう鍵
  , wNIdx, wCIdx :: !Int
  , wChain  :: [Rec]
  , wRehash :: !Bool
  , wAt     :: !(Vec, U.Vector Int)           -- ノイズ + 切り抜き後の（画素, 残った場所）
  , wCache  :: Maybe Scores
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-12 Watermark and provenance" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      _ <- evaluate (V.length (wPats world0) + length (wChain world0))
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 =
  let art = makeArt12 1201
      pats = V.fromList (map markPattern (key12 : [ key12 + 7919 * k | k <- [1 .. 20] ]))
      mk = addMark12 art (V.head pats)
  in World art mk pats 0 0 (buildChain12 art mk) False (attack12 mk 0 1 77) Nothing []

-- 種から作る作品（白い紙に、やわらかい円と帯）。明るさ 0〜255
makeArt12 :: Int -> Vec
makeArt12 seed =
  let (blobs, ang, fq) = withSeed seed $ do
        bs <- replicateR 7 ((,,,) <$> rndRange 20 140 <*> rndRange 20 140 <*> rndRange 12 40 <*> rndRange 60 170)
        a <- rndRange 0 pi
        f <- rndRange 0.05 0.12
        pure (bs, a, f)
  in U.generate (w12 * w12) $ \i ->
       let (y, x) = i `divMod` w12
           xd = i2d x
           yd = i2d y
           v0 = 236 - 0.25 * yd + 18 * sin (fq * (xd * cos ang + yd * sin ang))
           v = foldl' (\v' (bx, by, r, d) -> let q = hypot (xd - bx) (yd - by) / r in if q < 1 then v' - d * (1 - q * q) else v') v0 blobs
       in clampv v 0 255

-- 鍵 → ±1 の模様
markPattern :: Int -> U.Vector Int
markPattern key = U.fromListN (w12 * w12) (withSeed key (replicateR (w12 * w12) (fmap (\u -> if u < 0.5 then -1 else 1) rnd)))

-- 0〜255 の外にはみ出してもそのまま（丸めない）
addMark12 :: Vec -> U.Vector Int -> Vec
addMark12 img p = U.zipWith (\v s -> v + amp12 * i2d s) img p

-- ノイズを足し、まん中の正方形だけ残す → (画素, 残った場所)
attack12 :: Vec -> Double -> Double -> Int -> (Vec, U.Vector Int)
attack12 img noise keep seed =
  let ns = withSeed seed (randnVec (U.length img))
      out = U.zipWith (\v e -> v + noise * e) img ns
      m = jsRound (i2d w12 * keep)
      o = (w12 - m) `div` 2
  in (out, U.fromList [ y * w12 + x | y <- [o .. o + m - 1], x <- [o .. o + m - 1] ])

-- 相関の点数 z。まず「となり 4 つの平均との差」（細かい成分）だけを取り出す
detect12 :: Vec -> U.Vector Int -> U.Vector Int -> Double
detect12 px idx p =
  let inR = U.accumulate (\_ b -> b) (U.replicate (U.length px) False) (U.map (\i -> (i, True)) idx)
      (s, v, n) = U.foldl' (\(!s0, !v0, !n0) i ->
                    let (y, x) = i `divMod` w12
                    in if x < 1 || y < 1 || x >= w12 - 1 || y >= w12 - 1 || not (inR U.! (i - 1)) || not (inR U.! (i + 1)) || not (inR U.! (i - w12)) || not (inR U.! (i + w12))
                         then (s0, v0, n0)
                         else let r = px U.! i - (px U.! (i - 1) + px U.! (i + 1) + px U.! (i - w12) + px U.! (i + w12)) / 4
                              in (s0 + r * i2d (p U.! i), v0 + r * r, n0 + 1 :: Int)) (0, 0, 0) idx
  in if n > 0 then s / sqrt (max 1e-12 v) else 0   -- 透かしがなければ平均 0、ばらつき 1 くらい

imgHash12 :: Vec -> String
imgHash12 px = hex8 (U.foldl' (\h v -> let q = fromIntegral (jsRound (v * 16) .&. 0xffff) :: Word32
                                           h1 = (h `xor` (q .&. 255)) * 16777619
                                       in (h1 `xor` (q `shiftR` 8)) * 16777619) 0x811c9dc5 px)

-- 鎖の 1 つ分のハッシュ
linkHash :: String -> String -> String -> String
linkHash prev desc ih = hex8 (strHash (prev ++ "|" ++ desc ++ "|" ++ ih))

-- 編集の記録：作成 → 透かし → 明るさ → 切り抜き → 公開（内容は p5.js 版と同じ文字列）
buildChain12 :: Vec -> Vec -> [Rec]
buildChain12 art mk =
  let cropped = fst (attack12 mk 0 0.6 1)
      steps = [ ("作成（種 1201 から生成）", art), ("透かしを入れる（鍵の番号は秘密）", mk), ("明るさを少し上げる", U.map (+ 6) mk)
              , ("まん中を切り抜く", cropped), ("公開する", cropped) ]
      go _ [] = []
      go prev ((d, px) : rest) = let ih = imgHash12 px; h = linkHash prev d ih in Rec d ih prev h : go h rest
  in go "00000000" steps

-- 画面に出す英語の名前
descEn :: String -> String
descEn d
  | "作成" `isPrefixOf'` d = "Create (seed 1201)"
  | "透かし" `isPrefixOf'` d = "Add watermark (secret key)"
  | "明るさ" `isPrefixOf'` d = "Brighten a little"
  | "まん中" `isPrefixOf'` d = "Crop the center"
  | otherwise = "Publish"
  where isPrefixOf' a b = take (length a) b == a

edited :: Rec -> Bool
edited r = "（書きかえ）" `isSuffixOf` rcDesc r

-- 最初に切れている場所（−1 なら全部 OK）
verifyChain :: [Rec] -> Int
verifyChain ch = go "00000000" (zip [0 ..] ch)
  where go _ [] = -1
        go prev ((k, r) : rest) = if rcPrev r /= prev || linkHash (rcPrev r) (rcDesc r) (rcIh r) /= rcH r then k else go (rcH r) rest

-- k 番目の内容を書きかえる（rehash なら、その記録のハッシュも計算し直す）
tamper12 :: Int -> Bool -> [Rec] -> [Rec]
tamper12 k rehash = modifyAt k $ \r ->
  let base = if edited r then take (length (rcDesc r) - length "（書きかえ）") (rcDesc r) else rcDesc r
      d = base ++ "（書きかえ）"
  in r { rcDesc = d, rcH = if rehash then linkHash (rcPrev r) d (rcIh r) else rcH r }

step :: Env -> World -> World
step env w = case wCache w of
  Just _ | envFrame env `mod` 30 /= 1 -> w
  _ -> let n = at' noises12 (wNIdx w) 0
           c = at' crops12 (wCIdx w) 1
           at = attack12 (wMarked w) n c 77
           (px, idx) = at
           pats = wPats w
       in w { wAt = at, wCache = Just (Scores (detect12 px idx (V.head pats)) (detect12 (fst (attack12 (wArt w) n c 77)) idx (V.head pats))
                                              [ detect12 px idx p | p <- drop 1 (V.toList pats) ]) }

-- 0〜255 の配列を画面に（gain 倍して offs を足す）
showGray :: Vec -> Float -> Float -> Float -> Double -> Double -> Picture
showGray px x y sz gain offs =
  Pictures [ imgPic x y sz sz w12 w12 (\xx yy -> let v = w8 (clampv ((px U.! (yy * w12 + xx) - offs) * gain + (if offs /= 0 then 128 else 0)) 0 255) in (v, v, v))
           , Color (col linec) (frameTL 1 x y sz sz) ]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Invisible watermark and provenance: add a faint key pattern, find it by correlation"
        ("Up/Down noise (" ++ jsNum nz ++ ")   Left/Right crop (side " ++ show (jsRound (cr * 100)) ++ "%)   Click edit a record   T also recompute its hash (" ++ (if wRehash w then "on" else "off") ++ ")   R restore   S save")
    , note "original" 30 (y0 - 10) ink 14, showGray (wArt w) 30 y0 sz 1 0
    , note "marked (looks same)" 230 (y0 - 10) ink 14, showGray (wMarked w) 230 y0 sz 1 0
    , note "difference x 20" 430 (y0 - 10) ink 14, showGray (U.zipWith (-) (wMarked w) (wArt w)) 430 y0 sz 20 0.0001
    , note "after noise + crop" 630 (y0 - 10) ink 14, showGray shown 630 y0 sz 1 0
    , note "detection score z (right key and 20 wrong keys)" lx (ly - 20) ink 14
    , Color (col linec) (thickLine 2 (lx, ly + 30) (lx + lw, ly + 30)) ]
  ++ concat [ [ Color (col linec) (Line [(xv v, ly + 24), (xv v, ly + 36)]), note (show (round v :: Int)) (xv v - 4) (ly + 54) dimc 14 ] | v <- [0, 10 .. 60] ]
  ++ [ Color (col orange) (Line [(xv thr12, ly), (xv thr12, ly + 44)]) ]
  ++ (case wCache w of
        Just c ->
          [ Color (colA 160 dimc) (circleAt (xv v) (ly + 30) 9) | v <- scWrong c ]
          ++ [ Color (col blue) (circleAt (xv (scRight c)) (ly + 30) 14), Color (col orange) (rectTL (xv (scPlain c) - 5) (ly + 25) 10 10)
             , note ("right key z = " ++ fmtN (scRight c) 1 ++ (if scRight c > thr12 then "  -> watermark found" else "  -> not found")) lx (ly + 84) (if scRight c > thr12 then blue else badc) 15
             , note ("max of 20 wrong keys " ++ fmtN (maxL (scWrong c)) 1 ++ "   unmarked picture " ++ fmtN (scPlain c) 1 ++ " (square)") lx (ly + 106) dimc 14 ]
        Nothing -> [])
  ++ [ note ("threshold " ++ jsNum thr12 ++ " (orange line). pixels kept " ++ show (U.length (snd (wAt w)))) lx (ly + 126) dimc 14
     , note "More noise or fewer pixels -> lower score (roughly z = 3 sqrt(pixels) / spread of the fine detail)" 30 (y0 + sz + 26) dimc 14
     , note ("Provenance record (hash chain): " ++ (if bad < 0 then "all links hold OK" else "broken at record " ++ show (bad + 1))) 30 (cy - 14) (if bad < 0 then okc else badc) 15 ]
  ++ concat [ [ Color (col panelc) (rectTL x cy bw 150), Color (col (if broken then badc else linec)) (frameTL (if broken then 2 else 1) x cy bw 150)
              , note (show (k + 1) ++ ". " ++ descEn (rcDesc r)) (x + 10) (cy + 24) (if edited r then badc else ink) 14
              , note (if edited r then "(edited)" else "") (x + 10) (cy + 42) badc 14
              , note ("prev hash " ++ rcPrev r) (x + 10) (cy + 62) dimc 14
              , note ("image hash " ++ rcIh r) (x + 10) (cy + 82) dimc 14
              , note ("this record " ++ rcH r) (x + 10) (cy + 106) ink 14
              , note (if ok then "recomputed: same OK" else "recomputed: differs x") (x + 10) (cy + 132) (if ok then okc else badc) 14 ]
              ++ [ Color (col (if rcPrev nxt == rcH r then dimc else badc)) (arrowLine 2 (x + bw + 2) (cy + 75) (x + bw + 16) (cy + 75) 6) | Just nxt <- [lookup (k + 1) (zip [0 ..] (wChain w))] ]
            | (k, r) <- zip [0 :: Int ..] (wChain w), let x = 30 + i2f k * (bw + 18), let broken = bad >= 0 && k >= bad, let ok = linkHash (rcPrev r) (rcDesc r) (rcIh r) == rcH r ]
  ++ [ note "this record's hash = hash(prev hash | content | image hash). Editing anything breaks this record or the next record's \"prev hash\"" 30 (cy + 178) ink 14
     , note "With T on the edited record looks fine, but the next one no longer links. If ALL records are rebuilt, this chain alone cannot tell -> real systems use signatures" 30 (cy + 198) dimc 14
     , note "Note: this FNV hash is a toy; one can make collisions on purpose. It is NOT a real digital signature" 30 (cy + 218) orange 14
     , drawSelfTest env (wTest w) ] )
  where
    nz = at' noises12 (wNIdx w) 0
    cr = at' crops12 (wCIdx w) 1
    sz = 180
    y0 = 130
    m = jsRound (i2d w12 * cr)
    o = (w12 - m) `div` 2
    shown = U.imap (\i v -> let (y, x) = i `divMod` w12 in if x < o || x >= o + m || y < o || y >= o + m then 245 else v) (fst (wAt w))
    lx = 840
    ly = 150
    lw = 380
    sc = lw / 64
    xv v = lx + f2 (clampv (v + 4) 0 64) * sc
    bad = verifyChain (wChain w)
    cy = 400
    bw = 226

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hits = [ k | k <- [0 .. length (wChain w) - 1], let x = 30 + i2f k * 244, mx >= x && mx <= x + 226 && my >= 400 && my <= 550 ]
    in pure (foldl' (\ww k -> ww { wChain = tamper12 k (wRehash ww) (wChain ww) }) w hits)
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wNIdx = min (length noises12 - 1) (wNIdx w + 1), wCache = Nothing }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wNIdx = max 0 (wNIdx w - 1), wCache = Nothing }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wCIdx = min (length crops12 - 1) (wCIdx w + 1), wCache = Nothing }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wCIdx = max 0 (wCIdx w - 1), wCache = Nothing }
  EventKey (Char c) Down _ _
    | c == 't' || c == 'T' -> pure w { wRehash = not (wRehash w) }
    | c == 'r' || c == 'R' -> pure w { wChain = buildChain12 (wArt w) (wMarked w) }
    | c == 's' || c == 'S' -> saveSvg "watermark" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ノイズ 40・切り抜き 15% にすると、透かしは見つかる？ 正しい鍵とちがう鍵の点がまざるのはどこから？
-- 2. ★ amp12 を 1 にすると？ 10 にすると、差 × 20 の絵と、見た目はどうなる？
-- 3. 2 番目の記録を書きかえると、どこが ✗ になる？ T を「する」にして書きかえると？
-- 4. 透かしも来歴の記録も、消されたり作り直されたりすることがある。どんなときに役に立ち、どんなときに足りない？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let art = makeArt12 1201
      pat = markPattern key12
      wrongs = [ markPattern (key12 + 7919 * k) | k <- [1 .. 20] ]
      mk = addMark12 art pat
      res = [ (r, maxL ws) | (nz, kp) <- [(0, 1), (20, 1), (20, 0.5), (40, 0.6)]
            , let (px, idx) = attack12 mk nz kp 5, let r = detect12 px idx pat, let ws = [ detect12 px idx p | p <- wrongs ] ]
      ok = all (\(r, mw) -> r > mw && r > thr12) res
      pl = detect12 art (snd (attack12 art 0 1 5)) pat
      dmax = U.maximum (U.zipWith (\a b -> abs (a - b)) mk art)
      base = buildChain12 art mk
      n = length base
      brk = and [ b == k || (re && b == k + 1) || (re && k == n - 1 && b == -1) | k <- [0 .. n - 1], re <- [False, True], let b = verifyChain (tamper12 k re base) ]
      lastRe = tamper12 (n - 1) True base
      px2 = mk U.// [(100, mk U.! 100 + 1)]
  in [ ("正しい鍵の点数は、ちがう鍵 20 個のどれよりも大きく、しきい値をこえる（ノイズ・切り抜きの 4 通り：" ++ joinWith "、" [ fmtN r 1 ++ ">" ++ fmtN mw 1 | (r, mw) <- res ] ++ "）", ok)
     , ("透かしのない絵では、正しい鍵でも点数はしきい値より小さい（" ++ fmtN pl 2 ++ "）", abs pl < thr12)
     , ("透かしの差は、どの画素も ±" ++ jsNum amp12 ++ " だけ（0〜255 のうち）", near dmax amp12 1e-9)
     , ("来歴の鎖：そのままなら全部つながる。どの記録（" ++ show n ++ " 個）を書きかえても、そこか次で切れる", n == 5 && verifyChain base == -1 && brk)
     , ("最後の記録をハッシュごと作り直されると、この鎖だけでは見破れない（だから本物は暗号の署名を使う）", verifyChain lastRe == -1)
     , ("絵のハッシュは、1 画素だけ変えても変わる。同じ絵なら同じ", imgHash12 mk /= imgHash12 px2 && imgHash12 mk == imgHash12 (addMark12 (makeArt12 1201) (markPattern key12))) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where

  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 文字列のハッシュ（FNV-1a 32 ビット。暗号には使えない、おもちゃのハッシュ）
strHash :: String -> Word32
strHash = foldl' one 0x811c9dc5 . concatMap utf16
  where
    one h c = let h1 = (h `xor` (c .&. 255)) * 16777619 in (h1 `xor` (c `shiftR` 8)) * 16777619
    utf16 ch = let o = fromEnum ch in
      if o < 0x10000 then [fromIntegral o]
      else let o' = o - 0x10000 in [fromIntegral (0xD800 + (o' `shiftR` 10)), fromIntegral (0xDC00 + (o' .&. 0x3FF))]

hex8 :: Word32 -> String
hex8 h = let s = showHex' h in replicate (8 - length s) '0' ++ s
  where showHex' v = if v < 16 then [hexD v] else showHex' (v `div` 16) ++ [hexD (v `mod` 16)]
        hexD v = "0123456789abcdef" !! fromIntegral v

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)
