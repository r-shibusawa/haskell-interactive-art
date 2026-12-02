-- ============================================
-- 77-00 VLA の全体像 ─ カメラの画像・言葉の指示・腕の状態を、どれも「トークン（数の並び）」にして 1 列に並べ、
-- 1 つのモデルに通して、最後の「行動トークン」から腕の動きを取り出す。その流れを 1 段ずつ、数の表つきで見る。
-- ここの重みは学習前の乱数（流れを見るため。学習させるのは 07）。本物の VLA をうんと小さくしたおもちゃ版
-- 操作：← → 段を進める・戻す / 1〜4 指示を変える / ↑↓ 表の行を選ぶ / クリック 画像のパッチを選ぶ / R 別の場面
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', isPrefixOf, sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dim0, psz, nbin :: Int
dim0 = 8                                      -- ★ トークン 1 つのベクトルの長さ
psz = 4                                       -- ★ パッチの大きさ（4 × 4 画素 → 16 × 16 の画像は 16 枚）
nbin = 16                                     -- ★ 行動の数（−1〜1）を何個の区間に分けてトークンにするか

instrs0 :: [String]
instrs0 = ["赤いブロックを青い箱に入れて", "緑のブロックを紫の箱に入れて", "黄色いブロックを左に置いて", "机を片づけて"]   -- ★ 指示

instrsEn :: [String]                          -- 画面に出す指示の意味（画面の指示は単語ごとの英語 glossText）
instrsEn = ["put the red block in the blue box", "put the green block in the purple box", "place the yellow block on the left", "clear up the table"]

stages :: [String]
stages = ["1 Overview", "2 Cut", "3 Patches", "4 Words", "5 Arm state", "6 Sequence", "7 LayerNorm", "8 Attention", "9 Action"]

-- 学習前の乱数の重み
data Wts = Wts { wpW, embE, wsW, eAct, wqW, wkW, wvW, woW :: !Vec }

-- 全部の段の途中の数
data Pipe = Pipe
  { pImg :: Vec, pPatches :: [Vec], pPv :: [Vec], pIds :: [Int], pWv :: [Vec], pSt :: [Double], pSv :: Vec
  , pRows :: [Vec], pLabels :: [String], pN :: !Int, pX :: Vec, pLN :: Vec, pAt :: Attn, pOut :: [Double], pToks :: [Int], pDec :: [Double] }

data World = World
  { wStage   :: !Int
  , wInstr   :: !Int
  , wScene   :: SimW
  , wPipe    :: Pipe
  , wSel     :: !Int                          -- 選んだパッチ
  , wRow     :: !Int                          -- 選んだ表の行
  , wSeed    :: !Int
  , wWts     :: Wts
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-00 VLA overview" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = newScene (World 0 0 sc0 (runPipe sc0 "" wts0) 5 0 77 wts0 []) 77
  where sc0 = worldNew [] []
        wts0 = makeWeights 1

makeWeights :: Int -> Wts                     -- 学習前の乱数の重み（種 sd で決まる）
makeWeights sd = withSeed sd $ do
  let d = dim0
      s = 1 / sqrt (i2d d)
  a <- randArr (48 * d) 0.3
  b <- randArr (vocabN * d) 1
  c <- randArr (3 * d) 1
  e <- randArr d 1
  q <- randArr (d * d) s
  k <- randArr (d * d) s
  v <- randArr (d * d) s
  o <- randArr (3 * d) s
  pure (Wts a b c e q k v o)

newScene :: World -> Int -> World
newScene w sd =
  let sc = withSeed sd (worldRand 3 2)
      wts = makeWeights 1
  in w { wSeed = sd, wScene = sc, wWts = wts, wPipe = runPipe sc (at' instrs0 (wInstr w) "") wts }

-- 全部の段を計算して、途中の数を全部とっておく
runPipe :: SimW -> String -> Wts -> Pipe
runPipe w instr p =
  let d = dim0
      img = renderScene (sceneItems w)
      patches = cutPatches img psz
      tbl = let (r, g, b) = rgbD tableRgb in [r, g, b]
      pv = [ U.generate d (\t -> foldl' (\z k -> z + (vecAt v k - at' tbl (k `mod` 3) 0 / 255) * vecAt (wpW p) (k * d + t)) 0 [0 .. 47]) | v <- patches ]
      ids = toIds instr
      wv = [ U.slice (i * d) d (embE p) | i <- ids ]
      st = [swEx w - 0.5, swEy w - 0.5, if swHeld w >= 0 then 1 else 0]
      sv = U.generate d (\t -> foldl' (\z k -> z + at' st k 0 * vecAt (wsW p) (k * d + t)) 0 [0 .. 2])
      rows = pv ++ wv ++ [sv, eAct p]
      labels = [ "P" ++ show k | k <- [0 .. length pv - 1] ] ++ map glossTok ids ++ ["state", "action"]
      n = length rows
      x = U.concat [ U.zipWith (+) v (posEnc i d) | (i, v) <- zip [0 ..] rows ]
      ln = U.concat [ layerNormOf (rowOf x d i) | i <- [0 .. n - 1] ]
      at = attnFwd ln n d (wqW p) (wkW p) (wvW p) False Nothing
      lastY = rowOf (atY at) d (n - 1)
      out = [ tanh (foldl' (\z t -> z + vecAt (woW p) (k * d + t) * vecAt lastY t) 0 [0 .. d - 1]) | k <- [0 .. 2] ]
      toks = map toBin out
  in Pipe img patches pv ids wv st sv rows labels n x ln at out toks (map fromBin toks)

toBin :: Double -> Int                        -- −1〜1 → 0〜nbin−1 の番号
toBin v = if isNaN v then 0 else max 0 (min (nbin - 1) (floorI ((v + 1) / 2 * i2d nbin)))

fromBin :: Int -> Double                      -- 番号 → 区間のまん中の値
fromBin k = -1 + (i2d k + 0.5) * 2 / i2d nbin

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "VLA overview: image, words and arm state all become tokens"
      "Left/Right stage   1-4 instruction   Up/Down table row   click choose a patch   R new scene   (untrained random weights; a tiny toy VLA)" ]
  ++ [ Pictures [ Color (col (if on then (222, 234, 252) else panelc)) (rectTL x 92 128 30)
                , Color (col (if on then mblue else linec)) (frameTL (if on then 2 else 1) x 92 128 30)
                , sayM s (x + 64) 107 14 (col (if on then mblue else dimc)) ]
     | (i, s) <- zip [0 ..] stages, let x = 30 + i2f i * 136, let on = i == wStage w ]
  ++ [ drawPix (pImg pp) 30 140 256
     , Color (col mred) (frameTL 2 (30 + i2f pc * 64) (140 + i2f pr * 64) 64 64)
     , note "Instruction (1-4):" 30 424 ink 14
     , noteWrap ("\"" ++ glossText (at' instrs0 (wInstr w) "") ++ "\"") 30 446 270 mblue 15
     , noteWrap ("(= " ++ at' instrsEn (wInstr w) "" ++ ")") 30 490 270 dimc 14
     , noteWrap ("Arm state: hand (" ++ fmtN (swEx sc) 2 ++ ", " ++ fmtN (swEy sc) 2 ++ "), not holding") 30 545 270 dimc 14 ]
  ++ [ stagePic (wStage w)
     , drawSelfTest env (wTest w) ])
  where
    pp = wPipe w
    sc = wScene w
    pr = wSel w `div` 4
    pc = wSel w `mod` 4
    x0 = 320
    y0 = 140
    stagePic st = case st of
      0 -> drawOverview pp x0 y0
      1 -> drawPatchTable pp (wSel w) x0 y0
      2 -> Pictures [ note ("48 numbers of a patch -> multiply-add (weights Wp) -> vector of length " ++ show dim0 ++ " (table color subtracted first)") x0 (y0 + 8) ink 14
                    , drawMatrix env x0 (y0 + 30) (pPv pp) (take 16 (pLabels pp)) 2.5 0 ]
      3 -> drawWords pp (wInstr w) x0 y0
      4 -> Pictures [ note ("Arm state [x - 0.5, y - 0.5, holding?] = [" ++ intercalate' ", " (map (`fmtN` 2) (pSt pp)) ++ "]") x0 (y0 + 8) ink 15
                    , note ("-> multiply by weights Ws -> vector of length " ++ show dim0) x0 (y0 + 32) dimc 14
                    , drawMatrix env x0 (y0 + 50) [pSv pp] ["state"] 2.5 (-1) ]
      5 -> Pictures [ note ("One row: 16 patches + " ++ show (length (pIds pp)) ++ " words + 1 state + 1 action = " ++ show (pN pp) ++ " tokens, each plus sin/cos position info") x0 (y0 + 8) ink 14
                    , drawMatrix env x0 (y0 + 30) (rowsOf pp (pX pp)) (pLabels pp) 2.5 (wRow w) ]
      6 -> drawNorm env pp (wRow w) x0 y0
      7 -> drawAttn pp x0 y0
      _ -> drawAction pp sc x0 y0

intercalate' :: String -> [String] -> String
intercalate' sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

rowsOf :: Pipe -> Vec -> [Vec]
rowsOf pp m = [ rowOf m dim0 i | i <- [0 .. pN pp - 1] ]

-- 行列を色と数で（青 = プラス、赤 = マイナス）。行の高さは画面に収まるように
drawMatrix :: Env -> Float -> Float -> [Vec] -> [String] -> Double -> Int -> Picture
drawMatrix env x y rows labels sc hi =
  let nr = length rows
      ch = i2f (min 22 (floor (min 600 (envH env - y - 30) / i2f (max 1 nr)) :: Int))
      cw = 62
  in Pictures (concat
       [ [ Color (col (255, 236, 200)) (rectTL (x - 4) (y + i2f i * ch) (90 + cw * i2f (U.length r) + 8) ch) | i == hi ]
         ++ [ sayRM lb (x + 84) (y + i2f i * ch + ch / 2) 14 (col ink) ]
         ++ concat [ [ Color (col (divCol (v / sc))) (rectTL (x + 90 + i2f t * cw) (y + i2f i * ch + 1) (cw - 2) (ch - 2))
                     , sayM (fmtN v 2) (x + 90 + i2f t * cw + cw / 2) (y + i2f i * ch + ch / 2) 14 (col ink) ]
                   | (t, v) <- zip [0 :: Int ..] (U.toList r) ]
       | (i, r, lb) <- zip3 [0 ..] rows (labels ++ repeat "") ])

-- 流れの図
drawOverview :: Pipe -> Float -> Float -> Picture
drawOverview pp x y = Pictures
  [ box x (y + 20) 200 64 "Camera image" "16x16 -> 16 patches" mblue
  , box x (y + 110) 200 64 "Instruction" "words -> vectors" mred
  , box x (y + 200) 200 64 "Arm state" "hand xy, holding?" mgreen
  , Pictures [ Color (col (kindCol i)) (rectTL (tx + i2f i * cw) ty (cw - 3) 40) | i <- [0 .. n - 1] ]
  , note ("Token row (" ++ show n ++ " tokens, each a vector of length " ++ show dim0 ++ ")") tx (ty - 12) ink 14
  , Pictures [ arrowLine dimc 2 (x + 204, y + yy) (tx - 8, ty + 20) 7 | yy <- [52, 142, 232] ]
  , box tx (ty + 90) (i2f n * cw) 70 "Model (attention layers, repeated)" "each token reads all the others" ink
  , arrowLine dimc 2 (tx + i2f n * cw / 2, ty + 44) (tx + i2f n * cw / 2, ty + 86) 7
  , arrowLine morng 2 (ax + cw / 2, ty + 164) (ax + cw / 2, ty + 210) 7
  , box (ax - 150) (ty + 214) 300 64 "Action tokens -> motion" ("[" ++ intercalate' ", " (map show (pToks pp)) ++ "] -> x, y, grip") morng
  , note "Left/Right: look inside one stage at a time. Every number is really computed." x (y + 470) dimc 14 ]
  where
    n = pN pp
    nw = length (pIds pp)
    tx = x + 260
    ty = y + 120
    cw = min 20 (600 / i2f n)
    ax = tx + i2f (n - 1) * cw
    kindCol i = if i < 16 then mblue else if i < 16 + nw then mred else if i == n - 1 then morng else mgreen
    box bx by bw bh t s c = Pictures
      [ Color (col whiteC) (rectTL bx by bw bh), Color (col c) (frameTL 2 bx by bw bh)
      , sayM t (bx + bw / 2) (by + bh / 2 - 10) 16 (col c)
      , sayM s (bx + bw / 2) (by + bh / 2 + 12) 14 (col dimc) ]

drawPatchTable :: Pipe -> Int -> Float -> Float -> Picture
drawPatchTable pp sel x y = Pictures (
  [ note ("Cut into " ++ show psz ++ "x" ++ show psz ++ "-pixel patches -> 16. Patch " ++ show sel ++ " (red frame, click) = " ++ show (psz * psz) ++ " px x RGB = 48 numbers") x (y + 8) ink 14 ]
  ++ concat [ [ Color (col (f2 (vecAt v (p * 3)) * 255, f2 (vecAt v (p * 3 + 1)) * 255, f2 (vecAt v (p * 3 + 2)) * 255)) (rectTL bx by 50 50)
              , sayLM ("R " ++ fmtN (vecAt v (p * 3)) 2) (bx + 58) (by + 9) 14 (col ink)
              , sayLM ("G " ++ fmtN (vecAt v (p * 3 + 1)) 2) (bx + 58) (by + 25) 14 (col ink)
              , sayLM ("B " ++ fmtN (vecAt v (p * 3 + 2)) 2) (bx + 58) (by + 41) 14 (col ink) ]
            | p <- [0 .. psz * psz - 1], let r = p `div` psz, let c = p `mod` psz, let bx = x + i2f c * 210, let by = y + 40 + i2f r * 70 ]
  ++ [ note "R, G, B of each pixel in (row, column) order in one row = the \"raw\" token of this patch" x (y + 340) dimc 14 ])
  where v = at' (pPatches pp) sel U.empty

drawWords :: Pipe -> Int -> Float -> Float -> Picture
drawWords pp ins x y = Pictures (
  [ note ("\"" ++ glossText (at' instrs0 ins "") ++ "\" -> longest-match words -> vocab ids -> rows of table E") x (y + 8) ink 15 ]
  ++ concat [ [ sayRM (glossTok i) (x + 110) (yy + ch / 2) 15 (col mred)
              , sayLM ("#" ++ show i) (x + 120) (yy + ch / 2) 14 (col dimc) ]
              ++ concat [ [ Color (col (divCol (v / 2.5))) (rectTL (x + 170 + i2f t * 62) (yy + 2) 60 (ch - 4))
                          , sayM (fmtN v 2) (x + 200 + i2f t * 62) (yy + ch / 2) 14 (col ink) ]
                        | (t, v) <- zip [0 :: Int ..] (U.toList wv) ]
            | (k, i, wv) <- zip3 [0 :: Int ..] (pIds pp) (pWv pp), let yy = y + 40 + i2f k * ch ]
  ++ [ note ("The same word always gets the same vector (just a table lookup). Vocabulary: " ++ show vocabN ++ " words; unknown -> <?> (id 1)") x (y + 60 + i2f (length (pIds pp)) * ch) dimc 14 ])
  where ch = 30

drawNorm :: Env -> Pipe -> Int -> Float -> Float -> Picture
drawNorm env pp row x y =
  let i = max 0 (min (pN pp - 1) row)
      a = rowOf (pX pp) dim0 i
      b = rowOf (pLN pp) dim0 i
  in Pictures
       [ note "Layer norm: each token vector gets mean 0, variance 1 (so the next step is stable)" x (y + 8) ink 15
       , note ("Row " ++ show i ++ " \"" ++ at' (pLabels pp) i "" ++ "\" (Up/Down)   before: mean " ++ fmtN (meanOf (U.toList a)) 3
               ++ "   after: mean " ++ fmtN (meanOf (U.toList b)) 3 ++ ", variance " ++ fmtN (meanOf (map (\v -> v * v) (U.toList b))) 3) x (y + 34) mblue 14
       , drawMatrix env x (y + 50) [a, b] ["before", "after"] 2.5 (-1)
       , drawMatrix env x (y + 120) (rowsOf pp (pLN pp)) (pLabels pp) 2 i ]

drawAttn :: Pipe -> Float -> Float -> Picture
drawAttn pp x y = Pictures (
  [ note "Attention: how much each row token looks at each column (rows sum to 1). Bottom = action token" x (y + 8) ink 14 ]
  ++ [ Color (col (heatCol (vecAt (at' aa i U.empty) j * 3))) (rectTL (x + 70 + i2f j * c) (y + 30 + i2f i * c) (c - 1) (c - 1)) | i <- [0 .. n - 1], j <- [0 .. n - 1] ]
  ++ [ sayRM lb (x + 66) (y + 30 + i2f i * c + c / 2) 14 (col ink) | (i, lb) <- zip [0 ..] (pLabels pp) ]
  ++ [ Color (col morng) (frameTL 2 (x + 70) (y + 30 + i2f (n - 1) * c) (i2f n * c) c)
     , note "Patches the action token looked at (%; also on the image)" ax (y + 40) morng 14 ]
  ++ concat [ [ Color (col (heatCol (vecAt lastA k * 6))) (rectTL (ax + i2f (k `mod` 4) * 52) (y + 56 + i2f (k `div` 4) * 44) 50 42)
              , sayM (fmtN (vecAt lastA k * 100) 1) (ax + i2f (k `mod` 4) * 52 + 25) (y + 77 + i2f (k `div` 4) * 44) 14 (col ink) ]
            | k <- [0 .. 15] ]
  ++ [ Color (colA (220 * f2 (clampv (vecAt lastA k * 6) 0 1)) morng) (rectTL (30 + i2f (k `mod` 4) * 64 + 26) (140 + i2f (k `div` 4) * 64 + 26) 12 12) | k <- [0 .. 15] ]
  ++ [ noteWrap "Untrained, so this is not a meaningful way of looking yet (after training in 07 it looks at the red place)" ax (y + 250) (1250 - ax) dimc 14 ])
  where
    n = pN pp
    aa = atA (pAt pp)
    c = i2f (min 17 (floor (560 / i2f n) :: Int))
    ax = x + 90 + i2f n * c
    lastA = at' aa (n - 1) U.empty

drawAction :: Pipe -> SimW -> Float -> Float -> Picture
drawAction pp sc x y = Pictures (
  [ note ("Last vector of the action token -> 3 numbers (-1 to 1) -> each falls in one of " ++ show nbin ++ " bins = action token id") x (y + 8) ink 14 ]
  ++ concat [ [ note nm x (yy + 6) ink 14 ]
              ++ [ Pictures [ Color (col (if b == at' (pToks pp) k 0 then (255, 214, 150) else whiteC)) (rectTL (gxx + i2f b * gww / i2f nbin) (yy - 12) (gww / i2f nbin) 24)
                            , Color (col linec) (frameTL 1 (gxx + i2f b * gww / i2f nbin) (yy - 12) (gww / i2f nbin) 24) ] | b <- [0 .. nbin - 1] ]
              ++ [ let px = gxx + (f2 o + 1) / 2 * gww in Color (col mred) (lineW 3 (px, yy - 18) (px, yy + 18))
                 , note ("value " ++ fmtN o 3 ++ " -> id " ++ show (at' (pToks pp) k 0) ++ " -> back " ++ fmtN (at' (pDec pp) k 0) 3 ++ "  (error <= half a bin, " ++ fmtN (1 / i2d nbin) 3 ++ ")") gxx (yy + 38) dimc 14 ]
            | (k, nm, o) <- zip3 [0 :: Int ..] ["right (x speed)", "forward (y speed)", "grip+ / release-"] (pOut pp)
            , let yy = y + 60 + i2f k * 90 ]
  ++ [ arrowLine morng 3 (cx, cy) (cx + f2 vx * 60, cy - f2 vy * 60) 10
     , note "Orange arrow on the image = this action. Untrained, so still random." x (y + 340) dimc 14 ])
  where
    gxx = x + 200
    gww = 600
    vx = at' (pDec pp) 0 0
    vy = at' (pDec pp) 1 0
    cx = 30 + i2f (pxOf (swEx sc)) * 16 + 8
    cy = 140 + i2f (pyOf (swEy sc)) * 16 + 8

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
    in pure (if mx >= 30 && mx < 286 && my >= 140 && my < 396 then w { wSel = floor ((my - 140) / 64) * 4 + floor ((mx - 30) / 64) } else w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wStage = min (length stages - 1) (wStage w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wStage = max 0 (wStage w - 1) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wRow = max 0 (wRow w - 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wRow = min (pN (wPipe w) - 1) (wRow w + 1) }
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' ->
        let ins = fromEnum c - fromEnum '1'
            pp = runPipe (wScene w) (at' instrs0 ins "") (wWts w)
        in pure w { wInstr = ins, wPipe = pp, wRow = min (wRow w) (pN pp - 1) }
    | c == 'r' || c == 'R' -> pure (newScene w (wSeed w + 1))
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 指示を 1〜4 で変えると、⑥ の列の長さ（トークンの数）はどう変わる？ 画像のトークンの数は？
-- 2. psz を 2 にすると、パッチは何枚？ 列はどれだけ長くなる？（注意の計算は列の長さの 2 乗で増える）
--    （画面の画像の上の 4 × 4 の枠とクリックは 4 枚 × 4 枚のまま）
-- 3. ⑦ で、正規化の前と後の平均と分散をくらべよう
-- 4. ⑧ の行動トークンの行は、どの種類のトークンをよく見ている？ 学習すると変わる（07）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let w = withSeed 5 (worldRand 3 2)
      pw = makeWeights 1
      p = runPipe w (at' instrs0 0 "") pw
      d = dim0
      okPatch = and [ vecAt (at' (pPatches p) k U.empty) q == vecAt (pImg p) ((yy * imgN + xx) * 3 + q `mod` 3)
                    | k <- [0 .. 15], q <- [0 .. 47]
                    , let yy = (k `div` 4) * psz + (q `div` 3) `div` psz
                    , let xx = (k `mod` 4) * psz + (q `div` 3) `mod` psz ]
      lnOk = and [ near m 0 1e-9 && near v 1 1e-3
                 | i <- [0 .. pN p - 1], let r = U.toList (rowOf (pLN p) d i), let m = meanOf r, let v = meanOf (map (\x -> (x - m) * (x - m)) r) ]
      vs = takeWhile (<= 1) (iterate (+ 0.001) (-1))
      worst = foldl' (\a v -> maxN a (abs (fromBin (toBin v) - v))) 0 vs
      p2 = runPipe w (at' instrs0 0 "") (makeWeights 1)
  in [ ("指示 → 番号 → 文に戻すと、元の文と同じ（4 つの指示）", all (\s -> fromIds (toIds s) == s && all (/= unkId) (toIds s)) instrs0)
     , ("16 枚のパッチを並べ直すと、元の画像とぴったり同じ", okPatch)
     , ("トークンの数 = パッチ 16 + 単語の数 + 状態 1 + 行動 1", pN p == 16 + length (toIds (at' instrs0 0 "")) + 2 && length (pRows p) == pN p)
     , ("レイヤー正規化の後：どの行も平均 0・分散 1", lnOk)
     , ("注意の重み：どの行も 0 以上で合計 1", all (\r -> U.all (>= 0) r && near (sumOf (U.toList r)) 1 1e-12) (atA (pAt p)))
     , ("行動 → 番号 → 値に戻したずれは、区間の半分以下", worst <= 1 / i2d nbin + 1e-12)
     , ("同じ種の重み・同じ場面なら、行動トークンも同じ", pToks p2 == pToks p && and (zipWith (==) (pOut p2) (pOut p))) ]

-- ==================================================
-- ここから下は「VLA の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- 日本語の単語は画面では英語（つなぎの語はローマ字）で書く（glossTok）
-- ==================================================
-- ---- 色と小さな道具（研究室のホワイトボード：白い板、黒っぽいマーカー、青・赤・緑のマーカー）
type RGB = (Float, Float, Float)

bgc, ink, mblue, mred, mgreen, morng, mpurp, dimc, panelc, linec, gridc, whiteC :: RGB
bgc = (250, 250, 246)                         -- 背景（ホワイトボード）
ink = (38, 42, 50)                            -- 文字（黒っぽいマーカー）
mblue = (30, 86, 196)
mred = (210, 52, 44)
mgreen = (46, 160, 86)
morng = (226, 128, 24)
mpurp = (126, 70, 176)
dimc = (112, 118, 128)
panelc = (240, 242, 246)
linec = (196, 202, 212)
gridc = (236, 239, 244)
whiteC = (255, 255, 255)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- ホワイトボードの薄い方眼（40 ピクセルごと）
whiteboard :: Env -> Picture
whiteboard env = Color (col gridc) (Pictures (
  [ Line [(x, 0), (x, envH env)] | k <- [0 .. floor (envW env / 40) :: Int], let x = 40 * i2f k, x < envW env ] ++
  [ Line [(0, y), (envW env, y)] | k <- [0 .. floor (envH env / 40) :: Int], let y = 40 * i2f k, y < envH env ]))

-- 0〜1 → 白 → 青（注意の重みの色）
heatCol :: Double -> RGB
heatCol v0 = let v = f2 (clampv v0 0 1) in (250 - 220 * v, 250 - 164 * v, 246 - 50 * v)

-- −1〜1 → 赤 ・ 白 ・ 青（符号のある数）
divCol :: Double -> RGB
divCol v0 = let v = f2 (clampv v0 (-1) 1) in
  if v >= 0 then (250 - 220 * v, 250 - 164 * v, 246 - 50 * v) else (250 + 40 * v, 250 + 198 * v, 246 + 202 * v)

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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


-- 1 つの並びの Adam：(新しい P, M, V)
adamVec :: Double -> Double -> Double -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec c1 c2 lr nb p g m v =
  let gi i = clampv (vecAt g i / nb) (-50) 50
      m' = U.imap (\i mi -> 0.9 * mi + (1 - 0.9) * gi i) m
      v' = U.imap (\i vi -> let q = gi i in 0.999 * vi + (1 - 0.999) * q * q) v
      p' = U.imap (\i pi' -> pi' - (lr * U.unsafeIndex m' i / c1) / (sqrt (U.unsafeIndex v' i / c2) + 1e-8)) p
  in (p', m', v')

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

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


rndRange :: Double -> Double -> R Double       -- a〜b の一様乱数
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

rndInt :: Int -> R Int                       -- 0〜n−1 の整数（p5.js 版の rndInt(n)）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

-- 並びをまぜる（後ろから、0〜i の番号と入れかえる）
shuffleArr :: [a] -> R [a]
shuffleArr xs0 = go (Seq.fromList xs0) (length xs0 - 1)
  where
    go s i | i <= 0 = pure (foldr (:) [] s)
           | otherwise = do
               j <- rndInt (i + 1)
               let a = Seq.index s i
                   b = Seq.index s j
               go (Seq.update j a (Seq.update i b s)) (i - 1)

-- 別の用事で乱数を使う（p5.js 版の rngPush(s) … rngPop()）：種 s の列で計算して、今の列は進めない
rngLocal :: Int -> R a -> R a
rngLocal s m = R (\g -> (fst (runR m (rngOf s)), g))

-- 長さ n、sc 倍の正規分布の乱数の並び
randArr :: Int -> Double -> R Vec
randArr n sc = fmap U.fromList (replicateR n (fmap (* sc) randn))

type Vec = U.Vector Double

vecAt :: Vec -> Int -> Double                 -- i 番目（はみ出したら 0）
vecAt v i = if i >= 0 && i < U.length v then U.unsafeIndex v i else 0

-- ---- 小さな語彙（この教材のために作った 32 語）。番号 = 並びの位置
vocab :: [String]
vocab = [ "<始>", "<?>", "<終>"
        , "赤い", "緑の", "黄色い", "青い", "紫の"                 -- 色（ブロックは赤・緑・黄、箱は青・紫）
        , "ブロック", "箱", "もの", "机", "全部"                    -- もの
        , "左", "右", "まん中"                                       -- 場所
        , "を", "に", "へ", "の", "と", "、", "。"                  -- つなぎ
        , "つかんで", "入れて", "置いて", "押して", "運んで", "片づけて"   -- 動き
        , "まず", "次に", "それから" ]                               -- 順番

-- 画面に出すときの書き方（gloss は日本語を出せないので、英語・つなぎの語はローマ字）
vocabEn :: [String]
vocabEn = [ "<BOS>", "<?>", "<EOS>"
          , "red", "green", "yellow", "blue", "purple"
          , "block", "box", "thing", "table", "all"
          , "left", "right", "middle"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "grab", "put-in", "place", "push", "carry", "clear-up"
          , "first", "next", "then" ]

-- ローマ字（日本語の単語そのものを見せたいとき：01 の単語分けなど）
vocabRo :: [String]
vocabRo = [ "<BOS>", "<?>", "<EOS>"
          , "akai", "midori-no", "kiiroi", "aoi", "murasaki-no"
          , "burokku", "hako", "mono", "tsukue", "zenbu"
          , "hidari", "migi", "mannaka"
          , "wo", "ni", "e", "no", "to", ",", "."
          , "tsukande", "irete", "oite", "oshite", "hakonde", "katazukete"
          , "mazu", "tsugini", "sorekara" ]

romaTok :: Int -> String
romaTok k = at' vocabRo k "<?>"

vocabN, unkId :: Int
vocabN = 32
unkId = 1

vocabAt :: Int -> String                      -- 番号の語（なければ "<?>"）
vocabAt k = at' vocab k "<?>"

glossTok :: Int -> String                     -- 番号の語を画面用に
glossTok k = at' vocabEn k "<?>"

wordId :: String -> Int                       -- 語の番号（なければ <?> = 1）
wordId w = headOr unkId [ i | (i, v) <- zip [0 ..] vocab, v == w ]

-- 文 → 番号の列（いちばん長く一致する語から取る「最長一致」）。知らない文字は <?> 1 つにまとめる
toIds :: String -> [Int]
toIds = go False
  where
    go _ [] = []
    go unk s@(c : rest)
      | c == ' ' = go unk rest
      | otherwise = case longest s of
          Nothing -> if unk then go True rest else unkId : go True rest
          Just (k, n) -> k : go False (drop n s)
    longest s = foldl' (\b (k, w) -> let n = length w in if n > maybe 0 snd b && w `isPrefixOf` s then Just (k, n) else b) Nothing (drop 3 (zip [0 ..] vocab))

fromIds :: [Int] -> String                    -- 番号の列 → 文
fromIds = concatMap vocabAt

-- 文を画面用に：語は glossTok、知らない語は unkWords の書き方（なければ <?>）、語のあいだは空白
glossIds :: [Int] -> String
glossIds = unwords . map glossTok

glossText :: String -> String
glossText = unwords . go
  where
    go [] = []
    go s@(c : rest)
      | c == ' ' = go rest
      | otherwise = case [ (k, length w) | (k, w) <- drop 3 (zip [0 ..] vocab), w `isPrefixOf` s ] of
          [] -> let (u, r) = spanUnk s in (headOr "<?>" [ e | (j, e) <- unkWords, j == u ]) : go r
          ms -> let (k, n) = foldl' (\(bk, bn) (k', n') -> if n' > bn then (k', n') else (bk, bn)) (0, 0) ms in glossTok k : go (drop n s)
    spanUnk s = case s of
      [] -> ([], [])
      (c : r) | c == ' ' || any (`isPrefixOf` s) (drop 3 vocab) -> ([], s)
              | otherwise -> let (a, b) = spanUnk r in (c : a, b)

unkWords :: [(String, String)]                -- 語彙にない語の画面での書き方
unkWords = [("ボール", "booru(ball)"), ("棚", "tana(shelf)")]

colName, colEn :: [String]
colName = ["赤い", "緑の", "黄色い", "青い", "紫の"]   -- 色の番号 0〜4（0〜2 = ブロック、3・4 = 箱）
colEn = ["red", "green", "yellow", "blue", "purple"]

colRgb :: Int -> RGB
colRgb k = at' [(214, 52, 44), (52, 164, 80), (236, 196, 36), (40, 92, 214), (140, 70, 184)] k ink

tableRgb :: RGB                               -- 机の色
tableRgb = (226, 210, 180)

-- 画像に描く物：Item { 種類 0 ブロック / 1 箱 / 2 手先, 色, x, y }
data Item = Item { itKind, itCol :: !Int, itX, itY :: !Double }

-- ---- 16 × 16 の机の画像を作る。物 = Item { 種類 0 ブロック（3 × 3 の四角）/ 1 箱（5 × 5 の枠）/ 2 手先, 色, x, y }。x, y は 0〜1（y は奥が 1）
imgN :: Int
imgN = 16

pxOf, pyOf :: Double -> Int
pxOf x = max 0 (min (imgN - 1) (jsRound (x * i2d (imgN - 1))))
pyOf y = if isNaN y then 0 else max 0 (min (imgN - 1) (jsRound ((1 - y) * i2d (imgN - 1))))

rgbD :: RGB -> (Double, Double, Double)
rgbD (r, g, b) = (realToFrac r, realToFrac g, realToFrac b)

-- 画像：長さ 16 × 16 × 3、値は 0〜1。番号 = (行 × 16 + 列) × 3 + 色
renderScene :: [Item] -> Vec
renderScene items = runST $ do
  img <- UM.new (imgN * imgN * 3)
  let (tr, tg, tb) = rgbD tableRgb
  forM_ [0 .. imgN * imgN - 1] $ \p -> do
    UM.write img (p * 3) (tr / 255); UM.write img (p * 3 + 1) (tg / 255); UM.write img (p * 3 + 2) (tb / 255)
  let put px py c = when (px >= 0 && py >= 0 && px < imgN && py < imgN) $ do
        let (r, g, b) = rgbD c
            o = (py * imgN + px) * 3
        UM.write img o (r / 255); UM.write img (o + 1) (g / 255); UM.write img (o + 2) (b / 255)
  forM_ [1, 0, 2] $ \kind -> forM_ [ it | it <- items, itKind it == kind ] $ \it -> do   -- 箱 → ブロック → 手先 の順に上書き
    let cx = pxOf (itX it)
        cy = pyOf (itY it)
    case kind of
      1 -> forM_ [-2 .. 2] $ \dx -> forM_ [-2 .. 2] $ \dy -> when (abs dx == 2 || abs dy == 2) (put (cx + dx) (cy + dy) (colRgb (itCol it)))
      0 -> forM_ [-1 .. 1] $ \dx -> forM_ [-1 .. 1] $ \dy -> put (cx + dx) (cy + dy) (colRgb (itCol it))
      _ -> mapM_ (\(dx, dy) -> put (cx + dx) (cy + dy) ink) [(-1, -1), (1, -1), (-1, 1), (1, 1)]
  U.freeze img

-- 画像（0〜1、n × n）を左上 (x, y)、1 辺 w ピクセルで描く（1 画素 = 1 つの四角）
drawPixN :: Int -> Vec -> Float -> Float -> Float -> Picture
drawPixN n img x y w =
  let c = w / i2f n
      px p = let v k = f2 (clampv (vecAt img (p * 3 + k)) 0 1) * 255 in (v 0, v 1, v 2)
  in Pictures ([ Color (col (px (r * n + q))) (rectTL (x + i2f q * c) (y + i2f r * c) (c + 0.6) (c + 0.6)) | r <- [0 .. n - 1], q <- [0 .. n - 1] ]
               ++ [Color (col linec) (frameTL 1 x y w w)])

drawPix :: Vec -> Float -> Float -> Float -> Picture
drawPix = drawPixN imgN

-- 画像を ps × ps のパッチに切る。パッチ k = (行 r, 列 c) の中身を 1 列に並べたベクトル（長さ ps·ps·3）
cutPatches :: Vec -> Int -> [Vec]
cutPatches img ps =
  let n = imgN `div` ps
  in [ U.fromList [ vecAt img (((r * ps + y) * imgN + c * ps + x) * 3 + ch) | y <- [0 .. ps - 1], x <- [0 .. ps - 1], ch <- [0 .. 2] ]
     | r <- [0 .. n - 1], c <- [0 .. n - 1] ]

-- サイン・コサインの位置の情報（Transformer と同じ形の式）。長さ d
posEnc :: Int -> Int -> Vec
posEnc pos d = U.generate d (\i -> let i0 = i - i `mod` 2
                                       f = 100 ** (negate (i2d i0) / i2d d)
                                   in if even i then sin (i2d pos * f) else cos (i2d pos * f))

-- ---- 2D の「つかんで運ぶ」シミュレータ。机は 0〜1 の正方形（y は奥が 1）。ロボットの手先（ex, ey）が動き、ブロックをつかんで箱へ
-- ブロック Block { 色（0 赤・1 緑・2 黄）, x, y, 入った箱の番号（なければ −1）}、箱 BoxT { 色（3 青・4 紫）, x, y }
data Block = Block { bCol :: !Int, bX, bY :: !Double, bIn :: !Int }

data BoxT = BoxT { xCol :: !Int, xX, xY :: !Double }

data SimW = SimW { swBlocks :: [Block], swBoxes :: [BoxT], swEx, swEy :: !Double, swHeld :: !Int, swT :: !Int }

type Act = (Double, Double, Double)           -- 行動 [vx, vy, g]

vmax, grabR, boxR :: Double
vmax = 0.035                                  -- ★ 1 歩で動ける距離
grabR = 0.07                                  -- ★ つかめる距離
boxR = 0.1                                    -- ★ 箱に入ったとみなす距離

worldNew :: [(Int, Double, Double)] -> [(Int, Double, Double)] -> SimW
worldNew bls bxs = SimW [ Block c x y (-1) | (c, x, y) <- bls ] [ BoxT c x y | (c, x, y) <- bxs ] 0.5 0.08 (-1) 0

-- ランダムな場面（ブロック nb 個、箱 nx 個。箱は左右に 1 つずつ、重ならないように置く）
worldRand :: Int -> Int -> R SimW
worldRand nb nx = do
  u <- rnd
  let side = if u < 0.5 then 0 else 1 :: Int
      free pts x y r = all (\(px, py, pr) -> hypot (px - x) (py - y) > r + pr) pts
      place pts tries mk r lim = do
        (x, y) <- mk
        let t' = tries + 1
        if not (free pts x y r) && t' < lim then place pts t' mk r lim else pure (x, y, t')
      boxLoop (pts, bxs, tries) i = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure ((if i `mod` 2 == side then 0.1 else 0.62) + a * 0.28, 0.55 + b * 0.35) }) 0.1 500
        pure (pts ++ [(x, y, 0.1)], bxs ++ [(3 + i `mod` 2, x, y)], t')
  (pts1, bxs, tries1) <- foldlR boxLoop ([], [], 0 :: Int) [0 .. nx - 1]
  cols <- fmap (take nb) (shuffleArr [0, 1, 2])
  let blockLoop (pts, bls, tries) c = do
        (x, y, t') <- place pts tries (do { a <- rnd; b <- rnd; pure (0.08 + a * 0.84, 0.12 + b * 0.4) }) 0.06 900
        pure (pts ++ [(x, y, 0.06)], bls ++ [(c, x, y)], t')
  (_, bls, _) <- foldlR blockLoop (pts1, [], tries1) cols
  pure (worldNew (sortBy (\(a, _, _) (b, _, _) -> compare a b) bls) bxs)

blockOf :: SimW -> Int -> Int                 -- 色 c のブロックの番号（なければ −1）
blockOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBlocks w), bCol b == c ]

boxOf :: SimW -> Int -> Int
boxOf w c = headOr (-1) [ i | (i, b) <- zip [0 ..] (swBoxes w), xCol b == c ]

blockAt :: SimW -> Int -> Block
blockAt w i = at' (swBlocks w) i (Block 0 0 0 (-1))

boxAt :: SimW -> Int -> BoxT
boxAt w i = at' (swBoxes w) i (BoxT 3 0 0)

-- 行動 a = [vx, vy, g]：手先を動かす（速さに上限）、g > 0.5 なら閉じる（つかむ）、≤ 0.5 なら開く（はなす）
worldStep :: SimW -> Act -> SimW
worldStep w (a0, a1, a2) =
  let vx0 = clampv a0 (-1) 1 * vmax
      vy0 = clampv a1 (-1) 1 * vmax
      l = hypot vx0 vy0
      (vx, vy) = if l > vmax then (vx0 * (vmax / l), vy0 * (vmax / l)) else (vx0, vy0)
      ex = clampv (swEx w + vx) 0 1
      ey = clampv (swEy w + vy) 0 1
      bl0 = if swHeld w >= 0 then modifyAt (swHeld w) (\b -> b { bX = ex, bY = ey }) (swBlocks w) else swBlocks w
      w1 = w { swEx = ex, swEy = ey, swT = swT w + 1, swBlocks = bl0 }
  in if a2 > 0.5 && swHeld w1 < 0
       then let (best, _) = foldl' (\(bi, bd) (i, b) -> let d = hypot (bX b - ex) (bY b - ey) in if bIn b < 0 && d < bd then (i, d) else (bi, bd)) (-1, grabR) (zip [0 ..] bl0)
            in if best >= 0 then w1 { swHeld = best, swBlocks = modifyAt best (\b -> b { bX = ex, bY = ey }) bl0 } else w1
     else if a2 <= 0.5 && swHeld w1 >= 0
       then let b = blockAt w1 (swHeld w1)
                k = foldl' (\kk (i, x) -> if hypot (xX x - bX b) (xY x - bY b) < boxR then i else kk) (bIn b) (zip [0 ..] (swBoxes w1))
            in w1 { swHeld = -1, swBlocks = modifyAt (swHeld w1) (\bb -> bb { bIn = k }) bl0 }
     else w1

-- 目標の点へ向かう速度（−1〜1 に正規化）
moveToward :: SimW -> Double -> Double -> (Double, Double)
moveToward w tx ty =
  let dx = tx - swEx w
      dy = ty - swEy w
      l = hypot dx dy / vmax
  in if l > 1 then (dx / vmax / l, dy / vmax / l) else (dx / vmax, dy / vmax)

-- お手本（スクリプトの専門家）：ブロック bi を箱 xi へ。戻り値 [vx, vy, g]
expertAct :: SimW -> Int -> Int -> Act
expertAct w bi xi
  | bIn b == xi = (0, 0, 0)
  | swHeld w >= 0 && swHeld w /= bi = (0, 0, 0)            -- ちがう物を持っていたら、はなす
  | swHeld w /= bi = let (v0, v1) = moveToward w (bX b) (bY b) in (v0, v1, if hypot (bX b - swEx w) (bY b - swEy w) < 0.05 then 1 else 0)
  | otherwise = let (v0, v1) = moveToward w (xX x) (xY x) in (v0, v1, if hypot (xX x - swEx w) (xY x - swEy w) < 0.05 then 0 else 1)
  where
    b = blockAt w bi
    x = boxAt w xi

-- 画像を作るための物の一覧（image の Item）
sceneItems :: SimW -> [Item]
sceneItems w = [ Item 1 (xCol b) (xX b) (xY b) | b <- swBoxes w ] ++ [ Item 0 (bCol b) (bX b) (bY b) | b <- swBlocks w ] ++ [Item 2 0 (swEx w) (swEy w)]

-- ---- 注意（アテンション）の道具。行列は Double の並びに行ごとに並べる（n 行 × d 列なら [i * d + j]）
negInf :: Double
negInf = -1 / 0

-- ソフトマックス：exp(v − 最大) / 合計（いちばん大きい値を引いておくとあふれない）。−∞ は重み 0
softmaxOf :: Vec -> Vec
softmaxOf v =
  let m = U.foldl' (\a x -> if x > a then x else a) negInf v
      e = U.map (\x -> if x == negInf then 0 else exp (x - m)) v
      s = U.foldl' (+) 0 e
      s' = if s == 0 || isNaN s then 1 else s
  in U.map (/ s') e

-- (n × k) · (k × m)
matMul :: Vec -> Vec -> Int -> Int -> Int -> Vec
matMul a b n k m = U.generate (n * m) (\ij ->
  let (i, j) = ij `divMod` m
  in foldl' (\c t -> let av = U.unsafeIndex a (i * k + t) in if av == 0 then c else c + av * vecAt b (t * m + j)) 0 [0 .. k - 1])

-- 1 つの頭の注意の途中の値（逆伝播で使う）
data Attn = Attn { atX, atQ, atK, atV, atY :: !Vec, atA :: [Vec], atRows :: [Int], atN, atD :: !Int, atWq, atWk, atWv :: !Vec }

-- Q = XWq, K = XWk, V = XWv, A = softmax(QKᵀ/√d)（causal なら未来に −∞）, Y = X + AV。rows = 計算する行（クエリ）、Nothing なら全部
attnFwd :: Vec -> Int -> Int -> Vec -> Vec -> Vec -> Bool -> Maybe [Int] -> Attn
attnFwd x n d wq wk wv causal mrows =
  let rows = maybe [0 .. n - 1] id mrows
      q = matMul x wq n d d
      k = matMul x wk n d d
      v = matMul x wv n d d
      sc = 1 / sqrt (i2d d)
      aOf i = softmaxOf (U.generate n (\j -> if causal && j > i then negInf
                                            else foldl' (\z t -> z + U.unsafeIndex q (i * d + t) * U.unsafeIndex k (j * d + t)) 0 [0 .. d - 1] * sc))
      as = map aOf rows
      y = U.concat [ U.generate d (\t -> foldl' (\z j -> z + U.unsafeIndex a j * U.unsafeIndex v (j * d + t)) (U.unsafeIndex x (i * d + t)) [0 .. n - 1]) | (i, a) <- zip rows as ]
  in Attn x q k v y as rows n d wq wk wv

-- 逆伝播：dY（rows × d）から、重みの勾配 (gWq, gWk, gWv) に足し込み、(dX（n × d）, 新しい勾配) を返す
attnBwd :: Attn -> Vec -> (Vec, Vec, Vec) -> (Vec, (Vec, Vec, Vec))
attnBwd c dy (gq0, gk0, gv0) = runST $ do
  let n = atN c; d = atD c
      x = atX c; q = atQ c; k = atK c; v = atV c
      sc = 1 / sqrt (i2d d)
      ix vec i = U.unsafeIndex vec i
  dQ <- UM.replicate (n * d) 0
  dK <- UM.replicate (n * d) 0
  dV <- UM.replicate (n * d) 0
  dX <- UM.replicate (n * d) 0
  forM_ (zip3 [0 ..] (atRows c) (atA c)) $ \(r, i, a) -> do
    dA <- UM.replicate n 0
    forM_ [0 .. d - 1] $ \t -> UM.unsafeModify dX (+ vecAt dy (r * d + t)) (i * d + t)     -- 足し算の近道（残差）
    dotR <- newSTRef' 0
    forM_ [0 .. n - 1] $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        let z = foldl' (\zz t -> zz + vecAt dy (r * d + t) * ix v (j * d + t)) 0 [0 .. d - 1]
        forM_ [0 .. d - 1] $ \t -> UM.unsafeModify dV (+ aj * vecAt dy (r * d + t)) (j * d + t)
        UM.unsafeWrite dA j z
        UM.unsafeModify dotR (+ aj * z) 0
    dot <- UM.unsafeRead dotR 0
    forM_ [0 .. n - 1] $ \j -> do
      let aj = ix a j
      when (aj /= 0) $ do
        daj <- UM.unsafeRead dA j
        let ds = aj * (daj - dot) * sc                                                 -- ソフトマックスの微分
        forM_ [0 .. d - 1] $ \t -> do
          UM.unsafeModify dQ (+ ds * ix k (j * d + t)) (i * d + t)
          UM.unsafeModify dK (+ ds * ix q (i * d + t)) (j * d + t)
  gq <- U.thaw gq0
  gk <- U.thaw gk0
  gv <- U.thaw gv0
  forM_ [(dQ, atWq c, gq), (dK, atWk c, gk), (dV, atWv c, gv)] $ \(dM, w, gW) ->
    forM_ [0 .. n - 1] $ \i -> forM_ [0 .. d - 1] $ \t -> do
      g <- UM.unsafeRead dM (i * d + t)
      when (g /= 0) $ forM_ [0 .. d - 1] $ \s -> do
        UM.unsafeModify gW (+ ix x (i * d + s) * g) (s * d + t)
        UM.unsafeModify dX (+ ix w (s * d + t) * g) (i * d + s)
  dx' <- U.freeze dX
  gq' <- U.freeze gq
  gk' <- U.freeze gk
  gv' <- U.freeze gv
  pure (dx', (gq', gk', gv'))
  where newSTRef' z = UM.replicate 1 (z :: Double)

-- レイヤー正規化：平均 0・分散 1 にそろえる（学習する倍率とずらしは省略）
layerNormOf :: Vec -> Vec
layerNormOf v =
  let m = meanOf (U.toList v)
      s = sqrt (U.foldl' (\a x -> a + (x - m) * (x - m)) 0 v / i2d (U.length v) + 1e-5)
  in U.map (\x -> (x - m) / s) v

-- 行列の i 行目（d 列）
rowOf :: Vec -> Int -> Int -> Vec
rowOf m d i = U.generate d (\t -> vecAt m (i * d + t))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 白い枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col whiteC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveXs g arr (col c) sw i2d

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（色 c、太さ sw、矢じりの大きさ hs）
arrowLine :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine c sw (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color (col c) (Pictures
       [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- Math.log10（10 のべきはぴったり）
log10J :: Double -> Double
log10J v = let r = log v / log 10
               k = i2d (jsRound r)
           in if isFin r && 10 ** k == v then k else r

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lbl =
  let pos = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null pos then (0.01, 1) else (minimum pos, maximum pos)
      l0 = i2d (floorI (log10J lo))
      l1 = max (l0 + 1) (i2d (ceiling' (log10J hi)))
      ceiling' v = negate (floorI (negate v))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = l0, gy1 = l1 }
  in Pictures
       [ plotAxes gg "training steps" lbl [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show (e :: Int)) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [round l0 .. round l1] ]
       , drawCurve gg (map (\v -> log10J (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"; '⇔' -> "<->"; '▶' -> ">"; '「' -> "\""; '」' -> "\""; '（' -> "("; '）' -> ")"; '：' -> ":"; '、' -> ","; '。' -> "."; '　' -> "  "; '⊙' -> "*"; '↑' -> "Up"; '↓' -> "Down"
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

-- 幅 w で折り返す note（行の間は大きさ × 1.3）
noteWrap :: String -> Float -> Float -> Float -> RGB -> Float -> Picture
noteWrap s x y w c sz = Pictures [ note ln x (y + i2f i * max 14 sz * 1.3) c sz | (i, ln) <- zip [0 :: Int ..] (wrapText w (max 14 sz) s) ]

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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mgreen else col mred)
