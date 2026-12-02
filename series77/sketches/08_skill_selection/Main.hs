-- ============================================
-- 77-08 どの技を使うか ─ ロボットは「つかむ」「箱に置く」「手前へ押す」などの技（スキル）を持っている。指示に対して、技ごとに
-- 「言葉として合っているか」（言葉の点数：指示とこれまでにした技の列だけを見る）× 「今の状態でできるか」（できる度合い：机の上だけを見る）
-- を掛けた点数で、次の技を選ぶ。できない技（できる度合い 0）は、言葉の点数がどれだけ高くても選ばれない（SayCan の考え方のおもちゃ版）
-- 操作：1〜4 指示を変える / スペース 次の技を 1 つ / A 自動で続ける ⇔ 止める / R 別の場面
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
import Data.List (intercalate)
reach :: Double
reach = 0.85                                  -- ★ 腕の根元から手が届く距離（これより遠いブロックはつかめない）

animFr :: Int
animFr = 40                                   -- ★ 1 つの技を動かすコマ数

instrs8 :: [String]
instrs8 = ["机を片づけて", "赤いブロックを青い箱に入れて", "黄色いブロックを紫の箱に入れて", "緑のブロックを押して"]   -- ★ 指示

instrs8En :: [String]                         -- 画面に出す意味（指示そのものは単語ごとの英語 glossText）
instrs8En = ["clear up the table", "put the red block in the blue box", "put the yellow block in the purple box", "push the green block"]

base8 :: (Double, Double)
base8 = (0.5, -0.12)

-- 技：kind 0 つかむ・1 箱に置く・2 手前へ押す・3 終わり。arg = ブロックの色 0〜2 / 箱の色 3〜4
data Skill = Skill { skKind, skArg :: !Int } deriving Eq

-- 技を選んだ結果：言葉の点数、できる度合い、掛けた点数、いちばん大きい技
data Choice = Choice { chRel :: Vec, chAff :: [Double], chTot :: [Double], chBest :: !Int }

-- 動かしている技：技、何コマめ、始めと終わりの手先、終わったあとの机
data Anim8 = Anim8 { a8S :: Skill, a8F :: !Int, a8X0, a8Y0, a8X1, a8Y1 :: !Double, a8After :: SimW }

data World = World
  { wW     :: SimW
  , wStart :: SimW
  , wInstr :: !Int
  , wHist  :: [Skill]
  , wAuto  :: !Bool
  , wAnim  :: Maybe Anim8
  , wSc    :: Choice
  , wWait  :: !Int
  , wSeed  :: !Int
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "77-08 Skill selection" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = let s = scene8 80 in newScene8 (World s s 0 [] True Nothing (chooseSkill s "" []) 0 80 []) 80

skillList :: [Skill]
skillList = [ Skill 0 c | c <- [0 .. 2] ] ++ [ Skill 1 c | c <- [3, 4] ] ++ [ Skill 2 c | c <- [0 .. 2] ] ++ [Skill 3 (-1)]

skillName :: Skill -> String                  -- 画面用の技の名前
skillName s = case skKind s of
  0 -> "grab " ++ at' colEn (skArg s) "?" ++ " block"
  1 -> "put in " ++ at' colEn (skArg s) "?" ++ " box"
  2 -> "push " ++ at' colEn (skArg s) "?" ++ " block near"
  _ -> "done"

-- 箱は手の届く所に左右 1 つずつ、ブロックは 2 つが手前、1 つが奥（届かない）
scene8 :: Int -> SimW
scene8 sd = withSeed sd $ do
  far <- rndInt 3
  side <- rndInt 2
  let boxes = [(3, if side == 1 then 0.72 else 0.28, 0.5), (4, if side == 1 then 0.28 else 0.72, 0.5)]
  xs <- shuffleArr [0.15, 0.5, 0.85]
  blocks <- mapM (\c -> do
                     x <- rndRange (-0.06) 0.06
                     y <- if c == far then rndRange 0.86 0.93 else rndRange 0.12 0.3
                     pure (c, at' xs c 0 + x, y)) [0 .. 2]
  pure (worldNew blocks boxes)

reachable :: Block -> Bool
reachable b = hypot (bX b - fst base8) (bY b - snd base8) <= reach

-- 言葉の点数（おもちゃの「言語モデル」）：指示の単語とこれまでの技の列だけから、各技の点数 → ソフトマックスで確率
langScores :: String -> [Skill] -> Vec
langScores instr hist =
  let ids = toIds instr
      has wd = wordId wd `elem` ids
      allW = has "片づけて" || has "全部"
      placed = length (filter ((== 1) . skKind) hist)
      grabbed = map skArg (filter ((== 0) . skKind) hist)
      wantCols = filter (\c -> has (at' colName c "")) [0 .. 2]
      goalDone | allW = placed >= 3
               | has "押して" = any (\h -> skKind h == 2 && skArg h `elem` wantCols) hist
               | otherwise = placed >= 1 && all (`elem` grabbed) wantCols
      b c v = if c then v else 0
      score s = case skKind s of
        0 -> b (has (at' colName (skArg s) "")) 2.5 + b allW 1.5 + b (has "入れて") 0.5 - b (skArg s `elem` grabbed) 1
        1 -> b (has (at' colName (skArg s) "")) 2.5 + b allW 1 + b (has "入れて") 0.5
        2 -> b (has (at' colName (skArg s) "")) 1.5 + b (has "押して") 2 + b allW 0.5
        _ -> if goalDone then 5 else -1
  in softmaxOf (U.fromList (map score skillList))

-- できる度合い（机の上の状態だけを見る）
affordance :: SimW -> Skill -> Double
affordance w s =
  let b = blockAt w (blockOf w (skArg s))
  in case skKind s of
       0 -> if swHeld w < 0 && bIn b < 0 && reachable b then 1 else 0
       1 -> if swHeld w >= 0 then 1 else 0
       2 -> if swHeld w < 0 && bIn b < 0 then 1 else 0
       _ -> 1

-- 点数 = 言葉の点数 × できる度合い → いちばん大きい技
chooseSkill :: SimW -> String -> [Skill] -> Choice
chooseSkill w instr hist =
  let rel = langScores instr hist
      aff = map (affordance w) skillList
      tot = zipWith (*) (U.toList rel) aff
  in Choice rel aff tot (argMax tot)

-- 技の結果（台本どおりに動かす）
execSkill :: SimW -> Skill -> SimW
execSkill w s = case skKind s of
  0 -> let i = blockOf w (skArg s); b = blockAt w i in w { swHeld = i, swEx = bX b, swEy = bY b }
  1 | swHeld w >= 0 ->
      let k = boxOf w (skArg s)
          x = boxAt w k
          h = swHeld w
          b = blockAt w h
          ex = xX x; ey = xY x
      in w { swEx = ex, swEy = ey, swHeld = -1, swBlocks = modifyAt h (\bb -> bb { bX = ex + 0.02 * i2d (blockOf w (bCol b) - 1), bY = ey, bIn = k }) (swBlocks w) }
  2 -> let i = blockOf w (skArg s)
           b = blockAt w i
           y = if reachable b then max 0.1 (bY b - 0.1) else 0.3
       in w { swBlocks = modifyAt i (\bb -> bb { bY = y }) (swBlocks w), swEx = bX b, swEy = y + 0.06 }
  _ -> w

newScene8 :: World -> Int -> World
newScene8 w sd = restart8 w { wSeed = sd, wStart = scene8 sd }

restart8 :: World -> World
restart8 w = w { wW = wStart w, wHist = [], wAnim = Nothing, wWait = 0, wSc = chooseSkill (wStart w) (curInstr w) [] }

curInstr :: World -> String
curInstr w = at' instrs8 (wInstr w) ""

isFinished :: [Skill] -> Bool
isFinished h = not (null h) && skKind (lastOr (Skill 0 0) h) == 3

-- 次の技を選んで動かし始める
stepSkill :: World -> World
stepSkill w
  | maybe False (const True) (wAnim w) || isFinished (wHist w) || length (wHist w) >= 12 = w
  | otherwise =
      let sc = chooseSkill (wW w) (curInstr w) (wHist w)
          s = at' skillList (chBest sc) (Skill 3 (-1))
          after = execSkill (wW w) s
      in w { wSc = sc, wAnim = Just (Anim8 s 0 (swEx (wW w)) (swEy (wW w)) (swEx after) (swEy after) after) }

step :: World -> World
step w0 =
  let w1 = case wAnim w0 of
        Just a ->
          let f = a8F a + 1
              t = min 1 (i2d f / i2d animFr)
              e = t * t * (3 - 2 * t)
              ex = a8X0 a + (a8X1 a - a8X0 a) * e
              ey = a8Y0 a + (a8Y1 a - a8Y0 a) * e
              sw = wW w0
              sw' = sw { swEx = ex, swEy = ey, swBlocks = if swHeld sw >= 0 then modifyAt (swHeld sw) (\b -> b { bX = ex, bY = ey }) (swBlocks sw) else swBlocks sw }
          in if t >= 1
               then let af = a8After a
                        sw2 = sw' { swBlocks = swBlocks af, swHeld = swHeld af, swEx = swEx af, swEy = swEy af }
                        h = wHist w0 ++ [a8S a]
                    in w0 { wW = sw2, wHist = h, wAnim = Nothing, wSc = chooseSkill sw2 (curInstr w0) h }
               else w0 { wW = sw', wAnim = Just a { a8F = f } }
        Nothing | wAuto w0 -> let wt = wWait w0 + 1 in if wt > 30 then stepSkill w0 { wWait = 0 } else w0 { wWait = wt }
        _ -> w0
  in if isFinished (wHist w1) && wAuto w1
       then let wt = wWait w1 + 1 in if wt > 150 then restart8 w1 else w1 { wWait = wt }
       else w1

draw :: Env -> World -> Picture
draw env w = view env (
  [ whiteboard env
  , hudTitle env "Which skill to use: \"fits the words\" x \"possible now\""
      "1-4 instruction   Space next skill   A auto <-> stop   R new scene   (a toy version of the SayCan idea)"
  , drawTable vw (wW w) False
  , Color (colA 160 mgreen) (thickPath 2 [ (cx + rr * cos a, cy + rr * sin a) | k <- [0 .. 40 :: Int], let a = pi + 0.35 + (pi - 0.7) * i2f k / 40 ])
  , noteWrap "Green arc = reach of the arm (far blocks can't be grabbed -> push them near first)" 30 722 480 mgreen 14
  , note ("Instruction (1-4): \"" ++ glossText (curInstr w) ++ "\"") 30 106 ink 17
  , note ("(= " ++ at' instrs8En (wInstr w) "" ++ ")   " ++ if fin then "Done (skills used: " ++ show (length (wHist w) - 1) ++ ")" else if length (wHist w) >= 12 then "Stopped at 12" else if wAuto w then "Auto (A to stop)" else "Space: next skill") 30 134 (if fin then mgreen else dimc) 14
  -- ---- 点数の表
  , note "skill" tx (ty + 14) dimc 14, note "language (prob.)" (tx + 230) (ty + 14) mred 14
  , note "possible?" (tx + 410) (ty + 14) mgreen 14, note "product" (tx + 530) (ty + 14) mblue 14 ]
  ++ concat [ [ if best then Color (col (222, 234, 252)) (rectTL (tx - 8) (y - 4) 700 (rowH - 4)) else Blank
              , note (skillName s) tx (y + 20) (if best then mblue else ink) 14
              , Color (colA 200 mred) (rectTL (tx + 230) (y + 6) (160 * f2 r) 18)
              , note (fmtN r 2) (tx + 232 + 160 * f2 r) (y + 20) dimc 14
              , Color (col (if a /= 0 then mgreen else linec)) (rectTL (tx + 410) (y + 6) 18 18)
              , note (if a /= 0 then "yes" else "no") (tx + 434) (y + 20) (if a /= 0 then mgreen else dimc) 14
              , Color (colA 200 mblue) (rectTL (tx + 530) (y + 6) (120 * f2 (t / mx)) 18)
              , note (fmtN t 3) (tx + 535 + 120 * f2 (t / mx)) (y + 20) dimc 14 ]
            | (i, s, r, a, t) <- zip5' [0 ..] skillList (U.toList (chRel sc)) (chAff sc) (chTot sc)
            , let y = ty + 30 + i2f i * rowH, let best = i == chBest sc ]
  ++ [ noteWrap ("So far: " ++ (if null (wHist w) then "(nothing yet)" else intercalate " -> " (map skillName (wHist w)))) tx (ty + 30 + 10 * rowH + 24) 700 ink 14
     , note "Language score: looks only at the instruction and past skills (not the table)." tx 650 dimc 14
     , note "A toy that scores by matching words, in place of a language model." tx 670 dimc 14
     , note "Possible?: looks only at the table: hand free, object on the table, within reach." tx 690 dimc 14
     , drawSelfTest env (wTest w) ])
  where
    vw = VW 30 150 480
    fin = isFinished (wHist w)
    sc = wSc w
    tx = 560
    ty = 124
    rowH = 40
    mx = maxN (maxL (chTot sc)) 1e-9
    cx = tX vw (fst base8)
    cy = tY vw (snd base8)
    rr = f2 reach * vwS vw

zip5' :: [a] -> [b] -> [c] -> [d] -> [e] -> [(a, b, c, d, e)]
zip5' (a : as) (b : bs) (c : cs) (d : ds) (e : es) = (a, b, c, d, e) : zip5' as bs cs ds es
zip5' _ _ _ _ _ = []

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '4' -> pure (restart8 w { wInstr = fromEnum c - fromEnum '1' })
    | c == 'a' || c == 'A' -> pure w { wAuto = not (wAuto w) }
    | c == 'r' || c == 'R' -> pure (newScene8 w (wSeed w + 1))
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (stepSkill w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 指示 2 で、奥にあるのが赤のとき、最初に選ばれる技は？ 言葉の点数がいちばん高いのはどれ？
-- 2. reach を 1.2 にすると（全部届く）、技の列はどう変わる？
-- 3. langScores の「つかむ」の点数の 2.5 を 0 にすると、「片づけて」はどう進む？
-- 4. 「できるか」を 0 / 1 ではなく、距離で 0〜1 に変わるようにしてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let probs = and [ near (U.sum (langScores ins h)) 1 1e-12 | ins <- instrs8, h <- [[], [Skill 0 0], [Skill 0 0, Skill 1 3]] ]
      runPlan w0 ins = go w0 [] True (0 :: Int)
        where go w h nv k
                | k >= 12 = (w, h, nv)
                | otherwise = let c = chooseSkill w ins h
                                  s = at' skillList (chBest c) (Skill 3 (-1))
                                  nv' = nv && at' (chAff c) (chBest c) 0 /= 0
                                  h' = h ++ [s]
                              in if skKind s == 3 then (w, h', nv') else go (execSkill w s) h' nv' (k + 1)
      runs = [ runPlan (scene8 sd) ins | sd <- [1 .. 25], ins <- instrs8 ]
      never = and [ nv | (_, _, nv) <- runs ]
      allDone = and [ isFinished h | (_, h, _) <- runs ]
      (wEnd, _, _) = runPlan (scene8 80) (at' instrs8 0 "")
      w2 = scene8 80
      far = [ b | b <- swBlocks w2, not (reachable b) ]
      s0 = Skill 0 (case far of { (b : _) -> bCol b; [] -> 0 })
      a0 = affordance w2 s0
      w2' = execSkill w2 (Skill 2 (skArg s0))
  in [ ("言葉の点数（確率）は、どの指示・どの技の列でも合計 1", probs)
     , ("25 場面 × 4 指示で、できる度合い 0 の技は一度も選ばれない", never)
     , ("25 場面 × 4 指示が、どれも 12 個以内の技で「終わり」になる", allDone)
     , ("決まった場面で「机を片づけて」：終わったとき 3 つのブロックが全部箱の中", all (\b -> bIn b >= 0) (swBlocks wEnd))
     , ("奥のブロック：つかむのはできない（0）→ 手前へ押すと、できる（1）", not (null far) && a0 == 0 && affordance w2' s0 == 1) ]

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

-- ---- 机と腕を描く。VW { 机の左上 x y, 1 辺の画素数 s }
data VW = VW { vwX, vwY, vwS :: !Float }

tX, tY :: VW -> Double -> Float
tX vw x = vwX vw + f2 x * vwS vw
tY vw y = vwY vw + (1 - f2 y) * vwS vw

-- 机・箱・腕・ブロック・手先のつめ（noArm = True なら腕とつめを描かない）
drawTable :: VW -> SimW -> Bool -> Picture
drawTable vw w noArm = Pictures (
  [ Color (col tableRgb) (rectTL (vwX vw) (vwY vw) s s) ]
  ++ [ Color (col (colRgb (xCol x))) (frameTL (s * 0.018) (tX vw (xX x) - s * 0.07) (tY vw (xY x) - s * 0.07) (s * 0.14) (s * 0.14)) | x <- swBoxes w ]
  ++ [ drawArm vw (swEx w) (swEy w) | not noArm ]
  ++ [ Color (col (colRgb (bCol b))) (rectTL (tX vw (bX b) - r) (tY vw (bY b) - r) (2 * r) (2 * r)) | b <- swBlocks w ]
  ++ (if noArm then [] else
      let g = s * (if swHeld w >= 0 then 0.045 else 0.06)
          ex = tX vw (swEx w)
          ey = tY vw (swEy w)
      in [ Color (col ink) (Pictures [lineW 2 (ex - g, ey - 6) (ex - g, ey + 6), lineW 2 (ex + g, ey - 6) (ex + g, ey + 6)]) ]))
  where
    s = vwS vw
    r = s * 0.035

-- 机の手前のまん中に根元がある 2 関節の腕（絵のための逆運動学。肘は外側に曲げる）
drawArm :: VW -> Double -> Double -> Picture
drawArm vw ex ey =
  let bx = 0.5; by = -0.12; l1 = 0.68; l2 = 0.62
      dx = ex - bx
      dy = ey - by
      d = clampv (hypot dx dy) 0.08 (l1 + l2 - 1e-6)
      c = clampv ((d * d - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if ex < bx then 1 else -1) * acos c
      q1 = atan2 dy dx - atan2 (l2 * sin q2) (l1 + l2 * cos q2)
      mx = bx + l1 * cos q1
      my = by + l1 * sin q1
      s = vwS vw
  in Pictures
       [ Color (colA 200 (120, 126, 138)) (Pictures [ lineW (s * 0.04) (tX vw bx, tY vw by) (tX vw mx, tY vw my), lineW (s * 0.03) (tX vw mx, tY vw my) (tX vw ex, tY vw ey) ])
       , Color (col ink) (Pictures [ circleAt (tX vw bx) (tY vw by) (s * 0.07), circleAt (tX vw mx) (tY vw my) (s * 0.035) ]) ]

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
