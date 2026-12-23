-- ============================================
-- 01 刺激伝導系 ─ 心臓の拍は、右心房の「洞結節」から始まる。興奮は 心房 → 房室結節 → ヒス束 → 脚・プルキンエ線維 → 心室 の順に伝わる。
-- それぞれの部分を「長さ [mm] ÷ 伝わる速さ [m/s] = かかる時間 [ms]」の模型にして、時間の図（距離と時間のグラフ、ラダー図、心電図）にする。
-- 房室結節はわずか数 mm なのに、いちばん時間がかかる（心房が血液を送り終わるのを待つ）。心電図の PR 間隔 = 心室が興奮を始めるまでの時間の合計。
-- 長さと速さは教科書に書かれる目安の値。「伝わらない拍」は模型で、心電図もここで合成したもの（本物の記録ではない）
-- 操作：↑↓ 房室結節の速さ　← → 心拍数　B 伝わり方の模型を切りかえ（全部伝わる／だんだん遅れて抜ける／1 回おき）　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Char (toLower)
import Data.List (foldl')
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Part = Part { pName :: String, pLen, pSpd :: !Double, pCol :: !RGB }

-- 伝わる道の 5 つの部分。av = 房室結節の速さ [m/s]
parts :: Double -> [Part]                     -- ★ 長さ [mm] と速さ [m/s]（目安の値）
parts av =
  [ Part "atria" 40 0.8 ambc
  , Part "AV node" 4 av redc
  , Part "His bundle" 15 1.5 vioc
  , Part "Purkinje" 70 3.5 cyanc
  , Part "ventricles" 40 0.5 grnc ]

av0, slow, wenckStep :: Double
av0 = 0.05                                    -- ★ はじめの房室結節の速さ [m/s]
slow = 0.3                                    -- ★ 時間の進む速さ（1 = 本物と同じ）
wenckStep = 60                                -- ★「だんだん遅れる」模型で、1 拍ごとにのびる遅れ [ms]

data World = World
  { wAv     :: !Double
  , wHr     :: !Int                           -- 心拍数 [/分]
  , wMode   :: !Int                           -- 0 全部伝わる、1 だんだん遅れて抜ける、2 1 回おき
  , wNow    :: !Double
  , wPaused :: !Bool
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = World av0 66 0 0.5 False selfTest

main :: IO ()
main = runSketch (sketch "97-01 Conduction system" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (if wPaused w then w else w { wNow = wNow w + slow * msOf dt / 1000 })
  , skDraw  = draw
  , skEvent = event }

-- ---- 模型
partMs :: Part -> Double                      -- mm ÷ (m/s) = ms
partMs p = pLen p / pSpd p

delays :: Double -> Double -> [Double]        -- 5 つの部分にかかる時間 [ms]。extra = 房室結節でよぶんにかかる時間
delays av extra = [ partMs p + (if i == (1 :: Int) then extra else 0) | (i, p) <- zip [0 ..] (parts av) ]

prInterval :: Double -> Double -> Double      -- 心室が興奮を始めるまで [ms]
prInterval av extra = foldl' (+) extra (map partMs (take 4 (parts av)))

beatPlan :: Int -> Int -> (Double, Bool)      -- 模型 m の k 拍目：房室結節でよぶんにかかる時間 [ms] と、心室へ伝わるかどうか
beatPlan m k = case m of
  1 -> let j = k `mod` 4 in (i2d j * wenckStep, j < 3)
  2 -> (0, even k)
  _ -> (0, True)

-- 洞結節が興奮してから t [ms] 後、興奮はどこにいるか → (部分の番号, その中での進み 0〜1)
reachAt :: [Double] -> Double -> (Int, Double)
reachAt = go 0
  where go !i (d : ds) t = if t < d then (i, max 0 (t / d)) else go (i + 1) ds (t - d)
        go i [] _ = (i, 0)

qOnset :: Double                              -- QRS の始まり（R の頂点から）[s]
qOnset = headOr 0 [ wC v - wH v | v <- ecgWaves, wName v == 'Q' ]

-- その拍の心電図の山：P の始まりを「QRS の始まり − PR」に置く。伝わらない拍は P だけ
beatWaves :: Double -> Bool -> [Wv]
beatWaves pr pass = filter (\v -> pass || wName v == 'P') (wavesWith [('P', \v -> v { wC = qOnset - pr / 1000 + wH v })])

ecgAt :: World -> Double -> Double            -- 時刻 t [s] の II 誘導（洞結節は k·rr に興奮する）
ecgAt w t = sumOf [ ecgBeat (beatWaves pr pass) (t - (i2d k * rr + pr / 1000 - qOnset))
                  | k <- [k0 - 2 .. k0 + 1], let { (ex, pass) = beatPlan (wMode w) k; pr = prInterval (wAv w) ex } ]
  where rr = 60 / i2d (wHr w)
        k0 = floorI (t / rr)

measurePr :: [Wv] -> Maybe Int                -- 合成した 1 拍から PR を測る（1000 Hz。P の始まり → QRS の始まり）[ms]
measurePr wv = case reverse ons of { (a : b : _) -> Just (b - a); _ -> Nothing }
  where
    (ons, _, _) = foldl' one ([], False, 99 :: Int) [-600 .. 400]
    one (on, prev, quiet) i =
      let act = abs (ecgBeat wv (i2d i / 1000)) > 2e-6
      in (if act && not prev && quiet > 3 then (i - 1) : on else on, act, if act then 0 else quiet + 1)

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Conduction system: the path of excitation through the heart, and its timing"
  "up/down speed of the AV node   <- -> heart rate   B conduction model   space pause/run   S save (SVG)"
  [ drawHeart w t plan
  , drawDistance w t plan
  , drawLadder w rr
  , note ("conduction: " ++ at' ["every beat passes", "longer and longer delay, 1 of 4 drops (model)", "only every 2nd beat passes (model)"] (wMode w) "") 60 668 (if wMode w > 0 then redc else ink) 15
  , note ("heart rate " ++ show (wHr w) ++ " /min (sinus node fires every " ++ fmtN (rr * 1000) 0 ++ " ms)     AV node speed " ++ fmtN (wAv w) 3 ++ " m/s") 60 692 ink 14
  , note ("PR interval of this beat = " ++ drop 3 (concat [ " + " ++ fmtN d 0 | d <- take 4 (delays (wAv w) ex) ]) ++ " = " ++ fmtN (prInterval (wAv w) ex) 0 ++ " ms"
          ++ (if pass then "" else "   -> stops at the AV node (model)")) 60 717 (if pass then cyanc else redc) 15
  , note "PR interval often given in textbooks: 120-200 ms" 60 741 dimc 14 ]
  where
    rr = 60 / i2d (wHr w)
    k = floorI (wNow w / rr)
    plan@(ex, pass) = beatPlan (wMode w) k
    t = (wNow w - i2d k * rr) * 1000

-- ---- 左：心臓の模式図（正面から見た形。左が右心房・右心室）
drawHeart :: World -> Double -> (Double, Bool) -> Picture
drawHeart w t (ex, pass) = Pictures
  [ Pictures [ Pictures [Color (col panelc) (Polygon e), Color (col linec) (thickPath 2 (e ++ take 1 e))] | e <- atria 0 ]
  , if aFade <= 0 then Blank else Color (colA (120 * aFade) ambc) (Pictures [ Polygon p | e <- atria 1, let p = clipConvex e spread, not (null (drop 2 p)) ])
  , Color (col panelc) (Polygon ventricle)
  , Color (col linec) (thickPath 2 (ventricle ++ take 1 ventricle))
  , if vAmt <= 0 || vFade <= 0 then Blank else Color (colA (110 * vFade) grnc) (Polygon (clipHalf (0, 1) (630 - 300 * f2 vAmt) ventricle))
  -- 伝導路：ヒス束 → 左右の脚 → プルキンエ線維
  , pathPart (part 2) vioc [(300, 322), (300, 378)]
  , pathPart (part 3) cyanc [(300, 378), (276, 560), (165, 425)]
  , pathPart (part 3) cyanc [(300, 378), (324, 560), (440, 425)]
  -- 洞結節と房室結節
  , discAt (if t < 60 then ambc else dimc) 175 195 (if t < 60 then 22 else 16)
  , discAt (if avOn then redc else dimc) 300 322 (if avOn then 24 else 16)
  , if blocked && avOn then seg redc 3 (286, 344) (314, 344) else Blank
  , note "sinus node" 82 164 ambc 14
  , noteC "right atrium" 215 290 dimc 14
  , noteC "left atrium" 388 286 dimc 14
  , note "AV node" 318 326 redc 14
  , note "His bundle" 312 364 vioc 14
  , noteC "right" 232 420 dimc 14
  , noteC "ventricle" 232 438 dimc 14
  , noteC "left" 368 420 dimc 14
  , noteC "ventricle" 368 438 dimc 14
  , note "bundle branches," 356 584 cyanc 14
  , note "Purkinje fibres" 356 602 cyanc 14
  , note (fmtN t 0 ++ " ms after the sinus node: " ++ status) 60 122 (if stopped then redc else ink) 15 ]
  where
    ds = delays (wAv w) ex
    (si, fr) = reachAt ds t
    blocked = not pass
    stopped = blocked && si >= 2              -- 伝わらない拍：房室結節より先へは進まない
    part i | stopped || si < i = 0
           | si == i = f2 fr
           | otherwise = 1
    d0 = at' ds 0 50
    avOn = (si == 1 && not stopped) || (blocked && t >= d0 && t < d0 + 200)
    status | stopped = "stopped at the AV node (model)"
           | otherwise = maybe "waiting for the next beat" (("in the " ++) . pName) (headOr Nothing (map Just (drop si (parts (wAv w)))))
    ell x y a b = [ (x + a * cos th, y + b * sin th) | i <- [0 .. 47 :: Int], let th = tau * i2f i / 48 ]
    atria d = [ell 215 245 (85 - d) (70 - d), ell 385 240 (80 - d) (65 - d)]
    aFade = f2 (if t < 260 then 1 else max 0 (1 - (t - 260) / 120))
    spread = let r = 330 * f2 (min 1 (t / d0 * 0.8)) in ell 175 195 r r
    ventricle = [(140, 335), (460, 335), (478, 440), (300, 630), (122, 440)]
    tV = prInterval (wAv w) ex
    vAmt = if blocked then 0 else clampv ((t - tV) / at' ds 4 80) 0 1
    vFade = f2 (if t < tV + 330 then 1 else max 0 (1 - (t - tV - 330) / 120))

-- 凸多角形を半平面 n·p ≥ c で切る。clipConvex a b = 凸多角形 a と b の重なり（b は画面で時計回りの順）
clipHalf :: (Float, Float) -> Float -> [Point] -> [Point]
clipHalf (nx, ny) c ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    val (x, y) = nx * x + ny * y - c
    edge p q = [ p | val p >= 0 ] ++ [ mix (val p / (val p - val q)) p q | (val p >= 0) /= (val q >= 0) ]
    mix f (x1, y1) (x2, y2) = (x1 + (x2 - x1) * f, y1 + (y2 - y1) * f)

clipConvex :: [Point] -> [Point] -> [Point]
clipConvex a b = foldl' (\p ((x1, y1), (x2, y2)) -> let n = (y1 - y2, x2 - x1) in clipHalf n (fst n * x1 + snd n * y1) p) a (zip b (drop 1 b ++ take 1 b))

pathPart :: Float -> RGB -> [Point] -> Picture           -- 折れ線を、うすい色で全部 + 進んだ分（0〜1）だけ明るく
pathPart frac c pts = Pictures [Color (col linec) (thickPath 4 pts), Color (col c) (thickPath 4 (go (frac * sum lens) pts))]
  where
    lens = zipWith dist2 pts (drop 1 pts)
    go left (p@(x1, y1) : q@(x2, y2) : rest)
      | left <= 0 = [p]
      | left >= l = p : go (left - l) (q : rest)
      | otherwise = [p, (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l)]
      where l = dist2 p q
    go _ ps = ps

-- ---- 右上：距離と時間のグラフ（傾き = 速さ。房室結節はほとんど水平）
drawDistance :: World -> Double -> (Double, Bool) -> Picture
drawDistance w t (ex, pass) = Pictures
  [ plotAxes g "time after the sinus node fires [ms]" "distance travelled [mm] (slope = speed)" [ v | v <- [0, 50 .. 250], v <= gx1 g ] [0, 50, 100, 150]
  , Pictures [ Pictures [ seg (pCol p) 3 (gX g ta, gY g xa) (gX g (ta + d), gY g (xa + pLen p))
                        , note (pName p ++ "  " ++ jsNum (pLen p) ++ " / " ++ jsNum (pSpd p) ++ " = " ++ fmtN (partMs p) 0 ++ " ms" ++ (if i == 1 && ex > 0 then " (+ " ++ fmtN ex 0 ++ ")" else ""))
                               (gx g + 12) (gy g + 36 + i2f i * 17) (pCol p) 14 ]
             | (i, p, d, ta, xa) <- shown ]
  , note "length [mm] / speed [m/s] = time" (gx g + 12) (gy g + 18) dimc 14
  , Pictures [ discAt ink (gX g t) (gY g (xa + pLen p * fr)) 10 | (i, p, _, _, xa) <- shown, i == si ]
  , if pass then Pictures [seg cyanc 1 (xp, gy g) (xp, gy g + gh g), note "PR" (xp + 5) (gy g + gh g - 10) cyanc 14] else Blank ]
  where
    ps = parts (wAv w)
    ds = delays (wAv w) ex
    total = prInterval (wAv w) ex + at' ds 4 80
    g = G 640 150 590 190 0 (max 260 (i2d (ceilI (total / 20)) * 20)) 0 180
    shown = [ q | q@(i, _, _, _, _) <- zip5' [0 ..] ps ds (scanl (+) 0 ds) (scanl (+) 0 (map pLen ps)), pass || i < 2 ]
    zip5' (a : as) (b : bs) (c : cs) (d : dd) (e : es) = (a :: Int, b, c, d, e) : zip5' as bs cs dd es
    zip5' _ _ _ _ _ = []
    (si, fr) = reachAt ds t
    xp = gX g (prInterval (wAv w) ex)

-- ---- 右下：ラダー図（A = 心房、AV = 房室結節、V = 心室）と、同じ時間の心電図
drawLadder :: World -> Double -> Picture
drawLadder w rr = Pictures
  [ Color (col panelc) (rectTL x0 (yA - 14) wd (yV - yA + 28))
  , Color (col linec) (frameTL 1 x0 (yA - 14) wd (yV - yA + 28))
  , Color (col faintc) (Pictures [Line [(x0, y), (x0 + wd, y)] | y <- [yA + 12, yV - 12]])
  , noteR "A" (x0 - 8) (yA + 6) ambc 14
  , noteR "AV" (x0 - 8) ((yA + yV) / 2 + 5) redc 14
  , noteR "V" (x0 - 8) (yV + 4) grnc 14
  , note "ladder: bars = atria, ventricles; slope = AV node; x = stop" x0 (yA - 22) dimc 14
  , Pictures (map beatMarks [floorI (t0 / rr) - 1 .. floorI (now / rr)])
  , Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Color (col grnc) (polyline 2 [ (x0 + px, gY g (ecgAt w (t0 + realToFrac (px / wd) * spanS))) | i <- [0 .. floor (wd * 0.8 / 1.5) :: Int], let px = 1.5 * i2f i ])
  , note "ECG (lead II, model) [mV]" x0 (gy g - 7) dimc 14
  , seg dimc 1 (xAt now, yA - 14) (xAt now, gy g + gh g) ]
  where
    spanS = 4.2 :: Double
    now = wNow w
    t0 = now - spanS * 0.8
    x0 = 640
    wd = 590
    yA = 420
    yV = 500
    g = G x0 540 wd 100 t0 (t0 + spanS) (-0.5) 1.3
    xAt t = x0 + f2 ((t - t0) / spanS) * wd
    inside x = x >= x0 && x <= x0 + wd
    beatMarks k =
      let (ex, pass) = beatPlan (wMode w) k
          ds = delays (wAv w) ex
          ta = i2d k * rr
          t1 = ta + at' ds 0 0 / 1000
          t2 = t1 + at' ds 1 0 / 1000
          tv = ta + prInterval (wAv w) ex / 1000
          f0 = f2 ((min t2 now - t1) / (t2 - t1))
          f = if pass then f0 else min f0 0.5
          (xa, xb) = (xAt t1, xAt t2)
          pt q = (xa + (xb - xa) * q, yA + 12 + (yV - yA - 24) * q)
          fs' = clampF 0 1 ((x0 - xa) / (xb - xa))     -- 枠の左にはみ出す分は描かない
          (xe, ye) = pt f
      in Pictures
           [ if ta <= now && inside (xAt ta) then seg ambc 2.5 (xAt ta, yA - 12) (xAt ta, yA + 12) else Blank
           , if t1 < now && f > fs' then seg redc 2 (pt fs') (xe, ye) else Blank
           , if t1 < now && not pass && f0 >= 0.5 && inside xe then Pictures [seg redc 2 (xe - 5, ye - 5) (xe + 5, ye + 5), seg redc 2 (xe - 5, ye + 5) (xe + 5, ye - 5)] else Blank
           , if pass && tv < now && inside (xAt tv) then seg grnc 2.5 (xAt tv, yV - 12) (xAt tv, yV + 12) else Blank ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KU -> pure w { wAv = clampv (toFixedD (wAv w + 0.005) 3) 0.02 0.1 }
  Just KD -> pure w { wAv = clampv (toFixedD (wAv w - 0.005) 3) 0.02 0.1 }
  Just KL -> pure w { wHr = max 40 (wHr w - 2) }
  Just KR -> pure w { wHr = min 100 (wHr w + 2) }
  Just (KC 'b') -> pure w { wMode = (wMode w + 1) `mod` 3 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "conduction_system" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 距離と時間のグラフで、いちばん傾きが急なのはどこ？ いちばん平らなのは？ 速さは何倍ちがう？
-- 2. ↓ で房室結節を遅くしよう。PR 間隔が 200 ms をこえるのは、速さがいくつのとき？ 心電図のどこがのびる？
-- 3. B で「だんだん遅れて抜ける」模型にして、ラダー図の斜めの線と、心電図の P と QRS の間を見くらべよう
-- 4. ★ parts のプルキンエ線維の速さを 3.5 から 0.5（心室の筋肉と同じ）にすると、PR は何 ms のびる？ なぜ速い線維が必要？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("かかる時間 = 長さ ÷ 速さ：50・80・10・20・80 ms（手計算）", length ds == 5 && and (zipWith (\a b -> near a b 1e-9) ds [50, 80, 10, 20, 80]))
  , ("心室までの 4 つの時間の合計 = 表示する PR 間隔（160 ms）", near (pr 0) (sumOf (take 4 ds)) 1e-9 && near (pr 0) 160 1e-9)
  , ("合成した心電図から測った PR（P の始まり → QRS の始まり）= 時間の合計（2 ms 以内、遅れ 0・60・120 ms）", and [ maybe False (\m -> abs (i2d m - pr ex) <= 2) (measurePr (beatWaves (pr ex) True)) | ex <- [0, 60, 120] ])
  , ("房室結節はいちばん短い（4 mm）のに、PR 間隔の半分を占める", all (\p -> pLen p >= 4) (parts av0) && near (at' ds 1 0 / pr 0) 0.5 1e-9)
  , ("興奮の位置は時間とともに先へ進み、部分のつなぎ目でとぎれない（50 ms で心房 → 房室結節、240 ms で心室の終わり）"
    , and (zipWith (\a b -> b >= a - 1e-12) posns (drop 1 posns)) && fst (at 49.999999) == 0 && snd (at 49.999999) > 0.999 && fst (at 50.000001) == 1 && snd (at 50.000001) < 0.001 && fst (at 240.000001) == 5)
  , ("模型：400 拍のうち「だんだん遅れて抜ける」は 300 拍、「1 回おき」は 200 拍が心室へ伝わる。遅れは抜けるまで増える"
    , passes 1 == 300 && passes 2 == 200 && and [ fst (beatPlan 1 k) > fst (beatPlan 1 (k - 1)) | k <- [0 .. 399], k `mod` 4 `elem` [1, 2] ])
  , ("房室結節の速さを半分にすると、PR はちょうど 80 ms のびる（ほかは変わらない）", near (prInterval (av0 / 2) 0 - pr 0) 80 1e-9) ]
  where
    ds = map partMs (parts av0)
    pr = prInterval av0
    at = reachAt (delays av0 0)
    posns = [ let (i, f) = at (0.5 * i2d k) in i2d i + f | k <- [0 .. 500 :: Int] ]
    passes m = length (filter (snd . beatPlan m) [0 .. 399])

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 心電図を合成する道具（心臓ベクトルの模型）
-- 心臓の電気を、正面から見た平面の 1 本の矢印 H(t) で表す。H は P・Q・R・S・T の「なめらかな山」の和。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h のときだけ。c = 山の中心の時刻、h = 半分の幅）
-- 時刻 t は R 波の頂点を 0 とする秒。a = 大きさ [mV]、ax = 向き [度]（右向きが 0°、下向きが +90°）
data Wv = Wv { wName :: !Char, wC, wH, wA, wAx :: !Double } deriving (Eq, Show)

ecgWaves :: [Wv]
ecgWaves =
  [ Wv 'P' (-0.160) 0.045 0.15 50
  , Wv 'Q' (-0.030) 0.014 0.12 (-130)
  , Wv 'R' 0.000 0.022 1.10 60
  , Wv 'S' 0.030 0.016 0.25 (-110)
  , Wv 'T' 0.260 0.090 0.32 45 ]

hannBump :: Double -> Double -> Double -> Double
hannBump t c h = let d = (t - c) / h in if d <= -1 || d >= 1 then 0 else 0.5 * (1 + cos (pi * d))

-- 時刻 t の心臓ベクトル [mV]。turnDeg で全体を回す（電気軸を変える）
heartVec :: Double -> [Wv] -> Double -> (Double, Double)
heartVec t wv turnDeg = go 0 0 wv
  where
    go !hx !hy [] = (hx, hy)
    go !hx !hy (w : ws) =
      let b = hannBump t (wC w) (wH w)
          th = (wAx w + turnDeg) * pi / 180
      in if b == 0 then go hx hy ws else go (hx + wA w * b * cos th) (hy + wA w * b * sin th) ws

-- アイントホーフェンの三角形：右手 RA・左手 LA・左足 LL を正三角形の頂点に置く。
-- 電極の電位は「心臓ベクトル · 電極の方向」に比例。誘導は電位の差なので、I + III = II は作り方から必ず成り立つ
limbDir :: [(Double, Double)]                 -- RA, LA, LL の方向（y は下向きが正）
limbDir = [(-(sqrt 3) / 2, -0.5), (sqrt 3 / 2, -0.5), (0, 1)]

leadsOf :: (Double, Double) -> [Double]       -- → [I, II, III, aVR, aVL, aVF]（mV）
leadsOf (hx, hy) = case [ (1 / sqrt 3) * (hx * ux + hy * uy) | (ux, uy) <- limbDir ] of
  [ra, la, ll] -> [la - ra, ll - ra, ll - la, ra - (la + ll) / 2, la - (ra + ll) / 2, ll - (ra + la) / 2]
  _ -> []

-- 1 拍ぶん（t は R からの秒、li は誘導の番号）
ecgLead :: Int -> [Wv] -> Double -> Double -> Double
ecgLead li wv turnDeg t = case heartVec t wv turnDeg of
  (0, 0) -> 0
  h -> at' (leadsOf h) li 0

ecgBeat :: [Wv] -> Double -> Double           -- II 誘導の 1 拍
ecgBeat wv = ecgLead 1 wv 0

-- もとの波の組を写して、一部だけ変える：wavesWith [('P', \w -> w { wA = 0 })]
wavesWith :: [(Char, Wv -> Wv)] -> [Wv]
wavesWith changes = [ maybe w ($ w) (lookup (wName w) changes) | w <- ecgWaves ]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
