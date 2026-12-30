-- ============================================
-- 15 まるごと試す小さな研究室 ─ 2 つの画面案をえらび、計画 → 合成の参加者 → 分析 → 結論の文まで、1 つの流れで。このシリーズの道具のまとめ。
-- 計画：同じ人か別の人か（04）、順番は半分ずつ（05）、何人か。記録：時間（06）、できたか（00）、SUS（08）。分析：時間の比の 95 % 区間（07）。
-- 結論の文は、区間が「差なし」と「気にならない差（±10 %）」のどこにあるかだけで決める。言いすぎない文にするため、決まりは先に作っておく。
-- ← → くらべる 2 案　↑↓ 人数　Z 同じ人 ／ 別の人　N 別の参加者　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Plan = Plan { pName :: !String, pSec, pOk, pSus :: !Double, pTone :: !RGB, pBusy :: !Double, pScr :: !Int }

plans :: [Plan]                               -- ★ 植えつけた答え（時間の中央値、できる割合、SUS）
plans = [Plan "current screen" 60 0.82 62 sumi 0.9 3, Plan "all on one page" 47 0.86 71 aoi 0 2, Plan "large text" 58 0.94 73 yuka 0 1, Plan "picture guide" 60 0.82 76 kara 0.4 0]

planAt :: Int -> Plan
planAt k = at' plans k (Plan "" 60 0.8 60 sumi 0 0)

pairs :: [(Int, Int)]                         -- 最後の組は「同じ案どうし」：道具の点検
pairs = [(0, 1), (0, 2), (0, 3), (1, 3), (0, 0)]

care, warm :: Double                          -- ★ 気になる差、慣れ（2 回目は 0.92 倍）
care = 0.1
warm = 0.92

data Rec = Rec { sec :: !Double, okR :: !Bool, sus :: !Double }
data Guest = Guest { ga, gb :: !(Maybe Rec), bFirst :: !Bool }   -- 1 人の記録（A、B）と、B から始めたか

-- ---- 参加者を集めて、ためしてもらう（合成）
tryOne :: Plan -> Double -> Bool -> Rand Rec  -- u = 人ごとの速さ
tryOne q u late = do
  z <- randn
  v <- rnd
  y <- randn
  pure (Rec (pSec q * exp (0.32 * u + 0.25 * z) * (if late then warm else 1)) (v < pOk q) (clampv (i2d (jsRound ((pSus q - 6 * u + 11 * y) / 2.5)) * 2.5) 0 100))

invite :: Int -> Plan -> Plan -> Int -> Bool -> [Guest]   -- 同じ人なら n 人が両方（半分は B が先）。別の人なら n 人を半分ずつ
invite s a b n same = withSeed s (mapM one [0 .. n - 1])
  where
    one i = do
      let k = odd i
      u <- randn
      r <- tryOne (if k then b else a) u False
      if not same then pure (if k then Guest Nothing (Just r) k else Guest (Just r) Nothing k) else do
        q <- tryOne (if k then a else b) u True
        pure (if k then Guest (Just q) (Just r) k else Guest (Just r) (Just q) k)

data Judge = Judge { jr, jlo, jhi, jp :: !Double, jsus :: !TT, jok :: ![Int] }

judge :: [Guest] -> Bool -> Judge             -- 時間の比 B ÷ A（対数の差の t 区間をもどす）、できた割合、SUS の差
judge lab same = Judge (exp (tD t)) (exp (tLo t)) (exp (tHi t)) (tP t) (test sus) [good as, length as, good bs, length bs]
  where
    as = mapMaybe ga lab
    bs = mapMaybe gb lab
    test f = if same then tOne (zipWith (\p q -> f q - f p) as bs) else tTwo (map f as) (map f bs)
    t = test (log . sec)
    good = length . filter okR

verdict :: Double -> Double -> Int            -- 0 結論なし、1 B が速い（大きさは不明）、2 B が気になるほど速い、3 ほぼ同じ、−1・−2 は A
verdict lo hi
  | hi < 1 - care = 2
  | lo > 1 / (1 - care) = -2
  | lo > 1 - care && hi < 1 / (1 - care) = 3
  | hi < 1 = 1
  | lo > 1 = -1
  | otherwise = 0

wordsOf :: Judge -> String -> String -> Int -> Bool -> [String]   -- 結論の文を、決まりだけで作る
wordsOf r a b n same =
  [ q a ++ " and " ++ q b ++ " were compared with " ++ (if same then "the same " ++ show n ++ " people." else show n ++ " people in all (half each).")
  , (case verdict (jlo r) (jhi r) of
       0 -> "We cannot say which one takes less time."
       1 -> q b ++ " seems shorter. Whether the difference matters is not clear yet."
       2 -> q b ++ " is shorter by an amount that matters."
       3 -> "Any difference in time is within 10 %. They are about the same."
       -1 -> q a ++ " seems shorter. Whether the difference matters is not clear yet."
       _ -> q a ++ " is shorter by an amount that matters.") ++ " (95 % interval of B's time: " ++ amount (jlo r) ++ " to " ++ amount (jhi r) ++ ")"
  , if tLo s > 0 then "Satisfaction (SUS): " ++ q b ++ " is " ++ fmtN (tD s) 0 ++ " points higher." else if tHi s < 0 then "Satisfaction (SUS): " ++ q a ++ " is " ++ fmtN (-(tD s)) 0 ++ " points higher." else "The difference in satisfaction (SUS) is not clear." ]
  where
    q v = "\"" ++ v ++ "\""
    s = jsus r
    amount x = if x < 1 then fmtN (100 * (1 - x)) 0 ++ " % shorter" else fmtN (100 * (x - 1)) 0 ++ " % longer"

data World = World { pair, many, seed :: !Int, same :: !Bool, clock :: !Double, lab :: ![Guest], res :: !Judge, reps, hits, covers :: !Int, auto :: !Bool }

start15 :: World
start15 = fresh (World 0 24 1 True 0 [] (Judge 1 1 1 1 (TT 0 0 0 0 1) []) 0 0 0 True)

two :: World -> (Plan, Plan)
two w = let (a, b) = at' pairs (pair w) (0, 1) in (planAt a, planAt b)

fresh :: World -> World
fresh w = w { lab = l, res = judge l (same w), reps = 0, hits = 0, covers = 0, clock = 0 }
  where l = uncurry (invite (1500 + seed w)) (two w) (many w) (same w)

main :: IO ()
main = runSketch (sketch "116-15 A small lab for the whole test" start15)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "usability-lab" env (scene env w) >> pure w
      k -> pure (onEvent k w) }

step :: Double -> World -> World
step dt w0 = foldl' (\w _ -> if reps w < 3000 then again w else w) w2 [1 .. 6 :: Int]
  where
    w1 = w0 { clock = clock w0 + dt }
    w2 | auto w1 && clock w1 > 15 = let r = seed w1 + 1 in fresh w1 { pair = (pair w1 + 1) `mod` 5, same = r `mod` 4 /= 0, many = at' [24, 16, 40] (r `mod` 3) 24, seed = r }
       | otherwise = w1

again :: World -> World                       -- この計画を、もう 1 回くり返す
again w = w { reps = reps w + 1, hits = hits w + fromEnum (jp r < 0.05), covers = covers w + fromEnum (jlo r <= t && t <= jhi r) }
  where { (a, b) = two w; t = pSec b / pSec a; r = judge (invite (90000 + 31 * seed w + reps w) a b (many w) (same w)) (same w) }

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start15
  Ch 'z' -> fresh m { same = not (same w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  ArrR -> fresh m { pair = (pair w + 1) `mod` 5 }
  ArrL -> fresh m { pair = (pair w + 4) `mod` 5 }
  ArrU -> fresh m { many = clampI (many w + 4) 8 60 }
  ArrD -> fresh m { many = clampI (many w - 4) 8 60 }
  _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env, hudTitle env "A small lab for the whole test" "LEFT RIGHT two designs   UP DOWN people   Z same / different people   N other people   A auto   R restart   S save" ]
  ++ [ Pictures [polyA 255 c [(a, 84), (a + ww - 10, 84), (a + ww + 4, 99), (a + 12, 99)], polyA 255 c [(a + 12, 99), (a + ww + 4, 99), (a + ww - 10, 114), (a, 114)], say (show (k + 1) ++ " " ++ s) (a + ww / 2) 104 (if k <= stage then panelc else dimc) 15 C]
     | (k, s) <- ixs ["plan", "participants", "analysis", "conclusion"], let { a = 32 + i2f k * wd / 4; ww = wd / 4 - 12; c = if k < stage then yuka else if k == stage then aka else linec } ]
  -- ---- 左：計画の紙
  ++ [ sheet 32 y lw h1 "Plan" ]
  ++ concat [ [appPic (c - pw / 2) (y + 44) pw ph (pScr p) t (pBusy p), say s c (y + 64 + ph) t 17 C, sayFit nm c (y + 83 + ph) ink 14 C (lw * 0.46)] | (s, c, p, t, nm) <- [("A", 32 + lw * 0.27, pa, pTone pa, na), ("B", 32 + lw * 0.73, pb, tb, nb)] ]
  ++ concat [ [say a 50 b yuka 14 L, sayFit s 134 b ink 14 L (lw - 116)] | (k, (a, s)) <- ixs [("people", (if same w then "the same " ++ show (many w) else show (many w) ++ ", half each")), ("order", if same w then "half A first, half B first" else "only one per person"), ("measure", "time, success, SUS"), ("matters if", "10 % or more in time")], let b = y + 112 + ph + i2f k * 25, b <= y + h1 - 8 ]
  -- ---- まん中：部屋
  ++ [ sheet mx y mw h1 ("Room of the participants (" ++ show (many w) ++ " synthetic people)") ] ++ [ guest i q | (i, q) <- ixs (lab w) ]
  ++ [ sayFit "colour = design in use   check = done   triangle = failed in one" (mx + 16) (y + h1 - 12) dimc 14 L (mw - 28)
  -- ---- 右：分析
  , sheet sx y sw h1 "Analysis: B's time / A's time", boxA 170 paleb (px (1 - care)) (y + 44) (px (1 / (1 - care)) - px (1 - care)) (h1 * 0.5), seg 255 1.5 ink (px 1) (y + 44) (px 1) ay, seg 255 1.5 ink (sx + 16) ay (sx + sw - 16) ay ]
  ++ [ say (s ++ "x") (px v) (ay + 18) dimc 14 C | (v, s) <- [(0.5, "0.5"), (0.7, "0.7"), (1, "1"), (1.4, "1.4"), (2, "2")] ]
  ++ [ say "<- B is faster" (sx + 16) (ay + 38) tb 14 L, say "A is faster ->" (sx + sw - 16) (ay + 38) (pTone pa) 14 R ]
  ++ [ dotA 190 c (px r) (ay - 6 - i2f k * 11 - up) 10 | (r, k, c, up) <- stacked ]
  ++ (if stage < 2 then [] else
      [ seg 255 7 aka (toward (jlo rs)) cy (toward (jhi rs)) cy, dotA 255 ink (px (jr rs)) cy 13
      , sayFit (fmtN (jr rs) 2 ++ "x   (" ++ fmtN (jlo rs) 2 ++ " to " ++ fmtN (jhi rs) 2 ++ ")") (sx + 20) (ay + 66) aka 16 L (sw - 32)
      , sayFit ("success: A " ++ o 0 ++ " of " ++ o 1 ++ "   B " ++ o 2 ++ " of " ++ o 3) (sx + 20) (ay + 92) ink 14 L (sw - 32)
      , sayFit ("SUS difference " ++ (if tD (jsus rs) > 0 then "+" else "") ++ fmtN (tD (jsus rs)) 1 ++ "  (" ++ fmtN (tLo (jsus rs)) 1 ++ " to " ++ fmtN (tHi (jsus rs)) 1 ++ ")") (sx + 20) (ay + 116) ink 14 L (sw - 32) ])
  ++ [ sayFit (if same w then "dot = B / A of one person" else "dot = time of one person (geo. mean of A = 1x)") (sx + 16) (y + h1 - 12) dimc 14 L (sw - 28)
  -- ---- 下左：結論
  , sheet 32 yy bw hh "The conclusion (made by fixed rules only)" ]
  ++ (if stage == 3 then typed (floorI ((clock w - 9.5) * 80)) (yy + 56) (ixs (wordsOf rs na nb (many w) (same w)))
      else [ sayFit (at' ["First decide what to compare and which difference would matter.", "Do not look at results yet. Never stop early because of a peek.", "Look at the interval, not at a single number."] stage "") 50 (yy + 58) dimc 16 L (bw - 36) ])
  ++ [ sayFit "Results of synthetic people. Check with real screens and real people" 50 (yy + hh - 14) dimc 14 L (bw - 36)
  -- ---- 下右：この計画の力
  , sheet rx yy rw hh ("Repeating this plan " ++ show (reps w) ++ " times"), sayFit (if null' then "says \"different\" although equal" else "finds the true difference") (rx + 16) (yy + 58) ink 14 L (rw - 30)
  , hbar (rx + 16) (yy + 68) (rw - 100) 14 power (if null' then aka else aoi), say (pc power 0) (rx + rw - 16) (yy + 81) ink 18 R, seg 255 2.5 kara m8 (yy + 63) m8 (yy + 87)
  , sayFit ("interval holds the true ratio (" ++ fmtN truth 2 ++ "x)") (rx + 16) (yy + 112) ink 14 L (rw - 80), say (pc (rate covers) 0) (rx + rw - 16) (yy + 112) ink 16 R
  , sayBox (if null' then "The times were planted equal. Around 5 % (yellow line) means the tools work." else "Yellow line = 80 %. If it is not reached, take more people or compare within people.") (rx + 16) (yy + 138) (rw - 30) dimc
  , note env "People and records are all synthetic. We know the planted answers, so we can check the lab's own tools"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    t = clock w
    stage = if t < 1.6 then 0 else if t < 7 then 1 else if t < 9.5 then 2 else 3 :: Int
    go = clampv ((t - 1.6) / 5.2) 0 1
    (pa, pb) = two w
    copy = uncurry (==) (at' pairs (pair w) (0, 1))
    na = pName pa
    nb = if copy then "its copy" else pName pb
    tb = if copy then (90, 100, 120) else pTone pb
    y = 126
    hAll = envH env - y - 34
    wd = envW env - 62
    lw = wd * 0.25
    h1 = hAll * 0.6
    ph = min (h1 * 0.42) 170
    pw = ph * 0.56
    mx = 32 + lw + 16
    mw = wd * 0.45
    cs = max 1 (min 10 (ceiling (sqrt (i2d (many w) * 1.7)))) :: Int
    cw = (mw - 40) / i2f cs
    ch = (h1 - 84) / i2f (max 1 (ceiling (i2d (many w) / i2d cs) :: Int))
    sp = minimum [48, ch * 0.62, cw * 0.72]
    guest i q =
      let { x = mx + 20 + cw * (i2f (i `mod` cs) + 0.5); b = y + 44 + ch * (i2f (i `div` cs) + 0.86)
          ; as = [ (pTone pa, r) | Just r <- [ga q] ]; bs = [ (tb, r) | Just r <- [gb q] ]; sq = if bFirst q then bs ++ as else as ++ bs
          ; spent = go * 230; done = spent >= sumOf (map (sec . snd) sq) || go >= 1
          ; ((c, r0), left) = case sq of { (e : f : _) | spent > sec (snd e) -> (f, spent - sec (snd e)); (e : _) -> (e, spent); _ -> ((sumi, Rec 1 True 0), 0) }
          ; allOk = all (okR . snd) sq; (tx, ty) = (x + sp * 0.4, b - sp * 0.55 - 5) }
      in Pictures (
        [ personA 235 (x - sp * 0.12) b sp (if stage == 0 then mixCol c panelc 0.6 else c), roundA 130 kara 2 (x - sp * 0.55) b (sp * 1.1) 4
        , roundA 255 (50, 54, 70) 2 (x + sp * 0.26) (b - sp * 0.42) (sp * 0.24) (sp * 0.4), roundA 255 (if stage == 0 then linec else mixCol c panelc 0.25) 1 (x + sp * 0.29) (b - sp * 0.38) (sp * 0.18) (sp * 0.31)
        , hbar (x - sp * 0.5) (b + 8) sp 4 (if stage > 0 then (if done then 1 else left / sec r0) else 0) c ]
        ++ [ if allOk then lineP 2.5 okc [(tx - 5, ty), (tx - 1, ty + 5), (tx + 6, ty - 5)] else lineP 2 aka [(tx, ty - 6), (tx + 6, ty + 5), (tx - 6, ty + 5), (tx, ty - 6)] | done, stage > 0 ])
    sx = mx + mw + 16
    sw = envW env - sx - 30
    px v = sx + 20 + d2f ((clampv (log v) (log 0.45) (log 2.2) - log 0.45) / log (2.2 / 0.45)) * (sw - 40)
    ay = y + 44 + h1 * 0.5
    cy = ay - h1 * 0.4
    rs = res w
    grow = d2f (smooth01 (clampv (t - 7) 0 1))
    toward v = px (jr rs) + (px v - px (jr rs)) * grow
    o i = show (at' (jok rs) i 0)
    nSeen = if stage < 1 then 0 else floorI (go * i2d (many w))
    geoA = exp (meanOf [ log (sec r) | Just r <- map ga (lab w) ])
    dots = take nSeen (lab w) >>= \q -> case (ga q, gb q) of
      (Just a, Just b) -> let r = sec b / sec a in [(r, False, if r < 1 then tb else pTone pa, 0)]
      (Just a, _) -> [(sec a / geoA, False, pTone pa, h1 * 0.2)]
      (_, Just b) -> [(sec b / geoA, True, tb, 0)]
      _ -> []
    stacked = pileUp [] dots
      where { pileUp _ [] = []; pileUp m ((r, g, c, up) : rest) = let { e = (g, round (px r / 11) :: Int); k = fromMaybe 0 (lookup e m) } in (r, k :: Int, c, up) : pileUp ((e, k + 1) : m) rest }
    yy = y + h1 + 16
    hh = hAll - h1 - 16
    bw = wd * 0.62
    typed _ _ [] = []
    typed left b ((k, s) : r) = sayBox (take (max 0 left) s) 50 b (bw - 40) (if k == (1 :: Int) then aka else ink) : typed (left - length s) (b + 21 * i2f (length (wrapText (bw - 40) 14 s)) + 9) r
    rx = 32 + bw + 16
    rw = envW env - rx - 30
    rate f = i2d (f w) / i2d (max 1 (reps w))
    power = rate hits
    truth = pSec pb / pSec pa
    null' = truth == 1
    m8 = rx + 16 + (rw - 100) * (if null' then 0.05 else 0.8)

-- ---------- やってみよう ----------
-- 1. 5 組目（同じ案どうし）で、下右の割合が 5 % 前後になるのを待とう。何のための点検？
-- 2. 「別の人」にして 1 組目を。80 % に届かせるには、何人いる？
-- 3. 「絵で案内」（picture guide）は、時間が同じで SUS だけ高い。採用する？ 何を大事にするかを先に決めて話そう。
-- 4. ★ plans に自分の 2 案を書き、care（気になる差）も自分で決めよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えつけた差（60 秒と 47 秒）は、同じ 40 人なら 9 割以上の回で見つかる", fst p > 0.9)
  , ("差がなければ「ある」と言うのは、およそ 5 %（同じ人でも、別の人でも）", near (fst z) 0.05 0.02 && near (fst y) 0.05 0.02)
  , ("人数が多いほど、同じ人でくらべるほど、見つかりやすい", fst p > fst q + 0.1 && fst p > fst o + 0.1)
  , ("95 % 区間は、本当の比を 93〜97 % でふくむ", near (snd z) 0.95 0.02 && near (snd y) 0.95 0.02)
  , ("「速い」と書くのは、区間が 1 倍をふくまないときだけ", and [ fair (judge (invite s (planAt 0) (planAt (s `mod` 3 + 1)) 16 True) True) | s <- [0 .. 299] ])
  , ("結論の決まり：区間の場所ごとに 6 通り", and [ verdict a b == v | (a, b, v) <- [(0.6, 0.8, 2), (0.8, 0.97, 1), (0.95, 1.05, 3), (0.7, 1.3, 0), (1.05, 1.4, -1), (1.2, 1.6, -2)] ])
  , ("4000 人なら、植えつけた値がもどる（時間は 1 倍、SUS は +14 点）", near (jr big) 1 0.02 && near (tD (jsus big)) 14 1)
  , ("同じ種なら、同じ参加者", mark 3 == mark 3 && mark 3 /= mark 4) ]
  where
    rate a b n sm r s0 = let { t = pSec (planAt b) / pSec (planAt a); js = [ judge (invite (s0 + i) (planAt a) (planAt b) n sm) sm | i <- [0 .. r - 1] ]; part f = i2d (length (filter f js)) / i2d r } in (part ((< 0.05) . jp), part (\j -> jlo j <= t && t <= jhi j)) :: (Double, Double)
    p = rate 0 1 40 True 400 1000
    q = rate 0 1 12 True 400 2000
    z = rate 0 0 24 True 2500 3000
    y = rate 0 0 24 False 2500 9000
    o = rate 0 1 40 False 400 20000
    fair r = let v = verdict (jlo r) (jhi r) in if abs v == 1 || abs v == 2 then jp r < 0.05 && (if v > 0 then jr r < 1 else jr r > 1) else v /= 0 || jp r >= 0.05
    big = judge (invite 7 (planAt 0) (planAt 3) 4000 True) True
    mark s = intHash (U.fromList [ sec r | Just r <- map ga (invite s (planAt 0) (planAt 1) 10 True) ])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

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

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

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
sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let n = length a in if n > 1 then sqrt (varOf a * i2d n / i2d (n - 1)) else 0
-- ---- t 分布（少ない人数の平均をくらべるための分布）
lnGamma :: Double -> Double                   -- ガンマ関数の対数
lnGamma z = log (2.5066282746310005 * s / z) - t
  where
    t = z + 5.5 - (z + 0.5) * log (z + 5.5)
    s = foldl' (\q (k, v) -> q + v / (z + k)) 1.000000000190015 (zip [1 ..] [76.18009172947146, -86.50532032941677, 24.01409824083091, -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5])

betaInc :: Double -> Double -> Double -> Double   -- 不完全ベータ関数（連分数）
betaInc x a b
  | x <= 0 = 0
  | x >= 1 = 1
  | x > (a + 1) / (a + b + 2) = 1 - betaInc (1 - x) b a
  | otherwise = front * (go (0 :: Int) 1 1 0 - 1)
  where
    front = exp (lnGamma (a + b) - lnGamma a - lnGamma b + a * log x + b * log (1 - x)) / a
    tiny v = if abs v < 1e-300 then 1e-300 else v
    go i !f !c !d
      | i > 200 = f
      | abs (1 - c' * d') < 1e-12 = f'
      | otherwise = go (i + 1) f' c' d'
      where
        m = i2d (i `div` 2)
        u | i == 0 = 1
          | even i = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m))
          | otherwise = -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1))
        d' = 1 / tiny (1 + u * d)
        c' = tiny (1 + u / c)
        f' = f * c' * d'

tCdf :: Double -> Double -> Double            -- 自由度 nu の t 分布の、t より下の確率
tCdf t nu = let p = 0.5 * betaInc (nu / (nu + t * t)) (nu / 2) 0.5 in if t > 0 then 1 - p else p

tInv :: Double -> Double -> Double            -- その逆（2 分探索）
tInv p nu = go (0 :: Int) (-400) 400
  where go i a b = let m = (a + b) / 2 in if i >= 70 then m else if tCdf m nu < p then go (i + 1) m b else go (i + 1) a m

tCrit :: Int -> Double                        -- 両側 5 % の点（一度計算したら覚えておく）
tCrit nu = fromMaybe (tInv 0.975 (i2d nu)) (tCritBox V.!? nu)

tCritBox :: V.Vector Double
tCritBox = V.generate 1200 (\nu -> tInv 0.975 (i2d (max 1 nu)))

data TT = TT { tD, tSe, tLo, tHi, tP :: !Double }   -- 差、標準誤差、95 % 区間、p 値

ttOf :: Double -> Double -> Int -> TT
ttOf d se nu = let h = tCrit nu * se in TT d se (d - h) (d + h) (if se > 0 then 2 * tCdf (negate (abs (d / se))) (i2d nu) else 1)

tTwo :: [Double] -> [Double] -> TT            -- 2 つの組の平均の差（b − a）の t 検定。同じばらつきを仮定
tTwo a b = ttOf (meanOf b - meanOf a) (sp * sqrt (1 / na + 1 / nb)) (max 1 (length a + length b - 2))
  where { na = i2d (max 1 (length a)); nb = i2d (max 1 (length b)); sp = sqrt ((varOf a * na + varOf b * nb) / max 1 (na + nb - 2)) }

tOne :: [Double] -> TT                        -- 1 つの組（同じ人の差）の t 検定
tOne x = ttOf (meanOf x) (sdOf x / sqrt (i2d (max 1 (length x)))) (max 1 (length x - 1))
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
sprig :: Float -> Float -> Float -> Double -> RGB -> Picture          -- ユーカリの小枝。(x, y) = 根もと、a = 向き
sprig x y s a c = turnAt x y a (
  seg 255 (max 1 (s * 0.02)) c 0 0 0 (-s)
  : [ Translate 0 (-s * i2f k / 5.4) (turnAt 0 0 (q * 0.95) [ell 255 (mixCol c panelc (0.1 + 0.07 * i2d k)) 0 (-s * 0.12) (s * (0.17 - 0.014 * i2f k)) (s * (0.25 - 0.018 * i2f k))]) | k <- [1 .. 5 :: Int], q <- [-1, 1] ])

scrs :: [String]                              -- 6 つの画面の名前
scrs = ["entrance", "date", "people", "name", "payment", "done"]

appPic :: Float -> Float -> Float -> Float -> Int -> RGB -> Double -> Picture   -- ためす画面 1 枚。scr = scrs の番号、tone = 色、busy = ごちゃごちゃさ 0〜1
appPic x y w h scr tone busy = Pictures ([roundA 255 (50, 54, 70) 9 (x - 4) (y - 4) (w + 8) (h + 8), roundA 255 wh 6 x y w h, Translate x y (Scale u u (Pictures inner))])
  where
    u = w / 100
    hh = h / u
    wh = (255, 255, 255)
    pale = mixCol tone panelc 0.78
    mid = mixCol tone panelc 0.45
    b1 c a b p q = boxA 255 c a b p q
    b2 c a b p q r = roundA 255 c r a b p q
    rr = min 8 (6 / u)
    bar = polyA 255 tone ([ (rr - rr * cos t, rr - rr * sin t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [ (100 - rr + rr * sin t, rr - rr * cos t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [(100, 15), (0, 15)])
    t0 = if busy > 0 then 28 else 22
    go = [ b2 tone 18 (hh - 19) 64 11 5, b2 wh 38 (hh - 15.2) 24 3 1 ]
    inner = [ bar, b2 wh 6 6 30 3.4 1.5, b1 wh 86 4.5 8 1.6, b1 wh 86 7.5 8 1.6 ]
      ++ [ boxA 150 kara (6 + i2f k * 23) 17 20 7 | busy > 0, k <- [0 .. jsRound (busy * 4) - 1] ] ++ body
    body = case scr of
      0 -> [ b2 pale 8 t0 84 44 4, sprig 50 (t0 + 42) 36 (-0.35) tone, sprig 50 (t0 + 42) 38 0.4 tone, b1 mid 8 (t0 + 50) 60 4, b1 mid 8 (t0 + 58) 74 3, b1 mid 8 (t0 + 64) 48 3 ] ++ go
      1 -> [ b1 (if r * 7 + c == 17 then tone else if (r * 5 + c * 3) `mod` 7 < 2 then (228, 226, 220) else pale) (8 + i2f c * 12.2) (t0 + 8 + i2f r * 13) 10.4 11 | r <- [0 .. 4], c <- [0 .. 6 :: Int] ] ++ [ b1 mid 30 t0 40 4 ] ++ go
      2 -> concat [ [ b1 mid 8 (a + 6) 30 5, dotA 255 pale 54 (a + 8) 14, dotA 255 pale 86 (a + 8) 14, b1 tone 50.5 (a + 7.2) 7 1.7, b1 tone 82.5 (a + 7.2) 7 1.7, b1 tone 85.2 (a + 4.5) 1.7 7, b1 tone 67 (a + 3) 6 10 ] | r <- [0 .. 2 :: Int], let a = t0 + 24 * i2f r ] ++ go
      5 -> [ dotA 255 tone 50 (hh * 0.42) 46, lineP 5 wh [(39, hh * 0.42), (47, hh * 0.42 + 9), (62, hh * 0.42 - 9)], b1 mid 20 (hh * 0.42 + 32) 60 5, b1 mid 30 (hh * 0.42 + 42) 40 3 ]
      _ -> [ p | scr == 4, p <- [b2 mid 14 t0 72 32 4, b1 kara 20 (t0 + 8) 11 8, b1 wh 20 (t0 + 21) 46 3] ]
           ++ concat [ [b1 mid 8 (b + i2f r * 18) 26 3, b1 pale 8 (b + 5 + i2f r * 18) 84 9] | let b = if scr == 4 then t0 + 38 else t0, r <- [0 .. (if scr == 3 then 3 else 2) :: Int] ] ++ go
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
