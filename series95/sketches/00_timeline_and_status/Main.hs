-- ============================================
-- 00 年表と検証の状況 ─ 2026 年 10 月〜12 月に公開された、AI を使った 2 つの証明をめぐる出来事を年表にする。
-- 出来事をクリックすると「何が主張されたか」「だれが何を確認したと報告しているか」「何がまだか」を 3 段で表示する。
-- 【主張】【読み】文面は 2026-12-16 に読んだ資料の範囲だけ。どの原稿も査読前で、状況はその後変わっているかもしれない。
-- 証明の比較は Eto の解説（2026-12-13）による読み方。どちらが優れているかは述べない
-- 画面の文字は英語（gloss の文字は ASCII だけなので）
-- 操作：クリック 出来事を選ぶ　← → 前後の出来事　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Ratio (numerator, denominator, (%))

dayA0, dayB0 :: Double
dayA0 = 1                                     -- 年表の左端（10 月 1 日 = 1）
dayB0 = 81                                    -- 右端（12 月 20 日 = 81）

-- 出来事：通し日, 日付, 側（0 = テータの塔の側、1 = テンソルの側、2 = 読み手）, 見出し, 何が主張されたか, だれが何を確認したと報告しているか, 何がまだか
data Ev = Ev { eId :: String, eDay :: Double, eDate :: String, eSide :: Int, eHead :: String
             , eSkip :: Bool, eClaim, eChecked, eOpen :: String }

-- ★ 出来事（文面は p5.js 版の日本語を英語にしたもの。日付・名前・状況は「確かめた事実の一覧」にあるものだけ）
events0 :: [Ev]
events0 =
  [ Ev "oct06" 6 "Oct 6" 1 "AI math manuscripts released" False
      "OpenAI released a collection of AI-written mathematics manuscripts on GitHub (openai/math)."
      "The repository's own description calls the manuscripts \"raw research data rather than polished papers\", at various stages of verification; some have no Lean formalization."
      "None of the manuscripts has been peer reviewed."
  , Ev "nov20" 51 "Nov 20" 0 "Theta-tower proof" False
      "Levent Alpöge released a Lean formal proof, found using Claude, of the Riemann hypothesis and of GRH for Dirichlet L-functions (according to Eto's exposition). At its centre is \"a tower of m theta lifts on unitary groups\" (according to Eto's exposition)."
      "Eto's exposition says it was released as a formal proof in Lean. This material has not collected reports of who checked what."
      "Not peer reviewed. Expert assessment is not settled."
  , Ev "nov24" 55 "Nov 24" 1 "Placed tensors (9 papers)" False
      "OpenAI released 9 manuscripts including \"Euclidean geometry in the asymptotic spectrum of tensors\": tensor indices are placed at points of the plane or of space, and the price of a shared label is the mean width of the convex hull. One title is \"The exponent of matrix multiplication is 9/4\"."
      "This material has not collected reports of checks. \"ω = 9/4\" is a claim; the upper bound widely accepted before was ω < 2.3714 (2024)."
      "Not peer reviewed."
  , Ev "nov25" 56 "~Nov 25" 0 "Shorter Lean proof" False
      "Luke Sernau and others released a shortened Lean proof of the Nov 20 proof (according to Eto's exposition)."
      "This material has not collected reports of checks."
      "Not peer reviewed."
  , Ev "dec07" 68 "Dec 7" 0 "Further results announced" True
      "Alpöge announced further results obtained using Claude (including the extended Riemann hypothesis). The Lean statements are public."
      "As of Dec 13 the proof had not been released."
      "The proof is unreleased, so this material does not treat it."
  , Ev "dec11" 72.5 "Dec 11–12" 1 "Tensor proof (OpenAI)" False
      "OpenAI released 12 manuscripts including \"Arithmetic tensor geometry\", \"Adelic comparison for tensors and Hodge filtrations\" and \"The extended Riemann hypothesis for Dedekind zeta functions\" (dated the 11th, released the 12th). They cover ERH for all number fields, finite-order Hecke L-functions, and zeros and poles of Artin L-functions in the strip (not Artin's holomorphy conjecture). Manuscripts on the abc conjecture, Schanuel's conjecture and others appeared at the same time. The ERH manuscript says its argument is \"substantially different\" from Alpöge's and claims no priority."
      "According to Eto himself and two other public reports, the Lean proof of ERH compiles, is accepted by independent checkers (leanchecker, lean4lean, Comparator) and uses only the three standard axioms. Eto says he also checked that the formal statement matches the textbook meaning of the statement."
      "Eto says he has not checked \"that the Lean proof follows the argument of the paper step by step\". The general framework of arithmetic tensor geometry is outside the scope of the Lean check (the repository's own description). No manuscript has been peer reviewed. News reports say errors were found in some other proofs of the same release (possibly fixable). Expert assessment is not settled."
  , Ev "dec13" 74 "Dec 13" 2 "Eto's exposition" False
      "Tokuhiro Eto released an expository preprint that reads the tensor proof and compares it with the theta-tower proof. The side-by-side reading in this series follows that exposition [reading]."
      "Of the checks listed under Dec 11–12, Eto's own are reported in this exposition."
      "The exposition is also a preprint: one reader's way of reading. Other readings are possible."
  , Ev "dec16" 77 "Dec 16" 2 "This material" False
      "This material was written on 16 Dec 2026, only from the sources read that day. The sketches compute only small examples whose values are fixed by classical facts; they are not the proofs."
      "The computations in the sketches are checked by the self-test at start (bottom right). The sketches cannot check whether the two proofs are right."
      "Peer review, examination by experts, release of the proof announced on Dec 7, and more. The situation may have changed after this day." ]

sideName0 :: [String]
sideName0 = ["Theta-tower side (Alpöge–Claude)", "Tensor side (OpenAI)", "Reader / this material"]

lane0 :: [Int]
lane0 = [0, 0, 1, 1, 3, 0, 2, 0]               -- ★ ラベルを置く段（重ならないように、出来事ごとに決める）

data World = World { wSel :: !Int, wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "95-00 Timeline and status" (World 5 []))
  { skBack  = col paperc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 5 selfTest)
  , skStep  = \_ _ w -> pure w
  , skDraw  = draw
  , skEvent = event }

sideCol0 :: Int -> RGB
sideCol0 s = if s == 0 then madder else if s == 1 then cobalt else ink

dayX0 :: Float -> Double -> Float
dayX0 wd d = 60 + (wd - 120) * f2 ((d - dayA0) / (dayB0 - dayA0))

-- 出来事 k の点とラベルの位置（テータの側は軸の上、テンソルの側は下、読み手は上）：(x, y, ラベルの y, 上か)
eventPos0 :: Float -> Int -> (Float, Float, Float, Bool)
eventPos0 wd k =
  let e = at' events0 k (headOr undefinedEv events0)
      up = eSide e /= 1
      lane = i2f (at' lane0 k 0)
      ax = 240
  in (dayX0 wd (eDay e), ax, if up then ax - 40 - lane * 36 else ax + 50 + lane * 42, up)

undefinedEv :: Ev
undefinedEv = Ev "" 1 "" 2 "" False "" "" ""

draw :: Env -> World -> Picture
draw env w = view env
  ( [ paperBg env
    , hudTitle env "Timeline and status of checks: Oct-Dec 2026 (as of 2026-12-16)" "Click: select an event    <- ->: previous / next event    S: save (SVG)"
    , tierLine env "[claimed] [reading] Sources read on 2026-12-16 only. All unrefereed. No ranking."
    -- 軸と月
    , Color (col ink) (lineW 2 (dayX0 wd dayA0, ax) (dayX0 wd dayB0, ax)) ]
  ++ concat [ [Color (col ink) (Line [(dayX0 wd d, ax - 8), (dayX0 wd d, ax + 8)]), note nm (dayX0 wd d + 5) (ax + 22) dimc 14]
            | (d, nm) <- [(1, "Oct"), (32, "Nov"), (62, "Dec")] ]
  ++ [ Color (col linec) (Line [(dayX0 wd d, ax - 3), (dayX0 wd d, ax + 3)]) | d <- [1 .. dayB0] ]
  -- 出来事
  ++ concat [ eventPic k e | (k, e) <- zip [0 ..] events0 ]
  ++ [ legend 30 112 [ (madder, at' sideName0 0 "", False), (cobalt, at' sideName0 1 "", False), (ink, at' sideName0 2 "" ++ "    o = not treated here", False) ]
     -- 3 段の説明
     , note (eDate e ++ "   " ++ eHead e) bx (by - 14) c 20 ]
  ++ concat [ let x = bx + i2f j * (bw + 16)
              in [ panelBoxC x by bw bh (if j == 0 then Just c else Nothing)
                 , note hd (x + 16) (by + 28) ink 16
                 , paraP body (x + 16) (by + 56) (bw - 32) ink 14 18 ]
            | (j, (hd, body)) <- zip [0 :: Int ..] [("What was claimed", eClaim e), ("Who reports checking what", eChecked e), ("What is still open", eOpen e)] ]
  ++ [ note ("Event " ++ show (wSel w + 1) ++ " / " ++ show (length events0) ++ "   Dates, names and status only from this material's list of verified facts") 30 (envH env - 14) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    wd = envW env
    ax = 240
    e = at' events0 (wSel w) undefinedEv
    c = sideCol0 (eSide e)
    bx = 30
    bw = (wd - 60 - 32) / 3
    by = 380
    bh = envH env - by - 34
    eventPic k ev =
      let (px, py, ly, up) = eventPos0 wd k
          cc = sideCol0 (eSide ev)
          on = k == wSel w
          s = eDate ev ++ "   " ++ eHead ev
          sz = 14
          tw = textW s sz
          lx = clampF' (px - tw / 2) 20 (wd - tw - 20)
      in [ Color (col cc) (lineW (if on then 2.5 else 1) (px, py) (px, ly + (if up then 6 else -16)))
         , if eSkip ev then Color (col cc) (ringAt px py (if on then 18 else 13) 2) else Color (col cc) (circleAt px py (if on then 18 else 13)) ]
         ++ [ Color (col panelc) (rectTL (lx - 6) (ly - 16) (tw + 12) 22) | on ]
         ++ [ note s lx ly (if on then cc else dimc) sz ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        ds = [ min (hyp (mx - px) (my - py)) (hyp (mx - px) ((my - ly + 5) * 2)) | k <- [0 .. length events0 - 1], let (px, py, ly, _) = eventPos0 (envW env) k ]
        best = argMin (map realToFrac ds)
        bd = at' ds best 1e9
    in pure (if bd < 70 && my < 370 then w { wSel = best } else w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSel = min (length events0 - 1) (wSel w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSel = max 0 (wSel w - 1) }
  EventKey (Char c) Down _ _
    | c == 's' || c == 'S' -> saveSvg "timeline_and_status" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 8 つの出来事を順に開き、「確認したと報告されていること」と「まだのこと」を自分の言葉で 1 行ずつ言ってみよう
-- 2. 「Lean の証明がチェッカーに受理された」ことと「論文の議論が正しい」ことは、同じ？ ちがうなら、どこがちがう？（13 で考える）
-- 3. 12 月 7 日の出来事だけ ○ になっているのはなぜ？
-- 4. この年表は 2026-12-16 に書いた。今日までに変わったことを自分で調べて、★ events0 に 1 つ足してみよう（出どころも書く）

-- ---- 自己テスト
-- 画面の大きさは 1280 × 800 として確かめる（p5.js 版と同じ）
selfTest :: [(String, Bool)]
selfTest =
  let days = map eDay events0
      ids = map eId events0
      skips = filter eSkip events0
      allTxt = concatMap (\e -> eClaim e ++ eChecked e ++ eOpen e) events0
      has sub str = any (isPrefixOfS sub) (suffixes str)
      lower = map (\ch -> if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch)
      inScreen k = let (px, _, ly, _) = eventPos0 1280 k in px >= 0 && px <= 1280 && ly > 90 && ly < 390
  in [ ("出来事は 8 つで、日付の順に並んでいる", length events0 == 8 && and (zipWith (<) days (drop 1 days)))
     , ("日付は全部 10 月 1 日〜12 月 20 日の中", all (\d -> d >= dayA0 && d <= dayB0) days)
     , ("どの出来事にも 3 段（主張・確認の報告・まだのこと）が書いてある", all (\e -> length (eClaim e) > 10 && length (eChecked e) > 5 && length (eOpen e) > 5) events0)
     , ("出来事の名前は重ならない", length ids == length (uniq ids))
     , ("「扱わない」印は 12 月 7 日の 1 つだけで、「未公開」と書いてある", length skips == 1 && map eId skips == ["dec07"] && any (has "unreleased" . eOpen) skips)
     , ("「証明された」「解決した」と言い切る文がない", not (any (\ph -> has ph (lower allTxt)) ["was proved", "were proved", "has been proved", "is proved", "solved", "shown to be correct"]))
     , ("ラベルの段は出来事と同じ数で、どの出来事の点も画面の中", length lane0 == length events0 && all inScreen [0 .. length events0 - 1])
     , ("最初に選ばれている出来事はそのまま（" ++ eId (at' events0 5 undefinedEv) ++ "）", wSel (World 5 []) == 5) ]
  where
    suffixes s = case s of
      [] -> [[]]
      (_ : t) -> s : suffixes t
    isPrefixOfS a b = take (length a) b == a
    uniq = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- ==================================================
-- ここから下は「読みくらべの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）か、正確な Integer・Rational。描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（二色刷り：あたたかい灰色の紙、黒に近い文字、コバルト = テンソルの証明の側、茜色 = テータの塔の証明の側）
type RGB = (Float, Float, Float)

paperc, ink, cobalt, madder, dimc, panelc, linec, okc, badc :: RGB
paperc = (233, 230, 224)                      -- 背景（紙）
ink = (30, 30, 34)                            -- 文字
cobalt = (0, 71, 171)                         -- テンソルの証明（OpenAI、12 月 11–12 日公開）の色
madder = (176, 40, 52)                        -- テータの塔の証明（Alpöge–Claude、11 月 20 日）の色
dimc = (108, 105, 100)
panelc = (246, 244, 239)
linec = (196, 192, 184)
okc = (36, 118, 80)
badc = (190, 96, 0)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 紙の背景（p5.js 版の paperBg）
paperBg :: Env -> Picture
paperBg env = Color (col paperc) (rectTL 0 0 (envW env) (envH env))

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


-- a 以上 b 以下の整数（p5.js 版の rndIntIn）
rndIntIn :: Int -> Int -> R Int
rndIntIn a b = fmap (a +) (rndInt (b - a + 1))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }
gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g
-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
          'κ' -> "kappa"; 'ϱ' -> "rho"; 'ρ' -> "rho"; 'ℓ' -> "l"; 'Π' -> "prod "; '∏' -> "prod "; '【' -> "["; '】' -> "]"
          'ö' -> "o"; 'é' -> "e"; '⌊' -> "floor("; '⌋' -> ")"; '⁴' -> "^4"; '₂' -> "2"; '“' -> "\""; '”' -> "\""; '’' -> "'"; '–' -> "-"; '—' -> "-"; '　' -> "  "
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

-- 確かさの段のラベル（[classical] [claimed] [reading]）を 1 行で
tierLine :: Env -> String -> Picture
tierLine env s = tierLineAt env s 30 84

tierLineAt :: Env -> String -> Float -> Float -> Picture
tierLineAt env s x y = Pictures [ say ln x (y + 18 * i2f i) 14 (col ink) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - x - 30) 14 s) ]

-- 枠つきのパネル（色を渡すと太い色の枠）
panelBoxC :: Float -> Float -> Float -> Float -> Maybe RGB -> Picture
panelBoxC x y w h mc = case mc of
  Nothing -> panelBox x y w h
  Just c -> Pictures [Color (col panelc) (rectTL x y w h), Color (col c) (frameTL 2 x y w h)]

-- 折り返した段落を描く（左揃え・BASELINE、行の間隔 lead）。次の行の y も返す
para :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> (Picture, Float)
para s x y w c sz lead =
  let ls = wrapText w (max 14 sz) s
  in (Pictures [ say ln x (y + i2f i * lead) (max 14 sz) (col c) | (i, ln) <- zip [0 :: Int ..] ls ], y + i2f (length ls) * lead)

paraP :: String -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
paraP s x y w c sz lead = fst (para s x y w c sz lead)

-- 中央揃えの note
noteC :: String -> Float -> Float -> RGB -> Float -> Picture
noteC s x y c sz = sayC s x y (max 14 sz) (col c)

-- 点 (mx, my) が長方形の中か
hitBox :: (Float, Float) -> Float -> Float -> Float -> Float -> Bool
hitBox (mx, my) x y w h = mx >= x && mx <= x + w && my >= y && my <= y + h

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
