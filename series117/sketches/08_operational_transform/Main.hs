-- ============================================
-- 08 同じ文を同時に書く ─ 2 人が、離れた画面で同じ張り紙を書く。自分の画面はすぐ変わり、相手の操作は遅れてとどく。
-- 「2 文字めに入れる」という場所の数は、相手が先に直していると、ずれてしまう。そのまま使うと、2 つの画面が食い違う。
-- とどいた操作の場所を、自分のまだとどいていない操作に合わせて直す（操作変換）。待っている自分の操作のほうも、同時に直すのが大事。
-- 文は日本語のかな（1 ます = 1 字）。画面では、1 字ずつローマ字で見せる。
-- 1〜3 方法　N 2 人が同時に書く　← → 届くまでの時間　SPACE 自動で書くのを止める・動かす　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', mapAccumL, sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways, names :: [String]
ways = ["use it as it is", "fix only what arrives", "fix both (operational transform)"]
names = ["Hana", "Sora"]

colW :: Int -> RGB
colW i = at' [coral, sora] i ink

startS :: String                              -- ★ はじめの文（春の朝市に来てね = come to the spring market）
startS = "はるのあさいちにきてね"

putS :: [String]                              -- 2 人が入れる字（花と種もあるよ、焼きたてパンどうぞ）
putS = ["はなとたねもあるよ", "やきたてパンどうぞ"]

maxLen :: Int
maxLen = 20

-- ---- 操作：入れる・消す・何もしない、場所、字、だれ
data K = Ins | Del | Nop deriving Eq
data Op = Op { oK :: !K, oP :: !Int, oC :: !Char, oS :: !Int } deriving Eq

doOp :: String -> Op -> String
doOp s o = case oK o of
  Nop -> s
  Ins -> let (a, b) = splitAt (oP o) s in a ++ oC o : b
  Del -> let (a, b) = splitAt (oP o) s in a ++ drop 1 b

fit :: Op -> Op -> Op                         -- 操作 a を、b が先に起きたあとの文に合わせて直す
fit a b = case (oK a, oK b) of
  (Nop, _) -> a
  (_, Nop) -> a
  (Ins, Ins) -> if oP a < oP b || (oP a == oP b && oS a < oS b) then a else to 1     -- 同じ場所に入れたら、番号の小さい人の字が左
  (Del, Ins) -> if oP a < oP b then a else to 1
  (Ins, Del) -> if oP a <= oP b then a else to (-1)
  (Del, Del) | oP a < oP b -> a
             | oP a > oP b -> to (-1)
             | otherwise -> a { oK = Nop }                                              -- 同じ字を 2 人で消したら、2 度めは何もしない
  where to d = a { oP = oP a + d }

data Site = Site { sId :: !Int, sTxt :: !String, sent, got :: !Int, waitQ :: ![(Op, Int)] }     -- 出した数、受けた数、相手にまだとどいていない（かもしれない）自分の操作
data Letter = Letter { lOp :: !Op, lN, lSeen :: !Int }     -- 手紙：操作、何通めか、相手の操作をいくつ見たか

site :: Int -> String -> Site
site i s = Site i s 0 0 []

write :: Site -> Op -> (Site, Letter)         -- 自分の画面はすぐ変える
write q o = (q { sTxt = doOp (sTxt q) o, sent = sent q + 1, waitQ = waitQ q ++ [(o, sent q)] }, Letter o (sent q) (got q))

readL :: Int -> Site -> Letter -> (Site, Op)  -- 相手の手紙が来た。相手がもう見た自分の操作は、待ちからはずす
readL way q m = (q { sTxt = doOp (sTxt q) o, got = got q + 1, waitQ = ws }, o)
  where
    w0 = [ w | w@(_, n) <- waitQ q, n >= lSeen m ]
    (o, ws) = if way == 0 then (lOp m, w0) else mapAccumL (\b (a, n) -> (fit b a, (if way == 2 then fit a b else a, n))) (lOp m) w0

pick :: Site -> Double -> Rand Op             -- 合成の書き手
pick q r
  | n > 6 && (r < 0.42 || n >= maxLen) = fmap (\p -> Op Del p ' ' (sId q)) (rndInt n)
  | otherwise = do { p <- rndInt (n + 1); c <- rndInt (length mine); pure (Op Ins p (at' mine c 'は') (sId q)) }
  where { n = length (sTxt q); mine = at' putS (sId q) "は" }

trial :: Int -> Int -> Int -> Bool             -- 画面なしの試し：両方が書き、手紙はばらばらの速さで（同じ人の手紙は順番どおりに）とどく。最後に同じ文なら True
trial seed way rounds = let ((a, qa), (b, qb)) = withSeed seed (foldM turnR ((site 0 "あいうえ", []), (site 1 "あいうえ", [])) [1 .. rounds]) in done a qa == done b qb
  where
    done q box' = sTxt (foldl' (\s m -> fst (readL way s m)) q box')
    turnR st@(a, b) _ = do
      s <- rndInt 2
      u <- rnd
      let { (me, box0) = if s == 0 then a else b; (you, box1) = if s == 0 then b else a; out p q = if s == 0 then (p, q) else (q, p) }
      if u < 0.5 then do { r <- rnd; o <- pick me r; let { (me', m) = write me o }; pure (out (me', box0) (you, box1 ++ [m])) }
        else pure (case box0 of { (m : rest) -> out (fst (readL way me m), rest) (you, box1); _ -> st })

tries :: [Int]                                -- 方法ごとの、200 回のうち食い違った回数
tries = [ length [ () | i <- [0 .. 199], not (trial (9000 + i) k 24) ] | k <- [0 .. 2] ]

data Mail = Mail { mL :: !Letter, mFrom :: !Int, mT :: !Double }
data Pulse = Pulse { pS :: !Int, pO :: !Op, pRaw :: !(Maybe Op), pOld :: !String, pT :: !Double }     -- 画面で起きたこと（pRaw = 相手から来たときの、直す前の操作）
data World = World
  { way0 :: !Int, delay0 :: !Double, pad0, pad1 :: !Site, mail :: ![Mail], clock :: !Double, turn :: !Int, busy :: !Bool, rest :: !Double, seed0 :: !Int
  , story :: !(Maybe (String, Op, Op)), split0 :: !Int, pulse :: ![Pulse], rng :: !Rng, auto :: !Bool }

clear :: World -> World
clear w = w { rng = rngOf (800 + seed0 w), pad0 = site 0 startS, pad1 = site 1 startS, mail = [], pulse = [], turn = 0, rest = 0.8, story = Nothing }

start08 :: World
start08 = clear (World 2 1.6 (site 0 "") (site 1 "") [] 0 0 True 0 1 Nothing 0 [] (rngOf 1) True)

main :: IO ()
main = runSketch (sketch "117-08 Writing the same text together" start08)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "operational-transform" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

padOf :: Int -> World -> Site
padOf i w = if i == 0 then pad0 w else pad1 w

setPad :: Int -> Site -> World -> World
setPad i s w = if i == 0 then w { pad0 = s } else w { pad1 = s }

both :: World -> World                        -- 2 人が、相手を待たずに書く
both w0 = w2 { turn = turn w0 + 1, story = st }
  where
    ((q0, q1), g) = runRand (do { let { d = rndInt (if turn w0 `mod` 3 == 2 then 2 else 1) }; a <- d; b <- d; pure (a + 1, b + 1) }) (rng w0)
    w1 = foldl' (one 0) w0 { rng = g } [0 .. q0 - 1]
    w2 = foldl' (one 1) w1 [0 .. q1 - 1]
    one s w i =
      let { p = padOf s w; (o, g') = runRand (rnd >>= pick p) (rng w); (p', m) = write p o }
      in (setPad s p' w) { rng = g', mail = mail w ++ [Mail m s (-0.35 * i2d i)], pulse = pulse w ++ [Pulse s o Nothing (sTxt p) 0] }
    st = case (mail w2, reverse (pulse w2)) of
      ([a, b], p : q : _) | q0 == 1, q1 == 1, mFrom a == 0, mFrom b == 1, pOld p == pOld q -> Just (pOld p, lOp (mL a), lOp (mL b))
      _ -> story w0

step :: Double -> World -> World
step dt w0
  | not (null (mail w3)) = w3
  | rest w4 > 0 || not (busy w4) = w4
  | not same && turn w4 > 2 = (clear w4 { split0 = split0 w4 + 1, seed0 = seed0 w4 + 1 }) { rest = 0.5 }
  | otherwise = (both w4) { rest = if same then 1.8 else 2.4 }
  where
    t = clock w0 + dt
    k = at' [0, 2, 1, 2] (phase t 13 4) 0
    w1 | not (auto w0) = w0
       | k /= way0 w0 = clear w0 { clock = t, way0 = k, seed0 = seed0 w0 + 1 }
       | otherwise = w0 { clock = t }
    ms = [ m { mT = mT m + dt } | m <- mail w1 ]
    w2 = foldl' arrive w1 { mail = [ m | m <- ms, mT m < delay0 w1 ] } [ m | m <- ms, mT m >= delay0 w1 ]
    arrive w m = let { to = 1 - mFrom m; (p, o) = readL (way0 w) (padOf to w) (mL m) } in (setPad to p w) { pulse = pulse w ++ [Pulse to o (Just (lOp (mL m))) "" 0] }
    ps = [ p { pT = pT p + dt } | p <- pulse w2, pT p + dt < 2.6 ]
    w3 = w2 { pulse = drop (length ps - 8) ps }
    w4 = w3 { rest = rest w3 - dt }
    same = sTxt (pad0 w4) == sTxt (pad1 w4)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w wayTo (chipHit ways p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start08
      Ch 'n' -> if length (mail m) < 8 then both m else m
      ArrR -> m { delay0 = min 4 (delay0 w + 0.4) }
      ArrL -> m { delay0 = max 0.4 (delay0 w - 0.4) }
      Spc -> m { busy = not (busy w) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> wayTo (digitOf k - 1)
      _ -> w
  where
    m = w { auto = False }
    wayTo c = clear m { way0 = c, seed0 = seed0 w + 1, split0 = 0 }

ro :: Char -> String                          -- 1 字の読み
ro c = concat (romaji noKanji [c])

sayOp :: Op -> String
sayOp o = case oK o of { Nop -> "do nothing"; Ins -> "insert \"" ++ ro (oC o) ++ "\" at " ++ show (oP o + 1); Del -> "delete letter " ++ show (oP o + 1) }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Writing the same text together" "1-3 method   N both write at once   LEFT RIGHT delivery time   SPACE stop / go on writing   A auto   R restart   S save"
  , drawChips ways (way0 w), drawPad w 0 30 y pw top, drawPad w 1 (envW env - 30 - pw) y pw top, drawWire w (30 + pw) y (envW env - 60 - 2 * pw) top
  , drawDiamond w 30 (y + top + 16) dw (h - top - 16), drawWhy w (46 + dw) (y + top + 16) ((envW env - 76) * 0.38) (h - top - 16)
  , note env "The writers are synthetic. With 3 or more, someone (a server) must also decide who was first.", autoBadge env (auto w), drawSelfTest env ]
  where { (y, h) = (126, envH env - 172); top = h * 0.55; pw = (envW env - 60) * 0.35; dw = (envW env - 76) * 0.62 }

drawPad :: World -> Int -> Float -> Float -> Float -> Float -> Picture
drawPad w i x y wd h = Pictures (
  [ sheet x y wd h (at' names i "" ++ "'s screen") (colW i), markShape (if i == 1 then 1 else 4) (x + wd - 46) (y + 22) 9 (colW i) ]
  ++ concat [ [ roundA 255 (if diff then (250, 214, 204) else if hot then hima else (244, 238, 226)) 5 (cx + 2) (cy + 2) (cs - 4) (cs - 4) ] ++ [ seg 255 2 aka (cx + 8) (cy + cs - 7) (cx + cs - 8) (cy + cs - 7) | diff ]
                ++ [ say (ro c) (cx + cs / 2 + 2) (cy + cs / 2 + 14) ink 21 C, say (show (k + 1)) (cx + 6) (cy + 16) dimc 14 L ]
            | (k, c) <- ixs s, let { cx = x0 + i2f (k `mod` 6) * cs; cy = y + 46 + i2f (k `div` 6) * cs; hot = maybe False (\p -> pT p < 1 && oK (pO p) == Ins && oP (pO p) == k) lst; diff = null (mail w) && take 1 (drop k o2) /= [c] } ]
  ++ (case lst of
        Just p | Just r <- pRaw p -> [ say ("from the other: " ++ sayOp r) (x + 18) (y + h - 38) ink 15 L, say (if way0 w == 0 then "-> used as it is" else if pO p == r then "-> no need to fix" else "-> fixed: " ++ sayOp (pO p)) (x + 18) (y + h - 15) (if way0 w > 0 then okc else badc) 15 L ]
               | otherwise -> [ say ("own: " ++ sayOp (pO p)) (x + 18) (y + h - 38) ink 15 L ]
        _ -> []))
  where
    s = sTxt (padOf i w)
    o2 = sTxt (padOf (1 - i) w)
    cs = min 58 ((wd - 36) / 6)
    x0 = x + (wd - 6 * cs) / 2
    lst = listToMaybe (reverse [ p | p <- pulse w, pS p == i ])

drawWire :: World -> Float -> Float -> Float -> Float -> Picture     -- 行きかう手紙
drawWire w x y wd h = Pictures (
  [ arrowTo (x + 12) ya (x + wd - 12) ya (mixCol (colW 0) kami 0.3) 3, arrowTo (x + wd - 12) yb (x + 12) yb (mixCol (colW 1) kami 0.3) 3 ]
  ++ concat [ [ roundA 50 (60, 46, 30) 5 (px - 54) (py - 18) 112 42, roundA 255 kami 5 (px - 56) (py - 22) 112 42, frameR 2.5 c 5 (px - 56) (py - 22) 112 42, lineP 2.5 c [(px - 56, py - 22), (px, py - 6), (px + 56, py - 22)]
                , say (if oK o == Ins then "\"" ++ ro (oC o) ++ "\" at " ++ show (oP o + 1) else "delete " ++ show (oP o + 1)) px (py + 14) ink 14 C ]
            | m <- mail w, mT m >= 0, let { o = lOp (mL m); c = colW (mFrom m); u = d2f (mT m / delay0 w) * (wd - 120); (px, py) = if mFrom m == 1 then (x + wd - 60 - u, yb) else (x + 60 + u, ya) } ]
  ++ [ roundA 255 (if not quiet then kami else if same then mori else aka) 8 (x + 24) (yy - 24) (wd - 48) 40, say (if not quiet then "letters on the way" else if same then "same text" else "x  they differ") (x + wd / 2) (yy + 3) (if quiet then kami else ink) 18 C
     , say ("delivery " ++ fmtN (delay0 w) 1 ++ " s") (x + wd / 2) (yy + 42) ink 14 C, say ("differed " ++ show (split0 w) ++ " times so far") (x + wd / 2) (yy + 64) dimc 14 C ])
  where
    (ya, yb, yy) = (y + h * 0.3, y + h * 0.52, y + h * 0.76)
    quiet = null (mail w)
    same = sTxt (pad0 w) == sTxt (pad1 w)

drawDiamond :: World -> Float -> Float -> Float -> Float -> Picture  -- 同時に起きた 2 つの操作の、2 つの順番
drawDiamond w x y wd h = Pictures (sheet x y wd h "Do both orders reach the same text? (top: Hana first, bottom: Sora first)" hima : case story w of
  Nothing -> [say "When each writes one letter, the two paths appear here" (x + 20) (y + h / 2) dimc 14 L]
  Just (base, a, b) ->
    let { fx = way0 w > 0; b1 = if fx then fit b a else b; a1 = if fx then fit a b else a; sa = doOp base a; sb = doOp base b; ea = doOp sa b1; eb = doOp sb a1; bad = ea /= eb; pre = if fx then "fixed: " else ""; ca = mixCol coral ink 0.45; cb = mixCol sora ink 0.3 }
    in [ arrowTo (x0 + bw * 0.6) (cy - 24) x1 (cy - dy + 2) (colW 0) 3, arrowTo (x0 + bw * 0.6) (cy + 24) x1 (cy + dy - 2) (colW 1) 3, arrowTo (x1 + bw) (cy - dy) x2 (cy - dy) (colW 1) 3, arrowTo (x1 + bw) (cy + dy) x2 (cy + dy) (colW 0) 3
       , bx base x0 cy False, bx sa x1 (cy - dy) False, bx sb x1 (cy + dy) False, bx ea x2 (cy - dy) bad, bx eb x2 (cy + dy) bad
       , say (sayOp a) (x1 + bw / 2) (cy - dy + 40) ca 14 C, say (sayOp b) (x1 + bw / 2) (cy + dy - 30) cb 14 C, sayFit (pre ++ sayOp b1) (x2 + bw / 2) (cy - dy + 40) cb 14 C bw, sayFit (pre ++ sayOp a1) (x2 + bw / 2) (cy + dy - 30) ca 14 C bw
       , say (if bad then "different" else "same") (x2 + bw / 2) (cy + 6) (if bad then badc else okc) 17 C ])
  where
    (cy, dy, bw) = (y + h * 0.57, h * 0.28, wd * 0.29)
    (x0, x1, x2) = (x + 14, x + wd * 0.35, x + wd * 0.69)
    bx s px py bad = Pictures (roundA 255 (if bad then (250, 214, 204) else (244, 238, 226)) 6 px (py - 23) bw 46 : [ sayFit (concatMap ro l) (px + bw / 2) (py + dyL) ink 15 C (bw - 12) | (l, dyL) <- if length s > 11 then [(take 10 s, -4), (drop 10 s, 16)] else [(s, 5)] ])

drawWhy :: World -> Float -> Float -> Float -> Float -> Picture
drawWhy w x y wd h = Pictures (
  sheet x y wd h "How often they differed in 200 seeded trials" mori
  : [ Pictures [say s (x + 18) (yy + 4) (if k == way0 w then aka else ink) 14 L, hbar (x + 18) (yy + 11) (wd - 120) 11 (i2d r / 200) (if k == 2 then mori else coral), say (show r) (x + wd - 40) (yy + 20) (if r > 0 then badc else okc) 15 R] | (k, (s, r)) <- ixs (zip ways tries), let yy = y + 48 + i2f k * 40 ]
  ++ [ sayBox (at' ["The number for the place is already old. On the other screen it points at a different letter.", "One at a time, it works. When two come in a row, the waiting own operation is old too, and slips.", "The arriving operation and the waiting own ones are fixed to fit each other."] (way0 w) "") (x + 18) (y + 188) (wd - 36) ink ])

-- ---------- やってみよう ----------
-- 1. 1 の方法で、食い違わないのはどんなとき？（場所のはなれ方を見よう）
-- 2. N を続けて何度も押すと、2 の方法はいつ食い違う？
-- 3. 2 人が同じ場所に字を入れたら、どちらの字が左に来る？ そう決めないと何が起きる？
-- 4. ★ fit の「oP a == oP b && oS a < oS b」を「oP a == oP b」だけにすると、自己テストはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同時の 2 つの操作は、どちらを先にしても同じ文になる（4 字までの全部の組。同じ場所も含む）", and [ doOp (doOp s a) (fit b a) == doOp (doOp s b) (fit a b) | (s, a, b) <- two ] && n == 165 && length [ () | (_, a, b) <- two, oP a == oP b ] > 20)
  , ("そのまま使うと、半分より多くの組で食い違う", 2 * length [ () | (s, a, b) <- two, doOp (doOp s a) b /= doOp (doOp s b) a ] > n)
  , ("手紙がばらばらにとどく 200 回の試し：両方を直せば、食い違いは 0", at' tries 2 1 == 0)
  , ("来た操作だけ直すと、食い違いが残る。そのままだと、もっと多い", at' tries 1 0 > 0 && at' tries 0 0 > at' tries 1 0)
  , ("3 つずつ続けて入れても、2 人の字は 1 つも消えない", and [ keep (400 + i) | i <- [0 .. 59] ])
  , ("3 人めの操作は、直す順番で答えが変わる組がある（だから、この道具は 2 人用）", or [ doOp t (fit (fit c a) (fit b a)) /= doOp t (fit (fit c b) (fit a b)) | s <- ["あい", "あいう"], a <- ops s 0 'X', b <- ops s 1 'Y', c <- ops s 2 'Z', let t = doOp (doOp s a) (fit b a) ])
  , ("同じ字を 2 人が消しても、1 回だけ消える", null (sTxt (fst (readL 2 (site 0 "あ") (Letter (Op Del 0 ' ' 1) 0 0)))) && oK (fit (Op Del 2 ' ' 0) (Op Del 2 ' ' 1)) == Nop) ]
  where
    ops s w c = [ Op Ins p c w | p <- [0 .. length s] ] ++ [ Op Del p ' ' w | p <- [0 .. length s - 1] ]
    two = [ (s, a, b) | s <- ["", "あ", "あい", "あいう", "あいうえ"], a <- ops s 0 'X', b <- ops s 1 'Y' ]
    n = length two
    keep seed =
      let { ins q c = fmap (\p -> write q (Op Ins p c (sId q))) (rndInt (length (sTxt q) + 1))
          ; (p0, p1, as, bs) = withSeed seed (foldM (\(a, b, la, lb) (c, d) -> do { (a', m) <- ins a c; (b', m') <- ins b d; pure (a', b', la ++ [m], lb ++ [m']) }) (site 0 "あいう", site 1 "あいう", [], []) (zip "XYZ" "PQR"))
          ; end q ms = sTxt (foldl' (\s m -> fst (readL 2 s m)) q ms); (ta, tb) = (end p0 bs, end p1 as) }
      in ta == tb && sort ta == sort "あいうXYZPQR"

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> [Box]
chipBoxes items = [ (l, 84, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) 30 ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Picture       -- 札を左から並べる（sel = 選んでいる番号。0 から）
drawChips items sel = Pictures [ Pictures [ roundA 255 (if i == sel then mori else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items)) ]

chipHit :: [String] -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items), inBox p b ]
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
-- ---- かなの読み：画面の文字は ASCII だけなので、字を 1 つずつローマ字にする
kanaTab :: [(Char, String)]
kanaTab = zip "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをんーがぎぐげござじずぜぞだぢづでどばびぶべぼぱぴぷぺぽゃゅょ、。゛？［］"
  (words "a i u e o ka ki ku ke ko sa shi su se so ta chi tsu te to na ni nu ne no ha hi fu he ho ma mi mu me mo ya yu yo ra ri ru re ro wa o n - ga gi gu ge go za ji zu ze zo da ji zu de do ba bi bu be bo pa pi pu pe po ya yu yo , . \" ? [ ]")

hiraOf :: Char -> Char                        -- カタカナ → ひらがな
hiraOf c = if c >= 'ァ' && c <= 'ヶ' then toEnum (fromEnum c - 0x60) else c

-- 1 字ごとの読み（kanji = 漢字の読みの表。前の字、その字、次の字から決める）。きょ → k + yo、っ → 次の字のはじめの音、ことばの終わりの「は」→ wa
romaji :: (Char -> Char -> Char -> Maybe String) -> String -> [String]
romaji kanji s = go ' ' s
  where
    go _ [] = []
    go p (c : r) = one p c r : go c r
    base p c n = fromMaybe (fromMaybe [c] (kanji p c n)) (lookup (hiraOf c) kanaTab)
    one p c r
      | c == 'っ' || c == 'ッ' = case r of { (d : q) | (a : _) <- base c d (nxt q) -> if a == 'c' then "t" else [a]; _ -> "" }
      | c == 'は' && p /= ' ' && all (`elem` "、。") r = "wa"
      | hiraOf c `elem` "ゃゅょ" = drop (if hiraOf p `elem` "しちじ" then 1 else 0) (base p c (nxt r))
      | (d : _) <- r, hiraOf d `elem` "ゃゅょ" = let b = base p c d in take (length b - 1) b
      | otherwise = base p c (nxt r)
    nxt q = case q of { (d : _) -> d; _ -> ' ' }

noKanji :: Char -> Char -> Char -> Maybe String
noKanji _ _ _ = Nothing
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
