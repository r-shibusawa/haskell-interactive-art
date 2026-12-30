-- ============================================
-- 10 かなを入れる ─ 12 のキーで五十音。1 めくり入力（フリック）：押して、い段は左・う段は上・え段は右・お段は下へはじく。2 何度も押す入力：「お」は 5 回押す。
-- 1 文字あたりの動きの数を KSPC（keystrokes per character）という。めくりはいつも 1 に近く、何度も押す入力は、段と、同じキーが続くかで変わる。
-- 右下は、かなを漢字に変えるときの候補の順番。よく使う順に並べると、候補を送る回数がいちばん少ない。時間と使う回数は、この教材で決めた模型。
-- 計算はかなのまま。画面だけ、ローマ字で書く（x のついた字は、小さいかな）。
-- 1・2 入れ方　← → 文　Z 候補の順番　N 別の使い方　キーを押す・はじく 自分で入れる　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', nub, permutations, sortBy)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

keysK :: [String]                             -- 真ん中・左・上・右・下 の順
keysK = ["あいうえお", "かきくけこ", "さしすせそ", "たちつてと", "なにぬねの", "はひふへほ", "まみむめも", "や　ゆ　よ", "らりるれろ", "*", "わをんー", "、。？！"]

tapT, flickT, moveT :: Double                 -- ★ 1 回押す・はじく・別のキーへ移る時間（秒）。この教材で決めた数
tapT = 0.2
flickT = 0.27
moveT = 0.13

texts :: [(String, String)]                   -- 文と、その意味（画面に出す英語）
texts = [("きょうはいいてんき", "nice weather today"), ("ねこがにわであそぶ", "a cat plays in the garden"), ("でんしゃがとおる", "a train goes by"), ("がっこうのさくら", "cherry trees at school"), ("おおきなあおいそら", "a big blue sky"), ("ぴかぴかのがらす", "shiny glass"), ("よるのほしをみる", "watching the stars at night")]

marks :: [(String, String, Int)]              -- もと、変わったあと、小さなキー（゛゜小）を押す回数
marks = [("かきくけこさしすせそたちつてとはひふへほ", "がぎぐげござじずぜぞだぢづでどばびぶべぼ", 1), ("はひふへほ", "ぱぴぷぺぽ", 2), ("あいうえおつやゆよ", "ぁぃぅぇぉっゃゅょ", 1)]

cands :: [(String, String, [(String, Double)])]   -- ★ かな、画面の字、候補（漢字の意味）と、使う割合（合成）
cands =
  [ ("こうえん", "ko u e n", [("lecture", 5), ("park", 12), ("show", 3), ("support", 2), ("fine play", 1)])          -- 講演・公園・公演・後援・好演
  , ("きかい", "ki ka i", [("instrument", 1), ("chance", 8), ("strange", 1), ("machine", 11), ("shogi world", 1)])    -- 器械・機会・奇怪・機械・棋界
  , ("かんじ", "ka n ji", [("organizer", 2), ("kanji letter", 7), ("feeling", 13), ("auditor", 1), ("smile", 1)]) ]   -- 幹事・漢字・感じ・監事・莞爾

orders :: [(String, RGB)]
orders = [("fixed order", skyb), ("most recent first", plum), ("most used first", copper)]

weights :: Int -> [Double]
weights k = let (_, _, c) = at' cands k ("", "", []) in map snd c

roma :: Char -> String                        -- かな 1 字 → 画面に出すローマ字
roma c = fromMaybe [c] (lookup c table)
  where table = zip "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをんーがぎぐげござじずぜぞだぢづでどばびぶべぼぱぴぷぺぽぁぃぅぇぉっゃゅょ、。？！" (words "a i u e o ka ki ku ke ko sa shi su se so ta chi tsu te to na ni nu ne no ha hi fu he ho ma mi mu me mo ya yu yo ra ri ru re ro wa wo n - ga gi gu ge go za ji zu ze zo da di du de do ba bi bu be bo pa pi pu pe po xa xi xu xe xo xtsu xya xyu xyo , . ? !")

romaS :: String -> String
romaS = unwords . map roma

-- ---- かな → 動きの列。動き = キーの番号と、はじく向き（0〜4）。9 = ゛゜小、-1 = 同じキーが続くときの「送り」
data Op = Op { opK, opD :: !Int }

charAt :: String -> Int -> Maybe Char         -- 空いている所（全角の空白）は Nothing
charAt r i = case drop i r of { (c : _) | i >= 0, c /= '　' -> Just c; _ -> Nothing }

splitK :: Char -> (Char, Int)                 -- 濁点や小さい字 → もとの字と、゛゜小 を押す回数
splitK ch = fromMaybe (ch, 0) (listToMaybe [ (at' a i ch, if ch == 'づ' then 2 else n) | (a, b, n) <- marks, Just i <- [elemIndex ch b] ])

encode :: Int -> String -> [Op]
encode way = go Nothing
  where
    go _ [] = []
    go prev (ch : rest) = ops ++ replicate m (Op 9 0) ++ go (Just (if m > 0 then 9 else k)) rest
      where
        (b, m) = splitK ch
        (k, i) = fromMaybe (0, 0) (listToMaybe [ (q, j) | (q, r) <- ixs keysK, q /= 9, Just j <- [elemIndex b r] ])
        turn = if k == 7 then at' [0, 0, 1, 1, 2] i 0 else i
        ops | way == 0 = [Op k i]
            | otherwise = [ Op (-1) 0 | prev == Just k ] ++ replicate (turn + 1) (Op k 0)

markNext :: Char -> Char                      -- ゛゜小 のキー：か→が→か、は→ば→ぱ→は、つ→っ→づ→つ、や→ゃ→や
markNext ch = case listToMaybe (filter (elem ch) rings) of
  Just r | Just i <- elemIndex ch r -> at' r ((i + 1) `mod` length r) ch
  _ -> ch
  where rings = "つっづ" : [ [a, b, c] | (a, b, c) <- zip3 "はひふへほ" "ばびぶべぼ" "ぱぴぷぺぽ" ] ++ [ [a, b] | (p, q, _) <- marks, (a, b) <- zip p q ]

decode :: Int -> [Op] -> String               -- 動きの列 → 文字（本物の入力機のように、1 つずつ受けとる）
decode way = go [] Nothing 0
  where
    go s _ _ [] = reverse s
    go s prev n (Op k d : rest)
      | k < 0 = go s Nothing n rest
      | k == 9 = go (case s of { (c : r) -> markNext c : r; [] -> [] }) Nothing n rest
      | way == 0 = go (maybe s (: s) (charAt (at' keysK k "") d)) (Just k) n rest
      | prev == Just k = let i = (n + 1) `mod` max 1 (length r1) in go (maybe s (: drop 1 s) (charAt r1 i)) (Just k) i rest
      | otherwise = go (maybe s (: s) (charAt r1 0)) (Just k) 0 rest
      where r1 = filter (/= '　') (at' keysK k "")

opTime :: Maybe Int -> Op -> Double           -- 1 つ前のキー → この動きの時間
opTime prev o = (if opD o > 0 then flickT else tapT) + (if isJust prev && prev /= Just (opK o) then moveT else 0)

timeOf :: [Op] -> Double
timeOf ops = sumOf (zipWith opTime (Nothing : map (Just . opK) ops) ops)

kspc :: Int -> (Double, Double)               -- 7 つの文の、1 文字あたりの動きの数と時間
kspc way = (sumOf (map (i2d . length) os) / n, sumOf (map timeOf os) / n)
  where { os = map (encode way . fst) texts; n = sumOf (map (i2d . length . fst) texts) }

-- ---- 候補の順番：3 つの並べ方で、えらぶまでに送った回数を合成の利用者で数える
data Sim = Sim { cv :: ![[Double]], recent, most :: ![Int] }   -- 並べ方ごとの平均の移り変わりと、終わったときの 2 つの順番

byCount :: [Int] -> [Int]
byCount cnt = map fst (sortBy (comparing (negate . snd)) (ixs cnt))

pickSim :: Int -> Int -> Int -> Sim
pickSim k seed n = withSeed (1010 + seed * 10 + k) (go 0 [0 .. 4] (replicate 5 0) [0, 0, 0] [])
  where
    w = weights k
    tot = sumOf w
    go i rec cnt acc out
      | i >= n = pure (Sim [ reverse (map (\r -> at' r j 0) out) | j <- [0 .. 2] ] rec (byCount cnt))
      | otherwise = do
          r <- rnd
          let { c = choose 0 (r * tot) w; pos = [c, idx c rec, idx c (byCount cnt)]; acc' = zipWith (\a p -> a + i2d (p + 1)) acc pos; row = map (/ i2d (i + 1)) acc'; cnt' = modifyAt c (+ 1) cnt }
          sumOf row `seq` go (i + 1) (c : filter (/= c) rec) cnt' acc' (row : out)
    choose j r (v : vs) | r - v >= 0 && j < 4 = choose (j + 1) (r - v) vs
    choose j _ _ = j :: Int
    idx c = fromMaybe 0 . elemIndex c

meanPos :: [Double] -> [Int] -> Double        -- 並び order のとき、えらぶ候補の平均の番号
meanPos w order = sumOf [ i2d (i + 1) * at' w c 0 / sumOf w | (i, c) <- ixs order ]

bestOrder :: [Double] -> [Int]
bestOrder w = map fst (sortBy (comparing (negate . snd)) (ixs w))

data Press = Press { pOp :: !Op, pAt, pLen :: !Double }

data World = World { way0, txt0, ord0, seed :: !Int, ops0 :: ![Op], done :: !Int, ph, clock :: !Double, press :: !(Maybe Press), own :: ![Op], hold :: !(Maybe (Op, (Float, Float))), sims :: ![Sim], auto :: !Bool }

start10 :: World
start10 = load (World 0 0 2 1 [] 0 0 0 Nothing [] Nothing (simsOf 1) True)

simsOf :: Int -> [Sim]
simsOf s = [ pickSim k s 200 | k <- [0 .. 2] ]

load :: World -> World
load w = w { ops0 = encode (way0 w) (fst (at' texts (txt0 w) ("", ""))), done = 0, ph = 0 }

main :: IO ()
main = runSketch (sketch "113-10 Entering kana" start10)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (concatMap (concat . cv) (sims start10))) >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "kana-flick" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | not (auto w0) || p > 0 = w
  | (o : _) <- drop (done w) (ops0 w) =
      let len = opTime (if done w > 0 then fmap opK (listToMaybe (drop (done w - 1) (ops0 w))) else Nothing) o in w { done = done w + 1, ph = len, press = Just (Press o (clock w) len) }
  | p < -1.6 = load (if way0 w == 0 then w { way0 = 1 } else w { way0 = 0, txt0 = (txt0 w + 1) `mod` length texts })
  | otherwise = w
  where { p = if auto w0 then ph w0 - dt else ph w0; w = w0 { clock = clock w0 + dt, ph = p } }

data Lay = Lay { lpx, lpy, lpw, lph, lu, lkx, lky :: !Float }   -- 入力機の置き場所、キーの幅と左上

layOf :: Env -> Lay
layOf env = Lay (x + 30) (y + 20) pw ph' u (x + 30 + (pw - 4 * u) / 2) (y + 20 + ph' - 4 * u - 18)
  where { (x, y, w, h) = plateOf env; ph' = h - 40; pw = min (w * 0.58) (ph' * 0.72); u = min ((pw - 30) / 4) ((ph' - 150) / 4) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { c = floor ((mx - lkx l) / lu l) :: Int; r = floor ((my - lky l) / lu l) :: Int; m = if auto w then w { auto = False, own = [], hold = Nothing } else w }
      in if c < 0 || c > 3 || r < 0 || r > 3 || c == 3 && r > 1 then w
         else if c == 3 && r == 0 then m { own = take (length (own m) - 1) (own m) }
         else m { hold = Just (Op (if c == 3 then -1 else r * 3 + c) 0, (mx, my)) }
  | motionOf ev = case hold w of
      Just (o, (a, b)) | way0 w == 0 && opK o /= 9 && opK o >= 0 ->
        let { (mx, my) = mouseP env; dx = mx - a; dy = my - b; d = if dist2 (dx, dy) (0, 0) < 18 then 0 else if abs dx > abs dy then (if dx < 0 then 1 else 3) else if dy < 0 then 2 else 4 } in w { hold = Just (o { opD = d }, (a, b)) }
      _ -> w
  | releaseOf ev = case hold w of
      Just (o, _) -> let q = own w ++ [o] in w { own = drop (length q - 80) q, hold = Nothing }
      Nothing -> w
  | otherwise = case k of
      Ch 'a' -> if auto w then w { auto = False, own = [] } else load w { auto = True }
      Ch 'r' -> start10
      Ch '1' -> (load w { way0 = 0 }) { own = [] }
      Ch '2' -> (load w { way0 = 1 }) { own = [] }
      Ch 'z' -> w { ord0 = (ord0 w + 1) `mod` 3 }
      Ch 'n' -> w { seed = seed w + 1, sims = simsOf (seed w + 1) }
      ArrL -> load w { txt0 = (txt0 w + n - 1) `mod` n }
      ArrR -> load w { txt0 = (txt0 w + 1) `mod` n }
      _ -> w
  where { l = layOf env; n = length texts }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Entering kana" "1 2 method   LEFT RIGHT sentence   Z order of candidates   N other habits   PRESS OR FLICK THE KEYS yourself   A auto   R restart   S save"
  , boardBox x y wd h (
      [ roundA 255 (4, 26, 32) 28 px py pw ph', roundA 255 (226, 242, 238) 14 (px + 12) (py + 14) (pw - 24) (ky - py - 28)
      , sayFit (if auto w then "wanted: " ++ romaS goal else "your own text") (px + 26) (py + 40) dimc 14 L (pw - 52), sayFit (romaS (lastN 11 txt) ++ (if odd (floorI (clock w * 1.5)) then " |" else "")) (px + 26) (py + 82) ink 27 L (pw - 52) ]
      ++ [ say ("(" ++ gloss ++ ")") (px + 26) (py + 116) teal 14 L | auto w ] ++ [ say "one group = one kana   (x... = small kana)" (px + 26) (py + 152) dimc 14 L ]
      ++ [ Pictures (glassKey (qx - u / 2 + 4) (qy - u / 2 + 4) (u - 8) (u - 8) (if lit k then 1 else 0) 12 : face k r qx qy) | (k, r) <- ixs keysK, let (qx, qy) = keyC k ]
      ++ [ Pictures [glassKey (kx + 3 * u + 4) (ky + r * u + 4) (u - 8) (u - 8) (if r == 1 && lit (-1) then 1 else 0) 12, say s (kx + 3.5 * u) (ky + (r + 0.5) * u + 6) ink (u * 0.2) C] | (s, r) <- [("delete", 0), ("next", 1)] ]
      ++ concat [ petals o ++ [ fingerAt (qx + dx * u * 0.7 * s + 6) (qy + dy * u * 0.7 * s + 16) True 1.2 ] | Just (o, s) <- [act], let { (qx, qy) = keyC (opK o); (dx, dy) = at' [(0, 0), (-1, 0), (0, -1), (1, 0), (0, 1)] (opD o) (0, 0) } ]
      -- ---- 右：動きの記録と、候補
      ++ [ sayFit (if way0 w == 1 then "2 press many times" else "1 flick") tx (y + 48) lemon 18 L tw, say ("kana " ++ show (length txt) ++ "   actions " ++ show (length ops)) tx (y + 78) pale 15 L
         , say ("KSPC = " ++ (if null txt then "..." else fmtN (i2d (length ops) / i2d (length txt)) 2)) tx (y + 106) lemon 20 L, sayFit (if auto w then "model time " ++ fmtN (timeOf ops) 1 ++ " s" else "your record (not saved)") tx (y + 132) pale 14 L tw ]
      ++ [ if opD o > 0 then turnAt (bx + 6) (y + 160) (at' [0, pi, -pi / 2, 0, pi / 2] (opD o) 0) [Color (colA 230 c) (Polygon [(7, 0), (-5, -6), (-5, 6)])] else dotA 230 c (bx + 6) (y + 160) 11
         | (i, o) <- ixs (lastN (floor (tw / 17)) ops), let { bx = tx + i2f i * 17; c = if opK o == 9 then (244, 160, 108) else if opK o < 0 then (190, 160, 214) else lemon } ]
      ++ [ say "dot = press   arrow = flick" tx (y + 190) pale 14 L, sayFit ("candidates for \"" ++ cName ++ "\"") tx cy pale 15 L tw, sayFit ("(" ++ fst (at' orders (ord0 w) ("", ink)) ++ ")") tx (cy + 22) lemon 14 L tw ]
      ++ [ Pictures [glassKey tx by tw 40 (if i == 0 then 0.9 else 0) 9, sayFit (show (i + 1) ++ "   " ++ nm) (tx + 12) (by + 27) ink 17 L (tw - 36 - b), roundA 255 teal 3 (tx + tw - 12 - b) (by + 15) b 10]
         | (i, c) <- ixs list, let { by = cy + 38 + i2f i * 46; (nm, q) = at' cs c ("", 0); b = tw * 0.34 * d2f q / 13 } ]
      ++ [ say "bar = how often it is used" tx (cy + 288) pale 14 L ])
  , say "all 7 sentences (calculated)" rx 114 ink 14.5 L ]
  ++ [ Pictures [sayFit s rx yy (if i == way0 w then copper else ink) 15 L 96, say ("KSPC " ++ fmtN a 2) (rx + 104) yy dimc 14 L, hbar (rx + 194) (yy - 10) (rw - 194) 10 (a / 4) c, say (fmtN t 2 ++ " s / kana") (rx + 104) (yy + 26) dimc 14 L, hbar (rx + 214) (yy + 16) (rw - 214) 10 (t / 1.2) c]
     | (i, (s, (a, t), c)) <- ixs [("1 flick", kspc 0, copper), ("2 repeat", kspc 1, plum)], let yy = 144 + 72 * i2f i ]
  ++ [ sayBox "More actions can still be faster when each one is short. Counting alone does not decide the time." rx 290 rw dimc
     , plotAxes g "number of conversions" ("\"" ++ cName ++ "\": mean number of the chosen candidate") [0, 100, 200] [1, 2, 3, 4] ]
  ++ [ drawCurve g c (if i == ord0 w then 4 else 2.5) (zip [0 ..] v) | (i, (v, (_, c))) <- ixs (zip (cv sim) orders) ]
  ++ [ dashA 255 2 okc 5 5 [(gx g, gY g best), (gx g + gw g, gY g best)], say ("smallest possible " ++ fmtN best 2) (gx g + 8) (gY g best + 18) okc 14 L
     , legend rx (gy g + gh g + 56) [ (c, s ++ "   " ++ fmtN (at' v 199 0) 2) | ((s, c), v) <- zip orders (cv sim) ], autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    Lay px py pw ph' u kx ky = layOf env
    ops = if auto w then take (done w) (ops0 w) else own w
    txt = decode (way0 w) ops
    (goal, gloss) = at' texts (txt0 w) ("", "")
    lastN n v = drop (length v - n) v
    cd = txt0 w `mod` 3
    (_, cName, cs) = at' cands cd ("", "", [])
    sim = at' (sims w) cd (Sim [] [] [])
    list = at' [[0 .. 4], recent sim, most sim] (ord0 w) []
    best = meanPos (weights cd) (bestOrder (weights cd))
    keyC k = if k < 0 then (kx + 3.5 * u, ky + 1.5 * u) else (kx + (i2f (k `mod` 3) + 0.5) * u, ky + (i2f (k `div` 3) + 0.5) * u)
    act | auto w = case press w of { Just p | clock w - pAt p < pLen p * 0.8 -> Just (pOp p, d2f (smooth01 ((clock w - pAt p) / (pLen p * 0.5)))); _ -> Nothing }
        | otherwise = fmap (\(o, _) -> (o, 1)) (hold w)
    lit k = maybe False ((== k) . opK . fst) act
    face k r qx qy
      | k == 9 = [ say "dakuten" qx (qy - 2) ink 15 C, say "/ small" qx (qy + 17) ink 15 C ]
      | way0 w == 0 = say (roma (at' r 0 ' ')) qx (qy + u * 0.07) ink (u * 0.22) C : [ say (roma c) (qx + a * u) (qy + b * u) teal 14 C | (d, a, b) <- [(1, -0.32, 0.06), (2, 0, -0.24), (3, 0.32, 0.06), (4, 0, 0.38)], Just c <- [charAt r d] ]
      | otherwise = [ say (roma (at' r 0 ' ')) qx (qy + u * 0.08) ink (u * 0.27) C, say ("up to " ++ show (length (filter (/= '　') r))) qx (qy + u * 0.34) teal 14 C ]
    petals o
      | way0 w /= 0 || opK o == 9 || opK o < 0 = []
      | otherwise = [ Pictures [glassKey (qx + a * u * 0.82 - u * 0.32) (qy + b * u * 0.82 - u * 0.32) (u * 0.64) (u * 0.64) (if i == opD o then 1 else 0) 10, say (roma c) (qx + a * u * 0.82) (qy + b * u * 0.82 + u * 0.09) ink (u * 0.26) C]
                    | (i, a, b) <- [(1, -1, 0), (2, 0, -1), (3, 1, 0), (4, 0, 1)], Just c <- [charAt (at' keysK (opK o) "") i] ]
      where (qx, qy) = keyC (opK o)
    tx = px + pw + 26
    tw = x + wd - tx - 20
    cy = y + 250
    g = G (rx + 34) 366 (rw - 40) (max 90 (envH env * 0.24)) 0 200 1 4

-- ---------- やってみよう ----------
-- 1. キーを押して、左・上・右・下へはじいてみよう。「あおいそら」を 1 と 2 の両方で入れると、動きは何回ずつ？
-- 2. 2 では「おおきな」の「おお」に、なぜ「送り」（next）がいる？ めくり入力では？
-- 3. Z で候補の順番を変えよう。「最近使った順」が得なのは、どんな使い方のとき？
-- 4. ★ flickT を大きくする（はじくのが苦手な人・手袋）と、どちらの入れ方が速い？ 全部の人に 1 つの入れ方でよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どのかなも（" ++ show (length uniq) ++ " 字）、2 つの入れ方で入れて、もとの字にもどる", length uniq > 70 && all (\c -> back 0 [c] && back 1 [c]) uniq)
  , ("7 つの文も、そのままもどる", all (\(s, _) -> back 0 s && back 1 s) texts)
  , ("゛゜小 のない文では、めくり入力の KSPC はちょうど 1。が は 2、ぱ は 3 回", n 0 "あおいそら" == 5 && n 0 "が" == 2 && n 0 "ぱ" == 3)
  , ("何度も押す入力は、あ 1 回・お 5 回・「おお」は送りを入れて 11 回", n 1 "あ" == 1 && n 1 "お" == 5 && n 1 "おお" == 11)
  , ("どの字でも、めくり入力の動きの数は、何度も押す入力より多くならない", all (\c -> n 0 [c] <= n 1 [c]) uniq && fst (kspc 0) < fst (kspc 1))
  , ("候補の並べ方 120 通りを全部調べても、「よく使う順」の平均の番号が最小", length perms == 120 && and [ meanPos w q >= meanPos w (bestOrder w) - 1e-12 | w <- map weights [0 .. 2], q <- perms ])
  , ("使ううちに、数えて並べる方法は、最小の値に近づく（1000 回で +0.25 以内。3 つのことばとも）", and [ e2 - m < 0.25 && e2 > m - 0.25 && e2 <= at' (at' e 0 []) 999 0 | k <- [0 .. 2], let { w = weights k; m = meanPos w (bestOrder w); e = cv (pickSim k 4 1000); e2 = at' (at' e 2 []) 999 9 } ]) ]
  where
    uniq = nub (filter (`notElem` "　*") (concat keysK) ++ concat [ b | (_, b, _) <- marks ])
    back way s = decode way (encode way s) == s
    n way = length . encode way
    perms = permutations [0 .. 4]

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
