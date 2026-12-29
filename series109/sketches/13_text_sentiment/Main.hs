-- ============================================
-- 13 文の気分を数える ─ ことばの点数表と、「〜ない」の打ち消しだけで、短い文に点をつける。どこまで合って、どこで間違える？
--   文の点数 = 見つけたことばの点数の合計。すぐ後ろに「ない」があれば、直前のことばの点数の符号を反対にする
-- ← →（クリック） 文　N 打ち消しを使う・使わない　↑↓ 打ち消しの強さ　1〜4 種類で選ぶ　A 自動　R 最初から　S 画像を保存
-- （文も点数表も「作者のつもり」も、この教材のために作ったもの。だれかの本当の気持ちを当てるものではない）
-- 計算は日本語の文のまま行い、画面にはローマ字と英語の意味を出す
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', isPrefixOf, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

dict :: [(String, Double)]                    -- ★ ことばの点数表（−3〜3）
dict =
  [ ("楽しい", 2), ("楽しく", 2), ("楽しかった", 2), ("うれしい", 2), ("うれしく", 2), ("好き", 2), ("おいしい", 2), ("おいしく", 2), ("最高", 3), ("すてき", 2), ("きれい", 1), ("おもしろい", 2), ("おもしろく", 2), ("感謝", 2)
  , ("つまらない", -2), ("こわい", -2), ("こわく", -2), ("かなしい", -2), ("かなしく", -2), ("悪い", -2), ("悪く", -2), ("ひどい", -3), ("まずい", -2), ("まずく", -2), ("さびしい", -2), ("遅刻", -1), ("苦手", -1) ]

nots :: [String]                              -- 打ち消し
nots = ["ない", "なかった", "なくて", "ません"]

reach :: Int                                  -- ★ 打ち消しがとどく文字数
reach = 4

data Txt = Txt { tStr :: String, tMean :: !Double, tKind :: !Int, tRoma :: [String], tEng :: String }    -- 文、作者のつもり（+1 明るい、−1 暗い）、種類、切ったことばのローマ字、英語の意味

texts :: [Txt]                                -- ★ 文を足すときは、ローマ字を、切れ目ごとに分けて書く
texts =
  [ Txt "この本は楽しい" 1 0 ["kono hon wa", "tanoshii"] "This book is fun"
  , Txt "花がきれいで、友だちも好きだ" 1 0 ["hana ga", "kirei", "de, tomodachi mo", "suki", "da"] "The flowers are pretty, and I like my friends too"
  , Txt "つまらない話だった" (-1) 0 ["tsumaranai", "hanashi datta"] "It was a boring story"
  , Txt "スープがおいしくない" (-1) 1 ["suupu ga", "oishiku", "nai"] "The soup is not tasty"
  , Txt "悪くない考えだ" 1 1 ["waruku", "nai", "kangae da"] "It is not a bad idea"
  , Txt "ちっともこわくなかったよ" 1 1 ["chittomo", "kowaku", "nakatta", "yo"] "It was not scary at all"
  , Txt "おもしろくないわけではない" 1 1 ["omoshiroku", "nai", "wake de wa", "nai"] "It is not that it is not interesting"
  , Txt "また遅刻？ さすが、最高だね" (-1) 2 ["mata", "chikoku", "? sasuga,", "saikou", "da ne"] "Late again? Well done, you are the best"
  , Txt "楽しいと聞いていたのに" (-1) 3 ["tanoshii", "to kiite ita noni"] "But they told me it was fun..."
  , Txt "こわいけれど、もう一度乗りたい" 1 3 ["kowai", "keredo, mou ichido noritai"] "It is scary, but I want to ride it again"
  , Txt "感謝しかない" 1 3 ["kansha", "shika", "nai"] "I feel nothing but gratitude"
  , Txt "雨の音を聞きながら本を読んだ" 1 3 ["ame no oto wo kikinagara hon wo yonda"] "I read a book, listening to the rain" ]

kinds :: [String]                             -- そのまま・打ち消し・皮肉・文脈
kinds = ["plain", "negation", "irony", "context"]

data Kind = Hit | Not | Etc deriving Eq

data Tok = Tok { kW :: String, kKind :: !Kind, kAt :: !Int, kBase, kVal :: !Double, kFlips :: !Int, kUsed :: !Bool }    -- ことば、種類、場所、もとの点、いまの点、反対にした回数、使った打ち消しか

data World = World { autoOn :: !Bool, cur :: !Int, neg :: !Bool, str, tm, age :: !Double }    -- 文、打ち消しを使うか、その強さ、時計、文が出てからの時間

main :: IO ()
main = runSketch (sketch "109-13 Counting the mood of a text" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = World True 0 True 1 0 0

vocab :: [(String, Kind)]                     -- 長いことばから先に合わせる
vocab = orderBy (negate . length . fst) (map (\(k, _) -> (k, Hit)) dict ++ map (\k -> (k, Not)) nots)

-- 左から順に、点数表と打ち消しの中の、いちばん長いことばに合わせて切る
split :: String -> [Tok]
split = join' . go 0
  where
    go _ [] = []
    go i s@(c : cs) = case [ q | q@(k, _) <- vocab, k `isPrefixOf` s ] of
      ((k, kd) : _) -> let v = fromMaybe 0 (lookup k dict) in Tok k kd i v v 0 False : go (i + length k) (drop (length k) s)
      _ -> Tok [c] Etc i 0 0 0 False : go (i + 1) cs
    join' (a : b : r) | kKind a == Etc && kKind b == Etc = join' (a { kW = kW a ++ kW b } : r)
    join' (a : r) = a : join' r
    join' [] = []

-- 文の点数。打ち消しは、直前のことばの点数に −e をかける
score :: String -> Bool -> Double -> ([Tok], Double)
score s useNeg e = (ts, sumOf [ kVal q | q <- ts, kKind q == Hit ])
  where
    ts = go [] (-1) (-99) (split s)
    -- done：できた分（前から順）、li：直前のことばの番号、end：そのことば（か打ち消し）の終わり
    go done _ _ [] = done
    go done li end (q : qs) = case kKind q of
      Hit -> go (done ++ [q]) (length done) (kAt q + length (kW q)) qs
      Not | useNeg && li >= 0 && kAt q - end <= reach -> go (modifyAt li (\h -> h { kVal = kVal h * negate e, kFlips = kFlips h + 1 }) done ++ [q { kUsed = True }]) li (kAt q + length (kW q)) qs
      _ -> go (done ++ [q]) li end qs

right :: Bool -> Double -> Txt -> Bool        -- 点数の符号が、作者のつもりと同じか
right n e t = signum (snd (score (tStr t) n e)) == tMean t

sayV :: Double -> String
sayV v = (if v > 0 then "+" else "") ++ fmtN v (if abs (v - i2d (jsRound v)) > 1e-9 then 1 else 0)

go13 :: Int -> World -> World
go13 k w = w { cur = k `mod` 12, age = 0 }

step :: Double -> World -> World
step dt w0 | not (autoOn w) = w
           | tm w + dt > 4 = (go13 (cur w + 1) w) { tm = 0 }
           | otherwise = w { tm = tm w + dt }
  where w = w0 { age = age w0 + dt }

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Counting the mood of a text: a table of word points, and 'not'"
      ("LEFT RIGHT text   N negation is " ++ (if neg w then "used" else "NOT used") ++ "   UP DOWN strength of negation " ++ fmtN (str w) 1 ++ "   1-4 kind (" ++ joinWith ", " kinds ++ ")   A auto   R restart   S save")
  , note (at' kinds (tKind t) "" ++ " text:  \"" ++ tEng t ++ "\"") (envW env / 2) 122 dimc 16 C
  -- ---- 大きな文。見つけたことばが光る
  , Pictures [ word i q rm x tw | (i, (q, rm, x, tw)) <- ixs placed ]
  -- ---- 計算と、つもりとの比べ
  , Pictures [ Pictures [panelBox bx (y1 - 44) bw 84, note a (bx + 18) (y1 - 20) dimc 14 L, noteFit b (bx + 18) (y1 + 20) c 22 L (bw - 30)]
             | (i, (a, b, c)) <- ixs [ ("counted points", sayV total ++ (if total == 0 then " (neither)" else if total > 0 then "  bright" else "  dark"), moodCol (clampv (total / 2) (-1) 1)), ("meant by the author", if tMean t > 0 then "bright" else "dark", moodCol (tMean t)), ("compare", if ok then "o  the same" else "x  different", if ok then okc else coral) ]
             , let bx = envW env / 2 - (3 * bw + 52) / 2 + i2f i * (bw + 26) ]
  , if ok then Blank else noteFit (case tKind t of { 2 -> "Irony: bright words, opposite meaning. The table does not know HOW it is said"; 3 -> "Context: the flow of the text and unwritten feelings are not in points of single words"; _ -> "Without negation, a text with 'nai' (not) is read the wrong way round (N: use it)" }) (envW env / 2) (y1 + 66) amberc 15 C (envW env - 80)
  -- ---- 12 の文の一覧
  , Pictures [ Pictures
      [ boxR 225 8 (if k == cur w then mixCol panelc lilac 0.4 else panelc) bx by cw (rh - 5), note (at' kinds (tKind q) "") (bx + 12) ty dimc 14 L, noteFit (joinWith " " (tRoma q)) (bx + 90) ty (if k == cur w then cream else (220, 210, 228)) 15 L (cw - 250)
      , note (sayV v) (bx + cw - 118) ty (moodCol (clampv (v / 2) (-1) 1)) 15 R, note ("meant " ++ (if tMean q > 0 then "+" else "-")) (bx + cw - 32) ty dimc 14 R, note (if g then "o" else "x") (bx + cw - 10) ty (if g then okc else coral) 16 R ]
             | (k, q) <- ixs texts, let { bx = 40 + i2f (k `div` 6) * (cw + 30); by = y2 + i2f (k `mod` 6) * rh; ty = by + rh * 0.6; g = right (neg w) (str w) q; v = snd (score (tStr q) (neg w) (str w)) } ]
  , noteFit ("right texts: " ++ count True (str w) ++ " / 12 with negation, " ++ count False 1 ++ " / 12 without ('kansha shika nai' is right without it only by luck)") 40 (envH env - 64) cream 14 L (envW env - 80)
  , note "The points are about the words in the text. They are not the feeling of the person who wrote it" 40 (envH env - 40) dimc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    t = at' texts (cur w) (Txt "" 1 0 [] "")
    (toks, total) = score (tStr t) (neg w) (str w)
    ok = right (neg w) (str w) t
    count n e = show (length (filter (right n e) texts))
    romas = tRoma t ++ repeat ""
    wide z = sumF [ textW r z | (_, r) <- zip toks romas ] + gapW z * i2f (length toks - 1)
    gapW z = z * 0.45
    sumF = foldl' (+) 0
    sz = min 44 ((envW env - 160) / (wide 100 / 100))
    y = 200
    placed = go (envW env / 2 - wide sz / 2) (zip toks romas)
    go _ [] = []
    go x ((q, r) : rest) = let tw = textW r sz in (q, r, x, tw) : go (x + tw + gapW sz) rest
    plain = (214, 204, 224)
    word i q r x tw = Pictures
      [ if kKind q == Etc then Blank else Pictures [glowAt mid (y - sz * 0.35) (tw * 0.75) c (0.45 * pop), boxR 40 10 c (x - 6) (y - sz) (tw + 12) (sz * 1.35)]
      , note r x y (if kKind q == Etc then plain else mixCol plain c pop) sz L
      , case kKind q of
          Hit -> note (if kFlips q > 0 then sayV (kBase q) ++ " -> " ++ sayV (kVal q) else sayV (kVal q)) mid yy c 20 C
          Not -> note (if kUsed q then "flip" else if neg w then "(no word)" else "(not used)") mid yy coral 14 C
          Etc -> Blank ]
      where pop = easeT (age w * 2 - i2d i * 0.35)
            mid = x + tw / 2
            yy = y + sz * 0.62 + 18
            c = case kKind q of { Hit -> moodCol (clampv (kVal q / 2) (-1) 1); Not -> coral; Etc -> plain }
    y1 = 326
    bw = min 330 (envW env * 0.27)
    y2 = y1 + 88
    rh = min 40 ((envH env - y2 - 100) / 6)
    cw = (envW env - 110) / 2

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "text_sentiment" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure (go13 (cur w - 1) w) { autoOn = False }
  ArrR -> pure (go13 (cur w + 1) w) { autoOn = False }
  Ch 'n' -> pure w { neg = not (neg w), age = 0 }
  ArrU -> pure w { str = min 1 (i2d (jsRound (str w * 10 + 1)) / 10) }
  ArrD -> pure w { str = max 0.1 (i2d (jsRound (str w * 10 - 1)) / 10) }
  Ch c | c >= '1' && c <= '4' -> let { list = [ i | (i, t) <- ixs texts, tKind t == fromEnum c - 49 ]; p = maybe 0 (+ 1) (elemIndex (cur w) list) } in pure (go13 (at' list (p `mod` max 1 (length list)) 0) w) { autoOn = False }
  _ | Just _ <- clickOf env ev -> pure (go13 (cur w + 1) w) { autoOn = False }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. N で打ち消しを切ろう。どの文が間違いに変わる？　反対に、合うようになる文は？
-- 2. 「悪くない（waruku nai）」は「よい」と同じくらい明るい？　↓ で打ち消しの強さを変えて、点数をくらべよう
-- 3. 「感謝しかない（kansha shika nai）」を正しく読むには、どんな規則を足せばいい？　その規則は、ほかの文をこわさない？
-- 4. ★ texts に、友だちなら分かるけれど、この計算では間違える文を足そう（自分で作った文だけにしよう。12 の数も直そう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手計算：「花がきれいで、友だちも好きだ」= 1 + 2 = 3", v "花がきれいで、友だちも好きだ" == 3 && v "この本は楽しい" == 2)
  , ("「〜ない」は、直前のことばの符号を反対にする", v "おいしくない" == -2 && snd (score "おいしくない" False 1) == 2 && v "悪くない" == 2 && v "こわくなかった" == 2)
  , ("打ち消しが 2 回なら、もとの符号にもどる", v twice == 2 && length (filter kUsed (fst (score twice True 1))) == 2)
  , ("「つまらない」の「ない」は、打ち消しと数えない（長いことばを先に合わせる）", v "つまらない" == -2 && length (split "つまらない") == 1)
  , ("遠くはなれた「ない」は、とどかない", v "楽しい一日のあとで時間がない" == 2)
  , ("「そのまま」と「打ち消し」の 7 文は全部合い、皮肉と文脈の 5 文は全部間違える", and (take 7 a) && not (or (drop 7 a)) && length texts == 12)
  , ("打ち消しを使わないと、合う文がへる", n b < n a && n b > 0)
  , ("切ったことばをつなぐと、もとの文にもどる", and [ concatMap kW (split (tStr t)) == tStr t && length (split (tStr t)) == length (tRoma t) | t <- texts ]) ]
  where
    v s = snd (score s True 1)
    twice = "おもしろくないわけではない"
    a = map (right True 1) texts
    b = map (right False 1) texts
    n = length . filter id

-- ==================================================
-- ここから下は「感情の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕暮れと灯り：すみれ色の空、こはく・さんご・うすい空色）
type RGB = (Float, Float, Float)

night, dusk, cream, amberc, coral, skyc, lilac, okc, badc, dimc, panelc, linec, paperc, plumc :: RGB
night = (30, 24, 54)                          -- 背景の上
dusk = (74, 48, 92)                           -- 背景の下
cream = (250, 241, 228)                       -- 文字
amberc = (255, 192, 96)
coral = (255, 134, 116)
skyc = (150, 204, 242)
lilac = (190, 160, 232)
okc = (150, 224, 180)
badc = (255, 110, 110)
dimc = (196, 184, 210)
panelc = (44, 35, 72)
linec = (100, 86, 130)
paperc = (250, 244, 232)                      -- 紙の札と、その上の文字
plumc = (60, 40, 80)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColor (c1 r) (c1 g) (c1 b) (c1 a)
  where c1 v = if isNaN v then 0 else max 0 (min 1 (v / 255))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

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

dragOf :: Env -> Event -> Maybe (Float, Float)    -- 左ボタンを押した、または押したまま動かした位置
dragOf env ev = case ev of
  EventMotion (mx, my) | envDown env -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> clickOf env ev

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.05）
frameDt dt = realToFrac (max 0 (min 0.05 dt))

secs :: Env -> Double                         -- 起動してからの秒数
secs env = realToFrac (envTime env)

-- 夕暮れの空（たてのグラデーション）
duskBg :: Env -> Picture
duskBg env = if envW env == 1280 && envH env == 800 then dusk1280 else sky (envW env) (envH env)

dusk1280 :: Picture                           -- ふつうの大きさのときは 1 回だけ作って使いまわす
dusk1280 = sky 1280 800

sky :: Float -> Float -> Picture
sky w h = Pictures [ box (mixCol night dusk ((i2d i + 0.5) / 64)) 0 (i2f i * h / 64) w (h / 64 + 0.5) | i <- [0 .. 63 :: Int] ]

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
      | otherwise = reverse (dropWhile (== ' ') (reverse cur)) : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box amberc 0 18 14 26
  , noteFit t 30 38 cream 22 L (envW env - 60)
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

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [boxR 255 (h / 2) linec x y w h, boxR 255 (h / 2) c x y (max 2 (w * d2f (clampv frac 0 1))) h]

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

easeT :: Double -> Double                     -- なめらかに 0 → 1
easeT u = let t = clampv u 0 1 in t * t * (3 - 2 * t)

fmod1 :: Double -> Double                     -- 小数部分
fmod1 v = v - i2d (floorI v)

argMax :: [Double] -> Int                     -- いちばん大きいものの番号（同点なら小さい番号）
argMax xs = case ixs xs of { [] -> 0; (p : ps) -> fst (foldl' (\(i, a) (j, b) -> if b > a then (j, b) else (i, a)) p ps) }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf xs = case xs of { [] -> 0; (y : ys) -> foldl' min y ys }

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                    -- へこみのない多角形
polyA a c pts = if length pts < 3 then Blank else Color (colA a c) (Polygon pts)

boxR :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture    -- 角の丸い長方形（透明度 a、丸みの半径 r0）
boxR a r0 c x y w h = if w <= 0 || h <= 0 then Blank else polyA a c (roundPts r0 x y w h)

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos t, cy + r * sin t) | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 4 :: Int], let t = (q + i2f k / 4) * pi / 2 ]
  where r = max 0 (minimum [r0, w / 2, h / 2])

panelBox :: Float -> Float -> Float -> Float -> Picture                 -- 枠つきの板
panelBox x y w h = Pictures [polyA 225 panelc ps, Color (col linec) (poly ps)]
  where ps = roundPts 10 x y w h

ellPts :: Float -> Float -> Float -> Float -> [(Float, Float)]          -- だ円（中心、幅、高さ）
ellPts x y w h = [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. n - 1], let t = 2 * pi * i2f k / i2f n ]
  where n = max 10 (min 48 (round (sqrt (max w h) * 3.2))) :: Int

ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture
ell a c x y w h = polyA a c (ellPts x y w h)

-- ぼんやり光る円（中心の濃さ a は 0〜1、ふちで 0）。円を重ねて、中心からの距離に比例してうすくする
glowAt :: Float -> Float -> Float -> RGB -> Double -> Picture
glowAt x y r c a0
  | not (r > 0.5) || not (a0 > 0) = Blank
  | otherwise = Translate x y (Pictures [ Color (colA (255 * b) c) (disc q) | (q, b) <- glowRings r a0 ])

glowRings :: Float -> Double -> [(Float, Float)]    -- （半径, 1 枚の濃さ）を外から順に
glowRings r a0 = [ (r * (1 - i2f k / i2f n), 1 - (1 - al (k + 1)) / (1 - al k)) | k <- [0 .. n - 1] ]
  where
    a = min 0.96 (d2f a0)
    n = max 5 (min 22 (ceiling (6 + a * r / 4))) :: Int
    al k = a * i2f k / i2f n * (1 - 0.5 / i2f n)

moodCol :: Double -> RGB                      -- −1（空色）〜 +1（こはく色）。色の意味は、この教材の決めごと
moodCol v = if v >= 0 then mixCol (222, 210, 226) amberc v else mixCol (222, 210, 226) skyc (negate v)

autoBadge :: Env -> Bool -> Picture           -- 左下：自動デモ中かどうか
autoBadge env on = note (if on then "auto demo (A: stop)" else "manual (A: back to auto)") 30 (envH env - 12) (if on then amberc else dimc) 14 L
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

rndRange :: Double -> Double -> Rand Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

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
drawSelfTest env = note (selfTestLine selfTest) (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
