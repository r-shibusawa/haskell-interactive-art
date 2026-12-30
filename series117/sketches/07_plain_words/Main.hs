-- ============================================
-- 07 やさしいことばに ─ 町のお知らせを、文の長さ・漢字・むずかしいことばの数ではかる道具。
-- むずかしいことばをやさしいことばに置きかえ、長い文を短く分けると、数はよくなる。でも、数だけでは分かりやすさは決まらない。
-- 4 は、3 とまったく同じことばを並べかえた文。どの数も同じなのに、意味は通らない。最後は、読む人に読んでもらって確かめる。
-- 数えるのは、日本語の文。画面では、1 字ずつローマ字に直して見せる（色のついた所が漢字）。いちばん下に英語の意味。
-- 1〜4 直し方　N 別のお知らせ　← → 長すぎる文の線　K 漢字に色　H むずかしいことばに線　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (findIndex, foldl', isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- ★ お知らせ：もとの文、人が書き直した文（| はことばの切れ目）、2 つの文の英語の意味
notes :: [(String, String, String, String)]
notes =
  [ ( "当該|催事は|荒天時においては|中止と|いたしますが、|小雨の|場合は|屋根を|有する|通りに|会場を|変更の|上|実施いたしますので、|事前に|確認の|上|来場|願います。"
    , "朝市は、|日曜の|朝 9 時に|始まります。|小雨の|日は、|屋根の|ある|通りで|開きます。|風や|雨が|強い|日は、|休みです。|当日の|朝 7 時に、|広場の|掲示板で|お知らせします。"
    , "The said event shall be cancelled in inclement weather; in light rain it shall be conducted at a venue relocated to a street possessing a roof; kindly verify beforehand prior to attendance."
    , "The market starts at 9 on Sunday. In light rain, it opens in the street with a roof. In strong wind or rain, it is closed. At 7 that morning, look at the notice board in the square." )
  , ( "可燃物は|収集日当日の|午前八時までに|所定の|場所へ|搬出し、|前夜の|搬出は|鳥獣による|散乱を|招く|おそれが|あるため|厳に|慎まれたく、|あわせて|分別の|徹底を|お願い|申し上げます。"
    , "燃える|ごみは、|火曜と|金曜に|集めます。|朝 8 時までに、|決まった|場所へ|出してください。|夜の|うちに|出すと、|鳥が|散らかします。|燃える|ものと|燃えない|ものは、|分けてください。"
    , "Combustibles shall be conveyed to the prescribed place by 8 a.m. of the collection day; conveyance on the preceding night may invite scattering by fauna and is strictly discouraged; thorough separation is requested."
    , "We collect burnable waste on Tuesday and Friday. Put it at the set place by 8 in the morning. If you put it out at night, birds scatter it. Keep burnable and other waste apart." )
  , ( "蔵書点検に|伴い|下記の|期間は|休館と|いたしますが、|返却に|ついては|玄関脇の|返却口を|終日|開放して|おりますので|適宜|利用いただき、|延滞の|ないよう|留意|願います。"
    , "本の|数を|調べるため、|月曜から|3 日間、|図書館を|休みます。|本は|返せます。|入口の|横の|箱に|入れてください。|箱は、|いつでも|使えます。"
    , "Owing to stocktaking, the library shall be closed for the period below; the return slot beside the entrance remains accessible all day; kindly utilise it as appropriate and take heed to avoid arrears."
    , "To count the books, the library closes for 3 days from Monday. You can still return books. Put them in the box beside the entrance. You can use the box at any time." ) ]

easier :: Map.Map String String               -- ★ むずかしいことば → やさしいことば（この教材で作った小さな辞書）
easier = Map.fromList
  [ ("当該", "この"), ("催事は", "朝市は"), ("荒天時においては", "雨や風が強いときは"), ("有する", "ある"), ("変更の", "変えた"), ("実施いたしますので、", "開きますので、"), ("事前に", "前もって"), ("来場", "来て"), ("願います。", "ください。")
  , ("可燃物は", "燃えるごみは"), ("収集日当日の", "集める日の"), ("所定の", "決まった"), ("搬出し、", "出し、"), ("搬出は", "出すと"), ("鳥獣による", "鳥や動物が"), ("散乱を", "ちらかす"), ("招く", "ことの"), ("厳に", "かならず"), ("慎まれたく、", "やめて、"), ("徹底を", "守ることを"), ("申し上げます。", "します。")
  , ("蔵書点検に", "本の数を調べることに"), ("伴い", "ともない"), ("下記の", "下の"), ("終日", "一日中"), ("適宜", "都合のよいときに"), ("延滞の", "返しわすれの"), ("留意", "注意して") ]

readK :: Char -> Char -> Char -> Maybe String     -- 漢字の読み（このお知らせの中だけ。前の字と次の字で変わるものを先に）
readK p c n = case c of
  '雨' | p == '小' -> Just "same"
  '場' | p `elem` "会来" -> Just "jou"
  '合' | p == '都' -> Just "gou"
  '変' | n == '更' -> Just "hen"
  '上' | p == 'し' -> Just "a"
  '中' | p == '日' -> Just "juu"
  '前' | p `elem` "事午" || n == '夜' -> Just "zen"
  '来' | n == '場' -> Just "rai"
  '日' | n == '曜' || p == '一' -> Just "nichi"
       | n == '当' -> Just "bi"
       | p `elem` "当終" -> Just "jitsu"
       | n == '間' -> Just "ka"
  '開' | n == '放' -> Just "kai"
  '休' | n == '館' -> Just "kyuu"
  '燃' | p == '可' -> Just "nen"
  '集' | p == '収' -> Just "shuu"
  '出' | p == '搬' -> Just "shutsu"
  '夜' | p == '前' -> Just "ya"
  '鳥' | n == '獣' -> Just "chou"
  '散' | n == '乱' -> Just "san"
  '分' | n == '別' -> Just "bun"
  '下' | n == '記' -> Just "ka"
  '返' | n == '却' -> Just "hen"
  '入' | n == '口' -> Just "iri"
  _ -> lookup c tab
  where
    tab = zip "当該催事荒天時中止小雨場合屋根有通会変更上実施前確認来願朝市日曜始開風強休広掲示板知可燃物収集午八所定搬出夜鳥獣散乱招厳慎分別徹底申火金決動守蔵書点検伴下記期間館返却玄関脇口終放適宜利用延滞留意本数調月図入横箱使一都注"
      (words "tou gai sai ji kou ten ji chuu shi ko ame ba ai ya ne yuu too kai ka kou ue jis shi mae kaku nin ki nega asa ichi hi you haji hira kaze tsuyo yasu hiro kei ji ban shi ka mo butsu shuu atsu go hachi sho tei han da yoru tori juu chi ran mane gen tsutsushi wa betsu tet tei mou ka kin ki dou mamo zou sho ten ken tomona shita ki ki kan kan kae kyaku gen kan waki guchi shuu hou teki gi ri you en tai ryuu i hon kazu shira getsu to i yoko hako tsuka ichi tsu chuu")

ways :: [String]
ways = ["original", "words replaced", "rewritten by a person", "the rewrite, only reordered"]

line0, runMax :: Int                          -- ★ 目安の線：1 文の字数、ことばの中で漢字が続く数（むずかしいことばは 0）。この教材の線引き
line0 = 40
runMax = 3

-- ---- 数える道具
isKanji, isMark :: Char -> Bool
isKanji c = c >= '\x4e00' && c <= '\x9fff'
isMark c = c `elem` "、。 "

runOf :: [String] -> Int                      -- 1 つのことばの中で、漢字が続くいちばん長い数
runOf t = foldl' max 0 (concatMap (scanl (\k c -> if isKanji c then k + 1 else 0) 0) t)

ends :: String -> Bool
ends w = "。" `isSuffixOf` w

sents :: [String] -> [[String]]               -- 「。」で文に分ける
sents t = case break ends t of { ([], []) -> []; (a, e : r) -> (a ++ [e]) : sents r; (a, []) -> [a] }

chars :: [String] -> String                   -- 点・丸・すきまを除いた字
chars = filter (not . isMark) . concat

isHard :: String -> Bool
isHard w = Map.member w easier

data Meter = Meter { nChar, nSent :: !Int, mean :: !Double, longest :: !Int, kanjiR :: !Double, run :: !Int, hard :: !Int } deriving Eq

measure :: [String] -> Meter
measure t = Meter n (length s) (i2d n / i2d (max 1 (length s))) (foldl' max 0 s) (if n > 0 then i2d (length (filter isKanji c)) / i2d n else 0) (runOf t) (length (filter isHard t))
  where { c = chars t; n = length c; s = map (length . chars) (sents t) }

swapW :: [String] -> [String]                 -- 辞書で置きかえる
swapW = map (\w -> Map.findWithDefault w w easier)

reorder :: Int -> [String] -> [String]        -- 「。」で終わることばの場所も、文の長さもそのまま。ほかのことばを文の中だけで並べかえる
reorder seed t = withSeed seed (fmap concat (mapM one (sents t)))
  where one s = let q = take (length s - 1) s in fmap (\o -> (if length q > 1 && o == q then reverse q else o) ++ drop (length q) s) (shuffleR q)

splitBar :: String -> [String]
splitBar s = case break (== '|') s of { (a, _ : r) -> a : splitBar r; (a, []) -> [a] }

makeText :: Int -> Int -> [String]
makeText n way = case drop n notes of
  ((a, b, _, _) : _) -> case way of { 0 -> splitBar a; 1 -> swapW (splitBar a); 2 -> splitBar b; _ -> reorder (70 + n) (splitBar b) }
  _ -> []

texts :: [[[String]]]                         -- お知らせ 3 つ × 直し方 4 つ
texts = [ [ makeText n k | k <- [0 .. 3] ] | n <- [0 .. 2] ]

meters :: [[Meter]]
meters = map (map measure) texts

textOf :: Int -> Int -> [String]
textOf n k = at' (at' texts n []) k []

data World = World { way0, note0, lineL :: !Int, tint, mark0 :: !Bool, clock :: !Double, auto :: !Bool }

start07 :: World
start07 = World 0 0 line0 True True 0 True

main :: IO ()
main = runSketch (sketch "117-07 Plain words" start07)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "plain-words" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w = if auto w then w { clock = t, way0 = phase t 4 4, note0 = phase t 16 3 } else w
  where t = clock w + dt

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> m { way0 = c }) (chipHit ways p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start07
      Ch 'n' -> m { note0 = (note0 w + 1) `mod` 3 }
      ArrR -> m { lineL = min 80 (lineL w + 5) }
      ArrL -> m { lineL = max 15 (lineL w - 5) }
      Ch 'k' -> m { tint = not (tint w) }
      Ch 'h' -> m { mark0 = not (mark0 w) }
      _ | digitOf k >= 1 && digitOf k <= 4 -> m { way0 = digitOf k - 1 }
      _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Plain words" "1-4 how it is rewritten   N another notice   LEFT RIGHT line for a long sentence   K colour the kanji   H mark hard words   A auto   R restart   S save"
  , drawChips ways (way0 w), drawNote w 30 126 wd h, drawMeter w (wd + 50) 126 (envW env - wd - 80) h
  , note env "Notices, word list and goal lines were made for this sketch. What is plain differs by reader.", autoBadge env (auto w), drawSelfTest env ]
  where (wd, h) = (envW env * 0.58, envH env - 172)

drawNote :: World -> Float -> Float -> Float -> Float -> Picture     -- 掲示板のお知らせ
drawNote w x y wd h = Pictures (
  [ sheet x y wd h "" cc, roundA 255 cc 6 x y wd 60, boxA 255 cc x (y + 30) wd 30, markShape (at' [4, 1, 3] (note0 w) 0) (x + 36) (y + 30) 14 kami
  , say (at' ["Morning market notice", "How to put out waste", "Library closing days"] (note0 w) "") (x + 62) (y + 40) (if note0 w == 0 then ink else kami) 27 L ]
  ++ pics
  ++ [ say "In English" (x + 30) (yEn + 6) dimc 14 L, sayBox english (x + 30) (yEn + 28) (wd - 60) dimc ]
  ++ [ sayFit ("Length of each sentence in Japanese letters (hatched = over " ++ show (lineL w) ++ ")") (x + 24) (low - 14) dimc 14 L (wd - 48) ]
  ++ concat [ [ patBox (if n > lineL w then 1 else 0) (x + 24) by (i2f (min n 90) * u) 17 (if n > lineL w then aka else mori), say (show n) (x + 32 + i2f (min n 90) * u) (by + 14) ink 14 L ] | (i, s) <- ixs ss, let { n = length (chars s); by = low + i2f i * 26 } ]
  ++ [ dashA 255 1.5 ink 4 4 [(lx, low - 6), (lx, low + i2f (length ss) * 26)] ])
  where
    cc = at' [coral, mori, sora] (note0 w) mori
    ss = sents (textOf (note0 w) (way0 w))
    low = y + h - 30 - i2f (length ss) * 26
    u = (wd - 110) / 90
    lx = x + 24 + u * i2f (lineL w)
    fs = 18
    px = x + 30
    english = case drop (note0 w) notes of
      ((_, _, a, b) : _) -> at' [a, "The same long sentence, with easier words in the places of the hard ones.", b, "The words of 3 in another order. No sense can be made of it."] (way0 w) ""
      _ -> ""
    yEn = min (low - 118) (yLast + 34)
    (pics, _, yLast) = foldl' put ([], px, y + 106) (textOf (note0 w) (way0 w))
    put (o, x0, y0) s =
      let { rs = romaji readK s; str = concat rs; tw = textW str fs; (bx, by) = if x0 + tw > x + wd - 26 then (px, y0 + 44) else (x0, y0)
          ; pos = scanl (+) 0 [ textW r fs | r <- rs ]; easy = concat (romaji readK (filter (not . isMark) (Map.findWithDefault "" s easier))); nx = bx + 9 + (if way0 w == 0 && isHard s then max tw (0.8 * textW easy 14) else tw)
          ; new = [ boxA 255 (248, 222, 150) (bx + a) (by - fs + 1) (textW r fs) (fs + 5) | tint w, (c, r, a) <- zip3 s rs pos, isKanji c ] ++ [ say str bx by ink fs L ]
              ++ (if isHard s && mark0 w then lineP 2.2 aka [ (bx + 4 * i2f q, by + 7 + 4 * i2f (q `mod` 2)) | q <- [0 .. floorI (f2d tw / 4)] ] : [ sayFit easy bx (by - fs - 1) aka 14 L (max 46 (0.8 * textW easy 14)) | way0 w == 0 ] else []) }
      in (o ++ new, if ends s then px else nx, if ends s then by + 36 else by)

drawMeter :: World -> Float -> Float -> Float -> Float -> Picture
drawMeter w x y wd h = Pictures (
  [ sheet x y wd h1 "Counting tools (big dot = this text)" hima ] ++ concat [ row i r | (i, r) <- ixs rows ]
  ++ [ sheet x yy wd h2 (if fine then "The numbers meet the goals" else "The numbers do not meet the goals") (if fine then mori else aka)
     , sayBox (at' [ "One sentence holds many things at once, and many words are runs of kanji.", "The words are easier now, but the sentence is still long, and some places read oddly: swapping words is not enough."
                   , "Split into sentences and put in the order readers need: when, where, what to do. Easy kanji are not always hard to read, even when there are many."
                   , "Exactly the same numbers as 3, yet it makes no sense. The tools see neither the order nor whether something important is missing." ] (way0 w) "") (x + 18) (yy + 52) (wd - 36) ink
     , say "The last check is to ask the readers" (x + 18) (yy + h2 - 22) aka 14 L ])
  where
    h1 = h * 0.6
    h2 = h - h1 - 16
    yy = y + h1 + 16
    allM = at' meters (note0 w) []
    m = at' allM (way0 w) (measure [])
    fine = mean m <= i2d (lineL w) && run m <= runMax && hard m == 0
    rows = [ ("mean sentence length", mean, 90, Just (i2d (lineL w)), \v -> fmtN v 0 ++ " letters"), ("longest sentence", i2d . longest, 90, Just (i2d (lineL w)), \v -> fmtN v 0 ++ " letters"), ("longest run of kanji", i2d . run, 6, Just (i2d runMax), \v -> fmtN v 0 ++ " letters")
           , ("share of kanji (no goal line)", kanjiR, 0.6, Nothing, \v -> fmtN (v * 100) 0 ++ " %"), ("hard words", i2d . hard, 14, Just 0, \v -> fmtN v 0) ]
    row i (s, f, mx, lim, shown) =
      let { y0 = y + 54 + i2f i * (h1 - 58) / 5; bw = wd - 40; bx = x + 20; v = f m; cut = maybe bw (\l -> max 4 (bw * d2f (l / mx))) lim; at0 q = bx + bw * d2f (clampv (f q / mx) 0 1)
          ; groups = foldl' (\g (k, q) -> let u = at0 q in case findIndex (\(c, _) -> abs (c - u) < 24) g of { Just j -> modifyAt j (\(c, l) -> (c, l ++ [k + 1])) g; _ -> g ++ [(u, [k + 1])] }) [] (ixs allM) }
      in [ say s bx y0 ink 14 L, say (shown v) (x + wd - 20) y0 (maybe ink (\l -> if v <= l then okc else badc) lim) 18 R, boxA 255 (if isJust lim then (206, 226, 212) else (232, 226, 214)) bx (y0 + 9) cut 13 ]
         ++ [ patBoxG 1 (bx + cut) (y0 + 9) (bw - cut) 13 (222, 176, 160) (246, 230, 218) | isJust lim ] ++ [ dotA 255 ink (at0 m) (y0 + 15.5) 15 ]
         ++ [ say (joinWith " " (map show l)) u (y0 + 38) dimc 14 (if u < bx + 12 then L else C) | (u, l) <- groups ]

-- ---------- やってみよう ----------
-- 1. 2 と 3 をくらべよう。「屋根をある通り」（yaneo aru toorini）のように、辞書だけでは直らない所は？
-- 2. 4 を声に出して読んでみよう。数は同じなのに、なぜ分からない？
-- 3. 漢字を全部ひらがなにすると、割合は 0。読みやすくなる？
-- 4. ★ notes に、身のまわりのお知らせを入れて、自分で書き直してみよう（新しい漢字は readK に読みを足す）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("決まった文で、字の数・文の数・漢字の割合が手で数えた答えと合う", nChar a == 7 + 10 && nSent a == 2 && near (mean a) 8.5 1e-9 && longest a == 10 && near (kanjiR a) (6 / 17) 1e-9 && hard a == 0)
  , ("むずかしいことばは、辞書にあるものだけを数える", hard b == 2 && kanjiR b == 6 / 7)
  , ("文に分けても、ことばは 1 つも失わない", and [ concat (sents (textOf n k)) == textOf n k && not (null (textOf n k)) | n <- ns, k <- [0 .. 3] ])
  , ("辞書で置きかえると、むずかしいことばは 0 になり、漢字の割合も減る。文の数は変わらない", and [ hard p > 4 && hard q == 0 && kanjiR q < kanjiR p && nSent q == nSent p | n <- ns, let { p = me n 0; q = me n 1 } ])
  , ("人が書き直した文は、3 つの目安を全部満たす。もとの文は満たさない", and [ mean q <= 40 && run q <= 3 && hard q == 0 && mean p > 40 && hard p > 4 | n <- ns, let { p = me n 0; q = me n 2 } ])
  , ("漢字の割合は、書き直した朝市の文のほうが、置きかえただけの文より多い（割合だけでは決まらない）", kanjiR (me 0 2) > kanjiR (me 0 1))
  , ("並べかえた文は、順番がちがうのに、どの数も同じ（数の限界）", and [ concat (textOf n 3) /= concat (textOf n 2) && me n 3 == me n 2 | n <- ns ])
  , ("空の文でも、数はこわれない", let e = measure [] in nChar e == 0 && mean e == 0 && kanjiR e == 0 && longest e == 0) ]
  where
    a = measure (splitBar "朝市は、|休みです。|雨の|日も|来て|ください。")
    b = measure ["当該", "催事は", "中止。"]
    ns = [0 .. 2]
    me n k = measure (textOf n k)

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
-- ---- まぜる（後ろから順に、くじで選んだ所と入れかえる）
shuffleR :: [a] -> Rand [a]
shuffleR xs = fmap swaps (mapM (\i -> fmap ((,) i) (rndInt (i + 1))) [n - 1, n - 2 .. 1])
  where
    n = length xs
    swaps js = V.toList (V.modify (\v -> mapM_ (\(i, j) -> VM.swap v i j) js) (V.fromList xs))
-- ---- 点線
dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（透明度、太さ、色、線の長さ、すき間）
dashA a wt c on off ps = Pictures [ seg a wt c x1 y1 x2 y2 | ((x1, y1), (x2, y2)) <- dashPts [on, off] ps ]

dashPts :: [Float] -> [(Float, Float)] -> [((Float, Float), (Float, Float))]      -- 折れ線を、線・すき間・線・すき間…の長さの並び（偶数個）で切った、線の部分
dashPts pat = go (cycle (zip pat (cycle [True, False])))
  where
    go ((d, on) : ps) (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ((d, on) : ps) (p : rest)
      | d < l = let m = (x1 + (x2 - x1) * d / l, y1 + (y2 - y1) * d / l) in [ (p, m) | on ] ++ go ps (m : q : rest)
      | otherwise = [ (p, q) | on ] ++ go ((d - l, on) : ps) (q : rest)
      where l = dist2 p q
    go _ _ = []

dashBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture     -- 点線の四角
dashBox wt c on off x y w h = dashA 255 wt c on off [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture    -- 点線の輪（直径 d）
dashRing wt c x y d = Pictures [ linePA 255 wt c [ (x + r * cos (t + s * 0.09), y + r * sin (t + s * 0.09)) | s <- [0 .. 3] ] | k <- [0 .. 11 :: Int], let t = i2f k * pi / 6 ]
  where r = d / 2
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
