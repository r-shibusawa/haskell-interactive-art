-- ============================================
-- 15 みんなの壁画 ─ 4 人の合成の描き手と自分が、離れた 3 つの画面で、同じ壁に描く。このシリーズのまとめの作品。
-- どのます目も「番号のいちばん新しい 1 筆」だけを見せる規則なので、とどく順がちがっても、最後は同じ絵になる（09 の考え方）。
-- 色ごとに形もちがうので、色が見分けにくくても、白黒でも、絵の部分が読める（02 の考え方）。電波が切れても、描き続けられる。
-- ドラッグ 描く　1〜6 色と形　7 消す　← → 筆の太さ　O 図書館の電波　G 白黒　N 次の絵　A 描き手を止める・動かす　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (foldM)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (findIndex, foldl', nub, permutations, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gw', gh' :: Int                               -- 壁のます目
gw' = 64
gh' = 40

inks :: [(RGB, Int, String, String)]          -- ★ 色、形の番号、名前（形は 6 つともちがうように）
inks = [(coral, 4, "coral", "star"), (mori, 2, "green", "triangle"), (hima, 0, "yellow", "circle"), (sora, 3, "blue", "diamond"), (kuri, 1, "brown", "square"), ((150, 98, 150), 5, "violet", "cross")]

emptyI :: Int                                 -- 消す
emptyI = 6

sites, painters :: [String]                   -- 3 つの画面。描き手 i は、画面 i mod 3 の前にいる
sites = ["Square", "Station", "Library"]
painters = ["Hana", "Sora", "Umi", "Mori"]

-- ---- 規則：ます目ごとに、番号のいちばん新しい 1 筆だけを残す
data Stroke = Stroke { sAt, sInk, sN, sWho :: !Int }     -- どのます、どの色、番号（書いた順の数、人）
data Wall = Wall { wClock :: !Int, wCells :: !(Map.Map Int Stroke) }

blankW :: Wall
blankW = Wall 0 Map.empty

later :: Stroke -> Stroke -> Bool             -- 同じ数なら、人の番号の大きいほう
later a b = (sN a, sWho a) > (sN b, sWho b)

stamp :: Wall -> Int -> Int -> Int -> Stroke  -- 見たことのあるどの数よりも、大きい数を付ける
stamp w who at0 ink0 = Stroke at0 ink0 (wClock w + 1) who

takeS :: Wall -> Stroke -> (Wall, Bool)       -- 1 筆を受け取る。絵が変わったら True
takeS (Wall c m) o
  | maybe True (later o) (Map.lookup (sAt o) m) = (Wall (max c (sN o)) (Map.insert (sAt o) o m), True)
  | otherwise = (Wall (max c (sN o)) m, False)

takeAll :: Wall -> [Stroke] -> Wall
takeAll = foldl' (\w o -> fst (takeS w o))

printOf :: Wall -> Word32                     -- 絵の指紋（同じ絵なら同じ数）
printOf w = foldl' (\h i -> (h `xor` maybe 0 (fromIntegral . (+ 1) . sInk) (Map.lookup i (wCells w))) * 16777619) 0x811c9dc5 [0 .. gw' * gh' - 1]

hex8 :: Word32 -> String
hex8 v = [ at' "0123456789abcdef" (fromIntegral ((v `shiftR` s) .&. 15)) '0' | s <- [28, 24 .. 0] ]

-- ---- 絵の下書き：空・丘・家・花。人ごとに持ち場がちがい、はしは少し重なる。（だれが、どのます、どの色）の並び
sceneOf :: Int -> [(Int, Int, Int)]
sceneOf k = withSeed (150 + k) (do
  sunx <- fmap (+ 10) (rndInt 40)
  h0 <- rndRange 0.06 0.1
  h1 <- rndRange 0 6
  h2 <- rndRange 0.13 0.2
  h3 <- rndRange 0 6
  homes <- mapM (\i -> do { a <- rndInt 8; b <- rndInt 3; c <- rndInt 3; pure (6 + i * 21 + a, 7 + b, 6 + c) }) [0 .. 2]
  let hill x = 21 + 3.2 * sin (x * h0 * 2 + h1) + 1.6 * sin (x * h2 * 2 + h3)
  flowers <- mapM (\i -> do { a <- rndInt (gw' - 3); let { x = 1 + a }; b <- rndInt 8; pure (i, x, jsRound (hill (i2d x)) + 5 + b) }) [0 .. 25 :: Int]
  let night = k `mod` 3 == 2
      add who x y c = [ (who, y * gw' + x, c) | x >= 0, x < gw', y >= 0, y < gh' ]
      land x y = (if i2d y < hill (i2d x) + 1 then sky x y else []) ++ (if i2d y >= hill (i2d x) then add 2 x y (if (x * 3 + y * 5) `mod` 11 == 0 then 4 else 1) else [])
      sky x y
        | d < 4.6 = add 0 x y 2
        | d < 9 && even (floorI d) = add 0 x y 0
        | (x * 7 + y * 13) `mod` (if night then 11 else 5) == 0 = add 1 x y (if night then 2 else 3)
        | (x + y * 2) `mod` 3 /= 0 = add 1 x y (if night then 5 else 3)
        | otherwise = []
        where { a = i2d (x - sunx); b = i2d (y - 7) * 1.05; d = sqrt (a * a + b * b) }
      home (hx, w, h) = concat [ add 3 (hx + x) (gy - y) (if y > 1 && y < 4 && (x == 1 || x == w - 2) then 2 else 4) | y <- [0 .. h - 1], x <- [0 .. w - 1] ]
                     ++ concat [ add 3 (hx + x) (gy - h - y) 0 | y <- [0 .. (w + 1) `div` 2], x <- [y - 1 .. w - y] ]
        where gy = jsRound (hill (i2d hx + i2d w / 2)) + 3
      flower (i, x, y) = let c = at' [0, 5, 2] (i `mod` 3) 0 in concat [ add (if odd i then 0 else 3) (x + a) (y + b) (if a /= 0 || b /= 0 then c else if c == 2 then 0 else 2) | (a, b) <- [(0, 0), (1, 0), (-1, 0), (0, 1), (0, -1)] ]
      o1 = concat [ land x y | y <- [0 .. gh' - 1], x <- [0 .. gw' - 1] ] ++ concatMap home homes ++ concatMap flower flowers
      low (who, p, _) = who == 0 && p `div` gw' > 20
      top = Set.fromList [ p | q@(who, p, _) <- o1, who == 3 || low q ]
      under (who, p, _) = (who == 1 || who == 2) && Set.member p top
      o2 = [ q | q@(_, p, _) <- o1, not (under q) || (p * 7) `mod` 12 == 0 ]      -- 家と花の下は、ほとんどぬらない。少しだけ重ねて、先にぬっておく
  keys <- mapM (\q@(who, p, _) -> fmap (\u -> (if under q then -99 else 0) + floorI (i2d (p `mod` gw') / 8 + u * 1.4) + (if who == 3 then 3 else 0) + (if low q then 4 else 0)) rnd) o2
  pure (map snd (sortOn fst (zip keys o2))))

-- ---- 世界
data Hand = Hand { hK :: !Int, hWait :: !Double, hAt :: !Int }     -- 描き手：何筆めか、次までの秒、いまのます
data Post = Post { pFrom, pTo :: !Int, pO :: !Stroke, pT :: !Double }
data World = World
  { walls :: ![Wall], post :: ![Post], plan :: ![V.Vector (Int, Int)], hands :: ![Hand], nets :: ![Bool], pick, wide :: !Int, gray0 :: !Bool, pic :: !Int, idle :: !Double, total :: !Int, rng :: !Rng, auto :: !Bool
  , big :: Map.Map Int Picture, bigTint, small1, small2 :: Picture, prints :: [Word32] }        -- 描いた結果（変わったときだけ作り直す）

begin :: World -> World
begin w = paintAll w { walls = [blankW, blankW, blankW], post = [], plan = [ V.fromList [ (p, c) | (who, p, c) <- l, who == i ] | i <- [0 .. 3] ], hands = [ Hand 0 (0.2 * i2d i) 0 | i <- [0 .. 3 :: Int] ], nets = [True, True, True], idle = 0, total = 0, rng = rngOf (1500 + pic w) }
  where l = sceneOf (pic w)

start15 :: World
start15 = begin (World [] [] [] [] [] 0 1 False 0 0 0 (rngOf 1) True Map.empty Blank Blank Blank [])

wallOf :: Int -> World -> Wall
wallOf i w = at' (walls w) i blankW

netOf :: World -> Int -> Bool
netOf w i = at' (nets w) i False

setWall :: Int -> Wall -> World -> World
setWall i v w = w { walls = modifyAt i (const v) (walls w) }

put :: Int -> Stroke -> World -> World        -- 画面 i の壁に 1 筆。大きな絵は、そのますだけ描き直す
put i o w = let (v, new) = takeS (wallOf i w) o in (setWall i v w) { big = if i == 0 && new then dab (gray0 w) (big w) o else big w }

brush :: Int -> Int -> Int -> Int -> World -> World     -- 画面 i で描いて、ほかの 2 つへ送る
brush i who p c w0 = w2 { total = total w2 + 1, rng = g, post = new ++ post w2 }
  where
    o = stamp (wallOf i w0) who p c
    w2 = put i o w0
    (new, g) = runRand (mapM (\j -> fmap (\u -> Post i j o (0.2 + 1.6 * u)) rnd) [ j | j <- [0 .. 2], j /= i ]) (rng w2)

deliver :: Double -> World -> World
deliver dt w = foldl' (\v p -> put (pTo p) (pO p) v) w { post = [ p | p <- ps, pT p > 0 ] } [ p | p <- ps, pT p <= 0 ]
  where ps = [ if netOf w (pFrom p) && netOf w (pTo p) then p { pT = pT p - dt } else p | p <- post w ]

work :: Double -> World -> World              -- 合成の描き手
work dt w0 = foldl' one w0 [0 .. 3]
  where
    one w i = let h = at' (hands w) i (Hand 0 0 0) in go (4 :: Int) i (h { hWait = hWait h - dt }) w
    go n i h w = case at' (plan w) i V.empty V.!? hK h of
      Just (p, c) | n > 0, hWait h <= 0 -> go (n - 1) i (Hand (hK h + 1) (hWait h + 0.032) p) (brush (i `mod` 3) i p c w)
      _ -> w { hands = modifyAt i (const h) (hands w) }

doneOf :: World -> Int -> (Int, Int)          -- 描き手 i の、描いた筆の数と、全部の数
doneOf w i = (hK (at' (hands w) i (Hand 0 0 0)), V.length (at' (plan w) i V.empty))

step :: Double -> World -> World
step dt w0 = refresh w0 (deliver dt (if auto w0 then next (radio (work dt w0)) else w0))
  where
    radio w = let { (a, b) = doneOf w 1; t = i2d a / i2d (max 1 b) } in
      if t > 0.3 && t < 0.62 then (if netOf w 2 && idle w >= 0 then w { nets = modifyAt 2 (const False) (nets w), idle = -1 } else w) else if idle w == -1 then w { nets = modifyAt 2 (const True) (nets w), idle = 0 } else w
    next w | null (post w) && and [ a >= b | i <- [0 .. 3], let (a, b) = doneOf w i ] = if idle w + dt > 9 then begin w { pic = pic w + 1 } else w { idle = idle w + dt }
           | otherwise = w

-- ---- 絵にする
toneOf :: Bool -> Int -> RGB                  -- 色（白黒のときは、同じ明るさの灰色）
toneOf g i = let c = case drop i inks of { ((q, _, _, _) : _) -> q; _ -> kami } in if g then let v = d2f (unlin (lumOf (d3 c))) in (v, v, v) else c

shapeOf :: Int -> Int
shapeOf i = case drop i inks of { ((_, k, _, _) : _) -> k; _ -> 0 }

dab :: Bool -> Map.Map Int Picture -> Stroke -> Map.Map Int Picture     -- 1 ますの形（1 ます = 14）
dab g m o
  | sInk o == emptyI = Map.delete (sAt o) m
  | otherwise = Map.insert (sAt o) (markShape (shapeOf (sInk o)) (i2f (sAt o `mod` gw') * 14 + 7) (i2f (sAt o `div` gw') * 14 + 7) 6 (toneOf g (sInk o))) m

type Px = (Word8, Word8, Word8)

inkGrid :: Wall -> U.Vector Int
inkGrid w = U.replicate (gw' * gh') emptyI U.// [ (i, sInk o) | (i, o) <- Map.toList (wCells w) ]

px :: RGB -> Px
px (a, b, c) = (q a, q b, q c) where q v = fromIntegral (clampI (jsRound (f2d v)) 0 255)

tints, tones :: Bool -> U.Vector Px           -- ますの地の色、形の色（6 = 何もない）
tints g = U.fromList ([ px (mixCol (toneOf g i) kami 0.45) | i <- [0 .. 5] ] ++ [(246, 240, 226)])
tones g = U.fromList ([ px (toneOf g i) | i <- [0 .. 5] ] ++ [(246, 240, 226)])

masks :: U.Vector Bool                        -- 小さい画面での形（5 × 5 の点）：丸・四角・三角・ひし形・星・十字
masks = U.fromList (map (== '#') (concatMap (concat . words)
  [ ".###. ##### ##### ##### .###.", "##### ##### ##### ##### #####", "..#.. ..#.. .###. .###. #####", "..#.. .###. ##### .###. ..#..", "..#.. ##### .###. .###. .#.#.", "..#.. ..#.. ##### ..#.. ..#.." ]))

tintPic :: Bool -> Wall -> Picture
tintPic g w = let { v = inkGrid w; t = tints g } in pixelImage gw' gh' 1 (\x y -> t U.! (v U.! (y * gw' + x)))

smallPic :: Bool -> Wall -> Picture
smallPic g w = pixelImage (gw' * 5) (gh' * 5) 1 (\x y ->
  let { (cx, sx) = x `quotRem` 5; (cy, sy) = y `quotRem` 5; i = v U.! (cy * gw' + cx) } in if i < emptyI && masks U.! (ks U.! i * 25 + sy * 5 + sx) then c U.! i else t U.! i)
  where { v = inkGrid w; t = tints g; c = tones g; ks = U.fromList (map shapeOf [0 .. 5]) }

paintAll :: World -> World
paintAll w = w { big = foldl' (dab (gray0 w)) Map.empty (Map.elems (wCells (wallOf 0 w))), bigTint = tintPic (gray0 w) (wallOf 0 w), small1 = smallPic (gray0 w) (wallOf 1 w), small2 = smallPic (gray0 w) (wallOf 2 w), prints = map printOf (walls w) }

refresh :: World -> World -> World            -- 変わった壁だけ、絵と指紋を作り直す
refresh old w = w { bigTint = if new 0 then tintPic g (wallOf 0 w) else bigTint w, small1 = if new 1 then smallPic g (wallOf 1 w) else small1 w, small2 = if new 2 then smallPic g (wallOf 2 w) else small2 w
                  , prints = [ if new i then printOf (wallOf i w) else at' (prints w) i 0 | i <- [0 .. 2] ] }
  where { g = gray0 w; mark v = (wClock v, Map.size (wCells v)); new i = pic old /= pic w || mark (wallOf i old) /= mark (wallOf i w) || (total old, length (post old)) /= (total w, length (post w)) }

main :: IO ()
main = runSketch (sketch "117-15 Everyone's mural" start15)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "shared-mural" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe (paint env p w) (\i -> w { pick = i }) (findIndex (inBox p) (trays env))
  | EventMotion q <- ev, envDown env = paint env (mouseXY env q) w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> begin w { pic = 0, pick = 0, wide = 1, gray0 = False, auto = True }
      ArrR -> w { wide = min 3 (wide w + 1) }
      ArrL -> w { wide = max 1 (wide w - 1) }
      Ch 'o' -> w { nets = modifyAt 2 not (nets w), idle = if idle w == -1 then 0 else idle w }
      Ch 'g' -> paintAll w { gray0 = not (gray0 w) }
      Ch 'n' -> begin w { pic = pic w + 1 }
      _ | digitOf k >= 1 && digitOf k <= 7 -> w { pick = digitOf k - 1 }
      _ -> w

paint :: Env -> (Float, Float) -> World -> World     -- 自分の筆（人の番号 4）。広場の画面に描く
paint env (mx, my) w0
  | x < 0 || y < 0 || x >= gw' || y >= gh' = w0
  | otherwise = let w1 = foldl' one w0 [ (y + b) * gw' + x + a | a <- [-r .. r], b <- [-r .. r], x + a >= 0, x + a < gw', y + b >= 0, y + b < gh' ] in refresh w0 w1
  where
    ((ox, oy, _, _), k) = wallBox env
    (x, y, r) = (floorI (f2d ((mx - ox) / k)), floorI (f2d ((my - oy) / k)), wide w0 - 1)
    one w p = case Map.lookup p (wCells (wallOf 0 w)) of { Just c | sInk c == pick w, sWho c == 4 -> w; _ -> brush 0 4 p (pick w) w }

wallBox :: Env -> (Box, Float)
wallBox env = ((30 + (w - 64 * k) / 2, 126, 64 * k, 40 * k), k)
  where { w = envW env * 0.7; h = envH env - 130; k = min ((w - 40) / 64) ((h - 112) / 40) }

trays :: Env -> [Box]                         -- 絵の具の札
trays env = [ (46 + i2f i * pw, py, pw - 8, min 44 (envH env - 58 - py)) | i <- [0 .. 6 :: Int] ]
  where { ((_, oy, _, gh), _) = wallBox env; py = oy + gh + 14; pw = (envW env * 0.7 - 36) / 7 }

scene :: Env -> World -> Picture
scene env w = view env (
  [ boardBg env
  , hudTitle env "Everyone's mural" "drag to paint   1-6 colour and shape   7 erase   LEFT RIGHT brush size   O library signal   G grey   N next picture   A stop / go painters   R restart   S save"
  , roundA 60 (60, 46, 30) 8 34 90 wd h, roundA 255 kuri 8 30 84 wd h, roundA 255 (mixCol kuri kami 0.25) 5 38 92 (wd - 16) (h - 16)
  , say "The town wall (screen in the square)" 50 114 ink 16 L, say (at' ["morning", "noon", "night"] (pic w `mod` 3) "" ++ " picture   " ++ show (total w) ++ " strokes") (wd + 12) 114 ink 14 R
  , Translate (ox + gw / 2) (oy + gh / 2) (Scale k (-k) (bigTint w)), Translate ox oy (Scale (k / 14) (k / 14) (Pictures (Map.elems (big w)))) ]
  ++ concat [ [ handMark hx hy 20 (at' [coral, sora, mori, kuri] i ink), roundA 235 kami 5 (hx + 13) (hy + 12) 46 20, say n (hx + 36) (hy + 27) ink 14 C ]
            | (i, (n, q)) <- ixs (zip painters (hands w)), let { (a, b) = doneOf w i; hx = ox + (i2f (hAt q `mod` gw') + 0.5) * k; hy = oy + (i2f (hAt q `div` gw') + 0.5) * k }, auto w, a > 0, a < b, netOf w (i `mod` 3) ]
  ++ [ frameR 2 ink 3 (ox + i2f (floorI (f2d ((mx - ox) / k)) - r) * k) (oy + i2f (floorI (f2d ((my - oy) / k)) - r) * k) (i2f (2 * r + 1) * k) (i2f (2 * r + 1) * k) | inBox (mx, my) b0, let r = wide w - 1 ]
  ++ concat [ roundA 255 (if on then kami else (214, 198, 178)) 7 a b c d : [ frameR 2.5 ink 7 a b c d | on ]
              ++ (case drop i inks of
                    ((_, s, n1, n2) : _) -> [markEdge s (a + 22) (b + d / 2) 10 (toneOf (gray0 w) i) kami, say (show (i + 1) ++ " " ++ n1) (a + 40) (b + d / 2 - 2) ink 14 L, say n2 (a + 40) (b + d / 2 + 14) ink 14 L]
                    _ -> [say "7 erase" (a + c / 2) (b + d / 2 + 5) ink 14 C])
            | (i, (a, b, c, d)) <- ixs (trays env), let on = i == pick w ]
  ++ [ drawSites w (wd + 50) 84 (envW env - wd - 80) h
     , note env ("Strokes on the way: " ++ show (length (post w)) ++ ". Painters are synthetic. Yours are neither kept nor sent."), autoBadge env (auto w), drawSelfTest env ])
  where
    (wd, h) = (envW env * 0.7, envH env - 130)
    (b0@(ox, oy, gw, gh), k) = wallBox env
    (mx, my) = mouseP env

drawSites :: World -> Float -> Float -> Float -> Float -> Picture     -- ほかの 2 つの画面と、絵の指紋
drawSites w x y wd h = Pictures (
  concat [ [ sheet x y0 wd (hh + 54) ("Screen: " ++ at' sites i "") (if on then mori else aka), say (if on then "connected" else "no signal") (x + wd - 36) (y0 + 26) (if on then okc else badc) 14 R, Translate (x + wd / 2) (y0 + 40 + hh / 2) (Scale (hh / 200) (-hh / 200) p) ]
         | (i, y0, p) <- [(1, y, small1 w), (2, y + hh + 66, small2 w)], let on = netOf w i ]
  ++ [ sheet x y1 wd h1 "Fingerprints of the pictures" hima ]
  ++ concat [ [say (at' sites i "") (x + 18) (y1 + 52 + i2f i * 22) ink 14 L, say (hex8 f) (x + wd - 18) (y1 + 52 + i2f i * 22) ink 14 R] | (i, f) <- ixs (prints w) ]
  ++ (if h1 > 128 then [roundA 255 (if same then mori else (236, 230, 220)) 6 (x + 14) (y1 + h1 - 40) (wd - 28) 30, say (if same then "all three are the same" else if null (post w) then "" else "waiting for strokes to arrive") (x + wd / 2) (y1 + h1 - 20) (if same then kami else ink) 14 C] else []))
  where
    hh = min ((wd - 28) * 40 / 64) ((h - 270) / 2)
    y1 = y + 2 * (hh + 66)
    h1 = h - 2 * (hh + 66)
    same = case prints w of { (a : r) -> all (== a) r; _ -> True }

-- ---------- やってみよう ----------
-- 1. O で図書館の電波を切ってから、大きく描こう。つなぐと、図書館の絵はどう追いつく？
-- 2. G で白黒にしても、家・花・空は見分けられる？ 形がなかったら？
-- 3. 描き手と同じ所をなぞると、どちらが残る？ 規則を「古いほうが勝ち」にすると、どんな壁画になる？
-- 4. ★ inks の色と形を変えて、自分の町の壁画にしよう（形は 6 つともちがうように）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同じ 2 ますに重ねた 6 筆の、720 通りのとどき方で、どれも同じ絵", length orders == 720 && all ((== want) . run) orders)
  , ("とどいた順に重ねるだけの規則なら、順番で絵が変わる", Set.size (Set.fromList [ Map.toList (Map.fromList [ (sAt o, sInk o) | o <- l ]) | l <- orders ]) > 1)
  , ("同じ筆が 2 回とどいても、変わらない", run (six ++ six) == want)
  , ("4 人が描いた " ++ show (length ops) ++ " 筆：図書館だけ最後まで電波がなくても、つなげば 3 つとも同じ絵", apart && all ((== final) . printOf) ended && length ops > 1500)
  , ("全部の筆を、くじで 5 通りにまぜてとどけても同じ絵", all ((== final) . run) mixes)
  , ("同じますの筆の番号は、どれもちがう", Set.size (Set.fromList [ (sN o, sWho o, sAt o) | o <- ops ]) == length ops)
  , ("6 つの色の形は、全部ちがう（白黒でも読める）", length (nub [ k | (_, k, _, _) <- inks ]) == 6)
  , ("自分があとから描けば、かならず自分の筆が見える", case drop 9 ops of { (o9 : _) -> let { s1 = at' ended 1 blankW; (s, new) = takeS s1 (stamp s1 4 (sAt o9) 5) } in new && fmap sInk (Map.lookup (sAt o9) (wCells s)) == Just 5; _ -> False }) ]
  where
    run = printOf . takeAll blankW
    six = [ Stroke p c (1 + i `div` 2) who | (i, (who, p, c)) <- ixs [(0, 5, 0), (1, 5, 1), (2, 5, 2), (0, 6, 3), (3, 6, 4)] ] ++ [Stroke 5 emptyI 2 4]
    orders = permutations six
    want = run six
    final = printOf (at' ended 0 blankW)
    (ops, apart, ended, mixes) = withSeed 15 (do
      (s, rops, bx) <- foldM draw1 ([blankW, blankW, blankW], [], [[], [], []]) (ixs (sceneOf 0))
      e <- mapM (\(j, b) -> drain (length b) (at' s j blankW) b) (ixs bx)
      let o = reverse rops
      m <- replicateR 5 (shuffleR o)
      pure (o, printOf (at' s 2 blankW) /= printOf (at' s 0 blankW), map fst e, m))
    draw1 (s, rops, bx) (i, (who, p, c)) = do
      let { j0 = who `mod` 3; q = stamp (at' s j0 blankW) who p c; s1 = modifyAt j0 (`takeAll` [q]) s; b1 = [ if j == j0 then b else b ++ [q] | (j, b) <- ixs bx ] }
      if i `mod` 5 /= 0 then pure (s1, q : rops, b1) else do
        r <- mapM (\(j, b) -> if j < 2 then drain 6 (at' s1 j blankW) b else pure (at' s1 j blankW, b)) (ixs b1)
        pure (map fst r, q : rops, map snd r)
    drain n v b | n <= (0 :: Int) || null b = pure (v, b)
                | otherwise = do { j <- rndInt (length b); let { (x, y) = splitAt j b }; drain (n - 1) (takeAll v (take 1 y)) (x ++ drop 1 y) }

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
-- ---- 色の計算（Double。sRGB は 0〜255）
type D3 = (Double, Double, Double)

d3 :: RGB -> D3
d3 (a, b, c) = (f2d a, f2d b, f2d c)

rgbOf :: D3 -> RGB
rgbOf (a, b, c) = (d2f a, d2f b, d2f c)

mapD :: (Double -> Double) -> D3 -> D3
mapD f (a, b, c) = (f a, f b, f c)

mixD :: D3 -> D3 -> Double -> D3              -- 2 色のあいだ
mixD (a, b, c) (d, e, f) t0 = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)
  where t = clampv t0 0 1

rnd3 :: D3 -> D3                              -- 整数に丸める
rnd3 = mapD (i2d . jsRound)

linOf, unlin :: Double -> Double              -- 画面の数 → 光の強さ、その逆
linOf v0 = let v = v0 / 255 in if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
unlin v0 = let v = clampv v0 0 1 in 255 * (if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055)

lumOf :: D3 -> Double                         -- 相対輝度 0〜1
lumOf (r, g, b) = 0.2126 * linOf r + 0.7152 * linOf g + 0.0722 * linOf b

ratioL :: Double -> Double -> Double          -- 輝度どうしの比
ratioL p q = (max p q + 0.05) / (min p q + 0.05)

ratioOf :: D3 -> D3 -> Double                 -- コントラスト比 1〜21
ratioOf a b = ratioL (lumOf a) (lumOf b)

labOf :: D3 -> D3                             -- CIELAB（D65）
labOf (r0, g0, b0) = (116 * y - 16, 500 * (x - y), 200 * (y - z))
  where
    (r, g, b) = (linOf r0, linOf g0, linOf b0)
    f t = if t > 216 / 24389 then t ** (1 / 3) else (t * 24389 / 27 + 16) / 116
    x = f ((0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.9504700)
    y = f (0.2126729 * r + 0.7151522 * g + 0.0721750 * b)
    z = f ((0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.0888300)

gapLab :: D3 -> D3 -> Double
gapLab (a, b, c) (d, e, f) = sqrt ((a - d) * (a - d) + (b - e) * (b - e) + (c - f) * (c - f))

dE :: D3 -> D3 -> Double                      -- 色の差
dE a b = gapLab (labOf a) (labOf b)
-- ---- まぜる（後ろから順に、くじで選んだ所と入れかえる）
shuffleR :: [a] -> Rand [a]
shuffleR xs = fmap swaps (mapM (\i -> fmap ((,) i) (rndInt (i + 1))) [n - 1, n - 2 .. 1])
  where
    n = length xs
    swaps js = V.toList (V.modify (\v -> mapM_ (\(i, j) -> VM.swap v i j) js) (V.fromList xs))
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
