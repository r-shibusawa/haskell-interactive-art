-- ============================================
-- 12 うっかりとかんちがい ─ まちがいは、人の不注意だけでなく、画面と手順の作り方で増えたり減ったりする。券売機で 3 つの場面をためす。
-- 1 後始末：目的（券）がすんだあとに残る手順は、忘れやすい。先にカードを返せば、忘れようがない。
-- 2 似たボタン：見分ける手がかりの差 δ が小さいほど、押しちがえる。押しちがいの割合 = Φ(−δ)。
-- 3 確認画面：何も起きない確認が続くと、読まなくなる。読む割合 = r + (1 − r)·ρ^(これまでの回数)。
-- どの確率も、この教材で決めた模型。利用者は合成。本物の機械の事故の割合ではない。
-- 1〜3 場面　← → 場面の強さ　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

crowdN :: Int
crowdN = 400                                  -- 合成の利用者（確認画面では、1 人が使う回数）

keepR, fadeR :: Double
keepR = 0.05                                  -- ★ 慣れきっても読む割合 r
fadeR = 0.93                                  -- ★ 1 回ごとの減り方 ρ

-- 場面：名前、つまみ、まちがいの名前、3 つの作り方、ひとこと
data Case = Case { nameC, knobC, wordC :: String, waysC :: [String], memoC :: String }

cases :: [Case]
cases =
  [ Case "forgetting to tidy up" "busyness" "cards left behind" ["ticket, then card", "card, then ticket", "a sound after the ticket"] "Same people, same number of steps: only the order changes, and nobody forgets the card. A reminding sound helps, but does not reach zero."
  , Case "pressing a similar button" "how alike the buttons are" "wrong presses" ["same colour and shape", "another colour", "another colour, moved away"] "Separate \"buy\" and \"stop\" not only by colour but also by shape, words and place. Then people who find colours hard to tell apart have a cue, too."
  , Case "no longer reading the confirmation" "share of dangerous actions" "not stopped" ["always ask", "ask only if dangerous", "never ask, offer undo"] "If the machine always asks, people press \"yes\" without reading. Asking only when it is dangerous, or offering undo afterwards, protects better." ]

caseOf :: Int -> Case
caseOf m = at' cases m (Case "" "" "" [] "")

danger :: Double -> Double                    -- あぶない操作の割合
danger u = 0.02 + 0.16 * u

chance :: Int -> Int -> Double -> Double      -- 場面 1・2 の、1 回ごとのまちがいの確率
chance m v u = if m == 0 then at' [p, 0, p * 0.3] v 0 else phiCdf (negate (at' [2.4 - 2.0 * u, 2.8 - 1.4 * u, 3.4 - 1.2 * u] v 0))
  where p = 0.02 + 0.3 * u

runs :: Int -> Int -> Double -> Int -> Int -> U.Vector Int     -- 合成の n 回：0 = 無事、1 = まちがい、2 = あぶなかったが止まった
runs m v u seed n = withSeed (1212 + seed * 17 + m * 5 + v) (if m < 2 then fmap (U.map (\r -> if r < p then 1 else 0)) (rndVec n) else fmap ask (rndVec (2 * n)))
  where
    p = chance m v u
    ask rs = U.fromList (go 0 0)
      where
        go i bored
          | i >= n = []
          | rs U.! (2 * i) < danger u = (if rs U.! (2 * i + 1) < (if v == 2 then 0.9 else keepR + (1 - keepR) * fadeR ** bored) then 2 else 1) : go (i + 1) bored      -- 「もどす」は、気づけば（0.9）直せる
          | otherwise = 0 : go (i + 1) (if v == 0 then bored + 1 else bored)

expect :: Int -> Int -> Double -> Int -> Double       -- まちがいの数の期待値（式）
expect m v u n
  | m < 2 = i2d n * chance m v u
  | v == 1 = 0
  | v == 2 = i2d n * q * 0.1
  | otherwise = sumOf [ q * (1 - keepR) * (1 - w) | w <- take n (iterate (* g) 1) ]
  where { q = danger u; g = q + (1 - q) * fadeR }

data World = World { mode, seed, demo :: !Int, levels :: ![Double], sims :: [U.Vector Int], clock :: !Double, auto :: !Bool }

start12 :: World
start12 = renew (World 0 1 0 [0.5, 0.5, 0.5] [] 0 True)

levelOf :: World -> Double
levelOf w = at' (levels w) (mode w) 0.5

renew :: World -> World
renew w = w { sims = [ runs (mode w) v (levelOf w) (seed w) crowdN | v <- [0, 1, 2] ], clock = 0 }

main :: IO ()
main = runSketch (sketch "112-12 Slips and mistakes" start12)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "slips" env (scene env w) >> pure w
      k -> pure (onKey k w) }

step :: Double -> World -> World
step dt w0
  | auto w && clock w > 13 = renew w { demo = demo w + 1, mode = (demo w + 1) `mod` 3, seed = seed w + 1 }
  | otherwise = w
  where w = w0 { clock = clock w0 + dt }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start12
  Ch 'n' -> hand w { seed = seed w + 1 }
  ArrL -> hand w { levels = modifyAt (mode w) (\v -> max 0 (toFixed 1 (v - 0.1))) (levels w) }
  ArrR -> hand w { levels = modifyAt (mode w) (\v -> min 1 (toFixed 1 (v + 0.1))) (levels w) }
  _ | d >= 1 && d <= 3 -> hand w { mode = d - 1 }
  _ -> w
  where { hand v = renew v { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env (
  [ kamiBg env, hudTitle env "Slips and mistakes" "1-3 scene   LEFT RIGHT strength   N new people   A auto   R restart   S save", say (show (mode w + 1) ++ " " ++ nameC c) 40 112 shu 18 L
  , say (knobC c ++ ": " ++ (if mode w == 2 then fmtN (danger (levelOf w) * 100) 0 ++ " %" else fmtN (levelOf w) 1) ++ "     use " ++ show n ++ " of " ++ show crowdN ++ " (synthetic)") (envW env - 40) 112 ink 14 R ]
  ++ [ lane w v a (40 + i2f v * (wd + 20)) 128 wd (envH env - 240) n | (v, a) <- ixs (sims w) ]
  ++ [ panelBox 40 (envH env - 98) (envW env - 80) 58, sayBox (memoC c) 58 (envH env - 74) (envW env - 116) ink, autoBadge env (auto w), drawSelfTest env ])
  where { c = caseOf (mode w); wd = (envW env - 80 - 40) / 3; n = min crowdN (floorI (clock w * clock w * 3.2 + clock w * 2)) }

lane :: World -> Int -> U.Vector Int -> Float -> Float -> Float -> Float -> Int -> Picture
lane w v a x y wd h n = Pictures (
  [ panelBox x y wd h, sayFit (at' (waysC c) v "") (x + 16) (y + 26) ink 16 L (wd - 32), machine w v (x + 14) (y + 38) (wd - 28) mh ((clock w - 1.7 * i2d turn) / 1.7) (a U.! i0) i0 ]
  ++ [ boxA 255 (if i >= n then (232, 237, 239) else if r == 1 then shu else if r == 2 then okc else mizu) (x + 16 + i2f (i `mod` 32) * d) (y + mh + 54 + i2f (i `div` 32) * d) (d - 2) (d - 2) | (i, r) <- ixs (U.toList a) ]
  ++ [ say (wordC c) (x + 16) ty dimc 14 L, say (show bad) (x + wd - 16) (ty + 2) (if bad > 0 then shu else okc) 24 R, sayFit ("theory: " ++ fmtN (expect (mode w) v (levelOf w) crowdN) 1 ++ " in " ++ show crowdN ++ " uses") (x + 16) (ty + 26) ink 14 L (wd - 130)
     , if mode w == 2 then say ("stopped " ++ show (U.length (U.filter (== 2) (U.take n a)))) (x + wd - 16) (ty + 26) okc 14 R else Blank ])
  where
    c = caseOf (mode w)
    mh = h * 0.5
    turn = floorI (clock w / 1.7)
    i0 = turn * 7 `mod` crowdN
    d = min ((wd - 30) / 32) ((h - mh - 116) / 13)
    ty = y + h - 44
    bad = U.length (U.filter (== 1) (U.take n a))

person :: Float -> Float -> Float -> RGB -> Picture
person x y s c = Pictures [ ell 26 ink x (y + 2) (s * 0.6) (s * 0.1), polyA 255 c body, lineP 1.5 ink (body ++ take 1 body), ell 255 ink x (y - s * 0.72) (s * 0.34 + 1.5) (s * 0.36 + 1.5), ell 255 panelc x (y - s * 0.72) (s * 0.34 - 1.5) (s * 0.36 - 1.5) ]
  where body = [(x - s * 0.2, y), (x - s * 0.16, y - s * 0.55), (x + s * 0.16, y - s * 0.55), (x + s * 0.2, y)]

card :: Float -> Float -> Picture
card x y = Pictures [rectSF 1.3 ink kin 3 (x - 17) (y - 11) 34 22, boxA 255 ink (x - 17) (y - 5) 34 5]

machine :: World -> Int -> Float -> Float -> Float -> Float -> Double -> Int -> Int -> Picture      -- 券売機の絵。u = 1 人ぶんの時間 0〜1、r = その人の結果
machine w v x y wd h u r i0 = Pictures (
  [ rectSF 1.6 ink (214, 232, 238) 10 mx (y + h * 0.06) mw (h * 0.89), rectSF 1.6 ink panelc 6 (mx + mw * 0.08) (y + h * 0.12) (mw * 0.84) (h * 0.44) ]
  ++ before ++ [person px base (h * 0.6) (mixCol c shiro 0.45)])
  where
    (mx, mw, base) = (x + wd * 0.08, wd * 0.5, y + h * 0.95)
    (sx, sy) = (mx + mw * 0.5, y + h * 0.34)
    c = at' [aoi, kin, namari, okc] (i0 `mod` 4) aoi
    out = if u > 0.82 then d2f ((u - 0.82) / 0.18) else 0
    px = x + wd * 0.76 + out * wd * 0.16
    msg s yy cc = sayFit s sx yy cc 14 C (mw * 0.78)
    result s cc = say s sx (y + h * 0.76) cc 14 C
    before = case mode w of { 0 -> slots; 1 -> buttons; _ -> confirm }
    -- 場面 1：カードと券
    slots =
      let { cs = (mx + mw * 0.28, y + h * 0.68); ts = (mx + mw * 0.72, y + h * 0.68); cardOut = if v == 1 then 0.4 else 0.62; ticket = if v == 1 then 0.68 else 0.4
          ; take' t = d2f (clampv ((u - t - 0.08) / 0.12) 0 1); (hx, hy) = (px - 22, base - h * 0.32); k1 = take' ticket; k2 = if r == 0 then take' cardOut else 0 }
      in [ Pictures [roundA 255 ink 2 (a - 22) (b - 3) 44 7, say s a (b + 42) dimc 14 C] | ((a, b), s) <- [(cs, "card"), (ts, "ticket")] ]
         ++ [ msg (if u < 0.4 then "choose a place" else if u < 0.62 then (if v == 1 then "take your card" else "take your ticket") else if v == 1 then "take your ticket" else if v == 2 then "beep! your card!" else "take your card") (sy + 5) (if u >= 0.62 && v == 2 then shu else ink) ]
         ++ [ rectSF 1.3 ink (255, 236, 226) 2 (fst ts + (hx - fst ts) * k1 - 13) (snd ts + 4 + (hy - snd ts) * k1) 26 16 | u > ticket ]
         ++ [ Pictures [card (fst cs + (hx - fst cs) * k2) (snd cs + 14 + (hy - snd cs - 14) * k2), if r /= 0 && u > 0.82 then say "forgotten!" (fst cs + 14) (snd cs - 12) shu 15 C else Blank] | u > cardOut ]
    -- 場面 2：「買う」と「やめる」
    buttons =
      let { bw = mw * 0.33; gap = if v == 2 then mw * 0.1 else 6; by = sy - 16; x1 = sx - gap / 2 - bw; x2 = sx + gap / 2; y2 = if v == 2 then by + h * 0.12 else by
          ; k = d2f (minJerk (clampv (u / 0.5) 0 1)) * (1 - out); tx = if r > 0 then x2 + bw * 0.4 else x1 + bw * 0.5; ty = (if r > 0 then y2 else by) + 30; hx = px - 20 + (tx - px + 20) * k; hy = base - h * 0.32 + (ty - base + h * 0.32) * k }
      in [ msg "buy it?" (by - 12) ink, rectSF 1.3 ink (if v > 0 then (250, 200, 180) else (224, 236, 240)) (if v > 0 then 16 else 5) x1 by bw 32, rectSF 1.3 ink (224, 236, 240) 5 x2 y2 bw 32, say "buy" (x1 + bw / 2) (by + 21) ink 14 C, say "stop" (x2 + bw / 2) (y2 + 21) ink 14 C, capSeg 255 7 c (px - 8) (base - h * 0.32) hx hy ]
         ++ [ result (if r > 0 then "oops, pressed \"stop\"" else "bought") (if r > 0 then shu else okc) | u > 0.5 ]
    -- 場面 3：確認画面
    confirm =
      let { bad = r > 0; ask = v == 0 || v == 1 && bad }
      in [ msg (if bad then "delete all" else "print 1 page") (sy - h * 0.12) (if bad then shu else ink) ]
         ++ (if ask && u > 0.2 && u < 0.7 then [ rectSF 1.4 ink (255, 250, 226) 6 (sx - mw * 0.37) (sy - 16) (mw * 0.74) 46, sayFit (if bad then "really delete?" else "are you sure?") sx (sy + 2) ink 14 C (mw * 0.7), say "yes    no" sx (sy + 22) aoi 14 C ]
             else [ btn (sx - mw * 0.25) sy (mw * 0.5) 28 "<- undo" okc (bad && r == 2 && u > 0.55) 14 | v == 2 && u > 0.3 ])
         ++ [ result (if not bad then "fine" else if r == 2 then (if v == 2 then "undone" else "noticed, stopped") else "went on unread...") (if r == 1 then shu else okc) | u > 0.7 ]

-- ---------- やってみよう ----------
-- 1. 1 の場面で「いそがしさ」（busyness）を 0 と 1 にしよう。順番を変えた機械（まん中）は？
-- 2. 3 の場面で、あぶない操作をまれにすると、「毎回きく」はどうなる？
-- 3. 身のまわりの機械で、目的のあとに残る手順をさがそう。先にできないかな？
-- 4. ★ fadeR（慣れの速さ）を 0.99 にすると、毎回きくのも役に立つ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("場面 1・2：4 万回の数は、式の期待値と合う（±5 標準偏差）", and [ abs (cnt m v u 90 40000 - e) <= 5 * sqrt (e + 1) | m <- [0, 1], v <- [0, 1, 2], u <- [0.2, 0.9], let e = expect m v u 40000 ])
  , ("場面 3「毎回きく」：150 回ぶんの平均は、慣れの式の期待値と合う（6 % 以内）", near (sumOf [ cnt 2 0 0.5 (200 + k) crowdN | k <- [0 .. 149] ] / 150 / expect 2 0 0.5 crowdN) 1 0.06)
  , ("カードを先に返す順なら、取り忘れは 0。いそがしくても変わらない", and [ cnt 0 1 u 3 5000 == 0 | u <- [0, 0.5, 1] ] && cnt 0 0 1 3 5000 > 0)
  , ("手がかりを足すほど、押しちがいはへる。似ているほど、ふえる", and [ chance 1 0 u > chance 1 1 u && chance 1 1 u > chance 1 2 u | u <- [0, 0.5, 1] ] && and [ chance 1 v 0.9 > chance 1 v 0.1 | v <- [0, 1, 2] ])
  , ("手がかりの差が 0 なら、押しちがいは五分五分", near (phiCdf 0) 0.5 1e-12 && near (phiCdf (-1.959964)) 0.025 1e-6)
  , ("「毎回きく」は、あぶない操作がまれなほど、見のがす割合が高い", missed 0 > missed 0.5 && missed 0.5 > missed 1 && missed 0.5 > 0.7)
  , ("見のがす数は「毎回きく」>「もどす」>「あぶない時だけ」", expect 2 0 0.5 400 > expect 2 2 0.5 400 && expect 2 2 0.5 400 > expect 2 1 0.5 400) ]
  where
    cnt m v u seed' n = i2d (U.length (U.filter (== 1) (runs m v u seed' n)))
    missed u = expect 2 0 u crowdN / (i2d crowdN * danger u)

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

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

-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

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

rndVec :: Int -> Rand (U.Vector Double)  -- rnd を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

phiCdf :: Double -> Double                    -- 正規分布の下側の確率 Φ(z)（誤差関数の級数と連分数）
phiCdf z = if z < 0 then (1 - e) / 2 else (1 + e) / 2
  where
    x = abs z / sqrt 2
    e | x < 2.5 = 2 / sqrt pi * snd (foldl' (\(!t, !s) n -> let t' = t * (-(x * x)) / n in (t', s + t' / (2 * n + 1))) (x, x) [1 .. 79])
      | otherwise = 1 - exp (-(x * x)) / sqrt pi / (x + foldl' (\f k -> (k / 2) / (x + f)) 0 [60, 59 .. 1])

toFixed :: Int -> Double -> Double            -- 小数 d 桁に丸める
toFixed d v = i2d (jsRound (v * 10 ^ d)) / 10 ^ d

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

btn :: Float -> Float -> Float -> Float -> String -> RGB -> Bool -> Float -> Picture   -- ボタン。on = 朱でぬる
btn x y w h s c on sz = Pictures [ rectSF (if on then 2.4 else 1.6) (if on then shu else c) (if on then (253, 226, 216) else panelc) (min 8 (h / 3)) x y w h
  , sayFit s (x + w / 2) (y + h / 2 + sz * 0.42) (if on then shu else ink) sz C (max 10 (w - 8)) ]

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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
