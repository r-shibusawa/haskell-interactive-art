-- ============================================
-- 15 小さな会話劇 🔊 ─ 2 体のロボットと人が、ことばを使わずに劇をする。使えるのは、視線・うなずき・身ぶり・音・間だけ。台本の札を並べかえて、自分の劇にしよう。
-- 札は 1 枚ずつ順番に演じられ、「同時に」の札は、前の札と一緒に始まる。劇の長さ = 組ごとの、いちばん長い札の合計。止まっている時間（間）も、りっぱな演技。
-- 舞台の姿は、台本と時刻だけから決まるので、コマの速さが変わっても、同じ劇になる。気持ちを読みとるのは見る人で、ロボットは合図を出しているだけ。
-- 1〜3 台本　スペース 止める・進める　← → 札を選ぶ　↑↓ しぐさを変える　W だれが　Z X 札を動かす　I 足す　D 消す　T 同時に　V 間の長さ　Q 音　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Art.Runtime (isTestMode)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Act = SeeMate | SeeStar | SeeHall | Nodding | Shaking | Pointing | Waving | Bowing | Offering | Taking | Putting | ToneRise | ToneFall | ToneShake | Resting deriving (Eq, Enum, Bounded)

acts :: [(Act, String, String, Double)]       -- ★ しぐさ：台本に書く名前、画面の名前、かかる秒
acts =
  [ (SeeMate, "partner", "look at the partner", 0.7), (SeeStar, "star", "look at the star", 0.7), (SeeHall, "hall", "look at the hall", 0.7), (Nodding, "nod", "nod", 0.9), (Shaking, "shake", "shake the head", 1)   -- 相手を見る、星を見る、客席を見る、うなずく、首を横にふる
  , (Pointing, "point", "point", 1.2), (Waving, "wave", "wave", 1.3), (Bowing, "bow", "bow", 1.2), (Offering, "please", "\"please\"", 1.2), (Taking, "take", "take", 1), (Putting, "put", "put back", 1)                 -- 指さす、手をふる、おじぎ、どうぞ、取る、置く
  , (ToneRise, "rise", "rising sound", 0.5), (ToneFall, "fall", "falling sound", 0.7), (ToneShake, "wobble", "wobbly sound", 0.9), (Resting, "pause", "(pause)", 1) ]                                                  -- 上がる音、下がる音、ゆれる音、間

infoOf :: Act -> (String, String, Double)
infoOf a = fromMaybe ("", "", 1) (listToMaybe [ (s, n, t) | (b, s, n, t) <- acts, a == b ])

secOf :: Act -> Double
secOf a = let (_, _, t) = infoOf a in t

shortOf, longOf :: Act -> String
shortOf a = let (s, _, _) = infoOf a in s
longOf a = let (_, n, _) = infoOf a in n

persons :: [String]                           -- ミント、すもも、人
persons = ["Mint", "Plum", "person"]

plays :: [(String, String)]                   -- ★ 台本：だれ（0〜2）と、しぐさ。+ は「前の札と同時に」（ゆずりあい、見つけたよ、すれちがい）
plays =
  [ ("After you", "0 star|1 star +|0 point|1 point +|0 partner|1 partner +|2 pause|0 fall|0 please|1 shake|1 please|2 star|2 take|0 partner|1 partner +|0 rise|1 nod +|2 bow")
  , ("Found it", "0 hall|0 star|0 rise|0 partner|1 partner|0 point|0 star +|1 star|1 partner|1 nod|0 nod +|0 take|0 please|1 rise|1 bow|2 wave")
  , ("Missed", "0 partner|0 wave|1 star +|0 pause|0 fall|0 hall|1 partner|1 rise|1 pause|0 partner|0 wobble|1 bow|0 nod|0 wave|1 wave +|2 nod +") ]

data Card = Card { who :: !Int, act :: !Act, same :: !Bool } deriving Eq
data Cue = Cue { cid :: !Int, card :: !Card, at0, to0 :: !Double }
data Plan = Plan { cues :: [Cue], lenT :: !Double }

-- ---- 台本のしくみ
readPlay :: String -> Maybe [Card]            -- 知らないことばがあれば Nothing
readPlay s = mapM one (cut s)
  where
    cut t = let (a, r) = break (== '|') t in a : (case r of { (_ : q) -> cut q; [] -> [] })
    one t = case words t of
      (w : a : r) -> Card <$> lookup w [("0", 0), ("1", 1), ("2", 2)] <*> listToMaybe [ b | (b, n, _, _) <- acts, n == a ] <*> pure (r == ["+"])
      _ -> Nothing

compile :: [Card] -> Double -> Plan           -- 札 → 始まりと終わりの時刻。「同時に」の札は、前の札と同じ時刻に始まる
compile cards rest = go (ixs cards) 0 0 []
  where
    go [] _ end out = Plan (reverse out) end
    go ((i, c) : r) from end out =
      let { !f | same c && i > 0 = from
               | i > 0 = end + rest
               | otherwise = 0
          ; !t = f + secOf (act c) }
      in go r f (max (if same c && i > 0 then end else f) t) (Cue i c f t : out)

between :: Plan -> Double -> Double -> [Cue]  -- 時刻 a をすぎて b までに始まる札（はじまり 0 の札は a = −1 から数える）
between p a b = [ c | c <- cues p, at0 c > a, at0 c <= b ]

owner :: Plan -> Double -> Int                -- 星を持っている人（−1 = 台の上）
owner p t = foldl' one (-1) [ card c | c <- cues p, t >= at0 c + secOf (act (card c)) * 0.6 ]
  where one o c | act c == Taking = who c
                | act c == Putting && o == who c = -1
                | otherwise = o

data Arm = ArmRest | ArmPoint | ArmWave | ArmGive deriving Eq
data Pose = Pose { gaze, old :: !Act, mixv, nodP, turnP, up, sing, bowP, swing :: !Double, arm :: !Arm, fing :: !Bool }

poseAt :: Plan -> Int -> Double -> Pose       -- その時刻の姿：視線は次に変わるまで残り、うなずきや手は札の間だけ
poseAt p w t = foldl' one (Pose SeeHall SeeHall 1 0 0 0 0 0 0 ArmRest False) [ c | c <- cues p, who (card c) == w, t >= at0 c ]
  where
    one q c
      | a `elem` [SeeMate, SeeStar, SeeHall] = if gaze q == a then q else q { old = gaze q, gaze = a, mixv = smooth01 (u / 0.6) }
      | u >= 1 = q
      | otherwise = case a of
          Nodding -> q { nodP = max 0 (sin (u * 4 * pi)) }
          Shaking -> q { turnP = sin (u * 4 * pi) * bell }
          Bowing -> q { bowP = bell, nodP = bell }
          Pointing -> q { arm = ArmPoint, up = hold, fing = True }
          Taking -> q { arm = ArmPoint, up = hold, fing = False }
          Putting -> q { arm = ArmPoint, up = hold, fing = False }
          Waving -> q { arm = ArmWave, up = hold, swing = sin (u * 6 * pi) }
          Offering -> q { arm = ArmGive, up = hold }
          _ | isTone a -> q { sing = bell }
            | otherwise -> q
      where { a = act (card c); u = (t - at0 c) / secOf a; bell = sin (pi * clampv u 0 1); hold = smooth01 (min u (1 - u) / 0.28) }

isTone :: Act -> Bool
isTone a = a `elem` [ToneRise, ToneFall, ToneShake]

tunesOf :: Card -> [Tune]                     -- 札の音
tunesOf c = case act c of
  ToneRise -> [Tune [b, b * 1.12, b * 1.5] 0.4 0.55 Triangle]
  ToneFall -> [Tune [b * 1.2, b, b * 0.75] 0.6 0.5 Triangle]
  ToneShake -> [Tune [ b * (1 - 0.01 * i + 0.07 * sin (i * 1.9)) | i <- [0 .. 18] ] 0.8 0.5 Triangle]
  Nodding -> [Tune [b * 0.7, b * 0.66] 0.12 0.25 Sine]
  Pointing -> [Tune [b * 1.5, b * 1.5] 0.09 0.2 Sine]
  _ -> []
  where b = at' [440, 330, 250] (who c) 330

data World = World { playNo, pick :: !Int, cards :: ![Card], plan :: !Plan, time, rest0 :: !Double, fired, run :: !Bool, com :: !Com }

start15 :: World
start15 = open 0 (World 0 0 [] (Plan [] 0) 0 0.25 False True com0)

open :: Int -> World -> World                 -- k 番の台本を開く
open k w = stageAt 0 w { playNo = k, cards = fromMaybe [] (readPlay (snd (at' plays k ("", "")))), pick = 0 }

stageAt :: Double -> World -> World           -- 時刻 t から演じる
stageAt t w = w { plan = compile (cards w) (rest0 w), time = t, fired = False }

main :: IO ()
main = runSketch (sketch "120-15 A small play" start15)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep = \_ dt w -> let (w', ts) = step (frameDt dt) w in w' `seq` (playTunes (com w') ts >> pure w')
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "puppet-theater" env (scene env w) >> pure w
      k -> do
        let { w' = maybe (onKey k w) (onClick env w) (clickOf env ev); beep = cOn (com w') && k == Ch 'q' }
        wakeSound (com w) (com w')
        playTunes (com w') [ Tune [440, 520] 0.15 0.4 Triangle | beep ]
        pure w' }

step :: Double -> World -> (World, [Tune])
step dt w
  | not (run w) = (w, [])
  | t <= lenT (plan w) + 2 = (w1, ts)
  | cAuto (com w) = (open ((playNo w + 1) `mod` length plays) w1, ts)
  | otherwise = (stageAt 0 w1, ts)
  where
    before = if time w == 0 && not (fired w) then -1 else time w
    t = time w + dt
    cs = between (plan w) before t
    ts = concatMap (tunesOf . card) cs
    w1 = w { time = t, fired = fired w || not (null cs), pick = if cAuto (com w) then maybe (pick w) cid (listToMaybe (reverse cs)) else pick w }

onClick :: Env -> World -> (Float, Float) -> World
onClick env w0 p = case chipHit (map fst plays) 122 124 p of
  Just k -> (open k m) { run = True }
  Nothing -> case [ i | (i, b) <- cardBoxes (cardArea env) w, inBox p b ] of { (i : _) -> m { pick = i }; _ -> w }
  where { w = if cOn (com w0) then w0 else w0 { com = toggleSound (com w0) }; m = w { com = (com w) { cAuto = False } } }

edit :: ([Card] -> Int -> ([Card], Int)) -> World -> World      -- 直したら、その札の少し前から演じる
edit f w = (stageAt (max 0 (maybe 0 at0 (listToMaybe (drop j (cues (compile cs (rest0 w))))) - 0.6)) w { cards = cs, pick = j }) { fired = True, run = True }
  where { (cs, i) = f (cards w) (pick w); j = clampI i 0 (max 0 (length cs - 1)) }

swapWith :: Int -> [Card] -> Int -> ([Card], Int)     -- 札を d だけ動かす
swapWith d cs i = case (cs' i, cs' j) of
  (Just a, Just b) -> (modifyAt i (const b) (modifyAt j (const a) cs), j)
  _ -> (cs, i)
  where { j = i + d; cs' k = if k < 0 then Nothing else listToMaybe (drop k cs) }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'q' -> w { com = toggleSound (com w) }
  Ch 'a' -> let c = com w in w { com = c { cAuto = not (cAuto c) }, run = run w || not (cAuto c) }
  Ch 'r' -> start15 { com = (com w) { cAuto = True } }
  Spc -> m { run = not (run w) }
  ArrR -> m { pick = clampI (pick w + 1) 0 (max 0 (length (cards w) - 1)) }
  ArrL -> m { pick = clampI (pick w - 1) 0 (max 0 (length (cards w) - 1)) }
  ArrU -> change (\c -> c { act = turnAct (-1) (act c) })
  ArrD -> change (\c -> c { act = turnAct 1 (act c) })
  Ch 'w' -> change (\c -> c { who = (who c + 1) `mod` 3 })
  Ch 't' -> change (\c -> c { same = not (same c) })
  Ch 'z' -> edit (swapWith (-1)) m
  Ch 'x' -> edit (swapWith 1) m
  Ch 'i' -> edit (\cs i -> if length cs < 26 then (take (i + 1) cs ++ Card (maybe 0 who (listToMaybe (drop i cs))) Resting False : drop (i + 1) cs, i + 1) else (cs, i)) m
  Ch 'd' -> edit (\cs i -> if length cs > 1 then (take i cs ++ drop (i + 1) cs, i) else (cs, i)) m
  Ch 'v' -> edit (,) m { rest0 = if rest0 w >= 0.9 then 0 else rest0 w + 0.25 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> (open (digitOf k - 1) m) { run = True }
    | otherwise -> w
  where
    m = w { com = (com w) { cAuto = False } }
    change f = edit (\cs i -> (modifyAt i f cs, i)) m
    turnAct d a = toEnum ((fromEnum a + d) `mod` (fromEnum (maxBound :: Act) + 1))

-- ---- 画面
cardArea :: Env -> Box
cardArea env = let hh = envH env - 124 in (30, 98 + hh * 0.66, envW env - 60, hh * 0.34 - 14)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "A small play" "1-3 play   SPACE stop   LEFT RIGHT card   UP DOWN action   W who   Z X move   I D add, delete   T together   V gaps   Q sound   A R S"
  , stage (30, 84, envW env - 60, (envH env - 124) * 0.66) w, cardView (cardArea env) w, soundBadge env (com w), autoBadge env (cAuto (com w)), drawSelfTest env ]

stage :: Box -> World -> Picture
stage (x, y, w, h) st = Pictures (
  [ theater x y w h ] ++ concat [ actor i | i <- [2, 0, 1] ]
  ++ [ softDot (fst star) (snd star) 44 spot 0.8, toy 3 (fst star) (snd star) 17 (255, 222, 120) ]
  ++ (if shut > 0.001 then [ clipBox x y w h 12 [ Translate x y (Scale shut 1 cloth), Translate (x + w) y (Scale (-shut) 1 cloth) ] ] else [])
  ++ [ roundA 190 (40, 16, 44) 14 (x + w / 2 - 210) (y + h - 40) 420 28, sayFit (if not (null nowOn) then joinWith "    " [ if act c == Resting then "(pause)" else at' persons (who c) "" ++ ": " ++ longOf (act c) | c <- nowOn ] else if t > lenT p then "The end" else "...") (x + w / 2) (y + h - 21) kami 15 C 400
     , drawChips (map fst plays) (playNo st) (x + 92) (y + 40), if run st then Blank else say "stopped (SPACE: go on)" (x + w - 90) (y + 60) spot 14 R ])
  where
    p = plan st
    s = h * 0.72
    t = time st
    own = owner p t
    sx = x + w * 0.5
    sy = y + h * 0.66
    nowOn = [ card c | c <- cues p, t >= at0 c, t < to0 c ]
    shut = d2f (clampv (if t < 0.7 then 1 - t / 0.7 else if t > lenT p + 1 then (t - lenT p - 1) / 0.8 else 0) 0 1)
    cloth = drapes 0 0 (w / 2) h (96, 30, 62) (154, 58, 92) 26
    xOf i = x + w * at' [0.25, 0.75, 0.5] i 0.5
    -- i 番の役者の、大きさ・足もと・人形・手の場所
    figure i = (fy + d2f (bowP q) * big * 0.04, big * (1 - 0.05 * d2f (bowP q)), pup, q)
      where
        q = poseAt p i t
        big = if i == 2 then s * 0.72 else s
        fy = if i == 2 then y + h * 0.8 else y + h * 0.95
        right = i == 0
        m = if right then 1 else -1
        toward g = case g of
          SeeMate -> if i == 2 then (if sin (t * 0.7) > 0 then 0.9 else -0.9, 0.1) else (0.95 * m, 0)
          SeeStar -> if i == 2 then (0, 1) else (0.8 * m, 0.55)
          _ -> (0, 0.12)
        blend (a, b) (c, d) v = (a + (c - a) * v, b + (d - b) * v)
        lk = blend (toward (old q)) (toward (gaze q)) (mixv q)
        goal = case arm q of { ArmPoint -> (0.35, 0.2); ArmWave -> (-0.3, -1.3 + 0.35 * swing q); ArmGive -> (0.75, 0.05); ArmRest -> (0.94, 1.39) }
        ar = if own == i && arm q /= ArmGive then (0.7, -0.35) else blend (0.94, 1.39) goal (up q)
        base = if i == 2 then person0 else robot0
        posed = base { suit = at' [mint, (186, 130, 184), spot] i spot, look = lk, turn = fst lk * 0.5 + 0.7 * turnP q, nod = clampv (nodP q + snd lk * 0.3) (-1) 1, talk = sing q, lamp = if i < 2 then 0.12 + 0.88 * sing q else 0
                     , finger = if fing q && up q > 0.5 then (if right then HandR else HandL) else NoHand }
        pup = if right then posed { armR = ar } else posed { armL = (pi - fst ar, pi - snd ar) }
    star | own < 0 = (sx, sy)
         | otherwise = let { (fy, big, pup, _) = figure own; (hx, hy) = handAt (xOf own) fy big pup (own == 0) } in (hx + (if own == 0 then 4 else -4), hy - big * 0.06)
    actor i = [ puppet (xOf i) fy big pup ]
              ++ [ linePA (255 * d2f (min 1 (sing q * 2))) 4 spot [ (xOf i + big * 0.12 + v * 80, fy - big * 1.03 - (case a of { ToneRise -> 26; ToneFall -> -26; _ -> 0 }) * (v - 0.5) + (if a == ToneShake then 9 * sin (v * 20) else 0)) | k <- [0 .. floorI (24 * u)], let v = i2f k / 24 ]
                 | sing q > 0.05, Just c <- [listToMaybe [ e | e <- cues p, who (card e) == i, t >= at0 e, t < to0 e, isTone (act (card e)) ]], let { a = act (card c); u = (t - at0 c) / secOf a } ]
              ++ (if i == 2 then [ roundA 255 (96, 58, 56) 6 (sx - 46) (sy + 18) 92 (h * 0.2), roundA 255 (126, 78, 70) 5 (sx - 54) (sy + 12) 108 12 ] else [])
      where (fy, big, pup, q) = figure i

xAt :: Box -> Plan -> Double -> Float         -- 時刻 → 台本の横の場所
xAt (x, _, w, _) p t = x + 74 + (w - 90) * d2f (t / max 0.1 (lenT p))

rowH :: Box -> Float
rowH (_, _, _, h) = (h - 70) / 3

cardBoxes :: Box -> World -> [(Int, Box)]     -- 札の場所（同じ人の、同時の札は、たてに分ける）
cardBoxes b@(_, y, _, _) st = [ (cid c, (xAt b p (at0 c), y + 38 + i2f (who (card c)) * rh + i2f i * (bh + 1), xAt b p (to0 c) - xAt b p (at0 c) - 2, if n > 1 then bh else rh - 4))
  | c <- cues p, let { twins = [ cid o | o <- cues p, who (card o) == who (card c), at0 o == at0 c ]; n = length twins; i = length (takeWhile (/= cid c) twins); bh = (rh - 4) / i2f n - 1 } ]
  where { p = plan st; rh = rowH b }

cardView :: Box -> World -> Picture           -- 台本の札（時間の順。横の長さ = かかる秒）
cardView b@(x, y, w, h) st = Pictures (
  [ sheet x y w h "Script", say (fmtN (lenT p) 1 ++ " s   " ++ show (length (cards st)) ++ " cards   gap " ++ fmtN (rest0 st) 2 ++ " s") (x + 76) (y + 25) dimc 14 L ]
  ++ [ say (at' persons (who c) "" ++ ": " ++ longOf (act c) ++ (if same c && pick st > 0 then " (with the one before)" else "")) (x + w - 16) (y + 25) ink 15 R | c <- take 1 (drop (pick st) (cards st)) ]
  ++ concat [ [ roundA 255 (246, 237, 224) 4 (x + 74) (y0 + i2f i * rh) (w - 90) (rh - 4), say n (x + 14) (y0 + i2f i * rh + rh * 0.6) ink 14 L ] | (i, n) <- ixs persons ]
  ++ concat [ [ roundA 255 (if act c == Resting then (226, 214, 206) else at' [mint, (200, 160, 200), spot] (who c) spot) 5 bx by bw bh, if i == pick st then frameR 3 ink 5 (bx + 1) (by + 1) (bw - 2) (bh - 2) else Blank, sayFit (shortOf (act c)) (bx + bw / 2) (by + bh / 2 + 5) ink 14 C (bw - 4) ]
            | ((i, (bx, by, bw, bh)), c) <- zip (cardBoxes b st) (map card (cues p)) ]
  ++ [ seg 255 2 rosed u (y0 - 4) u (y0 + 3 * rh), say "Click a card to choose it. A script can have up to 26 cards." (x + 14) (y + h - 10) dimc 14 L ])
  where { p = plan st; y0 = y + 38; rh = rowH b; u = xAt b p (min (lenT p) (time st)) }

-- ---------- やってみよう ----------
-- 1. 3 番の「すれちがい」（Missed）で、4 枚めの「間」（pause）を D で消そう。さびしさは、どう変わる？
-- 2. V で札と札の間を 0 にすると、同じ札なのに、別の劇に見える？
-- 3. 「相手を見る → 星を見る → 相手を見る」（02 のいっしょに見る）を、自分の劇に入れよう
-- 4. ★ plays に、自分の台本を 1 つ足そう。題名は、見た人につけてもらおう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("劇の長さ = 組ごとのいちばん長い札 + 間（40 本の台本）", and [ near (lenT p) (sum gs + r * i2d (length gs - 1)) 1e-9 | (cs, r, p) <- runs, let gs = map maxOf (groups cs) ])
  , ("どのコマの速さでも、札は 1 枚もぬけず、2 度も演じない", and [ all (== 1) (U.toList (U.accum (+) (U.replicate (length cs) (0 :: Int)) [ (cid c, 1) | (a, b) <- slices dt (lenT p) (-1) 0, c <- between p a b ])) | (cs, _, p) <- runs, dt <- [0.016, 0.1, 0.37] ])
  , ("札の順番が守られ、「同時に」の札は前の札と同じ時刻", and [ at0 c >= at0 b - 1e-12 && (if same (card c) then at0 c == at0 b else at0 c >= to0 b + r - 1e-9) | (_, r, p) <- runs, (b, c) <- zip (cues p) (drop 1 (cues p)) ])
  , ("姿は時刻だけで決まり、どの値も決めた範囲の中", and [ nodP a == nodP b && up a == up b && unit (nodP a) && abs (turnP a) <= 1 && unit (up a) && unit (mixv a) | (_, _, p) <- runs, w <- [0, 1, 2], t <- times p, let { a = poseAt p w t; b = poseAt p w t } ])
  , ("星は、いつも 1 か所（台の上か、だれか 1 人の手）", and [ owner p t `elem` [-1, 0, 1, 2] | (_, _, p) <- runs, t <- times p ])
  , ("札を動かしても中身は減らず、もどせば、もとの台本", let { c0 = scriptOf 0; go d (c, i) = swapWith d c i; two = go 1 (go 1 (c0, 3)); back = go (-1) (go (-1) two) } in sort (map code (fst two)) == sort (map code c0) && back == (c0, 3))
  , ("用意した 3 つの台本は、知らないしぐさがなく、8〜30 秒", and [ maybe False (\c -> length c >= 8 && all ((<= 2) . who) c && lenT (compile c 0.25) >= 8 && lenT (compile c 0.25) <= 30) (readPlay s) | (_, s) <- plays ])
  , ("取る → 置く → 別の人が取る、で星が移る", let g = compile (fromMaybe [] (readPlay "2 take|2 put|0 take")) 0 in map (owner g) [0.2, 1.2, 1.9, 3] == [-1, 2, -1, 0]) ]
  where
    unit v = v >= 0 && v <= 1
    code c = who c * 100 + fromEnum (act c) * 2 + fromEnum (same c)
    scriptOf i = fromMaybe [] (readPlay (snd (at' plays i ("", ""))))
    times p = takeWhile (< lenT p) (iterate (+ 0.23) 0)
    slices dt end lastT t = if lastT >= end then [] else (lastT, t) : slices dt end t (t + dt)
    groups :: [Card] -> [[Double]]            -- 同時に始まる札の組ごとの秒
    groups [] = []
    groups (c : r) = let (g, q) = span same r in map (secOf . act) (c : g) : groups q
    runs = withSeed 15 (mapM (\i -> do
      n <- rndInt 20
      cs <- if i < 3 then pure (scriptOf i) else replicateR (n + 1) (do { w <- rndInt 3; a <- rndInt 15; u <- rnd; pure (Card w (toEnum a) (u < 0.3)) })
      r <- fmap ((* 0.25) . i2d) (rndInt 4)
      pure (cs, r, compile cs r)) [0 .. 39 :: Int])

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
-- ---- 人形（人とロボット）。(x, y) = 足もと、s = 高さ
data Hand = HandL | HandR | NoHand deriving Eq

data Pup = Pup
  { bot :: !Bool                              -- ロボットか
  , look :: !(Double, Double)                 -- 目の向き（−1〜1）
  , turn, nod, talk, lamp :: !Double          -- 首の左右、首の上下（−1〜1）、口、光（0〜1）
  , armL, armR :: !(Double, Double)           -- (上うで, 前うで) の角度（0 = 右、π/2 = 下）
  , lampCol, suit :: !RGB                     -- 光の色、服の色
  , finger :: !Hand                           -- 指を出す手
  , noArms :: !Bool }                         -- うでを描かない

person0, robot0 :: Pup                        -- ふつうに立っている人とロボット
person0 = Pup False (0, 0) 0 0 0 0 (2.2, 1.75) (0.94, 1.39) spot spot NoHand False
robot0 = person0 { bot = True, suit = mint }

limbEnd :: Float -> Float -> (Double, Double) -> Float -> ((Float, Float), (Float, Float))   -- 肩から 2 本の棒：ひじと手の場所
limbEnd x y (a1, a2) len = ((ex, ey), (ex + len * d2f (cos a2), ey + len * d2f (sin a2)))
  where { ex = x + len * d2f (cos a1); ey = y + len * d2f (sin a1) }

limb :: Float -> Float -> (Double, Double) -> Float -> RGB -> Float -> Picture
limb x y a len c sw = Pictures [ capSeg 255 sw c x y ex ey, capSeg 255 sw c ex ey hx hy ]
  where ((ex, ey), (hx, hy)) = limbEnd x y a len

puppet :: Float -> Float -> Float -> Pup -> Picture
puppet x y s o = Translate x y (Pictures (
  el 60 (30, 10, 30) 0 0 0.52 0.07
  : [ arm i | (i, False) <- front ]
  ++ [ pg c [(-0.1, -0.57), (0.1, -0.57), (0.21, -0.03), (-0.21, -0.03)]
     , Pictures [ pg c [(0.21 - 0.084 * i2f k, -0.03), (0.21 - 0.084 * i2f k - 0.042, 0), (0.21 - 0.084 * i2f (k + 1), -0.03)] | k <- [0 .. 4 :: Int] ] ]
  ++ [ el 255 (mixCol c kami 0.75) (i2f i * 0.045) (-0.555) 0.06 0.06 | i <- [-2 .. 2 :: Int] ]
  ++ [ el 255 dk 0 (-0.4) 0.026 0.026, el 255 dk 0 (-0.3) 0.026 0.026 ]
  ++ (if bot o then
        [ bar dk 0.014 hx (hy - 0.15) hx (hy - 0.215), if lamp o > 0 then softDot' hx (hy - 0.23) 0.16 (lampCol o) (0.75 * clampv (lamp o) 0 1) else Blank
        , el 255 (mixCol (120, 96, 116) (lampCol o) (lamp o)) hx (hy - 0.23) 0.055 0.055, bx dk (hx - hw - 0.025) (hy - 0.05) 0.05 0.1, bx dk (hx + hw - 0.025) (hy - 0.05) 0.05 0.1
        , roundA 255 skin (0.09 * s) ((hx - hw) * s) ((hy - 0.155) * s) (hw * 2 * s) (0.31 * s) ]
      else [ el 255 (mixCol c ink 0.62) hx (hy - 0.02) (hw * 2.16) 0.37, el 255 skin (hx + tn * 0.012) (hy + 0.022) (hw * 1.9) 0.305 ])
  ++ concat [ eye (fx + k * 0.075 * (1 - 0.18 * abs tn)) (fy - 0.012) | k <- [-1, 1] ]
  ++ (if bot o then [ bx (mixCol (190, 196, 190) mintd (tk * (1 - abs (i2d k) * 0.2))) (fx + i2f k * 0.024 - 0.008) (fy + 0.07 - t * 0.014 * q) 0.016 (0.024 + t * 0.028 * q) | k <- [-2 .. 2 :: Int], let q = 2 - abs (i2f k) ]
      else [ el 255 rosed fx (fy + 0.092) 0.06 (0.014 + 0.05 * t), el 90 rose (fx - 0.115) (fy + 0.06) 0.05 0.034, el 90 rose (fx + 0.115) (fy + 0.06) 0.05 0.034 ])
  ++ [ arm i | (i, True) <- front ]))
  where
    c = suit o
    dk = mixCol c ink 0.45
    skin = if bot o then (234, 240, 232) else (250, 226, 178)
    tn = d2f (clampv (turn o) (-1) 1)
    nd = d2f (clampv (nod o) (-1) 1)
    tk = clampv (talk o) 0 1
    t = d2f tk
    hw = 0.19
    hy = -0.77 + nd * 0.02
    hx = tn * 0.025
    (fx, fy) = (hx + tn * 0.075, hy + nd * 0.045)
    -- 高さを 1 とした長さで書けるように、s 倍して描く
    el a q px py w h = ell a q (px * s) (py * s) (w * s) (h * s)
    bx q px py w h = boxA 255 q (px * s) (py * s) (w * s) (h * s)
    pg q ps = polyA 255 q [ (px * s, py * s) | (px, py) <- ps ]
    bar q wt x1 y1 x2 y2 = Color (col q) (thickLine (wt * s) (x1 * s, y1 * s) (x2 * s, y2 * s))
    softDot' px py r q a = softDot (px * s) (py * s) (r * s) q a
    front = [ (i, sin (fst a) + sin (snd a) < 0.9) | (i, a) <- [(False, armL o), (True, armR o)], not (noArms o) ]   -- 上げた手は、体より手前に描く
    arm i =
      let a = if i then armR o else armL o
          sx = if i then 0.1 else -0.1
          ((ex, ey), (px, py)) = limbEnd sx (-0.52) a 0.17
          ca = d2f (cos (snd a))
          sa = d2f (sin (snd a))
      in Pictures ([ bar dk 0.052 sx (-0.52) ex ey, bar dk 0.052 ex ey px py, el 255 dk sx (-0.52) 0.052 0.052, el 255 dk ex ey 0.052 0.052, el 255 skin px py 0.085 0.085 ]
         ++ [ g | finger o == (if i then HandR else HandL), g <- [bar skin 0.026 px py (px + 0.085 * ca) (py + 0.085 * sa), el 255 skin (px + 0.085 * ca) (py + 0.085 * sa) 0.026 0.026] ])
    eye ex ey =
      let er = 0.052
          lx = d2f (clampv (fst (look o)) (-1) 1) * er * 0.5
          ly = d2f (clampv (snd (look o)) (-1) 1) * er * 0.5
          b = max 1 (s * 0.008) / s
          wh = (255, 255, 255)
      in [ el 255 dk ex ey (er * 2 + b) (er * 2.1 + b), el 255 wh ex ey (er * 2 - b) (er * 2.1 - b), el 255 ink (ex + lx) (ey + ly) (er * 1.05) (er * 1.05), el 255 wh (ex + lx - er * 0.18) (ey + ly - er * 0.2) (er * 0.3) (er * 0.3) ]

handAt :: Float -> Float -> Float -> Pup -> Bool -> (Float, Float)      -- 手の場所（True = 右の手）
handAt x y s o r = snd (limbEnd (x + (if r then 0.1 else -0.1) * s) (y - s * 0.52) (if r then armR o else armL o) (s * 0.17))
toy :: Int -> Float -> Float -> Float -> RGB -> Picture                    -- 小さな物：0 丸　1 四角　2 三角　3 星
toy kind x y r c = Pictures (case kind of
  0 -> [ ell 255 dk x y (r * 2 + sw) (r * 2 + sw), ell 255 c x y (r * 2 - sw) (r * 2 - sw) ]
  1 -> [ roundA 255 dk (r * 0.16) (x - r * 0.88 - sw / 2) (y - r * 0.88 - sw / 2) (r * 1.76 + sw) (r * 1.76 + sw), roundA 255 c (r * 0.1) (x - r * 0.88 + sw / 2) (y - r * 0.88 + sw / 2) (r * 1.76 - sw) (r * 1.76 - sw) ]
  2 -> let ps = [(x, y - r), (x + r, y + r * 0.8), (x - r, y + r * 0.8)] in [ polyA 255 c ps, edge ps ]
  _ -> let ps = [ (x + q * sin a, y - q * cos a) | i <- [0 .. 9 :: Int], let { q = if odd i then r * 0.48 else r * 1.08; a = i2f i * pi / 5 } ] in [ fanA 255 c (x, y) (ps ++ take 1 ps), edge ps ])
  where { dk = mixCol c ink 0.5; sw = max 1 (r * 0.1); edge ps = Color (col dk) (thickPath sw (ps ++ take 1 ps)) }
-- ---- 音の道具：波を計算して、一時フォルダーの WAV に書いてから鳴らす（Art.Sound の再生コマンドを使う）。全体の音量は小さめ
data Com = Com { cAuto, cOn :: !Bool }        -- 自動デモ中か、音が入っているか

com0 :: Com
com0 = Com True False

toggleSound :: Com -> Com
toggleSound c = c { cOn = not (cOn c) }

soundBadge :: Env -> Com -> Picture
soundBadge env c = say (if cOn c then "Sound: on (Q: off)" else "Sound: off (click or Q: on; start with a low volume)") 30 (envH env - 14) (if cOn c then okc else dimy) 14 L

master :: Double                              -- ★ 全体の音量（0.12 より大きくしても 0.12 で止まる）
master = 0.09

-- 高さの列（Hz）を sec 秒で鳴らす：（列、秒、音量、波形）
data Tune = Tune [Double] Double Double Wave

contour :: Tune -> U.Vector Double            -- 22050 Hz の波。高さは直線でつなぎ、はじめと終わりはなめらかに
contour (Tune hz sec0 vol0 kind) = U.fromList (go 0 0)
  where
    sec = max 0.08 sec0
    vol = min 0.8 vol0
    n = floorI (22050 * sec)
    fs = U.fromList [ clampv f 80 2000 | f <- hz ]
    m = U.length fs
    pitch t = let { q = t / sec * i2d (max 1 (m - 1)); k = min (m - 1) (floorI q); a = fs U.! k; b = fs U.! min (m - 1) (k + 1) } in a + (b - a) * clampv (q - i2d k) 0 1
    env t | t < atk = vol * t / atk
          | t > sec * 0.7 = vol * (sec - t) / (sec * 0.3)
          | otherwise = vol
    atk = min 0.03 (sec / 3)
    osc p = case kind of { Sine -> sin (2 * pi * p); Triangle -> if p < 0.25 then 4 * p else if p < 0.75 then 2 - 4 * p else 4 * p - 4; Square -> if p < 0.5 then 1 else -1; Sawtooth -> 2 * p - 1 }
    go :: Int -> Double -> [Double]
    go i !p | i >= n || m == 0 = []
            | otherwise = let { t = i2d i / 22050; p' = p + pitch t / 22050 } in env t * osc p : go (i + 1) (p' - i2d (floorI p'))

sndCount :: IORef Int                         -- WAV は 48 個を順番に使いまわす（ファイルがふえつづけないように）
sndCount = unsafePerformIO (newIORef 0)
{-# NOINLINE sndCount #-}

wakeSound :: Com -> Com -> IO ()              -- 音が入ったとき：無音を 1 つ鳴らして、一時フォルダーを用意する
wakeSound a b = when (cOn b && not (cOn a)) (playTone 22050 0 0.01 Sine)

playTunes :: Com -> [Tune] -> IO ()           -- 音が入っているときだけ鳴らす（自動テスト中は何もしない）
playTunes c ts = when (cOn c) (forM_ ts (\t -> let v = contour t in playEars (v, v) 22050))

playEars :: (U.Vector Double, U.Vector Double) -> Double -> IO ()         -- 左の波と右の波、標本化周波数
playEars (l, r) fs = unless isTestMode $ do
  k <- atomicModifyIORef' sndCount (\n -> ((n + 1) `mod` 48, n + 1))
  tmp <- fmap (fromMaybe "/tmp") (lookupEnv "TMPDIR")
  -- playTone は「波形_周波数_音量_長さ.wav」があればそれを鳴らすので、同じ名前で自分の波を置く。
  -- 22050 Hz の正弦波は 22050 Hz の標本化では無音なので、置けなかったときも変な音は出ない
  let vk = i2f k / 100
      q v = show (round (v * 100 :: Float) :: Int)
      path = tmp ++ "/haskell-art-sound/Sine_" ++ q 22050 ++ "_" ++ q vk ++ "_" ++ q 0.02 ++ ".wav"
      put n = do                              -- 一時フォルダーがまだないときは、少し待ってやりなおす
        e <- try (BL.writeFile path (BB.toLazyByteString (wavEars l r fs))) :: IO (Either SomeException ())
        case e of { Left _ | n > (0 :: Int) -> threadDelay 60000 >> put (n - 1); _ -> pure () }
  _ <- forkIO (put 5 >> playTone 22050 vk 0.02 Sine)
  pure ()

wavEars :: U.Vector Double -> U.Vector Double -> Double -> BB.Builder     -- 16 ビット・2 チャンネルの WAV
wavEars l r fs = mconcat
  [ BB.string7 "RIFF", w32 (36 + bytes), BB.string7 "WAVEfmt ", w32 16, BB.word16LE 1, BB.word16LE 2, w32 rate, w32 (rate * 4), BB.word16LE 4, BB.word16LE 16
  , BB.string7 "data", w32 bytes, U.foldr (\(a, b) z -> one a <> one b <> z) mempty (U.zip l r) ]
  where
    rate = floorI fs
    bytes = 4 * min (U.length l) (U.length r)
    w32 = BB.word32LE . fromIntegral
    one v = BB.int16LE (fromIntegral (jsRound (32000 * clampv (v * min 0.12 master) (-0.12) 0.12)))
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
