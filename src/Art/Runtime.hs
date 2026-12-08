module Art.Runtime (isTestMode, rememberBitmap, recallBitmap) where
import qualified Data.ByteString as B
import Data.IORef
import Graphics.Gloss.Data.Bitmap (BitmapData)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | ART_TEST が設定されているか（テストでは音・マイク・カメラを本物に繋がない）
isTestMode :: Bool
isTestMode = unsafePerformIO (maybe False (const True) <$> lookupEnv "ART_TEST")
{-# NOINLINE isTestMode #-}

-- SVG 保存のために、直近のピクセル画像の中身を覚えておく（BitmapData の中身は取り出せないため）
bitmaps :: IORef [(BitmapData, B.ByteString)]
bitmaps = unsafePerformIO (newIORef [])
{-# NOINLINE bitmaps #-}

-- 新しい順に、合計が約 64 MB（最低 32 枚、最大 4096 枚）に収まるだけ覚える。
-- 同じ画像をもう一度覚えさせると先頭へ移る（何フレームも使い回す画像が消えないように）。
rememberBitmap :: BitmapData -> B.ByteString -> BitmapData
rememberBitmap bd bs = unsafePerformIO (atomicModifyIORef' bitmaps (\m -> (trimBitmaps ((bd, bs) : filter ((/= bd) . fst) m), bd)))
{-# NOINLINE rememberBitmap #-}

trimBitmaps :: [(BitmapData, B.ByteString)] -> [(BitmapData, B.ByteString)]
trimBitmaps = go (0 :: Int) (0 :: Int)
  where
    budget = 64 * 1024 * 1024
    go _ _ [] = []
    go n total (e@(_, b) : rest)
      | n >= 4096 = []
      | n >= 32 && total + B.length b > budget = []
      | otherwise = e : go (n + 1) (total + B.length b) rest

recallBitmap :: BitmapData -> Maybe B.ByteString
recallBitmap bd = bd `seq` unsafePerformIO (lookup bd <$> readIORef bitmaps)  -- 先に bd を評価して登録させてから探す
{-# NOINLINE recallBitmap #-}
