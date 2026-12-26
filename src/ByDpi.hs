module ByDpi (getDpi, barHeightForDpi) where

import Control.Exception
import Control.Monad
import Data.List qualified as L
import Data.Maybe
import Foreign.C.String
import Graphics.X11.Xlib
import Graphics.X11.Xlib.Extras
import Text.Read

-- | Xのリソースの`Xft.dpi`からDPIを取得します。
-- 設定されていない場合は、Xの慣習の96とみなします。
getDpi :: IO Double
getDpi = fromMaybe 96 . (>>= parseXftDpi) <$> getResourceManager

-- | `xrdb`が書き込んだXのリソースの全文を取得します。
-- `resourceManagerString`はリソースが無いとNULLを読んで落ちるので、
-- ルートウィンドウのプロパティを直接読みます。
getResourceManager :: IO (Maybe String)
getResourceManager =
  bracket (openDisplay "") closeDisplay $ \dpy -> do
    property <- getWindowProperty8 dpy rESOURCE_MANAGER $ defaultRootWindow dpy
    return $ fmap castCCharToChar <$> property

-- | Xのリソースの全文から`Xft.dpi`の値を取り出します。
parseXftDpi :: String -> Maybe Double
parseXftDpi = listToMaybe . mapMaybe (readMaybe <=< L.stripPrefix "Xft.dpi:") . lines

-- | xmobarの高さをDPIから決めます。
-- 単位はpixelです。
-- 変える時はdotfilesのstalonetrayの`icon_size`も揃えます。
barHeightForDpi :: Double -> Int
barHeightForDpi 96 = 20
-- 大きくて致命的に困ることはないので144含めてデフォルト値は26。
barHeightForDpi _ = 26
