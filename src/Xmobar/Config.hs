module Xmobar.Config (mkConfig) where

import ByDpi
import Data.List qualified as L
import Himari
import TrayPadding
import Xmobar

mkConfig :: (MonadUnliftIO m) => m Config
mkConfig = do
  (commands', template') <- mkConfigByDevice
  dpi' <- getDpi
  return
    defaultConfig
      { font = "monospace"
      , dpi = dpi'
      , bgColor = "#000000"
      , fgColor = "#E0E0E0"
      , -- 画面の幅いっぱいに置き、
        -- 右端に重ねるトレイの分はxmonadが書き込む空白で空けます。
        position = TopSize L 100 $ barHeightForDpi dpi'
      , -- 起動時に重なりの一番下へ下がって、
        -- 右端に重ねるトレイを隠さないようにします。
        lowerOnStart = True
      , commands = commands'
      , sepChar = "%"
      , template = template'
      }

mkConfigByDevice :: (MonadUnliftIO m) => m ([Runnable], String)
mkConfigByDevice = do
  temp <- getTemp
  battery <- getBattery
  let runnable =
        [ Run XMonadLog
        , Run $ Cpu ["--ppad", "3"] basicRate
        , Run $ CpuFreq ["-t", "Freq: <max>GHz", "--ddigits", "2"] basicRate
        , Run $ Memory ["-t", "Mem: <used>M"] basicRate
        , Run $ Swap ["-t", "Swap: <used>M"] basicRate
        , Run $ DiskIO [("/", "IO: <read>|<write>")] ["--minwidth", "4"] basicRate
        , Run $ DynNetwork ["-t", "Net: <rx>KB|<tx>KB", "--minwidth", "2"] basicRate
        ]
          <> foldMap (pure . fst) temp
          <> foldMap (pure . fst) battery
          <> [ Run $ DateZone "%F%a%T" "ja_JP.utf8" "Japan" "date" 10
             , Run $ XPropertyLog trayPaddingProp
             ]
      tempTemplate = foldMap ((", " <>) . snd) temp
      batteryTemplate = foldMap ((", " <>) . snd) battery
  return
    ( runnable
    , "}%XMonadLog%{%cpu%, %cpufreq%, %memory%, %swap%, %diskio%, %dynnetwork%"
        <> tempTemplate
        <> batteryTemplate
        <> ", %date%"
        <> "%"
        <> trayPaddingProp
        <> "%"
    )

-- | AMDのCPUの温度を優先して、無ければ汎用の温度の表示を返します。
-- `IO`の`<|>`は例外が起きた時しか右側を試さないので、`Nothing`を見て切り替えます。
getTemp :: (MonadUnliftIO m) => m (Maybe (Runnable, String))
getTemp = getAmdTemp >>= maybe getGenericTemp (return . Just)

getAmdTemp :: (MonadIO m) => m (Maybe (Runnable, String))
getAmdTemp = do
  k10TempExists <- doesDirectoryExist "/sys/bus/pci/drivers/k10temp"
  return $
    if k10TempExists
      then Just (Run $ K10Temp "0000:00:18.3" ["-t", "Temp: <Tctl>°C"] basicRate, "%k10temp%")
      else Nothing

getGenericTemp :: (MonadUnliftIO m) => m (Maybe (Runnable, String))
getGenericTemp = do
  -- Check if any thermal zones exist
  thermalZonesExist <- doesDirectoryExist "/sys/class/thermal"
  if not thermalZonesExist
    then return Nothing
    else do
      -- Check if we have at least one thermal zone
      zones <- listDirectoryOrEmpty "/sys/class/thermal"
      let hasZones = L.any ("thermal_zone" `L.isPrefixOf`) zones
      return $
        if hasZones
          then Just (Run $ MultiCoreTemp ["-t", "Temp: <max>°C"] basicRate, "%multicoretemp%")
          else Nothing

-- | コンピュータ本体の電池がある時だけ電池の表示を返します。
-- 無線マウスなどの電池も`hidpp_battery_0`のような名前で同じ場所に現れるので、
-- 本体の電池の`BAT0`のような名前だけを対象にします。
getBattery :: (MonadUnliftIO m) => m (Maybe (Runnable, String))
getBattery = do
  supplies <- listDirectoryOrEmpty "/sys/class/power_supply"
  return $
    if L.any ("BAT" `L.isPrefixOf`) supplies
      then Just (Run $ Battery ["-t", "Bat: <acstatus> <left>%"] basicRate, "%battery%")
      else Nothing

-- | ディレクトリの中身を列挙します。存在しないなどで読めない場合は空とみなします。
listDirectoryOrEmpty :: (MonadUnliftIO m) => FilePath -> m [FilePath]
listDirectoryOrEmpty path = fromRight [] <$> tryIO (listDirectory path)

-- | 基本的な更新頻度。
basicRate :: Rate
basicRate = 300
