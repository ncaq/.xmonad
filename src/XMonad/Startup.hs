module XMonad.Startup (myStartupHook) where

import ByDpi
import HostChassis
import System.Environment
import XMonad
import XMonad.TouchPad

myStartupHook :: X ()
myStartupHook = do
  liftIO $ setEnv "_JAVA_AWT_WM_NONREPARENTING" "1"
  -- 各デバイス向け設定。
  hostChassis <- getHostChassisXMonad
  case hostChassis of
    HostChassisLaptop -> myStartupHookLaptop
    _ -> return ()
  barHeight <- liftIO getBarHeight
  -- SNI(StatusNotifierItem)をXEmbedに変換してstalonetrayで表示できるようにする。
  -- trayscaleなどのSNIアプリケーション向け。
  spawn "snixembed --fork"
  -- xmobarと同じモニタ0の右上にバーと同じ高さで置き、
  -- アイコンが増えたら左へ伸ばす。
  -- strutの自動判定で右端が予約されないように上端を明示する。
  spawn $
    unwords
      [ "stalonetray"
      , "--monitor 0"
      , "--geometry 1x1-0+0"
      , "--grow-gravity NE"
      , "--icon-gravity NE"
      , "--icon-size " <> show barHeight
      , "--kludges force_icons_size"
      , "--window-strut top"
      , "--background '#000000'"
      ]

-- | ラップトップ環境での初期設定。
myStartupHookLaptop :: X ()
myStartupHookLaptop = disableTouchPad
