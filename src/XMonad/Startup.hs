module XMonad.Startup (myStartupHook) where

import HostChassis
import System.Environment
import XMonad
import XMonad.TouchPad
import XMonad.Tray

myStartupHook :: X ()
myStartupHook = do
  liftIO $ setEnv "_JAVA_AWT_WM_NONREPARENTING" "1"
  -- 各デバイス向け設定。
  hostChassis <- getHostChassisXMonad
  case hostChassis of
    HostChassisLaptop -> myStartupHookLaptop
    _ -> return ()
  trayStartupHook

-- | ラップトップ環境での初期設定。
myStartupHookLaptop :: X ()
myStartupHookLaptop = disableTouchPad
