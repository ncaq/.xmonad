module XMonad.Startup (myStartupHook) where

import System.Environment
import XMonad
import XMonad.Tray

myStartupHook :: X ()
myStartupHook = do
  liftIO $ setEnv "_JAVA_AWT_WM_NONREPARENTING" "1"
  trayStartupHook
