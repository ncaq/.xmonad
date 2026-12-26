module XMonad.Config (mkMyConfig) where

import HostChassis
import XMonad
import XMonad.Hooks.EwmhDesktops
import XMonad.Hooks.ManageDocks
import XMonad.Hooks.Rescreen
import XMonad.Key
import XMonad.Layout.Spiral
import XMonad.ManageHook
import XMonad.Tray

mkMyConfig :: (MonadIO m) => m (XConfig (Choose Full (Choose (Mirror Tall) SpiralWithDir)))
mkMyConfig = do
  myManageHook <- mkMyManageHook
  hostChassis <- getHostChassisXMonad
  return $
    -- 画面の構成が変わったらモニタ0の幅からxmobarの空白を計算し直します。
    addAfterRescreenHook refreshTrayPadding $
      ewmhFullscreen $
        docks $
          def
            { terminal = "alacritty"
            , layoutHook = Full ||| Mirror (Tall 0 (3 / 100) 1) ||| spiral (4 / 3)
            , manageHook = myManageHook
            , modMask = mod4Mask
            , XMonad.keys = myKeys hostChassis
            , borderWidth = 0
            , -- トレイはxmonadとは別に起動するので、既に動いていればその幅から空白を計算します。
              startupHook = refreshTrayPadding
            , handleEventHook = trayEventHook
            , focusFollowsMouse = False
            }
