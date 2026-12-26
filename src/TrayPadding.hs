module TrayPadding (trayPaddingProp) where

import Himari

-- | xmobarの右端にシステムトレイ用の空白を空けるための、ルートウィンドウのプロパティ名です。
-- xmonadが空白のマークアップを書き込み、xmobarの`XPropertyLog`が読み取ります。
trayPaddingProp :: String
trayPaddingProp = "_XMONAD_TRAYPAD"
