-- | システムトレイの起動と、xmobarの右端にトレイ用の空白を空ける処理です。
--
-- xmobarは画面の幅いっぱいに置いて、その右端にstalonetrayを重ねます。
-- xmobarの右端には、トレイの幅と画面の幅の一定割合のうち大きい方の空白を空けます。
-- トレイのアイコンが少ない間は空白の幅が変わらないので時計の位置がぶれず、
-- アイコンが増えてトレイが一定割合を超えた時だけxmobarの表示が左へ縮みます。
module XMonad.Tray (trayStartupHook, trayEventHook, refreshTrayPadding) where

import ByDpi
import Control.Monad
import Data.List qualified as L
import Data.Maybe
import Data.Monoid
import TrayPadding
import XMonad
import XMonad.Hooks.StatusBar
import XMonad.Prelude (safeGetWindowAttributes)
import XMonad.StackSet qualified as W
import XMonad.Util.Hacks

-- | トレイの起動とxmobarの空白の初期化を行います。
trayStartupHook :: X ()
trayStartupHook = do
  -- xmonadの再起動ではトレイが動き続けているので、その幅から空白を計算し直します。
  -- 空白の計算と起動するかの判断が食い違わないように、問い合わせは1回だけにします。
  trayWidth <- getTrayWidth
  setTrayPadding $ maybe 0 fromIntegral trayWidth
  barHeight <- liftIO getBarHeight
  -- SNI(StatusNotifierItem)をXEmbedに変換してstalonetrayで表示できるようにする。
  -- trayscaleなどのSNIアプリケーション向け。
  spawn "snixembed --fork"
  -- stalonetrayは後から起動したものがトレイの役割を奪い、
  -- 古いものは空のウィンドウとして残り続けるので、
  -- 既にトレイのウィンドウがある時は起動しません。
  -- トレイが落ちていればxmonadの再起動で起動し直せます。
  -- xmobarと同じモニタ0の右上にバーと同じ高さで置き、
  -- アイコンが増えたら左へ伸ばす。
  -- strutの自動判定で右端が予約されないように上端を明示する。
  when (isNothing trayWidth) $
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

-- | トレイの幅が変わるたびと、トレイが消えた時にxmobarの空白の幅を更新します。
trayEventHook :: Event -> X All
trayEventHook e = trayPaddingEventHook isTray setTrayPadding e <> trayDestroyEventHook e

-- | ウィンドウが壊された時に、トレイが消えていればxmobarの空白を最小幅に戻します。
-- 壊されたウィンドウのクラス名はもう取れないので、
-- どのウィンドウが壊された時もトレイの幅を数え直します。
trayDestroyEventHook :: Event -> X All
trayDestroyEventHook DestroyWindowEvent{} = refreshTrayPadding >> mempty
trayDestroyEventHook _ = mempty

-- | 今あるトレイのウィンドウの幅から、xmobarの右端に空ける空白を設定し直します。
refreshTrayPadding :: X ()
refreshTrayPadding = getTrayWidth >>= setTrayPadding . maybe 0 fromIntegral

-- | トレイのウィンドウを判定します。
isTray :: Query Bool
isTray = className =? "stalonetray"

-- | トレイが無い時でもxmobarの右端に空けておく、モニタ0の幅に対する割合です。
trayPaddingMinRatio :: Rational
trayPaddingMinRatio = 1 / 10

-- | トレイの幅を受け取って、xmobarの右端に空ける空白を設定します。
setTrayPadding :: Int -> X ()
setTrayPadding trayWidth = do
  screenWidth <- getScreen0Width
  let minWidth = floor $ fromIntegral screenWidth * trayPaddingMinRatio
  xmonadPropLog' trayPaddingProp $ "<hspace=" <> show (max trayWidth minWidth) <> "/>"

-- | xmobarとトレイを置いているモニタ0の幅を取得します。
getScreen0Width :: X Int
getScreen0Width = withWindowSet $ \ws ->
  return $
    maybe 0 (fromIntegral . rect_width . screenRect . W.screenDetail) $
      L.find ((== 0) . W.screen) (W.screens ws)

-- | 既に動いているトレイのウィンドウの幅を取得します。
getTrayWidth :: X (Maybe Dimension)
getTrayWidth = withDisplay $ \dpy -> do
  rootw <- asks theRoot
  (_, _, ws) <- io $ queryTree dpy rootw
  trays <- filterM (runQuery isTray) ws
  case trays of
    [] -> return Nothing
    -- 見つけてから属性を取るまでの間にトレイが終了していれば、
    -- 例外で止めずにトレイが無いものとして扱います。
    (tray : _) -> fmap (fromIntegral . wa_width) <$> safeGetWindowAttributes tray
