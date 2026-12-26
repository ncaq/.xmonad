-- | xmobarの右端にシステムトレイ用の空白を空ける処理です。
-- トレイのstalonetray自体はdotfilesのhome-managerがsystemdのユーザサービスとして起動します。
--
-- xmobarはモニタ0の幅いっぱいに置いて、その右端にstalonetrayを重ねます。
-- xmobarの右端には、トレイの幅とモニタ0の幅の一定割合のうち大きい方の空白を空けます。
-- トレイのアイコンが少ない間は空白の幅が変わらないので時計の位置がぶれず、
-- アイコンが増えてトレイが一定割合を超えた時だけxmobarの表示が左へ縮みます。
module XMonad.Tray (trayEventHook, refreshTrayPadding) where

import Control.Monad
import Data.List qualified as L
import Data.Monoid
import TrayPadding
import XMonad
import XMonad.Hooks.StatusBar
import XMonad.Prelude (safeGetWindowAttributes)
import XMonad.StackSet qualified as W
import XMonad.Util.ExtensibleState qualified as XS

-- | 見つけたトレイのウィンドウを覚えておく状態です。
-- 覚えておくことで、ほかのウィンドウのイベントのたびにトレイを探し直さずに済みます。
newtype TrayWindow = TrayWindow (Maybe Window)

instance ExtensionClass TrayWindow where
  initialValue = TrayWindow Nothing

-- | トレイの幅が変わるたびと、トレイが消えた時にxmobarの空白の幅を更新します。
trayEventHook :: Event -> X All
trayEventHook ConfigureEvent{ev_window = w, ev_width = width} = do
  whenX (isTrayWindow w) $ do
    XS.put $ TrayWindow $ Just w
    setTrayPadding $ fromIntegral width
  mempty
trayEventHook DestroyWindowEvent{ev_window = w} = do
  TrayWindow tray <- XS.get
  -- 覚えているトレイが壊された時だけ空白を最小幅に戻します。
  -- ほかのウィンドウが壊された時はトレイを探し直しません。
  when (tray == Just w) $ do
    XS.put $ TrayWindow Nothing
    setTrayPadding 0
  mempty
trayEventHook _ = mempty

-- | イベントのウィンドウがトレイかを判定します。
-- 覚えているトレイがあればウィンドウIDを比べるだけで済ませ、
-- 覚えていない時だけクラス名を問い合わせます。
isTrayWindow :: Window -> X Bool
isTrayWindow w = do
  TrayWindow tray <- XS.get
  maybe (runQuery isTray w) (return . (== w)) tray

-- | トレイを探し直して覚え直し、その幅からxmobarの右端に空ける空白を設定し直します。
refreshTrayPadding :: X ()
refreshTrayPadding = do
  tray <- findTray
  XS.put $ TrayWindow $ fst <$> tray
  setTrayPadding $ maybe 0 (fromIntegral . snd) tray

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

-- | 既に動いているトレイのウィンドウとその幅を探します。
findTray :: X (Maybe (Window, Dimension))
findTray = withDisplay $ \dpy -> do
  rootw <- asks theRoot
  (_, _, ws) <- io $ queryTree dpy rootw
  trays <- filterM (runQuery isTray) ws
  case trays of
    [] -> return Nothing
    -- 見つけてから属性を取るまでの間にトレイが終了していれば、
    -- 例外で止めずにトレイが無いものとして扱います。
    (tray : _) -> fmap (\wa -> (tray, fromIntegral $ wa_width wa)) <$> safeGetWindowAttributes tray
