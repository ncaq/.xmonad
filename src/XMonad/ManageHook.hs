module XMonad.ManageHook (mkMyManageHook) where

import Data.Ratio
import XMonad
import XMonad.Hooks.ManageHelpers
import XMonad.Layout.IndependentScreens
import XMonad.StackSet qualified as W

mkMyManageHook :: (MonadIO m) => m ManageHook
mkMyManageHook = do
  screensAmount <- countScreens :: (MonadIO m) => m Int
  let screensManageHook = case screensAmount of
        4 -> myManageHookFor4
        _ -> myManageHookForSimple
  return $ do
    flameshotOverlay <- isFlameshotOverlay
    if flameshotOverlay
      then doFloatAsRequested
      else screensManageHook

-- | モニタ数が4つの場合に使われる`ManageHook`です。
myManageHookFor4 :: ManageHook
myManageHookFor4 =
  composeAll
    [ isDialog --> doFullFloat
    , className =? "firefox" --> doShift "3"
    , className =? "Alacritty" --> doShift "2"
    , return True --> doShift "1"
    ]

-- | モニタ数が2つ以下の場合に使われる`ManageHook`です。
-- マルチモニタでない部分に複数ワークスペース生成が行われた場合、
-- ワークスペース3にいるときにもワークスペース1にダイアログが表示されたりして不便なため、
-- なるべく一つしかワークスペースを使わないようにします。
myManageHookForSimple :: ManageHook
myManageHookForSimple =
  composeAll
    [ isDialog --> doFullFloat
    ]

-- | Flameshotの撮影画面、モニタの選択画面、ピン留めした画像かを判定します。
-- これらは常に手前に表示することを要求するので、
-- 普通に扱えば良い設定画面などと区別できます。
isFlameshotOverlay :: Query Bool
isFlameshotOverlay =
  className =? "flameshot" <&&> isInProperty "_NET_WM_STATE" "_NET_WM_STATE_ABOVE"

-- | ウィンドウが要求した位置と大きさのままフロートさせます。
-- 今のワークスペースに置いたままにするので、
-- 他のモニタの上に表示される場合もキーボードで操作できて、
-- 閉じれば元のウィンドウにフォーカスが戻ります。
doFloatAsRequested :: ManageHook
doFloatAsRequested = do
  w <- ask
  attributes <- liftX $ withDisplay $ \d -> io $ getWindowAttributes d w
  doF $ \ws ->
    W.float w (requestedRect (screenRect $ W.screenDetail $ W.current ws) attributes) ws

-- | ウィンドウが要求した位置と大きさを、画面に対する比率に変換します。
-- 他のモニタの上にある場合は0から1の範囲を超えます。
requestedRect :: Rectangle -> WindowAttributes -> W.RationalRect
requestedRect screen attributes =
  W.RationalRect
    ((toInteger (wa_x attributes) - toInteger (rect_x screen)) % screenWidth)
    ((toInteger (wa_y attributes) - toInteger (rect_y screen)) % screenHeight)
    (toInteger (wa_width attributes) % screenWidth)
    (toInteger (wa_height attributes) % screenHeight)
 where
  screenWidth = toInteger $ rect_width screen
  screenHeight = toInteger $ rect_height screen
