module Xmobar.AppMain (appMain) where

import Himari
import Xmobar
import Xmobar.Config

appMain :: IO ()
appMain = do
  config <- mkConfig
  xmobar config
