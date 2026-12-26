module XMonad.Pp (myPP) where

import Himari
import XMonad.Hooks.DynamicLog

myPP :: PP
myPP = xmobarPP{ppTitle = id}
