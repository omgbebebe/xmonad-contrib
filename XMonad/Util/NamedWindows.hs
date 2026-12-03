-----------------------------------------------------------------------------
-- |
-- Module      :  XMonad.Util.NamedWindows
-- Description :  Associate the X titles of windows with them.
-- Copyright   :  (c) David Roundy <droundy@darcs.net>
-- License     :  BSD3-style (see LICENSE)
--
-- Maintainer  :  none
-- Stability   :  unstable
-- Portability :  unportable
--
-- This module allows you to associate the X titles of windows with
-- them.
--
-----------------------------------------------------------------------------

module XMonad.Util.NamedWindows (
                                   -- * Usage
                                   -- $usage
                                   NamedWindow,
                                   getName,
                                   getNameWMClass,
                                   withNamedWindow,
                                   unName
                                  ) where

import XMonad.Prelude ( (>=>) )

import qualified XMonad.StackSet as W ( peek )


import XMonad

-- $usage
-- See "XMonad.Layout.Tabbed" for an example of its use.


data NamedWindow = NW !String !Window
instance Eq NamedWindow where
    (NW s _) == (NW s' _) = s == s'
instance Ord NamedWindow where
    compare (NW s _) (NW s' _) = compare s s'
instance Show NamedWindow where
    show (NW n _) = n

-- Under X11 this asked the server for _NET_WM_NAME with a WM_NAME fallback,
-- and resName on failure.  There are no window properties here: the title is
-- what the client last set with xdg_toplevel.set_title, which 'title' (and
-- behind it the window manager's own state) always knows, so the fallbacks
-- have nothing left to catch.
getName :: Window -> X NamedWindow
getName w = (`NW` w) <$> runQuery title w

-- | Get 'NamedWindow' using the window class ('appName' -- @app_id@ under
-- Wayland, the class part of @WM_CLASS@ under X11).
getNameWMClass :: Window -> X NamedWindow
getNameWMClass w = (`NW` w) <$> runQuery className w

unName :: NamedWindow -> Window
unName (NW _ w) = w

withNamedWindow :: (NamedWindow -> X ()) -> X ()
withNamedWindow f = do ws <- gets windowset
                       whenJust (W.peek ws) (getName >=> f)
