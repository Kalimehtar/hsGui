module GUI.Style
  ( Style (..)
  , defaultStyle
  , windowStyle
  , labelStyle
  , buttonStyle
  , entryStyle
  , textViewStyle
  , headerStyle
  , headerButtonStyle
  , accentColor
  , focusBorder
  , hoverColor
  , pressedColor
  , disabledFg
  , outerExtra
  , innerExtra
  , contentRect
  ) where

import GUI.Types

data Style = Style
  { styleMargin :: !Edges
  , stylePadding :: !Edges
  , styleBorder :: !Edges
  , styleBorderColor :: !Color
  , styleBg :: !Color
  , styleFg :: !Color
  , styleFontSize :: !Int
  , styleRadius :: !Int
  , styleVariant :: !FontVariant
  , styleWordWrap :: !Bool
  }
  deriving (Eq, Show)

defaultStyle :: Style
defaultStyle = Style
  { styleMargin = edges 0
  , stylePadding = edges 0
  , styleBorder = edges 0
  , styleBorderColor = Color 190 185 180 255
  , styleBg = Color 0 0 0 0
  , styleFg = Color 46 52 54 255
  , styleFontSize = 16
  , styleRadius = 0
  , styleVariant = Regular
  , styleWordWrap = False
  }

windowStyle :: Style
windowStyle = defaultStyle
  { stylePadding = edges 12
  , styleBg = Color 246 245 244 255
  }

labelStyle :: Style
labelStyle = defaultStyle
  { styleBg = Color 0 0 0 0
  , styleFg = Color 46 52 54 255
  }

-- Default AntdUI button: white face, gray border, radius 6.
-- Hover and press recolor the border and the text.
buttonStyle :: Style
buttonStyle = defaultStyle
  { stylePadding = Edges 4 15 4 15
  , styleBorder = edges 1
  , styleBorderColor = Color 217 217 217 255
  , styleBg = Color 255 255 255 255
  , styleFg = Color 31 31 31 255
  , styleFontSize = 14
  , styleRadius = 6
  }

entryStyle :: Style
entryStyle = defaultStyle
  { stylePadding = Edges 4 8 4 8
  , styleBorder = edges 1
  , styleBorderColor = Color 190 185 180 255
  , styleBg = Color 255 255 255 255
  , styleFg = Color 46 52 54 255
  }

textViewStyle :: Style
textViewStyle = entryStyle { styleWordWrap = True }

headerStyle :: Style
headerStyle = defaultStyle
  { stylePadding = Edges 4 8 4 8
  , styleBorder = Edges 0 0 1 0
  , styleBorderColor = Color 210 205 200 255
  , styleBg = Color 235 233 231 255
  , styleFg = Color 46 52 54 255
  , styleFontSize = 15
  }

headerButtonStyle :: Style
headerButtonStyle = buttonStyle
  { stylePadding = Edges 2 10 2 10
  , styleFontSize = 15
  , styleBg = Color 235 233 231 255
  , styleFg = Color 46 52 54 255
  , styleBorderColor = Color 190 185 180 255
  , styleRadius = 0
  }

accentColor :: Color
accentColor = Color 53 132 228 255

focusBorder :: Bool -> Style -> Color
focusBorder focused st
  | focused = accentColor
  | otherwise = styleBorderColor st

hoverColor :: Color
hoverColor = Color 230 240 250 255

pressedColor :: Color
pressedColor = Color 200 215 235 255

disabledFg :: Color
disabledFg = Color 160 160 160 255

-- Margin, border and padding along one axis. Included in measure.
outerExtra :: Style -> Orientation -> Int
outerExtra st orient = innerExtra st orient + along (styleMargin st)
  where
    along e = case orient of
      Horizontal -> edgeLeft e + edgeRight e
      Vertical -> edgeTop e + edgeBottom e

-- Border and padding. The allocation is the border box, so margin is excluded.
innerExtra :: Style -> Orientation -> Int
innerExtra st orient = along (styleBorder st) + along (stylePadding st)
  where
    along e = case orient of
      Horizontal -> edgeLeft e + edgeRight e
      Vertical -> edgeTop e + edgeBottom e

-- Local content box inside a border box of the given size.
contentRect :: Style -> Int -> Int -> Rect
contentRect st w h =
  let b = styleBorder st
      p = stylePadding st
      l = edgeLeft b + edgeLeft p
      t = edgeTop b + edgeTop p
      r = edgeRight b + edgeRight p
      bot = edgeBottom b + edgeBottom p
  in Rect l t (max 0 (w - l - r)) (max 0 (h - t - bot))
