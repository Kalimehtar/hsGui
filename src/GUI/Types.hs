module GUI.Types
  ( Color (..)
  , colorA
  , Rect (..)
  , rectContains
  , Edges (..)
  , edges
  , Orientation (..)
  , Align (..)
  , SizeRequest (..)
  , ResizeEdge (..)
  , edgeBits
  , MouseButton (..)
  , Press (..)
  , Key (..)
  , ScrollUnit (..)
  , Event (..)
  , RenderNode (..)
  , FontVariant (..)
  ) where

import qualified Data.ByteString as B
import Data.Text (Text)
import Data.Word (Word8)

data Color = Color !Word8 !Word8 !Word8 !Word8
  deriving (Eq, Show)

colorA :: Color -> Word8
colorA (Color _ _ _ a) = a

data Rect = Rect
  { rectX :: !Int
  , rectY :: !Int
  , rectW :: !Int
  , rectH :: !Int
  }
  deriving (Eq, Show)

rectContains :: Rect -> Int -> Int -> Bool
rectContains (Rect x y w h) px py =
  px >= x && py >= y && px < x + w && py < y + h

data Edges = Edges
  { edgeTop :: !Int
  , edgeRight :: !Int
  , edgeBottom :: !Int
  , edgeLeft :: !Int
  }
  deriving (Eq, Show)

edges :: Int -> Edges
edges n = Edges n n n n

data Orientation = Horizontal | Vertical
  deriving (Eq, Show)

data Align = AlignFill | AlignStart | AlignCenter | AlignEnd
  deriving (Eq, Show)

data SizeRequest = SizeRequest
  { sizeMin :: !Int
  , sizeNatural :: !Int
  }
  deriving (Eq, Show)

-- Edges match xdg_toplevel.resize: top 1, bottom 2, left 4, right 8.
data ResizeEdge
  = EdgeN | EdgeS | EdgeW | EdgeE
  | EdgeNW | EdgeNE | EdgeSW | EdgeSE
  deriving (Eq, Show)

edgeBits :: ResizeEdge -> Int
edgeBits EdgeN = 1
edgeBits EdgeS = 2
edgeBits EdgeW = 4
edgeBits EdgeE = 8
edgeBits EdgeNW = 5
edgeBits EdgeNE = 9
edgeBits EdgeSW = 6
edgeBits EdgeSE = 10

data MouseButton = LeftButton | MiddleButton | RightButton
  deriving (Eq, Show)

data Press = Press | Release
  deriving (Eq, Show)

data Key
  = KeyChar !Char
  | KeyEscape
  | KeyTab
  | KeyReturn
  | KeyBackspace
  | KeyDelete
  | KeyHome
  | KeyEnd
  | KeyLeft
  | KeyRight
  | KeyUp
  | KeyDown
  | KeyPageUp
  | KeyPageDown
  | KeySpace
  | KeyUnknown
  deriving (Eq, Show)

-- How `EvScroll` measures its distance. Positive is toward the end.
-- `ScrollLines` and `ScrollPages` count 120 as one line or one page,
-- so a partial wheel notch still moves.
data ScrollUnit = ScrollPixels | ScrollLines | ScrollPages
  deriving (Eq, Show)

data Event
  = EvPointerMove !Int !Int
  | EvPointerButton !MouseButton !Press !Int !Int
  | EvPointerEnter
  | EvPointerLeave
  | EvKey !Press !Key
  | EvPaste
  | EvCopy
  | EvUndo
  | EvCut
  | EvSelectAll
  | EvScroll !ScrollUnit !Int
  deriving (Eq, Show)

-- Which outline file to use. A missing file falls back to the loaded face.
data FontVariant = Regular | Bold | Italic | BoldItalic
  deriving (Eq, Ord, Show)

-- Coordinates in a node are logical pixels, local to the parent group.
data RenderNode
  = Fill !Rect !Color
  | Stroke !Rect !Edges !Color
  -- Rectangle, corner radius, fill, uniform border width, border color.
  -- Radius and border are in the same logical pixels as the rectangle.
  | RoundRect !Rect !Int !Color !Int !Color
  -- x, y, wrap width (below zero: no wrap), font size, color, text,
  -- wrap by words, variant
  | TextAt !Int !Int !Int !Int !Color !Text !Bool !FontVariant
  -- x, y, logical width and height, tightly packed BGRA
  | ImageAt !Int !Int !Int !Int !B.ByteString
  | Translate !Int !Int !RenderNode
  | Clip !Rect !RenderNode
  | Forest ![RenderNode]
  deriving (Eq, Show)
