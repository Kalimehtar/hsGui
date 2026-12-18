module GUI.Render
  ( renderWidget
  ) where

import Control.Monad (forM_, when)
import Data.Array.MArray (newArray, readArray, writeArray)
import Data.Array.Storable (StorableArray, withStorableArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (pokeByteOff)
import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Word (Word8)
import GUI.Text.Font
import GUI.Text.Layout
import GUI.Text.Raster
import GUI.Types
import GUI.Widget

data Env = Env
  { envBuf :: !(StorableArray Int Word8)
  , envWidth :: !Int
  , envHeight :: !Int
  , envScale :: !Int
  , envOriginX :: !Int
  , envOriginY :: !Int
  , envClip :: !Rect
  }

-- Logical size and integer scale. The result is tightly packed top-down BGRA,
-- physW * physH * 4 bytes. The backend copies it into the window buffer.
renderWidget
  :: Widget -> Int -> Int -> Int -> Int -> Int -> IO (StorableArray Int Word8)
renderWidget widget lw lh scale physW physH = do
  let s = max 1 scale
      pw = max 1 physW
      ph = max 1 physH
  widgetPlace widget (Rect 0 0 (max 1 lw) (max 1 lh))
  node <- widgetSnapshot widget
  buf <- newArray (0, pw * ph * 4 - 1) (0 :: Word8) :: IO (StorableArray Int Word8)
  let env0 = Env
        { envBuf = buf
        , envWidth = pw
        , envHeight = ph
        , envScale = s
        , envOriginX = 0
        , envOriginY = 0
        , envClip = Rect 0 0 pw ph
        }
  clear env0 (Color 246 245 244 255)
  paint env0 node
  pure buf

clear :: Env -> Color -> IO ()
clear env c = fillPixels env (Rect 0 0 (envWidth env) (envHeight env)) c

paint :: Env -> RenderNode -> IO ()
paint env node = case node of
  Forest ns -> mapM_ (paint env) ns
  Translate dx dy n ->
    paint env { envOriginX = envOriginX env + dx, envOriginY = envOriginY env + dy } n
  Clip r n ->
    paint env { envClip = intersectRect (envClip env) (logicalRect env r) } n
  Fill r c -> when (colorA c /= 0) $ fillPixels env (logicalRect env r) c
  Stroke r borders c -> stroke env r borders c
  RoundRect r radius fill bw borderC -> roundRect env r radius fill bw borderC
  TextAt x y wrapW fontSize color text wordWrap var ->
    drawText env x y wrapW fontSize color wordWrap var text
  ImageAt x y w h pixels ->
    drawImage env x y w h pixels

logicalRect :: Env -> Rect -> Rect
logicalRect env (Rect x y w h) =
  let s = envScale env
  in Rect
       ((envOriginX env + x) * s)
       ((envOriginY env + y) * s)
       (max 0 w * s)
       (max 0 h * s)

stroke :: Env -> Rect -> Edges -> Color -> IO ()
stroke env r (Edges t ri b l) c =
  let Rect x y w h = logicalRect env r
      s = envScale env
      tt = t * s
      rr = ri * s
      bb = b * s
      ll = l * s
  in do
    when (tt > 0) $ fillPixels env (Rect x y w tt) c
    when (bb > 0) $ fillPixels env (Rect x (y + max 0 (h - bb)) w bb) c
    when (ll > 0) $ fillPixels env (Rect x (y + tt) ll (max 0 (h - tt - bb))) c
    when (rr > 0) $
      fillPixels env (Rect (x + max 0 (w - rr)) (y + tt) rr (max 0 (h - tt - bb))) c

-- Antialiased rounded rectangle. A zero radius is a sharp rectangle.
roundRect :: Env -> Rect -> Int -> Color -> Int -> Color -> IO ()
roundRect env r radius fillC bw borderC
  | radius <= 0 = do
      when (colorA fillC /= 0) $ fillPixels env box fillC
      when (bw > 0 && colorA borderC /= 0) $ stroke env r (edges bw) borderC
  | otherwise = do
      -- The middle is a solid fill. Only the rim needs the coverage test.
      when (iw > 0 && ih > 0 && colorA fillC /= 0) $
        fillPixels env (Rect (x + pad) (y + pad) iw ih) fillC
      let Rect cx cy cw ch = intersectRect (envClip env) box
      forM_ [cy .. cy + ch - 1] $ \py ->
        forM_ [cx .. cx + cw - 1] $ \px ->
          when (px < x + pad || px >= x + w - pad || py < y + pad || py >= y + h - pad) $
            paintRound env px py x y w h rad border fillC borderC
  where
    s = envScale env
    box = logicalRect env r
    Rect x y w h = box
    rad = fromIntegral (max 0 (radius * s)) :: Double
    border = fromIntegral (max 0 (bw * s)) :: Double
    pad = ceiling rad + ceiling border + 1
    iw = w - 2 * pad
    ih = h - 2 * pad

paintRound
  :: Env -> Int -> Int -> Int -> Int -> Int -> Int -> Double -> Double -> Color -> Color -> IO ()
paintRound env px py x y w h rad border fill borderC =
  let sampleX = fromIntegral px + 0.5
      sampleY = fromIntegral py + 0.5
      outer = cover (sdRound sampleX sampleY x y w h rad)
      inset = round border :: Int
  in if outer == 0
       then pure ()
       else if inset <= 0
         then blend env px py fill outer
         else
           let iw = w - 2 * inset
               ih = h - 2 * inset
               inner
                 | iw <= 0 || ih <= 0 = 0
                 | otherwise =
                     cover
                       ( sdRound
                           sampleX
                           sampleY
                           (x + inset)
                           (y + inset)
                           iw
                           ih
                           (max 0 (rad - border))
                       )
               edge = max 0 (outer - inner)
           in do
                when (inner > 0 && colorA fill /= 0) $ blend env px py fill inner
                when (edge > 0 && colorA borderC /= 0) $ blend env px py borderC edge

sdRound :: Double -> Double -> Int -> Int -> Int -> Int -> Double -> Double
sdRound px py x y w h rad =
  let cx = fromIntegral x + fromIntegral w / 2
      cy = fromIntegral y + fromIntegral h / 2
      hx = fromIntegral w / 2
      hy = fromIntegral h / 2
      rr = max 0 (min rad (min hx hy))
      qx = abs (px - cx) - hx + rr
      qy = abs (py - cy) - hy + rr
      len = sqrt (max qx 0 ** 2 + max qy 0 ** 2)
  in min (max qx qy) 0 + len - rr

cover :: Double -> Int
cover sd =
  let v = 0.5 - sd
  in if v <= 0 then 0 else if v >= 1 then 255 else round (v * 255)

blend :: Env -> Int -> Int -> Color -> Int -> IO ()
blend env x y (Color r g b _) cov
  | cov <= 0 || not (inside env x y) = pure ()
  | cov >= 255 = putPix env x y (Color r g b 255)
  | otherwise = do
      (db, dg, dr) <- getPix env x y
      let c = fromIntegral cov
      putPix env x y (Color (mix dr r c) (mix dg g c) (mix db b c) 255)

-- A solid rectangle is one painted pixel doubled by memcpy across the row,
-- then that row doubled down the rectangle.
fillPixels :: Env -> Rect -> Color -> IO ()
fillPixels env rect (Color r g b a) =
  let Rect x y w h = intersectRect (envClip env) rect
  in when (w > 0 && h > 0) $
       withStorableArray (envBuf env) $ \base -> do
         let stride = envWidth env * 4
             dest = base `plusPtr` ((y * envWidth env + x) * 4)
         pokeByteOff dest 0 b
         pokeByteOff dest 1 g
         pokeByteOff dest 2 r
         pokeByteOff dest 3 a
         spread dest 4 (w * 4)
         spreadRows dest stride (w * 4) 1 h

spread :: Ptr a -> Int -> Int -> IO ()
spread p filled total
  | filled >= total = pure ()
  | otherwise = do
      let n = min filled (total - filled)
      copyBytes (p `plusPtr` filled) p n
      spread p (filled + n) total

spreadRows :: Ptr a -> Int -> Int -> Int -> Int -> IO ()
spreadRows src stride rowBytes filled total
  | filled >= total = pure ()
  | otherwise = do
      let n = min filled (total - filled)
          copyRow i
            | i >= n = pure ()
            | otherwise = do
                copyBytes
                  (src `plusPtr` ((filled + i) * stride))
                  (src `plusPtr` (i * stride))
                  rowBytes
                copyRow (i + 1)
      copyRow 0
      spreadRows src stride rowBytes (filled + n) total

putPix :: Env -> Int -> Int -> Color -> IO ()
putPix env x y (Color r g b a) = do
  let i = (y * envWidth env + x) * 4
      buf = envBuf env
  writeArray buf i b
  writeArray buf (i + 1) g
  writeArray buf (i + 2) r
  writeArray buf (i + 3) a

getPix :: Env -> Int -> Int -> IO (Word8, Word8, Word8)
getPix env x y = do
  let i = (y * envWidth env + x) * 4
      buf = envBuf env
  b <- readArray buf i
  g <- readArray buf (i + 1)
  r <- readArray buf (i + 2)
  pure (b, g, r)

drawText
  :: Env -> Int -> Int -> Int -> Int -> Color -> Bool -> FontVariant -> T.Text -> IO ()
drawText env x y wrapW fontSize color wordWrap var text
  | T.null text || fontSize <= 0 = pure ()
  | otherwise = do
      base <- requireFont
      let font = variantFont base var
      let s = envScale env
          physSize = max 1 (fontSize * s)
          place = if wordWrap then layoutWords else layoutText
          -- Logical layout, then scale. Widgets measure carets in the same pass.
          lay = place font fontSize wrapW text
          ox = (envOriginX env + x) * s
          oy = (envOriginY env + y) * s
      forM_ (tlGlyphs lay) $ \g -> do
        bmp <- glyphBitmap font physSize (pgChar g)
        blit env color bmp (ox + pgPenX g * s + gbLeft bmp) (oy + pgBaseline g * s - gbTop bmp)

blit :: Env -> Color -> GlyphBitmap -> Int -> Int -> IO ()
blit env (Color r g b _) bmp dx dy =
  forM_ [0 .. gbHeight bmp - 1] $ \row ->
    forM_ [0 .. gbWidth bmp - 1] $ \col -> do
      let cov = B.index (gbPixels bmp) (row * gbWidth bmp + col)
          px = dx + col
          py = dy + row
      when (cov /= 0 && inside env px py) $
        if cov == 255
          then putPix env px py (Color r g b 255)
          else do
            (db, dg, dr) <- getPix env px py
            putPix
              env
              px
              py
              (Color (mix dr r cov) (mix dg g cov) (mix db b cov) 255)

drawImage :: Env -> Int -> Int -> Int -> Int -> B.ByteString -> IO ()
drawImage env x y w h pixels
  | w < 1 || h < 1 || B.length pixels < w * h * 4 = pure ()
  | otherwise =
      let s = envScale env
          ox = (envOriginX env + x) * s
          oy = (envOriginY env + y) * s
      in forM_ [0 .. h - 1] $ \row ->
           forM_ [0 .. w - 1] $ \col ->
             let i = (row * w + col) * 4
                 b = B.index pixels i
                 g = B.index pixels (i + 1)
                 r = B.index pixels (i + 2)
                 a = B.index pixels (i + 3)
             in when (a /= 0) $
                  fillPixels env (Rect (ox + col * s) (oy + row * s) s s) (Color r g b a)

inside :: Env -> Int -> Int -> Bool
inside env x y =
  let Rect cx cy cw ch = envClip env
  in x >= cx && y >= cy && x < cx + cw && y < cy + ch
     && x >= 0 && y >= 0 && x < envWidth env && y < envHeight env

mix :: Word8 -> Word8 -> Word8 -> Word8
mix dst src cov =
  let c = fromIntegral cov :: Int
      d = fromIntegral dst
      s = fromIntegral src
  in fromIntegral ((s * c + d * (255 - c)) `div` 255)

intersectRect :: Rect -> Rect -> Rect
intersectRect (Rect x1 y1 w1 h1) (Rect x2 y2 w2 h2) =
  let x = max x1 x2
      y = max y1 y2
      r = min (x1 + w1) (x2 + w2)
      bot = min (y1 + h1) (y2 + h2)
  in Rect x y (max 0 (r - x)) (max 0 (bot - y))
