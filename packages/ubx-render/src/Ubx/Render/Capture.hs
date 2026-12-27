module Ubx.Render.Capture
  ( computeViewProjCamRel
  , projectEntityBboxes
  , encodeRgba8Png
  )
where

import Codec.Picture (Image (..), PixelRGBA8 (..), encodePng, generateImage)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (mapMaybe)
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import Ubx.Core.Math
import Ubx.Core.Schema
  ( CameraState (..)
  , DrawItem (..)
  , RenderFramePacket (..)
  , ScreenSpaceEntityBbox (..)
  )

computeViewProjCamRel :: CameraState -> Word32 -> Word32 -> (Mat4, Mat4)
computeViewProjCamRel cam w h =
  let aspect = fromIntegral (max 1 w) / fromIntegral (max 1 h)
      relTarget = v3Sub cam.camTarget cam.camPosition
      view = lookAtLh v3Zero relTarget cam.camUp
      proj = perspectiveLhReverseZVk aspect cam.camFovDeg cam.camNear cam.camFar
   in (view, mat4Mul proj view)

projectEntityBboxes :: RenderFramePacket -> Word32 -> Word32 -> [ScreenSpaceEntityBbox]
projectEntityBboxes packet w h =
  let (_view, vp) = computeViewProjCamRel packet.rfpCamera w h
      wf = fromIntegral w :: Float
      hf = fromIntegral h :: Float
      projectDraw d =
        let Aabb lo hi = d.diLocalAabb
            corners =
              [ Vec3 x y z
              | x <- [lo.v3x, hi.v3x]
              , y <- [lo.v3y, hi.v3y]
              , z <- [lo.v3z, hi.v3z]
              ]
            projCorner c =
              let pCamRel = mat4TransformPoint d.diCameraRelativeMatrix c
                  clip = mat4MulVec4 vp (Vec4 pCamRel.v3x pCamRel.v3y pCamRel.v3z 1.0)
               in if clip.v4w <= 1e-4
                    then Nothing
                    else
                      let ndcX = clip.v4x / clip.v4w
                          ndcY = clip.v4y / clip.v4w
                          px = (ndcX * 0.5 + 0.5) * wf
                          py = (ndcY * 0.5 + 0.5) * hf
                       in Just (px, py)
            pts = mapMaybe projCorner corners
         in case pts of
              [] -> ScreenSpaceEntityBbox d.diEntityId d.diLabel [0, 0] [0, 0] False
              _ ->
                let xs = map fst pts
                    ys = map snd pts
                    minX = minimum xs
                    maxX = maximum xs
                    minY = minimum ys
                    maxY = maximum ys
                    vis = maxX >= 0 && minX <= wf && maxY >= 0 && minY <= hf
                 in ScreenSpaceEntityBbox d.diEntityId d.diLabel [minX, minY] [maxX, maxY] vis
   in map projectDraw packet.rfpDraws

encodeRgba8Png :: Word32 -> Word32 -> VS.Vector Word8 -> ByteString
encodeRgba8Png w h pixels =
  let wi = fromIntegral w
      hi = fromIntegral h
      img :: Image PixelRGBA8
      img = generateImage sample wi hi
      sample x y =
        let off = (y * wi + x) * 4
         in PixelRGBA8 (pixels VS.! off) (pixels VS.! (off + 1)) (pixels VS.! (off + 2)) (pixels VS.! (off + 3))
   in BL.toStrict (encodePng img)
