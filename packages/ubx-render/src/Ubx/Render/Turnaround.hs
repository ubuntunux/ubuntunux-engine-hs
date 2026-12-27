-- | 4-view (`Front / Right / Back / Left`) 1.75m turnaround sheet compositor (`ingest-raw`).
module Ubx.Render.Turnaround
  ( renderTurnaroundSheet4
  )
where

import Data.ByteString (ByteString)
import Data.Vector.Storable qualified as VS
import Data.Word (Word32, Word8)
import Ubx.Core.Ids (mkHandle)
import Ubx.Core.Math
  ( Aabb (..)
  , Transform (..)
  , Vec3 (..)
  , Vec4 (..)
  , safeNormalize
  , transformToWorldMatrix
  , v3ToD
  , v3Zero
  , worldToCameraRelativeMatrix
  )
import Ubx.Core.Schema
  ( CameraState (..)
  , DrawItem (..)
  , OffscreenRenderTelemetry (..)
  , RenderFramePacket (..)
  )
import Ubx.Render.Capture (encodeRgba8Png)
import Ubx.Render.Types (OffscreenFrameResult (..))
import Ubx.Render.Vk.Offscreen (VkOffscreenRenderer (..), renderOffscreenFrameRgba)

-- | Renders Front(0°), Right(90°), Back(180°), Left(270°) into a 2x2 PNG sheet.
renderTurnaroundSheet4 ::
  VkOffscreenRenderer ->
  Vec4 ->
  IO (ByteString, Double, Word32, Word32)
renderTurnaroundSheet4 renderer baseColor = do
  let tileW = fromIntegral renderer.vorWidth :: Int
      tileH = fromIntegral renderer.vorHeight :: Int
      angles = [0.0, pi * 0.5, pi, pi * 1.5] :: [Float]
      mkPacket yaw =
        let dist = 4.2
            camPos = Vec3 (sin yaw * dist) 1.6 (-(cos yaw * dist))
            camPosD = v3ToD camPos
            cam =
              CameraState
                { camPosition = camPos
                , camTarget = Vec3 0.0 0.95 0.0
                , camUp = Vec3 0.0 1.0 0.0
                , camFovDeg = 42.0
                , camNear = 0.1
                , camFar = 60.0
                , camSunDir = safeNormalize (Vec3 0.45 0.78 (-0.55))
                , camSunIntensity = 1.3
                }
            tr = Transform v3Zero v3Zero (Vec3 1 1 1)
            d =
              DrawItem
                { diEntityId = mkHandle 1 1
                , diLabel = "turnaround_subject"
                , diMeshPath = "subject"
                , diMaterialPath = "default"
                , diTexturePath = Nothing
                , diWorldMatrix = transformToWorldMatrix tr
                , diPrevWorldMatrix = transformToWorldMatrix tr
                , diCameraRelativeMatrix = worldToCameraRelativeMatrix camPosD tr
                , diPrevCameraRelativeMatrix = worldToCameraRelativeMatrix camPosD tr
                , diBaseColorFactor = baseColor
                , diPbrParams = Vec4 0.42 0.35 1.0 0.0
                , diLocalAabb = Aabb (Vec3 (-0.8) 0 (-0.8)) (Vec3 0.8 1.8 0.8)
                }
         in RenderFramePacket 0 "turnaround" cam (Vec4 0.16 0.20 0.26 1.0) [d]
  views <- mapM (renderOffscreenFrameRgba renderer . mkPacket) angles
  let sheetW = tileW * 2
      sheetH = tileH * 2
      sheetBytes :: VS.Vector Word8
      sheetBytes =
        VS.generate (sheetW * sheetH * 4) $ \i ->
          let pIdx = i `div` 4
              ch = i `mod` 4
              sy = pIdx `div` sheetW
              sx = pIdx `mod` sheetW
              tx = sx `div` tileW
              ty = sy `div` tileH
              lx = sx `mod` tileW
              ly = sy `mod` tileH
              idx = ty * 2 + tx
           in if lx == 0 || ly == 0
                then if ch == 3 then 255 else 58
                else snd (views !! idx) VS.! ((ly * tileW + lx) * 4 + ch)
      tels = map (ofrTelemetry . fst) views
      avgMs = if null tels then 0 else sum (map (.ortGpuFrameMs) tels) / fromIntegral (length tels)
      errs = if null tels then 0 else maximum (map (.ortValidationErrors) tels)
      warns = if null tels then 0 else maximum (map (.ortValidationWarnings) tels)
  pure (encodeRgba8Png (fromIntegral sheetW) (fromIntegral sheetH) sheetBytes, avgMs, errs, warns)
