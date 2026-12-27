-- | 65-bone skinning palette, MasterPose, and dynamic weapon socket swaps (`ADR-009`).
module Ubx.Render.Skinning
  ( maxBonesPerPalette
  , BonePalette (..)
  , identityBonePalette
  , SocketAttachment (..)
  , computeSocketWorldTransform
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Ubx.Core.Math
  ( Mat4 (..)
  , Transform (..)
  , Vec3 (..)
  , Vec4 (..)
  , mat4Identity
  , v3Add
  )

maxBonesPerPalette :: Int
maxBonesPerPalette = 65

newtype BonePalette = BonePalette
  { bpMatrices :: [Mat4]
  }
  deriving stock (Eq, Show, Generic)

identityBonePalette :: Int -> BonePalette
identityBonePalette count =
  BonePalette (replicate (max 1 (min maxBonesPerPalette count)) mat4Identity)

data SocketAttachment = SocketAttachment
  { saSocketName :: !Text
  , saParentBone :: !Int
  , saWeaponId :: !Text
  , saColor :: !Vec4
  , saLocalOffset :: !Vec3
  , saScale :: !Vec3
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SocketAttachment
instance FromJSON SocketAttachment

computeSocketWorldTransform :: Transform -> BonePalette -> SocketAttachment -> Transform
computeSocketWorldTransform ownerTr (BonePalette bones) sock =
  let boneIdx = max 0 (min (length bones - 1) sock.saParentBone)
      boneOff =
        if null bones
          then Vec3 0 0 0
          else
            let c3 = (bones !! boneIdx).mCol3
             in Vec3 c3.v4x c3.v4y c3.v4z
   in Transform
        { trPosition = v3Add (v3Add ownerTr.trPosition boneOff) sock.saLocalOffset
        , trRotationYzx = ownerTr.trRotationYzx
        , trScale = sock.saScale
        }
