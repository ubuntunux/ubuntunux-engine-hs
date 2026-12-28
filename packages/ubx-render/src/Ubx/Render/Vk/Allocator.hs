{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Real `VkDeviceMemory` transient image aliasing via `VK_IMAGE_CREATE_ALIAS_BIT` (`Phase 7-A`).
-- Greedy interval packing shares backing memory blocks across non-overlapping pass lifetimes.
module Ubx.Render.Vk.Allocator
  ( UploadBudgetTracker (..)
  , newUploadBudgetTracker
  , resetUploadBudget
  , tryReserveUpload
  , AliasedImageSpec (..)
  , AliasedImage (..)
  , AliasedTransientPool (..)
  , allocateAliasedImages
  , freeAliasedPool
  , lookupAliasedImage
  )
where

import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Word (Word32, Word64)
import Ubx.Render.Vk.Context (VkContext (..), findMemoryType)
import Ubx.Render.Vk.Resources (createImageView2D)
import Vulkan.Core10 qualified as Vk
import Vulkan.Zero (zero)

-- | Tracks per-frame CPU-to-GPU upload budgets (`bytes`).
data UploadBudgetTracker = UploadBudgetTracker
  { ubtLimitBytes :: !Word64
  , ubtUsedBytes :: !Word64
  }
  deriving stock (Eq, Show)

newUploadBudgetTracker :: Word64 -> UploadBudgetTracker
newUploadBudgetTracker limitBytes = UploadBudgetTracker limitBytes 0

resetUploadBudget :: UploadBudgetTracker -> UploadBudgetTracker
resetUploadBudget t = t {ubtUsedBytes = 0}

tryReserveUpload :: Word64 -> UploadBudgetTracker -> Maybe UploadBudgetTracker
tryReserveUpload bytes t
  | t.ubtUsedBytes + bytes <= t.ubtLimitBytes = Just (t {ubtUsedBytes = t.ubtUsedBytes + bytes})
  | otherwise = Nothing

data AliasedImageSpec = AliasedImageSpec
  { aisName :: !Text
  , aisWidth :: !Word32
  , aisHeight :: !Word32
  , aisFormat :: !Vk.Format
  , aisUsage :: !Vk.ImageUsageFlags
  , aisAspect :: !Vk.ImageAspectFlags
  , aisFirstPass :: !Word32
  , aisLastPass :: !Word32
  }
  deriving stock (Eq, Show)

data AliasedImage = AliasedImage
  { aiName :: !Text
  , aiImage :: !Vk.Image
  , aiView :: !Vk.ImageView
  , aiFormat :: !Vk.Format
  , aiWidth :: !Word32
  , aiHeight :: !Word32
  , aiBlockIndex :: !Int
  , aiOffset :: !Vk.DeviceSize
  , aiSize :: !Vk.DeviceSize
  }

data AliasedTransientPool = AliasedTransientPool
  { atpImages :: !(Map Text AliasedImage)
  , atpBlocks :: ![Vk.DeviceMemory]
  , atpUnaliasedBytes :: !Word64
  , atpAliasedBytes :: !Word64
  , atpSavedBytes :: !Word64
  , atpBlockCount :: !Int
  }

data PendingImg = PendingImg
  { piSpec :: !AliasedImageSpec
  , piImage :: !Vk.Image
  , piSize :: !Vk.DeviceSize
  , piAlign :: !Vk.DeviceSize
  , piMemType :: !Word32
  }

data Placement = Placement
  { plStart :: !Vk.DeviceSize
  , plEnd :: !Vk.DeviceSize
  , plFirstPass :: !Word32
  , plLastPass :: !Word32
  }

data VirtualBlock = VirtualBlock
  { vbMemType :: !Word32
  , vbSize :: !Vk.DeviceSize
  , vbPlacements :: ![Placement]
  }

alignUp :: Vk.DeviceSize -> Vk.DeviceSize -> Vk.DeviceSize
alignUp val align
  | align <= 1 = val
  | otherwise = ((val + align - 1) `div` align) * align

passesOverlap :: Word32 -> Word32 -> Word32 -> Word32 -> Bool
passesOverlap a0 a1 b0 b1 = a0 <= b1 && b0 <= a1

rangesOverlap :: Vk.DeviceSize -> Vk.DeviceSize -> Vk.DeviceSize -> Vk.DeviceSize -> Bool
rangesOverlap s0 e0 s1 e1 = s0 < e1 && s1 < e0

-- | Find the lowest aligned offset in a block that does not collide with any
-- placement whose pass lifetime overlaps `[firstP, lastP]`.
findFreeOffset ::
  VirtualBlock -> Vk.DeviceSize -> Vk.DeviceSize -> Word32 -> Word32 -> Vk.DeviceSize
findFreeOffset blk reqSize reqAlign firstP lastP = go 0
 where
  conflicting =
    [ p
    | p <- blk.vbPlacements
    , passesOverlap firstP lastP p.plFirstPass p.plLastPass
    ]
  go off =
    let aligned = alignUp off reqAlign
        end = aligned + reqSize
     in case find (\p -> rangesOverlap aligned end p.plStart p.plEnd) conflicting of
          Nothing -> aligned
          Just p -> go p.plEnd

packPending :: [VirtualBlock] -> PendingImg -> ([VirtualBlock], Int, Vk.DeviceSize)
packPending blocks item =
  case tryExisting 0 blocks of
    Just res -> res
    Nothing ->
      let blkIdx = length blocks
          newBlk =
            VirtualBlock
              { vbMemType = item.piMemType
              , vbSize = item.piSize
              , vbPlacements = [Placement 0 item.piSize item.piSpec.aisFirstPass item.piSpec.aisLastPass]
              }
       in (blocks <> [newBlk], blkIdx, 0)
 where
  tryExisting _ [] = Nothing
  tryExisting idx (b : bs)
    | b.vbMemType /= item.piMemType = do
        (rest, chosenIdx, off) <- tryExisting (idx + 1) bs
        Just (b : rest, chosenIdx, off)
    | otherwise =
        let off =
              findFreeOffset
                b
                item.piSize
                item.piAlign
                item.piSpec.aisFirstPass
                item.piSpec.aisLastPass
            end = off + item.piSize
            updated =
              b
                { vbSize = max b.vbSize end
                , vbPlacements =
                    Placement off end item.piSpec.aisFirstPass item.piSpec.aisLastPass : b.vbPlacements
                }
         in Just (updated : bs, idx, off)

allocateAliasedImages :: VkContext -> [AliasedImageSpec] -> IO AliasedTransientPool
allocateAliasedImages ctx specs = do
  let dev = ctx.vcDevice
  pendings <- mapM (createPending dev ctx) specs
  let sorted = sortOn (\p -> (p.piSpec.aisFirstPass, Down p.piSize)) pendings
      (vBlocks, assigned) =
        foldl'
          ( \(blks, acc) p ->
              let (blks', bIdx, off) = packPending blks p
               in (blks', (p, bIdx, off) : acc)
          )
          ([], [])
          sorted
  vkBlocks <-
    mapM
      ( \vb ->
          Vk.allocateMemory
            dev
            (zero {Vk.allocationSize = max 4096 vb.vbSize, Vk.memoryTypeIndex = vb.vbMemType})
            Nothing
      )
      vBlocks
  imagesList <-
    mapM
      ( \(p, bIdx, off) -> do
          let mem = vkBlocks !! bIdx
          Vk.bindImageMemory dev p.piImage mem off
          view <- createImageView2D ctx p.piImage p.piSpec.aisFormat p.piSpec.aisAspect
          pure
            ( p.piSpec.aisName
            , AliasedImage
                { aiName = p.piSpec.aisName
                , aiImage = p.piImage
                , aiView = view
                , aiFormat = p.piSpec.aisFormat
                , aiWidth = p.piSpec.aisWidth
                , aiHeight = p.piSpec.aisHeight
                , aiBlockIndex = bIdx
                , aiOffset = off
                , aiSize = p.piSize
                }
            )
      )
      assigned
  let unaliasedBytes = sum (map piSize pendings) :: Word64
      aliasedBytes = sum (map (max 4096 . vbSize) vBlocks) :: Word64
      savedBytes = if unaliasedBytes > aliasedBytes then unaliasedBytes - aliasedBytes else 0
  pure
    AliasedTransientPool
      { atpImages = Map.fromList imagesList
      , atpBlocks = vkBlocks
      , atpUnaliasedBytes = unaliasedBytes
      , atpAliasedBytes = aliasedBytes
      , atpSavedBytes = savedBytes
      , atpBlockCount = length vkBlocks
      }

createPending :: Vk.Device -> VkContext -> AliasedImageSpec -> IO PendingImg
createPending dev ctx spec = do
  let info :: Vk.ImageCreateInfo '[]
      info =
        zero
          { Vk.flags = Vk.IMAGE_CREATE_ALIAS_BIT
          , Vk.imageType = Vk.IMAGE_TYPE_2D
          , Vk.format = spec.aisFormat
          , Vk.extent = Vk.Extent3D (max 1 spec.aisWidth) (max 1 spec.aisHeight) 1
          , Vk.mipLevels = 1
          , Vk.arrayLayers = 1
          , Vk.samples = Vk.SAMPLE_COUNT_1_BIT
          , Vk.tiling = Vk.IMAGE_TILING_OPTIMAL
          , Vk.usage = spec.aisUsage
          , Vk.sharingMode = Vk.SHARING_MODE_EXCLUSIVE
          , Vk.initialLayout = Vk.IMAGE_LAYOUT_UNDEFINED
          }
  img <- Vk.createImage dev info Nothing
  req <- Vk.getImageMemoryRequirements dev img
  memType <- findMemoryType ctx (Vk.memoryTypeBits req) Vk.MEMORY_PROPERTY_DEVICE_LOCAL_BIT
  pure (PendingImg spec img req.size req.alignment memType)

freeAliasedPool :: VkContext -> AliasedTransientPool -> IO ()
freeAliasedPool ctx pool = do
  let dev = ctx.vcDevice
  mapM_ (\ai -> Vk.destroyImageView dev ai.aiView Nothing) (Map.elems pool.atpImages)
  mapM_ (\ai -> Vk.destroyImage dev ai.aiImage Nothing) (Map.elems pool.atpImages)
  mapM_ (\mem -> Vk.freeMemory dev mem Nothing) pool.atpBlocks

lookupAliasedImage :: Text -> AliasedTransientPool -> Maybe AliasedImage
lookupAliasedImage name pool = Map.lookup name pool.atpImages
