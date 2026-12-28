{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -Wno-pattern-namespace-specifier #-}

-- | Core Vulkan 1.3 instance/device/queue/validation context.
-- All raw Vulkan handles and FFI callbacks are isolated inside `Ubx.Render.Vk.*`.
module Ubx.Render.Vk.Context
  ( VkContext (..)
  , createVkContext
  , destroyVkContext
  , readValidationCounters
  , findMemoryType
  , cmdImageBarrier2
  )
where

import Control.Monad (when)
import Data.Bits (testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr, castPtr, freeHaskellFunPtr, nullPtr)
import System.IO (hPutStrLn, stderr)
import Ubx.Render.Types (RendererConfig (..), ValidationCounters (..))
import Vulkan.CStruct (peekCStruct)
import Vulkan.CStruct.Extends (SomeStruct (..), pattern (:&), pattern (::&))
import Vulkan.Core10 qualified as Vk
import Vulkan.Core12 qualified as Vk12
import Vulkan.Core13 qualified as Vk13
import Vulkan.Extensions.VK_EXT_debug_utils qualified as Debug
import Vulkan.Extensions.VK_KHR_swapchain qualified as Swap
import Vulkan.Version (pattern MAKE_API_VERSION)
import Vulkan.Zero (zero)

foreign import ccall "wrapper"
  mkDebugCallback ::
    Debug.FN_vkDebugUtilsMessengerCallbackEXT -> IO Debug.PFN_vkDebugUtilsMessengerCallbackEXT

data VkContext = VkContext
  { vcInstance :: !Vk.Instance
  , vcDebugMessenger :: !(Maybe Debug.DebugUtilsMessengerEXT)
  , vcDebugCallbackPtr :: !(Maybe Debug.PFN_vkDebugUtilsMessengerCallbackEXT)
  , vcCounters :: !(IORef ValidationCounters)
  , vcValidationEnabled :: !Bool
  , vcPhysicalDevice :: !Vk.PhysicalDevice
  , vcDeviceName :: !Text
  , vcMemProps :: !Vk.PhysicalDeviceMemoryProperties
  , vcTimestampPeriodNs :: !Double
  , vcGraphicsQueueFamily :: !Word32
  , vcTransferQueueFamily :: !Word32
  , vcHasDedicatedTransfer :: !Bool
  , vcBindlessSupported :: !Bool
  , vcDrawIndirectCountSupported :: !Bool
  , vcDevice :: !Vk.Device
  , vcGraphicsQueue :: !Vk.Queue
  , vcTransferQueue :: !Vk.Queue
  , vcCommandPool :: !Vk.CommandPool
  , vcTransferCommandPool :: !Vk.CommandPool
  , vcTransferTimelineSem :: !Vk.Semaphore
  , vcTransferTimelineVal :: !(IORef Word64)
  }

createVkContext :: RendererConfig -> [ByteString] -> Bool -> IO (Either Text VkContext)
createVkContext cfg extraSurfaceExts enableSwapchain = do
  countersRef <- newIORef (ValidationCounters 0 0)
  (_, availLayers) <- Vk.enumerateInstanceLayerProperties
  let valLayerName = "VK_LAYER_KHRONOS_validation" :: ByteString
      hasValidation =
        cfg.rcEnableValidation
          && any (\l -> Vk.layerName l == valLayerName) (V.toList availLayers)
      layers = if hasValidation then V.singleton valLayerName else V.empty
      exts =
        V.fromList $
          extraSurfaceExts
            <> [Debug.EXT_DEBUG_UTILS_EXTENSION_NAME | hasValidation]
      appInfo :: Vk.ApplicationInfo
      appInfo =
        zero
          { Vk.applicationName = Just (TE.encodeUtf8 cfg.rcAppName)
          , Vk.applicationVersion = MAKE_API_VERSION 0 1 0
          , Vk.engineName = Just "ubuntunux-engine-hs"
          , Vk.engineVersion = MAKE_API_VERSION 0 1 0
          , Vk.apiVersion = Vk13.API_VERSION_1_3
          }
  mCbPtr <-
    if hasValidation
      then do
        cb <- mkDebugCallback (debugCallback countersRef)
        pure (Just cb)
      else pure Nothing
  let instInfo :: Vk.InstanceCreateInfo '[]
      instInfo =
        zero
          { Vk.applicationInfo = Just appInfo
          , Vk.enabledLayerNames = layers
          , Vk.enabledExtensionNames = exts
          }
  inst <- Vk.createInstance instInfo Nothing
  mMessenger <- case mCbPtr of
    Just cbPtr -> do
      let msgrInfo :: Debug.DebugUtilsMessengerCreateInfoEXT
          msgrInfo =
            zero
              { Debug.messageSeverity =
                  Debug.DEBUG_UTILS_MESSAGE_SEVERITY_ERROR_BIT_EXT
                    .|. Debug.DEBUG_UTILS_MESSAGE_SEVERITY_WARNING_BIT_EXT
              , Debug.messageType =
                  Debug.DEBUG_UTILS_MESSAGE_TYPE_GENERAL_BIT_EXT
                    .|. Debug.DEBUG_UTILS_MESSAGE_TYPE_VALIDATION_BIT_EXT
                    .|. Debug.DEBUG_UTILS_MESSAGE_TYPE_PERFORMANCE_BIT_EXT
              , Debug.pfnUserCallback = cbPtr
              , Debug.userData = nullPtr
              }
      m <- Debug.createDebugUtilsMessengerEXT inst msgrInfo Nothing
      pure (Just m)
    Nothing -> pure Nothing

  (_, gpus) <- Vk.enumeratePhysicalDevices inst
  if V.null gpus
    then do
      cleanupInst inst mMessenger mCbPtr
      pure (Left "no Vulkan physical devices found")
    else do
      gpuInfos <- mapM inspectGpu (V.toList gpus)
      let suitable = [g | g <- gpuInfos, Just _ <- [gpuQfam g]]
          chosen =
            if cfg.rcPreferDiscreteGpu
              then case find (\g -> gpuType g == Vk.PHYSICAL_DEVICE_TYPE_DISCRETE_GPU) suitable of
                Just d -> Just d
                Nothing -> case suitable of
                  (x : _) -> Just x
                  [] -> Nothing
              else case suitable of
                (x : _) -> Just x
                [] -> Nothing
      case chosen of
        Nothing -> do
          cleanupInst inst mMessenger mCbPtr
          pure (Left "no Vulkan 1.3 graphics queue physical device found")
        Just gi -> do
          let qFam = fromMaybe 0 (gpuQfam gi)
              tFam = fromMaybe qFam (gpuDedicatedTfam gi)
              hasDedicatedTransfer = tFam /= qFam
              qInfo :: Vk.DeviceQueueCreateInfo '[]
              qInfo =
                zero
                  { Vk.queueFamilyIndex = qFam
                  , Vk.queuePriorities = V.singleton 1.0
                  }
              tInfo :: Vk.DeviceQueueCreateInfo '[]
              tInfo =
                zero
                  { Vk.queueFamilyIndex = tFam
                  , Vk.queuePriorities = V.singleton 0.5
                  }
              queueCreateInfos =
                if hasDedicatedTransfer
                  then V.fromList [SomeStruct qInfo, SomeStruct tInfo]
                  else V.singleton (SomeStruct qInfo)
              v11Features :: Vk12.PhysicalDeviceVulkan11Features
              v11Features = zero {Vk12.shaderDrawParameters = True}
              v12Features :: Vk12.PhysicalDeviceVulkan12Features
              v12Features =
                zero
                  { Vk12.timelineSemaphore = True
                  , Vk12.drawIndirectCount = True
                  , Vk12.descriptorIndexing = True
                  , Vk12.runtimeDescriptorArray = True
                  , Vk12.shaderSampledImageArrayNonUniformIndexing = True
                  , Vk12.descriptorBindingPartiallyBound = True
                  , Vk12.descriptorBindingSampledImageUpdateAfterBind = True
                  , Vk12.descriptorBindingVariableDescriptorCount = True
                  }
              v13Features :: Vk13.PhysicalDeviceVulkan13Features
              v13Features =
                zero
                  { Vk13.dynamicRendering = True
                  , Vk13.synchronization2 = True
                  }
              devExts =
                if enableSwapchain
                  then V.singleton Swap.KHR_SWAPCHAIN_EXTENSION_NAME
                  else V.empty
              devInfo ::
                Vk.DeviceCreateInfo
                  '[ Vk12.PhysicalDeviceVulkan11Features
                   , Vk12.PhysicalDeviceVulkan12Features
                   , Vk13.PhysicalDeviceVulkan13Features
                   ]
              devInfo =
                zero
                  { Vk.queueCreateInfos = queueCreateInfos
                  , Vk.enabledExtensionNames = devExts
                  , Vk.enabledFeatures = Just (zero {Vk.multiDrawIndirect = True})
                  }
                  ::& v11Features
                    :& v12Features
                    :& v13Features
                    :& ()
          dev <- Vk.createDevice (gpuDev gi) devInfo Nothing
          queue <- Vk.getDeviceQueue dev qFam 0
          tQueue <- if hasDedicatedTransfer then Vk.getDeviceQueue dev tFam 0 else pure queue
          let poolInfo :: Vk.CommandPoolCreateInfo '[]
              poolInfo =
                zero
                  { Vk.queueFamilyIndex = qFam
                  , Vk.flags = Vk.COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT
                  }
              tPoolInfo :: Vk.CommandPoolCreateInfo '[]
              tPoolInfo =
                zero
                  { Vk.queueFamilyIndex = tFam
                  , Vk.flags = Vk.COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT
                  }
          pool <- Vk.createCommandPool dev poolInfo Nothing
          tPool <- Vk.createCommandPool dev tPoolInfo Nothing
          let semTypeInfo :: Vk12.SemaphoreTypeCreateInfo
              semTypeInfo =
                zero
                  { Vk12.semaphoreType = Vk12.SEMAPHORE_TYPE_TIMELINE
                  , Vk12.initialValue = 0
                  }
              semInfo :: Vk.SemaphoreCreateInfo '[Vk12.SemaphoreTypeCreateInfo]
              semInfo = zero ::& semTypeInfo :& ()
          tSem <- Vk.createSemaphore dev semInfo Nothing
          tValRef <- newIORef (0 :: Word64)
          memProps <- Vk.getPhysicalDeviceMemoryProperties (gpuDev gi)
          props <- Vk.getPhysicalDeviceProperties (gpuDev gi)
          let period = realToFrac (Vk.timestampPeriod (Vk.limits props)) :: Double
          pure $
            Right
              VkContext
                { vcInstance = inst
                , vcDebugMessenger = mMessenger
                , vcDebugCallbackPtr = mCbPtr
                , vcCounters = countersRef
                , vcValidationEnabled = hasValidation
                , vcPhysicalDevice = gpuDev gi
                , vcDeviceName = TE.decodeUtf8Lenient (Vk.deviceName props)
                , vcMemProps = memProps
                , vcTimestampPeriodNs = period
                , vcGraphicsQueueFamily = qFam
                , vcTransferQueueFamily = tFam
                , vcHasDedicatedTransfer = hasDedicatedTransfer
                , vcBindlessSupported = True
                , vcDrawIndirectCountSupported = True
                , vcDevice = dev
                , vcGraphicsQueue = queue
                , vcTransferQueue = tQueue
                , vcCommandPool = pool
                , vcTransferCommandPool = tPool
                , vcTransferTimelineSem = tSem
                , vcTransferTimelineVal = tValRef
                }

data GpuCandidate = GpuCandidate
  { gpuDev :: !Vk.PhysicalDevice
  , gpuType :: !Vk.PhysicalDeviceType
  , gpuQfam :: !(Maybe Word32)
  , gpuDedicatedTfam :: !(Maybe Word32)
  }

inspectGpu :: Vk.PhysicalDevice -> IO GpuCandidate
inspectGpu pd = do
  props <- Vk.getPhysicalDeviceProperties pd
  qfams <- Vk.getPhysicalDeviceQueueFamilyProperties pd
  let indexed = zip [0 :: Word32 ..] (V.toList qfams)
      matchGfx =
        find
          (\(_, qp) -> (Vk.queueFlags qp .&. Vk.QUEUE_GRAPHICS_BIT) /= zero)
          indexed
      matchTransfer =
        find
          ( \(_, qp) ->
              (Vk.queueFlags qp .&. Vk.QUEUE_TRANSFER_BIT) /= zero
                && (Vk.queueFlags qp .&. Vk.QUEUE_GRAPHICS_BIT) == zero
          )
          indexed
  pure (GpuCandidate pd (Vk.deviceType props) (fst <$> matchGfx) (fst <$> matchTransfer))

debugCallback ::
  IORef ValidationCounters ->
  Debug.DebugUtilsMessageSeverityFlagBitsEXT ->
  Debug.DebugUtilsMessageTypeFlagsEXT ->
  Ptr (SomeStruct Debug.DebugUtilsMessengerCallbackDataEXT) ->
  Ptr () ->
  IO Vk.Bool32
debugCallback ref sev _ty pData _user = do
  let isErr = sev == Debug.DEBUG_UTILS_MESSAGE_SEVERITY_ERROR_BIT_EXT
      isWarn = sev == Debug.DEBUG_UTILS_MESSAGE_SEVERITY_WARNING_BIT_EXT
  when isErr $ modifyIORef' ref (\c -> c {vcErrors = c.vcErrors + 1})
  when isWarn $ modifyIORef' ref (\c -> c {vcWarnings = c.vcWarnings + 1})
  when (isErr || isWarn) $
    when (pData /= nullPtr) $ do
      d <- peekCStruct @(Debug.DebugUtilsMessengerCallbackDataEXT '[]) (castPtr pData)
      let msg = maybe "<empty>" (T.unpack . TE.decodeUtf8Lenient) (Debug.message d)
      hPutStrLn stderr $ (if isErr then "[VVL ERROR] " else "[VVL WARN] ") <> msg
  pure Vk.FALSE

cleanupInst ::
  Vk.Instance ->
  Maybe Debug.DebugUtilsMessengerEXT ->
  Maybe Debug.PFN_vkDebugUtilsMessengerCallbackEXT ->
  IO ()
cleanupInst inst mMsgr mCb = do
  case mMsgr of
    Just m -> Debug.destroyDebugUtilsMessengerEXT inst m Nothing
    Nothing -> pure ()
  for_ mCb freeHaskellFunPtr
  Vk.destroyInstance inst Nothing

destroyVkContext :: VkContext -> IO ()
destroyVkContext ctx = do
  Vk.deviceWaitIdle ctx.vcDevice
  Vk.destroySemaphore ctx.vcDevice ctx.vcTransferTimelineSem Nothing
  Vk.destroyCommandPool ctx.vcDevice ctx.vcTransferCommandPool Nothing
  Vk.destroyCommandPool ctx.vcDevice ctx.vcCommandPool Nothing
  Vk.destroyDevice ctx.vcDevice Nothing
  cleanupInst ctx.vcInstance ctx.vcDebugMessenger ctx.vcDebugCallbackPtr

readValidationCounters :: VkContext -> IO ValidationCounters
readValidationCounters ctx = readIORef ctx.vcCounters

findMemoryType :: VkContext -> Word32 -> Vk.MemoryPropertyFlags -> IO Word32
findMemoryType ctx typeFilter reqFlags = do
  let types = zip [0 :: Word32 ..] (V.toList (Vk.memoryTypes ctx.vcMemProps))
  case find
    (\(i, mt) -> testBit typeFilter (fromIntegral i) && (Vk.propertyFlags mt .&. reqFlags) == reqFlags)
    types of
    Just (i, _) -> pure i
    Nothing -> fail "failed to find suitable Vulkan memory type"

cmdImageBarrier2 ::
  Vk.CommandBuffer ->
  Vk.Image ->
  Vk.ImageAspectFlags ->
  Vk.ImageLayout ->
  Vk.ImageLayout ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  Vk13.PipelineStageFlags2 ->
  Vk13.AccessFlags2 ->
  IO ()
cmdImageBarrier2 cmd img aspect oldLayout newLayout srcStage srcAccess dstStage dstAccess = do
  let barrier :: Vk13.ImageMemoryBarrier2 '[]
      barrier =
        zero
          { Vk13.srcStageMask = srcStage
          , Vk13.srcAccessMask = srcAccess
          , Vk13.dstStageMask = dstStage
          , Vk13.dstAccessMask = dstAccess
          , Vk13.oldLayout = oldLayout
          , Vk13.newLayout = newLayout
          , Vk13.srcQueueFamilyIndex = Vk.QUEUE_FAMILY_IGNORED
          , Vk13.dstQueueFamilyIndex = Vk.QUEUE_FAMILY_IGNORED
          , Vk13.image = img
          , Vk13.subresourceRange =
              zero
                { Vk.aspectMask = aspect
                , Vk.baseMipLevel = 0
                , Vk.levelCount = 1
                , Vk.baseArrayLayer = 0
                , Vk.layerCount = 1
                }
          }
      depInfo :: Vk13.DependencyInfo '[]
      depInfo =
        zero
          { Vk13.imageMemoryBarriers = V.singleton (SomeStruct barrier)
          }
  Vk13.cmdPipelineBarrier2 cmd depInfo
