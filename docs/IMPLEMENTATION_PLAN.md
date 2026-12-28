# ubuntunux-engine-hs 상세 구현 계획서 (v2.5)

본 문서는 [`ARCHITECTURE.md`](ARCHITECTURE.md) (`v2.5`)의 **4계층 10-패키지 Cabal 토폴로지 · `Hybrid G-Buffer Deferred + GPU-Driven Indirect + Bindless + Dual-Res TAAU+RCAS` (`ADR-002`/`ADR-008` `v2.5`) · `ubuntunux_asset_manager` 리더 전용 계약 & 범용 프레임워크 분리(`ADR-014`) · 크로스 컴파일 친화 `Cabal` 빌드**를 **Tracer Bullet + Always-Green** 전략으로 구현하기 위한 단계별 계획과 완료 검증 게이트를 정의합니다.

Rust 레퍼런스 엔진([`ubuntunux-engine` `v2.5`](file:///mnt/Workspace/GoldenHammer/ubuntunux-engine/docs/IMPLEMENTATION_PLAN.md))과 **정확히 동일한 목표·10대 그래픽스 패리티·13개 서브-Phase(`Phase 7-A ~ Phase 10`) 게이트**를 공유하며, 동반 실전 검증 게임(Living Testbed)은 호스트 저장소 **`dino-lancer-v` (초합체! 다이노 랜서 V)**입니다.

---

## 1. 구현 전략 · Core MVP · 측정 정직성 규칙

- **항상 초록불(Always-Green):** 모든 단계 종료 시 `fourmolu --mode check packages`, `hlint packages`, `cabal test all --enable-tests -j1 --ghc-options="-Wall -Werror"` 경고/실패 `0건`, 전 `.hs` 파일 `≤ 600 LOC`, `TemplateHaskell 0%`, `unsafePerformIO 0%`를 통과합니다.
- **크로스-엔진 에셋 무변환 호환:** 모든 에셋·`game_data`·`asset_layer.json`은 `ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md` 계약을 따르며 Rust `ubuntunux-engine`과 100% 상호 포팅됩니다.
- **양쪽 문서 동시 갱신 & 커밋 원칙:** 각 Phase 완료 시 본 문서/`ARCHITECTURE.md`/`README.md`와 `dino-lancer-v` 문서를 함께 갱신하며, 에이전트는 직접 `git commit`/`git push`를 실행하지 않습니다.
- **측정 정직성 (`metric_integrity`):** 실측 표기는 실행 경로에서 계산된 값만 허용하며, 고정값·합성 입력은 명시하고 `scripts/audit_metric_literals.py`로 자동 탐지합니다.
- **업스트림/레퍼런스 기준선 (`2026-12-28`):** `RustEngine3D @ 33629d9` (`67,081 LOC`) · `StoneAge @ d2b7a9ab` (`175,566 LOC`) · `ubuntunux-engine @ 38cde56` (`v2.5`) · `ubuntunux_asset_manager @ c119df9`.

### Core MVP 5대 축 (기반 완료)
1. 무전역 커널 (`ubx-core-ids`, `ubx-core-math`, `ubx-core-schema`, `ubx-sim-world`) — **Phase 0-A (완료)**
2. `.spv`+`.reflect.json` 헤드리스 Vulkan 1.3 오프스크린 렌더러 (`ubx-render` 최소판) — **Phase 0-B (완료)**
3. 레이어 `AssetDb`·보안 VFS/`UBPK`·웹 `Data Atlas`·`AutoCookWatcher` — **Phase 1 (완료)**
4. 순수 CPU 게임플레이 키트 (`ubx-sim-kits` 초판) — **Phase 2 (기반 완료 → Phase 8-C/9-A 프로덕션 고도화)**
5. Blender v2 연동 · 오디오/UI/워치독 · `studio_web` — **Phase 4 ~ 6 / Post-Phase 6 (기반 완료 → Phase 7~10 프로덕션 완성)**

---

## 2. 전체 로드맵 개요 (`v2.5`)

```mermaid
flowchart LR
    S0["Step 0: GHC 9.14.2 + Cabal (완료)"] --> P0A["Phase 0-A: Pure Kernel (완료)"]
    P0A --> P0B["Phase 0-B: SPIR-V & VK 1.3 (완료)"]
    P0B --> P1["Phase 1: AssetDb, Atlas & Watcher (완료)"]
    P1 --> P2["Phase 2: CPU sim-kits (기반 완료)"]
    P1 --> P3["Phase 3: RenderGraph Spec & Look-Dev (기반 완료)"]
    P2 --> P4["Phase 4: Blender v2 & LiveLink (기반 완료)"]
    P3 --> P4
    P4 --> P5["Phase 5: UI, Font, Audio, Ring (기반 완료)"]
    P5 --> P6["Phase 6 & Post-6-A/B: Studio, Deploy, Init-Int (완료)"]
    P6 --> P7["Phase 7 (A-F): Full High-End Render Pipeline & SceneLoader"]
    P7 --> P8["Phase 8 (A-C): Blender Anim, sim-kits::Anim & Physics/HitQuery"]
    P8 --> P9["Phase 9 (A-C): Tactical/Action, FX/Audio/Input & Persistence"]
    P9 --> P10["Phase 10: Game Production Entry Gate (1v1 Sandbox)"]
```

---

## 3. 기반 단계 구현 내역 (Step 0 ~ Post-Phase 6-B 완료) 및 현행 코드 정밀 감사

### 3.1 Step 0 ~ Phase 6 & Post-Phase 6-A/B 완료 요약

| 단계 | 상태 | 핵심 구현 및 검증 실측 요약 (`104 .hs / 18,379 LOC`, 최대 `598 LOC`) |
| :--- | :---: | :--- |
| **Step 0** *(툴체인)* | 완료 | `GHC 9.14.2` (`allow-newer: 0`), `Cabal 3.16.1.0`, `fourmolu 0.21.1.0`, `HLint v3.10`, `forge_cli` release, `verify-golden`/`verify_cross_lang.py` PASS |
| **Phase 0-A** *(Pure Kernel)* | 완료 | `ubx-core-{ids,math,schema}`, `ubx-sim-world`, `ubx-cli`: `50 액터 × 10,000틱` `BLAKE3` 일치(`89.3 ms`), `verify-golden-cross` PASS |
| **Phase 0-B** *(VK 1.3 Offscreen)* | 완료 | `.spv`+`.reflect.json` 로더, VK 1.3 `DynamicRendering`/`Sync2`, `LayerVfs`, `ShutdownController`, SDL2 스왑체인, `0.044 ms` (`RTX 4080 SUPER`), VVL `0/0` |
| **Phase 1** *(AssetDb / VFS / Atlas)* | 완료 | `AssetDb`/DAG/`Ed25519`, `UBPK` v1, `Lz4`/`L3DiskCache`/`FourLane`, `fsnotify` `AutoCookWatcher`(`0.284 ms`), `Filmstrip` `4×3`, `Data Atlas`, `StoneAge` 500파일 스캔 |
| **Phase 2** *(Pure `ubx-sim-kits` 초판)* | 기반 완료 | 8페이즈 `Schedule`/`CosmeticWorld`/`parallelGatherApply`, `Spatial`/`Physics`/`Navigation`/`Motor`(`CameraCutInputHold`)/`AgentAi`/`ScenarioCoop`/`ReplayDebug`/`PlaytestEval` |
| **Phase 3** *(선언형 `RenderGraph` / Look-Dev)* | 기반 완료 | 11피처 `RenderGraph`, `L1VramPool` 카운터, `ZeroPopLod` 함수, `Skinning` 61줄 유틸, `SpriteFlipbook` 양자화, CPU `LookDevPostFx`(필름↔클린/Wang 그레인/플래시 클램프/`SSIM`) |
| **Phase 4** *(Blender v2 / LiveLink)* | 기반 완료 | `ubx-cli ingest-raw`(4방향 `1.75m` 턴어라운드, VVL `0/0`), `Ubx.Runtime.LiveLink` TCP NDJSON 서버, `Gltf.hs` 멀티-primitive 병합 수정 |
| **Phase 5** *(`UiCore` / 한글 폰트 / 3D 오디오 / 링)* | 기반 완료 | `UiCore`(2-Pass/둥근 `ClipMask`/9-Slice), `FreeType2` 4× 한글 아틀라스(`flag freetype-font`), 순수 `Vector.Unboxed` 3D 믹서 + `libvorbis`(`flag system-vorbis`), `NetRollback`, `Watchdog` |
| **Phase 6 & Post-Phase 6-A** *(Studio / ADR-012·013·014 / 배포)* | 완료 | `StudioServer`(HTTP/1.1 + RFC 6455 WS), `game-next verify-e2e`, `ubuntunux_asset_manager`(`c119df9`) 서브모듈 공유, `deploy.py`(Linux `dist/DinoLancerV.zip`, `20,764,551 B`, `precompiled_spirv`, VVL `0/0`) |
| **Post-Phase 6-B** *(초기 런타임 통합 — 기존 7-A~7-G 완료분)* | 완료 | `StorableFrameRing`(monotonic 스톨 + `Vector.Storable.Mutable`), `metric_integrity`(`0` 위반), 실 `stepArena` `sim-balance`(1화 승률 `0.75`, Ep.12 `unmeasured`)/`replay-debug`(`tick 70`), `MeshCache`(다중 VB/IB + `.dds` `vkCmdCopyBufferToImage`), `AssetDocs` 기본 파서, 헤드리스 6패스 포워드 `GraphExec`(`1280×720` `0.028 ms` GPU, PostFX `SSIM=0.99995`), `GraphExecOpt` 단독 4패스 스모크(`hiz=4`, VVL `0/0`), 단독 2포즈 `SkinnedPipeline`(`SSIM=0.8625`), `EpisodeFlow`+`dlv-app` 자동 완주(`346.3 fps`), 2-프로세스 UDP 롤백(`rollback_tick: 8`), OpenSSL 3.0.15 `TLSv1.3` 실전송/`TLS 1.2` 거부(`rc13=0, rc12=1`) → 통합 러너 **`34/34` PASS · VVL `0/0`** *(호스트 `x86_64-w64-mingw32-ghc` 미설치로 Windows `.exe` 교차 빌드 제외)* |

### 3.2 현행 Haskell 구현 상태 vs `v2.5` 프로덕션 목표 정밀 비교 감사표 (§3.10 기준)

> [!IMPORTANT]
> 위 `Post-Phase 6-B` (기존 7-A~7-G) 완료분은 **정직한 계측 기반 + 포워드 6패스/스킨드/UDP/TLS 초기 통합 스모크** 달성 상태입니다. `ubuntunux-engine` `v2.5`의 **`StoneAge` 100% 그래픽스 패리티 및 범용 프레임워크 완성 기준**과 실제 Haskell 소스 파일(`104 .hs / 18,379 LOC`)을 대조한 미완 격차는 아래와 같습니다.

| 영역 | 현행 Haskell 구현 완료 (검증됨) | 미구현 · 스모크 수준 · `v2.5` 격차 (`Phase 7-A ~ Phase 10` 완성 대상) |
| :--- | :--- | :--- |
| **코어 · 스키마 · 로더** | `ubx-core-{ids,math,schema}`, `AssetLayerManifest`, `AssetDocs`(기본 `.scene`/`.matinst`/`.model`/`.fx`/`.hfield`), `ubx-sim-world`, `ubx-pipeline`, `LayerVfs`/`Lz4`/`SecurityCache`/`FourLane`/`Watcher`/`LiveLink`/`StudioServer`/`TlsStream`/`NetRollback`/`StorableFrameRing`, `deploy.py`, `metric_integrity` | `AssetDocs`에 전체 `.scene` TRS/콜라이더/라이트/스폰 및 `SkeletonData`/`AnimClipData`/`AnimEventMarker` 미구현(**Additive-Only**). **`Ubx.Runtime.SceneLoader`** 부재(`dlv-app`의 `App/Render.hs`가 `officialDlvMeshes` 하드코딩, `App/Live.hs`가 `combat_catalog.json`만 핫리로드하고 GPU 텍스처/재질/셰이더 재업로드 미연결) |
| **렌더링 & 셰이더 (`ubx-render`)** | VK 1.3 `DynamicRendering`/`Sync2`, `MeshCache`(메시별 VB/IB + `.dds`/`.tail.dds` `vkCmdCopyBufferToImage` + 정수 카운터 `L1VramPool` + CPU 거리 `selectLodWithHysteresis`), `GraphExec`(`598 LOC`, **헤드리스 전용** 6패스 포워드: `z_prepass→shadow_csm→main_pbr[static_pbr 96B PC]→sprite_flipbook→lookdev_postfx.comp→ui_overlay`), `GraphExecOpt`(1×1 더미 `hiz_cull` 외 3종 단독 스모크), `SkinnedPipeline`(단독 2포즈), `FreeType2` 4× 한글 아틀라스, `Filmstrip` `4×3`, `Turnaround` | **`7-A`:** `Swapchain`(현재 PostFX/그림자/UI 없는 단일 패스 포워드)과 헤드리스의 단일 `RgExecutor` 통합(`GraphExec.hs` `598 LOC` 분해), **이중 해상도(`InternalRenderExtent 0.5x~1.0x ↔ DisplayOutputExtent 1.0x`)**, 실 `VkDeviceMemory` 블록 서브할당(`64~256MB`)·비중첩 Transient RT 앨리어싱(`Vk.Allocator`), 실 Dedicated Transfer `VkQueue` + `VkTimelineSemaphore`(`Context.hs`는 그래픽 큐 1개뿐), `Live RenderGraph AOV Inspector`(`2D`/`2DArray`/`3D`/`Cube`).<br>**`7-B`:** 통합 아레나 VB/IB + `InstanceData` SSBO + **`MaterialData` SSBO**(128B PC 한계 돌파) + Current/Prev Bone SSBO, `generate_min_z.comp` + `hiz_cull.comp` → `vkCmdDrawIndexedIndirectCount`, 전역 `Set 0` Bindless `Sampler2D[]`, **4-MRT G-Buffer** + Reversed-Z + `STBN` LOD, **Slang 서피스 아키타입 7종**(`Standard`/`Skinned`/`Triplanar`/`Landscape CDLOD`/`Foliage Wind`/`Character Face`/`DynamicSurfaceStampFeature`).<br>**`7-C`:** `Deferred Decal`, `Camera-Relative` 4-Cascade `CSM` + `DPSM`/Spot + Contact Shadow, Compute `GTAO`/`SSR`/`SSGI`, 동적 큐브맵 `LightProbe` IBL, Tiled/Clustered `Deferred Lighting`.<br>**`7-D`:** Compute Bruneton 6-LUT `Sky`+`Aerial Perspective`, 3D `Froxel Fog` 본 그래프 통합, Compute `FFT Ocean`, 통합 `water_surface.slang`(바다/호수/강/폭포/동굴), `forward_stylized_fx.slang`.<br>**`7-E`:** **`TAAU + HDR-Safe AMD RCAS` (`Ubx.Render.Upscaler`)**, 모듈형 Compute Post-FX(`Velocity Motion Blur`, `Physical Bokeh DoF`, `CoD Tent Bloom`, `God-Rays`, `Auto-Exposure`, `AgX`/`ACES`+`32³` LUT, `Stylized Ink Outline`, `16-Bit Retro` + 특촬 필름/할레이션/그레인/플래시 클램프 노드).<br>**`7-F`:** `GraphExec` 하드코딩 4개 바+1줄 HUD를 대체하는 **`1.0x` 네이티브 GPU `UiOverlay`/`DebugWire`**(`UiCore` 위젯+`ClipMask`+9-Slice+3D 콜리전/선택 와이어) 및 `SceneLoader` |
| **스켈레탈 애니메이션 & Blender** | `blender_addon_v2` 기본 5종 JSON + 정적/기초 리깅 `.gltf+.bin`, `Gltf.hs` 멀티-primitive + `JOINTS_0`/`WEIGHTS_0` 파싱, `Ubx.Render.Skinning`(`61 LOC`: `identityBonePalette` + 단순 오프셋 덧셈) | `blender_addon_v2` MikkTSpace 탄젠트, **분리형 공유/리타게팅 `.gltf` 애니 클립(`export_anim.py` + 마커 JSON)** + 단일 파일 겸용, 실 자식 콜라이더(`UCX_*/UBX_*/USP_*/UCP_*`/`_camera_collision`)·소켓 Empty·전체 `.scene` TRS 추출; Haskell glTF `inverseBindMatrices`/노드 트리/`TANGENT`/애니 채널(`STEP`/`LINEAR`/`CUBICSPLINE`, `F*M*F`); **Layer 1 고정 틱 `Ubx.Sim.Kits.Anim`**(샘플러·크로스페이드·1D/2D 블렌드·본 마스크·루트모션·리타게팅·2-Bone IK·`AnimNotify`·소켓 `Mat4`·`skinMatrices`/`prevSkinMatrices`) |
| **물리 · 이동 · 전투 프레임워크 & 오염 제거** | `Spatial`(`HeightField`+`WorldCellStreamer`+선형 `[BvhEntry]`), `Physics`(5샘플 `sweptSphereHitsAabb`, 60틱 `RewindBuffer`, 관절 제한 없는 질점 12-iter PBD), `Motor`(`48 LOC` 충돌 없는 등속 이동 + `CameraCutInputHold`), `Navigation`(그리드 A*), `AgentAi`(`101 LOC` 축약형) | **`8-C`:** 선형 `[BvhEntry]` → 평탄화 불변 **SAH AABB 트리(`Vector BvhNode`, `SpatialBvh`)** + 복합 셰이프, `BehaviorRegistry` 플러그형 **`MotorKinematic`**(경사/계단/벽/액터 밀어내기/코요테/선입력/임펄스), 3D 본-캡슐 스윕 **`HitQuery`**(`HitFilterSet`), 데이터 드리븐 **관절 제한 PBD 래그돌**.<br>**`9-A`:** 범용 `InputBuffer`/`ActionTimeline`/`StatModifierStack`/`CameraRig`(락온·셰이크·`_camera_collision`)/`NavAgent`(스무딩·회피·`FlowField`+`Boids`)/`TacticalFsm`+`AiProfile`/`PlayPatternTracker`/6대 `AgentAi`/`WeightedSpawnDirector` 완성 + **`ubx-sim-kits` 내 게임 심볼 오염 제거(`AgentAi.hs`의 `smCityDamagePct`/`GoalCombine`, `ScenarioCoop.hs`의 `cibCombineReady`)** |
| **VFX · 디바이스 IO · 상위 런타임 셸** | `Ubx.Runtime.Audio` 순수 `Vector.Unboxed` 3D 믹서 + 무전 필터 + `libvorbis` 메모리 디코더, `UiCore` 2-Pass + `hitTestUi`, `StorableFrameRing` 단위 테스트 | **`9-B`:** `.fx` 드리븐 `CosmeticWorld` + `particle_sim.comp`/`vkCmdDrawIndirect` GPU 파티클/무기 리본 트레일(`fx_translucent.slang` + 12~15fps 플립북 통합), **실 스트리밍 오디오 장치 출력**(`Ubx.Runtime.AudioDevice`: `App/Audio.hs`의 no-op `\_ _ -> pure ()` 콜백과 110Hz 더미 사인 대체, 락프리 SPSC `Vector.Storable.Mutable` → `SDL.Audio` 스테레오, BGM 크로스페이드/보이스 스틸링/`SimEvent` 라우터), **하드웨어 입력**(`Ubx.Runtime.InputDevices`: `App/Loop.hs` 키보드 전용 폴링 대체, `SDL.Input.GameController` + 마우스 raw 상대 델타 + 커서 그랩 + 리바인드), `UiCore` 마우스 이벤트/줄바꿈/`L10nCatalog`.<br>**`9-C`:** `.scenario` 스플라인/`ControlMode` 실행기, 버전 관대형 **`Persistence`**, 인게임 **`ConsoleOverlay`**(`EngineCommand`), **`Runner` 선택형 `PipelinedTwoFrameRing`** 멀티스레드 모드 |

---

## 4. 게임 제작 돌입을 위한 프로덕션 엔진 · 범용 프레임워크 세부 구현 계획 (`Phase 7 ~ Phase 10`, `v2.5`)

### 4.1 단계별 목표 및 최종 목표 (Final Goal)
- **단계별 목표:**
  1. **Phase 7 (`7-A ~ 7-F`):** `StoneAge`/`RustEngine3D` 100% 그래픽스 패리티 + 차세대 확장(`Dual-Res RenderGraph`, `Hybrid G-Buffer Deferred + Hi-Z Indirect + Bindless + MaterialData SSBO`, Slang 서피스 아키타입 7종, `Deferred Decal`/`CSM`/`DPSM`/`GTAO`/`SSR`/`SSGI`/동적 IBL, Compute `Bruneton Sky`/`Froxel Fog`/`FFT Ocean`·통합 `Water`/`Waterfall`, `TAAU+RCAS`/`Upscaler`/`Bokeh DoF`/`Motion Blur`/`Bloom`/`God-Rays`/`AgX`·`ACES`+`32³` LUT/`16-Bit Retro` + 특촬 필름 모듈, 네이티브 `1.0x` UI/폰트/디버그 오버레이 & `SceneLoader`) 완수.
  2. **Phase 8 (`8-A ~ 8-C`):** `blender_addon_v2` 실전 익스포터(분리형 공유 애니 + 계층 추출), Layer 1 고정 틱 결정론 `Ubx.Sim.Kits.Anim`, 평탄화 SAH `SpatialBvh` · `MotorKinematic` · 3D 본-캡슐 스윕 `HitQuery` · 관절 제한 래그돌 완성.
  3. **Phase 9 (`9-A ~ 9-C`):** 장르 불변 액션/전술/내비/스폰 프레임워크 + `ubx-sim-kits` 오염 제거, `CosmeticWorld` GPU 파티클/트레일, `SDL.Audio`/`SDL.Input.GameController` 실 디바이스 IO, `.scenario`/세이브/콘솔/`PipelinedTwoFrameRing` 연결.
- **최종 목표 (`Phase 10` — Game Production Entry Gate):**
  - `ubuntunux-engine-hs` 코어, 범용 `ubx-sim-kits` 프레임워크, Blender/SC 제작→쿠킹→런타임 파이프라인을 100% 완성하고, `dino-lancer-v` 내 **무-하드코딩 최소 검증 샌드박스(플레이어 1기체 `tyranno_lancer` + 더미/보스 1타겟 `kaiju_bargas`)**로 종단 검증을 통과해 **즉시 `dino-lancer-v` 제1화 본편 및 12화 시즌 제작에 돌입할 수 있는 상태**를 확정합니다.

### 4.2 `StoneAge` / `RustEngine3D` / `dino-lancer-v` 이식 및 분리 경계 기준표 (`ADR-014`)

| 구분 | 대상 | 원칙 |
| :--- | :--- | :--- |
| **이식·현대화 (엔진 코어)** | `RgExecutor`, `Dual-Res RenderGraph`, `G-Buffer Deferred`+`Hi-Z Indirect`/`Bindless`/`MaterialData` SSBO, Slang 서피스 7종, `Decal`/`CSM`/`DPSM`/Contact Shadow/`GTAO`/`SSR`/`SSGI`/동적 IBL, Bruneton `Sky`, `Froxel Fog`, Compute `FFT Ocean`·통합 `Water`/`Waterfall`, `TAAU+RCAS`/`Upscaler`/`Motion Blur`/`Bokeh DoF`/`Bloom`/`God-Rays`/`Auto-Exposure`/`AgX`·`ACES`+`32³` LUT/`Outline`/`16-Bit Retro`, Live AOV, glTF 스킨/애니/탄젠트, GPU 파티클/트레일, UI/`FreeType2`/디버그 와이어, `SDL.Audio`/`GameController`/마우스 델타, `SceneLoader`, `Persistence`, `ConsoleOverlay` | 전역 상태/`unsafePerformIO`/`TH` **0%**, Layer 2 C FFI **`flag` 격리**, `.hs` `≤ 600 LOC`, `ubuntunux_asset_manager` **Additive-Only** |
| **일반화 이식 (`ubx-sim-kits`)** | `Anim`, `SpatialBvh`(SAH), `MotorKinematic`, `HitQuery`, 관절 제한 `Ragdoll`, `InputBuffer`, `ActionTimeline`, `StatModifierStack`, `CameraRig`, `NavAgent`, `TacticalAi`/`AgentAi`, `WeightedSpawnDirector`, `ScenarioCoop`, `UiCore`/`L10nCatalog` | 특정 게임 열거형/공식/이름 **0%**, `IO`/GPU/`C FFI` **0%**, 순수 데이터 주입 & `BLAKE3` 결정론 |
| **이식 제외 (게임 특화 로직)** | `StoneAge` 라이프심(`fishing`, `wardrobe`, `cave_mural`, `living_home` 등) 및 `dino-lancer-v` 고유 규칙(`MechaTag`, `DinoMorph`, `Combine`, `smCityDamagePct`, `GoalCombine`, `cibCombineReady`, 도시 피해율/시청률/CRT UI) | `ubuntunux-engine-hs` 유입 금지 (`dlv-domain` 전용) |

---

### 4.3 세부 구현 단계 (13개 독립 검증 가능 서브-Phase)

*(전체 10대 그래픽스 도메인 매핑은 [`ARCHITECTURE.md` §9.6](ARCHITECTURE.md) 참조)*

#### Phase 7-A: `RenderGraph` 통합 GPU 실행기 · 이중 해상도(`Internal` ↔ `Display`) · `Vk.Allocator` 앨리어싱 · Dedicated Transfer `VkQueue` · Live AOV Inspector
- **목표:** 헤드리스(`Offscreen`/`GraphExec`)와 윈도우(`Swapchain`)를 단일 모듈형 `RenderGraph` GPU 실행기로 통합하고, 이중 해상도 규약·블록 서브할당 VRAM 풀·Dedicated Transfer 큐·실시간 AOV 인스펙터를 개통합니다.
- **현행 Haskell 대조:** `GraphExec.hs`(`598 LOC`)는 헤드리스 포워드 전용, `Swapchain.hs`는 PostFX/그림자/UI 없는 단일 패스 포워드, `Context.hs`는 그래픽 큐 1개뿐, `L1VramPool`은 정수 카운터만 검사.
- **원본 참조:** `render_graph.rs`, `allocator.rs`, `render_debug_target_overlay`.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/{RenderGraph.hs, Vk/Context.hs, Vk/Allocator.hs, Vk/RgExecutor.hs, Vk/Swapchain.hs, Passes/AovInspector.hs}`
- **구현 항목:**
  1. `GraphExec.hs`를 `RgExecutor.hs`+패스 모듈로 분해하고 `RgBarrier` → `vkCmdPipelineBarrier2`(`ImageMemoryBarrier2`/`BufferMemoryBarrier2`) 실제 실행기 통합.
  2. `Vk.Allocator`: `VkDeviceMemory` `64~256MB` 블록 서브할당 및 비중첩 수명 Transient RT 메모리 앨리어싱 실할당.
  3. **이중 해상도(`InternalRenderExtent` `0.5x~1.0x` + Halton Jitter + Negative Mip Bias ↔ `DisplayOutputExtent` `1.0x` 네이티브)** 리소스 스케일링 및 헤드리스/스왑체인 단일 실행 경로.
  4. `Vk.Context`: Dedicated Transfer `VkQueue`(`VK_QUEUE_TRANSFER_BIT`) 및 `VkTimelineSemaphore` 실생성·동기화 연결.
  5. `AovInspector`: `2D`/`2DArray`/`3D`(Froxel)/`Cube`(IBL) 전 RenderTarget 실시간 열람 오버레이.
- **검증 & 테스트 게이트:** 오프스크린·윈도우 동일 `RenderGraph` 실행, `0.67x` 내부/`1.0x` 출력 분리 리사이즈, Transient 앨리어싱 VRAM 절감량 `> 0`, Transfer 스톨 `0.0 ms`, 정적 3종 및 VVL `0/0`.

#### Phase 7-B: 통합 지오메트리 아레나 · `Hi-Z` GPU-Driven Indirect Draw · 전역 `Bindless` · 4-MRT `G-Buffer` & Slang 서피스 아키타입 7종
- **목표:** `StoneAge/src/render_pass/*`의 모든 불투명 서피스 도메인을 보일러플레이트 0줄·128B PushConstant 한계 돌파(`MaterialData` SSBO) 구조로 이식·고도화합니다.
- **현행 Haskell 대조:** `MeshCache.hs`는 메시별 개별 `VkBuffer` 바인딩+`static_pbr` 96B PC, `GraphExecOpt.hs`의 `hiz_cull`은 1×1 더미 이미지 스모크.
- **원본 참조:** `depth_prepass.rs`, `generate_min_z.comp`, `render_object.glsl`, `Standard.glsl`, `TriplanarBasic.glsl`, `render_landscape.glsl`, `VegetationShader.glsl`, `render_grass.glsl`, `render_character_face.glsl`, `render_cave_wall_mural.rs`.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/{Vk/Bindless.hs, Vk/Indirect.hs, Vk/GBuffer.hs, Passes/DynamicSurface.hs}`, 공용 `ubuntunux_asset_manager/shaders/slang/{common/bindless.slang, passes/{gbuffer_standard,gbuffer_skinned,gbuffer_triplanar,gbuffer_landscape_cdlod,gbuffer_foliage_wind,gbuffer_character_face}.slang}`, `glsl/culling/{generate_min_z,hiz_cull}.comp` *(읽기/Additive 조율)*
- **구현 항목:**
  1. 통합 VB/IB 아레나 + `InstanceData` SSBO + 임의 크기 **`MaterialData` SSBO** + Current/Prev Bone Palette SSBO.
  2. Reversed-Z `Hi-Z` 피라미드(`generate_min_z.comp`) + `hiz_cull.comp` → `vkCmdDrawIndexedIndirectCount`(미지원 시 `vkCmdDrawIndexedIndirect` 폴백).
  3. 전역 `Set 0` Bindless `Sampler2D[]`(+ Mip Bias 샘플러) 및 `.reflect.json` 자동 디스크립터 레이아웃.
  4. `DynamicRendering`(`LOAD_OP_CLEAR`, `VkRenderPass` 0개) **4-MRT G-Buffer**(`RT0 SceneAlbedo+Emissive`, `RT1 SceneMaterial[R/M/OctVertexNormal]`, `RT2 SceneNormal+ShadingModelId`, `RT3 SceneVelocity[RG16F]`) + Reversed-Z `SceneDepth`, `STBN` 블루노이즈 무튀김 LOD(`LOD0..3`/`HLOD`/Octahedral Impostor).
  5. **Slang 서피스 아키타입 7종:** `gbuffer_standard`(+Unlit Emissive), `gbuffer_skinned`(65-bone + `prev_bones` 모션 벡터), `gbuffer_triplanar`, `gbuffer_landscape_cdlod`(5레이어 Stochastic + `CDLOD` + `Hole Mask`), `gbuffer_foliage_wind`(캔틸레버 바람 + 이전 프레임 변위 `SceneVelocity`), `gbuffer_character_face`(분리형 표정 UV + `Subsurface`), 범용 `DynamicSurfaceStampFeature`.
- **검증 & 테스트 게이트:** 다중 머티리얼 `1,000+` 인스턴스 단일 Indirect Draw 호출, 4종 G-Buffer AOV 덤프 및 이동/바람 비영 `SceneVelocity`, 전 아키타입 `cook-shd`·`verify_cross_lang.py` PASS, VVL `0/0`.

#### Phase 7-C: `Deferred Decal` · `Camera-Relative` `CSM`/`DPSM`/접촉 그림자 · Compute `GTAO`/`SSR`/`SSGI` · 동적 큐브맵 IBL · Tiled/Clustered 디퍼드 라이팅
- **목표:** 검증된 그림자·AO·GI·반사·동적 IBL 수식을 순수 Compute/`DynamicRendering` 패스로 승격하고, 고정 라이트 배열 한계와 데칼 부재를 해소합니다.
- **현행 Haskell 대조:** 현재 `GraphExec.hs`는 단일 방향 그림자(`shadow_csm`) + 포워드 `main_pbr`뿐이며 Decal/GTAO/SSR/SSGI/IBL/Clustered 라이팅 부재.
- **원본 참조:** `render_shadow.rs`, `render_shadow_dpsm.frag`, `render_shadow_ao.frag`, `render_ssr.frag`, `render_ssgi.frag`, `RenderContext_LightProbe`, `{convolve,prefilter,blend}_cube_map.comp`, `composite_gbuffer.frag`.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/Passes/{ShadowCsm.hs, Decal.hs, SsGi.hs, LightProbe.hs, DeferredLight.hs}`, 공용 `shaders/glsl/lighting/*.comp`
- **구현 항목:**
  1. `Camera-Relative` 텍셀 스냅 안정화 4-Cascade `CSM` + Indirect 다중 로컬 광원 `DPSM`/Spot Shadow Atlas + Screen-Space Contact Shadows.
  2. 조명 전 G-Buffer 덮어쓰기 **`Deferred Decal` 패스**(크레이터·충격 흔적·장판 예고).
  3. 순수 Compute `GTAO + Bent Normal`, 시간축 누적 `Hi-Z SSR`, `SSGI`.
  4. 시분할 동적 큐브맵 `LightProbe` 캡처 + `convolve`/`prefilter`/`blend` Compute IBL.
  5. Tiled / 3D-Clustered `Deferred Lighting Composite`(`ShadingModelId` 5종 + 선택형 `DDGI-lite`/`VK_KHR_ray_query` 슬롯).
- **검증 & 테스트 게이트:** 조명/그림자/반사/데칼/동적 IBL 검증 씬 골든 PNG SSIM & AOV 판독, 다중 포인트 라이트 GPU 타임스탬프 JSON, VVL `0/0`.

#### Phase 7-D: Compute Bruneton `Atmosphere`/`Sky` · 3D `Froxel Fog` · Compute `FFT Ocean` & 통합 `Water`/`Waterfall` · `Stylized FX`
- **목표:** 하늘·대기·구름·볼류메트릭 안개·바다·호수·강·폭포·동굴 수면 및 절차적 화염/오라를 `StoneAge`/`RustEngine3D` 동등 이상 품질로 완성합니다.
- **현행 Haskell 대조:** `GraphExecOpt.hs`의 `fft_ocean`/`froxel_fog`는 단독 스모크 디스패치 수준이며 메인 그래프 미통합, Bruneton 대기/통합 `water_surface`/`forward_stylized_fx` 부재.
- **원본 참조:** `precomputed_atmosphere/*`, `volumetric_fog_{inject,integrate}.comp`, `fft_ocean/*`, `render_water.glsl`, `ocean_water_shading.glsl`, `render_stylized_fx.glsl`.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/Passes/{Atmosphere.hs, FroxelFog.hs, OceanWater.hs, StylizedFx.hs}`, 공용 `shaders/glsl/{atmosphere/*.comp, volumetrics/froxel_fog.comp, ocean/fft_ocean.comp}`, `slang/passes/{water_surface,forward_stylized_fx}.slang`
- **구현 항목:**
  1. Compute Bruneton `Precomputed Atmosphere`: 6종 LUT 베이커(`studio_web` 실시간 연동) + 스카이 돔(태양/달/별/구름) + `Aerial Perspective`.
  2. 클러스터 로컬 광원 산란 통합 3D `Froxel Volumetric Fog`(`inject` + 시간축 재투영 + `integrate`).
  3. Shared-Memory Compute `FFT Ocean`(`fft_ocean.comp`: 스펙트럼/Slope Variance 3D LUT/IFFT/빗방울 파문/야코비안 폼).
  4. 통합 `water_surface.slang`(바다/호수/강/**폭포 버텍스 유속**/동굴 수면 굴절, Beer-Lambert 흡수, SSS, 해안선 포말, SSR/IBL 반사).
  5. `forward_stylized_fx.slang`(절차적 정점 파동 기반 화염/합체 오라/에너지 쉴드 반투명 패스).
- **검증 & 테스트 게이트:** 해변/분화구 호수 씬 낮·황혼·야간 대기, 3D Froxel 안개(AOV), `FFT Ocean`+호수/폭포 굴절·반사 시각 검증 & 골든 SSIM, GPU 타임스탬프 JSON, VVL `0/0`.

#### Phase 7-E: Temporal 업스케일러(`TAAU + RCAS` · `Upscaler`) & 시네마틱/아티스틱/특촬 Post-FX 모듈 스위트
- **목표:** 단일 패스 후처리(`lookdev_postfx.comp`)를 독립 토글 가능한 모듈형 Compute `RenderFeature` 체인으로 분해하고 업스케일링 및 영화적·특촬 후처리 전종을 완성합니다.
- **현행 Haskell 대조:** `LookDevPostFx.hs`가 단일 컴퓨트 셰이더 파라미터 변환만 담당하며 `TAAU`/`RCAS`/`Motion Blur`/`Bokeh DoF`/`Bloom`/`God-Rays`/`Auto-Exposure`/`AgX`/`32³` LUT/`Stylized Outline` 부재.
- **원본 참조:** `render_taa.frag`, `render_motion_blur.frag`, `render_final.frag`, `render_bloom_*.frag`, `compute_focus_distance.comp`, `depth_of_field.frag`, `light_shaft.frag`.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/{Upscaler.hs, Passes/{TaauRcas.hs, MotionBlur.hs, BokehDof.hs, BloomGodRays.hs, TonemapGrade.hs}}`, 공용 `shaders/glsl/postfx/{taau_resolve,rcas_hdr,motion_blur,bokeh_dof,bloom_dual_filter,god_rays,auto_exposure,tonemap_grade,stylized_outline,retro_16bit}.comp`
- **구현 항목:**
  1. **`TAAU` + HDR-Safe AMD `RCAS` + `Ubx.Render.Upscaler` 플러그인 경계** (`FSR 2/3`/`XeSS`/`DLSS` 수용), Reversed-Z 3×3 속도 팽창, `YCoCg` 분산 AABB 클리핑, Catmull-Rom 재구성.
  2. 타일 최대 속도 `Velocity Motion Blur`.
  3. Reversed-Z `Physical Bokeh DoF`: 5-tap 오토포커스(및 `.scenario` 수동 초점 / 미니어처 틸트시프트) + 12-tap Vogel 디스크 보케.
  4. Karis + CoD Dual-Filter 5-Mip Tent `HDR Bloom` & 태양/달 방사형 `God-Rays`.
  5. 로그 루마 `Auto-Exposure` + `AgX Punchy` & `ACES Filmic` 듀얼 톤매퍼 + `32³` 3D Color Grading LUT + Vignette.
  6. Depth+Normal Sobel `Stylized Ink Outline` + 지터 보정 `16-Bit Retro Pixel-Art` + 특촬 35mm 필름/할레이션/Wang 그레인/광과민성 플래시 감소 클램프 노드(클린 3D 모드 실시간 토글).
- **검증 & 테스트 게이트:** `0.67x → 1.0x TAAU + RCAS` 대 네이티브 `1.0x` SSIM/선명도 비교 리포트, 각 Post-FX 및 필름↔클린 개별 토글 A/B PNG, 패스별 GPU 타임스탬프 JSON, VVL `0/0`.

#### Phase 7-F: 네이티브 `1.0x` GPU 오버레이(`UI`/`FreeType2` 폰트/`Sprite2D`/`3D DebugWire`) & `Ubx.Runtime.SceneLoader`
- **목표:** 업스케일 블러 없는 `1.0x` 네이티브 오버레이를 완성하고, 코드 하드코딩 0줄로 `.scene`/`.model`/`.matinst` 데이터만으로 씬·한글 HUD·콜리전 와이어를 즉시 구동합니다.
- **현행 Haskell 대조:** `GraphExec.hs`는 4개 사각 바+1줄 텍스트만 하드코딩해 렌더, `App/Render.hs`는 `officialDlvMeshes` 하드코딩, `AssetDocs`는 파서만 있고 씬 인스턴스화 로더 부재.
- **대상 파일 (`≤ 600 LOC`):** `ubx-render/src/Ubx/Render/Passes/{UiOverlay.hs, DebugWire.hs}`, `ubx-runtime/src/Ubx/Runtime/SceneLoader.hs`, `ubx-core-schema/src/Ubx/Core/Schema/AssetDocs.hs` (**Additive-Only**)
- **구현 항목:**
  1. `DisplayOutputExtent`(`1.0x` 네이티브) 위 `RenderFramePacket` `uiPrimitives`(`UiCore` 위젯 + 둥근 `ClipMask` + 9-Slice + `FreeType2` 4× 한글 아틀라스), `sprites2d`, `debugPrimitives`(3D 선/캡슐/AABB/`BoundBox`/선택 외곽선) GPU 렌더링.
  2. `SceneLoader`: `VirtualAssetIo` 경유 `.scene` + `.hfield` + `.model` + `.matinst` 로드 → `SimWorld`/`SpatialBvh`/`VkRenderer` 자동 등록 + `AutoCookWatcher` GPU 텍스처/재질/셰이더 라이브 핫리로드.
- **검증 & 테스트 게이트:** 하드코딩 메쉬 경로 0줄로 `.scene` 로드·렌더(`0.67x` 업스케일 중에도 한글 HUD `1.0x` 선명도 유지), 오프스크린/윈도우 일치, `verify-golden`/`verify_cross_lang.py` PASS, VVL `0/0`.

#### Phase 8-A: `blender_addon_v2` 실전 익스포터 완성 & Haskell glTF 스킨/애니 디코더
- **목표:** Blender 5.3.1 → 엔진 5종+분리형 공유 애니메이션 익스포트/디코드 루프를 완성합니다.
- **현행 Haskell 대조:** `Gltf.hs`는 정적 멀티-primitive + `JOINTS_0`/`WEIGHTS_0` 정점까지만 파싱하며 `inverseBindMatrices`, 노드 계층, `TANGENT`, 애니메이션 채널(`STEP`/`LINEAR`/`CUBICSPLINE`) 파싱 부재.
- **대상 파일 (`≤ 600 LOC`):** 공용 `ubuntunux_asset_manager/blender_addon_v2/{export_mesh,export_anim,export_model,export_scene,export_fx,export_scenario}.py`, `ubx-core-schema/src/Ubx/Core/Schema/{Gltf.hs, AnimDocs.hs}` (**Additive-Only** `SkeletonData`, `AnimClipData`, `AnimEventMarker`)
- **구현 항목:**
  1. MikkTSpace 탄젠트 익스포트 활성화.
  2. **분리형 공유/리타게팅 `.gltf` 애니메이션 클립(Action/NLA + 타임라인 이벤트 마커 JSON)** 기본 지원 + **단일 파일 내장형 `.gltf`** 겸용.
  3. 자식 콜라이더(`UCX_*/UBX_*/USP_*/UCP_*` + `_camera_collision`), 본 소켓 Empty, `.scene` 전체 TRS/라이트/스폰, `.fx`, `.scenario` 실계층 추출(`LayerExportContext` 격리 유지).
  4. Haskell glTF 스킨/웨이트/`inverseBindMatrices`/`TANGENT`/애니 채널 디코더(`VirtualAssetIo`, `F * M * F` RH→LH).
- **검증 & 테스트 게이트:** 헤드리스 Blender 5.3으로 리그+공유 클립 3종+콜라이더/소켓+`.scene` 익스포트 → `asset-layers --strict` PASS → `blender_addon_unittest` & Haskell 로더 왕복 PASS.

#### Phase 8-B: Layer 1 고정 틱 결정론 스켈레탈 애니메이션 프레임워크 (`Ubx.Sim.Kits.Anim`)
- **목표:** 애니메이션·소켓·루트모션·이벤트를 Layer 1 시뮬레이션 권위(`IO 0%`, `C FFI 0%`)로 올려 헤드리스/리플레이/렌더가 바이트 단위로 일치하게 합니다.
- **현행 Haskell 대조:** `Ubx.Render.Skinning`(`61 LOC`)은 Layer 2의 단순 오프셋 계산 유틸일 뿐이며 `SkinnedPipeline.hs`는 단독 2포즈 검증용.
- **대상 파일 (`≤ 600 LOC`):** `ubx-sim-kits/src/Ubx/Sim/Kits/Anim/{Mod.hs, Skeleton.hs, Clip.hs, Blend.hs, LayerMask.hs, RootMotion.hs, Ik.hs, Notify.hs}` (`Ubx.Render.Skinning`은 소비/재익스포트)
- **구현 항목:**
  1. 60 Hz 결정론 키프레임 샘플러, 크로스페이드, 1D/2D 블렌드 스페이스.
  2. 상/하체 본 마스크 오버라이드·애디티브 레이어, 루트모션 델타 추출, rest-delta 비율 보존 리타게팅.
  3. 2-Bone 발/에임 IK + 후방 반구 에임 감쇠, 제네릭 태그 `AnimNotify` 구간/트리거 방출, 동적 본 소켓 `Mat4`.
  4. 보간된 `skinMatrices`/`prevSkinMatrices` → `RenderFramePacket` 추출(G-Buffer `RT3 SceneVelocity` 직결).
- **검증 & 테스트 게이트:** GPU 0% `10,000틱` 쌍둥이 `BLAKE3` 일치, `capture-filmstrip` 스킨드 블렌드/소켓/모션벡터 시각 확인, `foot_skate_cm_per_sec` 측정, VVL `0/0`.

#### Phase 8-C: 공간 SAH `SpatialBvh` · `MotorKinematic` · 3D 본-캡슐 스윕 `HitQuery` · 관절 제한 래그돌
- **목표:** 3D 액션·RPG·FPS 공통 물리 충돌·이동·근접/원거리 타격 판정 코어를 완성합니다(`IO 0%`, `C FFI 0%`).
- **현행 Haskell 대조:** `Spatial.hs`는 선형 `[BvhEntry]`(`O(N)`), `Motor.hs`는 충돌 없는 등속 이동(`48 LOC`), `Physics.hs`는 5샘플 `sweptSphereHitsAabb`와 관절 제한 없는 질점 PBD.
- **대상 파일 (`≤ 600 LOC`):** `ubx-sim-kits/src/Ubx/Sim/Kits/{SpatialBvh.hs, MotorKinematic.hs, HitQuery.hs, Physics.hs}`
- **구현 항목:**
  1. 평탄화 불변 **SAH AABB 트리(`Vector BvhNode`)** + Box/Sphere/Capsule/Convex 복합 셰이프.
  2. `BehaviorRegistry` 플러그형 `MotorKinematic`(경사 제한, 계단 스텝업, 벽 슬라이딩, 액터 간 캡슐 밀어내기, 코요테/선입력 점프, 감쇠 외부 임펄스, `CameraCutInputHold` 옵션 통합).
  3. `HitQuery`: `BoneCapsuleHitbox` + 무기 소켓 궤적 `ShapeSweep`/`CapsuleOverlap` + 스윙별 중복 적중 필터(`HitFilterSet`).
  4. 데이터 드리븐 **관절 제한(Joint-Limited) PBD 래그돌** 전환기.
- **검증 & 테스트 게이트:** 경사/계단/벽 코스 바닥 낙하·터널링 `0건`, 3D 캡슐 스윕 `replay-debug` 1틱 Diff 및 `DebugWire` 필름스트립 시각 확인.

#### Phase 9-A: 범용 액션 타임라인 · 선입력 · `CameraRig` · `NavAgent` · 전술 AI · 가중치 스폰 & 오염 제거
- **목표:** 데이터 주입만으로 구동되는 범용 액션/전술/내비/스폰 프레임워크를 완성하고 `ubx-sim-kits` 내 게임 특화 심볼을 0%로 정리합니다.
- **현행 Haskell 대조:** `AgentAi.hs`(`101 LOC`)에 `smCityDamagePct`/`GoalCombine`, `ScenarioCoop.hs`에 `cibCombineReady` 오염 잔존.
- **대상 파일 (`≤ 600 LOC`):** `ubx-sim-kits/src/Ubx/Sim/Kits/{ActionTimeline.hs, InputBuffer.hs, StatModifier.hs, CameraRig.hs, NavAgent.hs, TacticalAi.hs, SpawnDirector.hs, AgentAi.hs, ScenarioCoop.hs}`
- **구현 항목:**
  1. `InputBufferQueue`, 제네릭 `Startup/Active/Recovery/CancelWindow` 상태기, `StatModifierStack`(Base/Add/Mul/Timed).
  2. 범용 `CameraRig`(오빗, 소프트/하드 락온 프레이밍, 트라우마 셰이크, `_camera_collision` 스윕, `CameraCutInputHold`).
  3. `NavAgent`(A* 코너 스무딩, 로컬 회피, 끼임 복구, `FlowField`+`Boids`).
  4. 데이터 드리븐 `TacticalFsm` + `AiProfile` 응답 곡선 + `PlayPatternTracker` + 6대 범용 `AgentAi` + `SeededRng` `WeightedSpawnDirector`.
  5. `AgentAi.hs` (`smCityDamagePct`/`GoalCombine`), `ScenarioCoop.hs` (`cibCombineReady`) 게임 심볼 제거 → `dlv-domain` 이관.
- **검증 & 테스트 게이트:** `50 에이전트 × 20,000틱` 쌍둥이 `BLAKE3` 일치, `ubx-sim-kits` 내 특정 게임/라이프심 심볼 `0건`, `Data Atlas`/`studio_web` 노출 확인.

#### Phase 9-B: `CosmeticWorld` GPU 파티클/리본 트레일 & `SDL.Audio`·`SDL.Input.GameController` 실 디바이스 IO·UI 상호작용
- **목표:** 시뮬레이션 결정론 오염 `0%`로 GPU VFX, 실 오디오 스트리밍 출력, 실 게임패드/마우스 입력, 실사용 UI를 연결합니다.
- **현행 Haskell 대조:** `App/Audio.hs`의 `SDL.openAudioDevice` 콜백이 no-op(`\_ _ -> pure ()`)이며 `110Hz` 더미 사인 사용, `App/Loop.hs`가 키보드 전용 폴링, GPU 파티클/리본 트레일 부재.
- **대상 파일 (`≤ 600 LOC`):** `ubx-sim-world/src/Ubx/Sim/Schedule.hs`, `ubx-render/src/Ubx/Render/Passes/ParticlesFx.hs`, 공용 `shaders/{glsl/fx/particle_sim.comp, slang/passes/fx_translucent.slang}`, `ubx-runtime/src/Ubx/Runtime/{AudioDevice.hs, InputDevices.hs}`, `ubx-sim-kits/src/Ubx/Sim/Kits/{UiCore.hs, L10n.hs}`
- **구현 항목:**
  1. `.fx` 드리븐 `CosmeticWorld` 이미터 + `particle_sim.comp` & `vkCmdDrawIndirect` GPU 파티클/무기 리본 트레일(`Forward Translucent`, 12~15fps 플립북 통합).
  2. `AudioDevice` (`flag native-window`): 락프리 SPSC `Vector.Storable.Mutable` 스테레오 PCM 링 → 실 `SDL.openAudioDevice` 콜백, `VirtualAssetIo` `.bank`/`.ogg` 전체 디코드, 루프 BGM/앰비언트 크로스페이드, 보이스 스틸링, `SimEvent` 라우터, 무전 필터는 통신/UI 버스 한정.
  3. `InputDevices` (`flag native-window`): `SDL.Input.GameController` 핫플러그/아날로그 축 + `SDL.Input.Mouse` raw 상대 델타 + 커서 그랩 해제 훅 + 리바인딩 → `(Tick, PlayerId, InputFrame)`.
  4. `UiCore` 마우스 호버/클릭 디스패치, 한/영 줄바꿈, 폴백 안전 `L10nCatalog`(EN/KR).
- **검증 & 테스트 게이트:** FX/오디오 ON vs OFF 간 `SimWorld` `BLAKE3` 완전 일치, 헤드리스 CI 무디바이스 안전 폴백, 실실행 `ImpactSync ≤ 16.67~33ms`, `audit_audio.py` PASS, VVL `0/0`.

#### Phase 9-C: `.scenario` 실행기 · 버전 관대형 `Persistence` · 인게임 `ConsoleOverlay` · `PipelinedTwoFrameRing`
- **목표:** 컷신 연출, 영속 저장, 실시간 디버깅, 멀티스레드 파이프라이닝 런타임 셸을 마감합니다.
- **대상 파일 (`≤ 600 LOC`):** `ubx-sim-kits/src/Ubx/Sim/Kits/ScenarioCoop.hs`, `ubx-runtime/src/Ubx/Runtime/{Persistence.hs, ConsoleOverlay.hs, Runner.hs}`
- **구현 항목:**
  1. Blender `.scenario` 카메라 스플라인/컷·액터 트랙·큐·`ControlMode` 격리 실행기.
  2. 필드/열거형 변경에 관대한 범용 세이브/옵션 JSON 영속화(`Layer 2/3` IO 어댑터).
  3. `EngineCommand`/`EngineQuery` 버스에 직결되는 인게임 디버그 콘솔 오버레이.
  4. `Runner.hs` 내 결정론 락스텝과 병행하는 선택형 `PipelinedTwoFrameRing` 멀티스레드 모드(`Sim Thread ↔ StorableFrameRing ↔ Render Thread`).
- **검증 & 테스트 게이트:** 컷신→플레이 `ControlMode` 인계 테스트, 구/신 스키마 세이브 호환 테스트, 콘솔 커맨드 왕복, `2-Frame Ring` 120프레임 데드락 `0건` · VVL `0/0`.

#### Phase 10: 게임 제작 돌입 최종 검증 게이트 (Minimal Reference Sandbox & Cross-Project Freeze)
- **목표:** 전체 엔진·범용 `ubx-sim-kits` 프레임워크·제작 파이프라인을 **`dino-lancer-v` 최소 레퍼런스 샌드박스(플레이어 1기체 `tyranno_lancer` + 더미/보스 1타겟 `kaiju_bargas`)**로 종단 관통 검증하고 본편 제작 돌입을 선언합니다.
- **대상 파일:** `dino-lancer-v/packages/{dlv-domain, dlv-app, dlv-cli}`(1v1 샌드박스 최소 배선), `dino-lancer-v/tools/build_dlv_assets_blender.py`, `deploy.py`
- **구현 항목:**
  1. Blender 익스포트 `.scene` 1개 + 분리형 공유 클립 리깅 `tyranno_lancer` `.model` + `kaiju_bargas` 1타겟을 코드 하드코딩 0줄로 로드.
  2. `Dual-Res G-Buffer Deferred + Hi-Z Indirect + Bindless + TAAU+RCAS` + `Ubx.Sim.Kits.Anim` + 3D `HitQuery` + `MotorKinematic` + `CameraRig`(`CameraCutInputHold`) + `TacticalAi` + Decal/GPU 파티클/플립북 + `SDL.Audio` `.bank` SFX/루프 + `GameController`/마우스/선입력 + `1.0x` 한글 HUD/콘솔/세이브 전 기능 동시 연결.
  3. `game-next verify-e2e` 및 Rust `ubuntunux-engine` 크로스-엔진 에셋 무변환 호환 + `deploy.py` Linux `.zip`(`precompiled_spirv` + `UBPK`) 검증 *(Windows `.exe`는 `x86_64-w64-mingw32-ghc` 설치 시 활성화)*.
- **최종 Exit Gate (게임 제작 돌입 기준):** `ubuntunux_asset_manager` · `ubuntunux-engine-hs` · `dino-lancer-v` 전체 정적 게이트(`fourmolu`/`hlint`/`cabal test -Wall -Werror`/`metric_integrity`) & `./run_test.sh --profile full --static` 100% PASS, `PersonaPlaytestBot` · `PlaytestWatchdog` · `ImpactSyncReport` · `LocomotionFeelReport` · `audit_audio.py` PASS, 배포판 독립 실행 **VVL `0/0`**. → **이 게이트 통과 즉시 `dino-lancer-v` 제1화 본편 및 12화 시즌 제작에 돌입합니다.**
