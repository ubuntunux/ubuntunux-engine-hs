# ubuntunux-engine-hs 아키텍처 설계서 (v2.5)

본 문서는 Rust 레퍼런스 엔진(`ubuntunux-engine` `v2.5`)과 동일한 설계 철학·포맷 계약·검증 기준·**`StoneAge`/`RustEngine3D` 100% 그래픽스 패리티 및 차세대 확장 목표**를 갖는 **AI-Native Haskell 3D 게임 엔진**의 아키텍처 설계서입니다. 핵심 의사결정(**ADR-001 ~ ADR-014**), **4계층 10-패키지 Cabal 토폴로지**, **리소스 제작 3원화 & 웹 `Data Atlas`**, **Vulkan 1.3 `Hybrid G-Buffer Deferred + GPU-Driven Indirect + Bindless + Dual-Res TAAU+RCAS` 렌더링 파이프라인**, **런타임 플러그인/전략 핫스왑**, **3계층 스트리밍 캐시 · 4-Lane 로딩 · 무튀김(Zero-Pop) LOD**, **`StoneAge` 범용 AI/전술 프레임워크**, **AI 자가 플레이 · 감각/재미 텔레메트리 · 시간 여행 디버깅(`ADR-011`)**, **에셋 레이어 오버레이(`ADR-012`)**, **폐루프 프로시저럴 오디오(`ADR-013`)**, **`ubuntunux_asset_manager` 리더 전용 공용 계약 & 범용 프레임워크 분리(`ADR-014`)**를 정의합니다.

> **핵심 설계 대원칙: 이중 닫힌 루프 (Dual Closed-Loop)**
> AI 에이전트가 코드와 리소스를 추측으로 생성하지 않도록, **① 공용 리소스 제작·쿠킹·시각화 루프(`ubuntunux_asset_manager`의 `forge_cli` / `blender_addon_v2` / `Data Atlas`)**와 **② 결정론적 Haskell 시뮬레이션·렌더링 실행 루프(`ubx-cli` / `HotReloadBridge` / `AutoCookWatcher`)** 양쪽에서 **정량 지표(JSON) + 시각/청각 산출물 + Dry-run/롤백 안전장치**를 즉시 되돌려받도록 설계합니다.

---

## 0. 업스트림 & Rust 레퍼런스 기준선 · 이식 전 재분석 프로토콜

`RustEngine3D`, `StoneAge`, 그리고 Rust 레퍼런스 엔진(`ubuntunux-engine`)은 계속 진화하므로, 모든 기능 이식 작업은 착수 전 [`AGENTS.md`](../AGENTS.md)의 **Pre-Port Audit**를 수행하여 본 문서와 [`IMPLEMENTATION_PLAN.md`](IMPLEMENTATION_PLAN.md)를 최신 코드 기준으로 동기화합니다.

| 참조 저장소 | 감사 일자 | 기준선 커밋 SHA (로컬/원격) | 규모 / 역할 |
| :--- | :---: | :--- | :---: |
| `RustEngine3D` | `2026-12-28` | `33629d9` (`33629d9c06af09763d7e525ba375a3b62f669b32`) | `67,081 LOC` (`src/`, 읽기 전용 업스트림) |
| `StoneAge` | `2026-12-28` | `d2b7a9ab` (`d2b7a9abd659ca384889d5dbe1626f1ff50e2600`) | `175,566 LOC` (`src/`, 읽기 전용 업스트림) |
| `ubuntunux-engine` | `2026-12-29` | `cb9c137` (`GoldenHammer @ abb9e6e` Phase 7~10 + `FullGraphicsRuntime` + `gh_app` 풀스택 완료) | Rust 레퍼런스 엔진 |
| `ubuntunux_asset_manager` | `2026-12-29` | `3f27f99` (51종 셰이더 + `export_anim.py` + `core_schema/src/anim.rs` 마운트 완료) | 공용 서브모듈 (언어 중립 계약/쿠커/셰이더) |

**프로덕션 전환 재감사 메모 (`2026-12-28`, `v2.5`):**
- **기반 구축 완료 (`Phase 0~6` + `Post-Phase 6-B` 초기 통합):** `ubuntunux-engine-hs`와 `dino-lancer-v`는 **`104 .hs / 18,379 LOC`**(최대 `598 LOC`, `TemplateHaskell 0%`, `unsafePerformIO 0%`, `dlv-domain IO 0%`)로 결정론 `Columnar Persistent SimWorld`, `AssetDb`/`UBPK`/`ADR-012` 레이어 오버레이, `ADR-013` 오디오 파이프라인 연동, `StorableFrameRing`, `MeshCache`, 기본 `AssetDocs` 파서, 헤드리스 전용 6패스 포워드 `GraphExec` + 옵션 4패스 단독 스모크(`GraphExecOpt`), 단독 2포즈 `SkinnedPipeline`, 2-프로세스 UDP 롤백, OpenSSL 3.0.15 `TLS 1.3` 루프백 스트리밍까지 통합 러너 **`34/34` PASS · VVL `0/0`**을 달성했습니다.
- **`v2.5` 공식 개정 사유:** 초기 `Clustered Forward+` 단독안과 기존 포워드 스모크(`GraphExec`)는 화면 공간 GI(`GTAO`/`SSR`/`SSGI`), `Deferred Decal`, 다수 동적 광원, 이중 해상도 업스케일링(`TAAU + RCAS`) 및 `StoneAge`/`RustEngine3D` 10대 그래픽스 도메인 100% 패리티를 충족하지 못합니다. 따라서 본 설계서를 **`Hybrid G-Buffer Deferred (4-MRT + Reversed-Z + Camera-Relative) + Hi-Z GPU-Driven Indirect Draw + Bindless Set 0 + MaterialData SSBO + Dual-Res TAAU+RCAS + Forward Translucent`**으로 공식 개정합니다.
- **범용 프레임워크 완성 & 도메인 오염 제거 (`ADR-014`):** `Phase 7-A ~ Phase 10` (13개 서브-Phase)에서는 라이프심 및 특정 게임 심볼(`StoneAge`의 `wardrobe`, 기존 `Ubx.Sim.Kits.AgentAi`의 `smCityDamagePct`/`GoalCombine`, `Ubx.Sim.Kits.ScenarioCoop`의 `cibCombineReady`)을 엔진에서 완전히 배제·정리하고, Layer 1 고정 틱 결정론 `Ubx.Sim.Kits.Anim`, 분리형 공유 `.gltf` 애니메이션 익스포터, SAH `CollisionBvh`, `KinematicCharacterMotor`, 3D `HitQuery`, 실 디바이스 `SDL.Audio`/`SDL.Input.GameController`, `Ubx.Runtime.SceneLoader`를 완성하여 즉시 본편 게임 제작에 돌입할 수 있는 상태를 확정합니다.

**리소스 레이어 서브시스템 재감사 메모 (`2026-12-27`):**
- `StoneAge`/`RustEngine3D`의 파일 복사(`engine_resources`), `mtime` 감시, 런타임 쿠킹, 비결정 순회 부작용을 제거하기 위해 **`asset_layer.json` 기반 무복사 오버레이 마운트 & 레이어 고정 Blender 익스포트(`ADR-012`)**를 유지하며, 공용 도구 일체를 **`ubuntunux_asset_manager` 서브모듈**로 공유합니다.

**`2026-12-20` → `2026-12-28` 주요 업스트림 반영 항목:**
- 복합 회전 콜리전·레이어 마스크(`_camera_collision`), 이중선형 LOD0 `HeightField`(`hole_mask`), 본-캡슐 히트박스 리와인드, 속도 게이트 CCD, 적응형 더블버퍼 래그돌 → 순수 Haskell 결정론 솔버(`ubx-sim-kits`, `Phase 8-C`)로 이식·고도화.
- 마스터 포즈 스켈레탈 동기화, 동적 본 소켓, 후방 반구 본 에임 감쇠, rest-delta 사전 계산 비율 보존 리타게팅, 분리형 얼굴 아틀라스 → Layer 1 `Ubx.Sim.Kits.Anim`(`Phase 8-B`) 및 `gbuffer_character_face.slang`(`Phase 7-B`).
- 실입력 자동화 플레이테스트 & 워치독, 온디맨드 오프스크린 스탬프(`DynamicSurfaceStampFeature`), Unlit Emissive, 16-Bit 픽셀아트 후처리 모드, 빗방울 바다 파문, 공간 오디오 업데이터, 둥근 부모 UI 마스크, 한글 TTF 4× 슈퍼샘플 + S-커브 LUT, 스프링 암 카메라 충돌, NPC 자기관찰 피드백·자발적 거절·스토리렛 안무 조율.

---

## 1. 전체 3-Project 통합 아키텍처 (3-Domain Authoring + Dual Closed-Loop)

```mermaid
flowchart TD
    subgraph Shared["ResourceManagerProject: ubuntunux_asset_manager (Submodule)"]
        SPEC["spec/ (ASSET_FORMAT_SPEC.md, 27 JSON Schemas, golden_fixtures)"]
        SHD["shaders/ (Slang Surface + Compute/LUT/PostFX GLSL)"]
        FORGE["forge_cli (cook-shd, cook-tex, cook-audio, MCP 8 Tools)"]
        TOOLS["blender_addon_v2 (ADR-012) + tools/audio (ADR-013) + visualize_data.py + studio_web"]
    end

    subgraph Engine["EngineProject: ubuntunux-engine-hs (10-Package Cabal Workspace)"]
        L0["Layer 0 (IO 0%, C FFI 0%): ubx-core-ids, ubx-core-math, ubx-core-schema"]
        L1["Layer 1 (IO/GPU 0%, C FFI 0%): ubx-sim-world, ubx-sim-kits"]
        PKT["RenderFramePacket (StorableFrameRing 2-Frame, CPU Camera-Relative)"]
        L2R["Layer 2: ubx-render (VK 1.3 Dual-Res G-Buffer Deferred, Hi-Z Indirect, Bindless, TAAU+RCAS, AOV)"]
        L2T["Layer 2: ubx-runtime (Layered VFS/UBPK/TLS 1.3/4-Lane, SceneLoader, AudioDevice, InputDevices, Studio WS)"]
        L3E["Layer 3-A: ubx-pipeline (Layered AssetDb/DAG/ForgeBridge), ubx-cli, game-next"]
    end

    subgraph Game["GameProject: dino-lancer-v (Host Living Testbed)"]
        GDOM["dlv-domain (IO/GPU 0%): MechaTag, DinoMorph, Combine, City/Rating, Ep.1/12 Flow, CRT UI"]
        GCLI["dlv-cli: Schema Dump, Sim, Balance, Playtest, Look-Dev, Filmstrip, Phase5/7"]
        GAPP["dlv-app: Windowed / Headless Sandbox & Ep.1 Vertical Slice"]
    end

    SPEC --> L0
    SHD --> FORGE
    FORGE --> L2R
    FORGE --> L3E
    TOOLS --> Game
    L0 --> L1
    L1 --> PKT --> L2R
    L1 --> L2T
    L2R --> L2T
    L2T --> L3E
    L1 --> GDOM
    GDOM --> GCLI
    GDOM --> GAPP
    L2T --> GCLI
    L2T --> GAPP
    L3E --> GCLI
```

---

## 2. 6대 핵심 불변식의 Haskell 승격 & 실시간 3대 런타임 규약

Rust에서 `clippy.toml`과 코딩 규율로 유지하던 핵심 제약이 Haskell에서는 **타입 시스템**으로 강제됩니다. 대신 Haskell 고유의 GC 스터터와 Lazy Space Leak 위험은 3대 런타임 규약으로 원천 차단합니다.

| 불변식 | Rust 원본 (`ubuntunux-engine` `v2.5`) | Haskell 승격 설계 및 방어 기제 |
| :--- | :--- | :--- |
| **1. 무전역 & 핸들 안전성** | `unsafe_code = "forbid"`, `Handle<T>`, 128-bit `AssetGuid` | `unsafePerformIO` 전역 `IORef`/`MVar` 금지. `type role Handle nominal` 팬텀 `newtype Handle a = Handle Word64` (`idx :: Word32`, `gen :: Word32`) + `AssetGuid Word64 Word64`. `Ptr`/`Foreign` FFI는 Layer 2 내부 경계 모듈에만 한정 |
| **2. World-as-Value & Sim/IO 분리** | `clippy.toml` 시계 금지, `hecs` `Clone` | **타입에 `IO`가 없음 = GPU·파일·시계·네트워크 의존성 물리적 `0%`**. 영속 불변 `IntMap`/`Map` 구조 공유 덕분에 **`clone`/`snapshot`/`restore`/`dryRun`이 `O(1)`**. 전 모듈 `StrictData` + `UNPACK` + `NFData`(`deepseq`) 강제 |
| **3. CPU-First 공간 권위** | `.hfield`(Hole Mask) + SAH `CollisionBvh` | `Data.Vector.Unboxed` 기반 불변 `HeightField`(`Vector Float` + `Vector Word8` `holeMask`) 및 평탄화 SAH `Vector BvhNode`로 헤드리스 전투·네비게이션·카메라 충돌 100% 일치 |
| **4. 단일 진실 스키마 & 버스** | `serde` + `schemars::JsonSchema` | `TemplateHaskell 0%`. `GHC.Generics` 기반 `HasJsonSchema`로 **단일 ADT에서 `ToJSON`/`FromJSON`(unknown 키 무시)과 Draft 2020-12 JSON Schema 27종+를 동시 생성** |
| **5. 선언형 Dual-Res RenderGraph & SPIR-V** | `ash` VK 1.3 + `Hybrid G-Buffer Deferred` + `Hi-Z Indirect` + `Bindless` + `spirq` | Hackage **`vulkan`** (`DynamicRendering`, `Synchronization2`, `TimelineSemaphore`, `Hi-Z` Indirect Draw, 전역 `Set 0` Bindless, `MaterialData` SSBO, Dual-Res `InternalRenderExtent ↔ DisplayOutputExtent`, 닫힌 `RenderResourceId` ADT 기반 리소스 계약) + `forge_cli cook-shd` 출력 **`.spv` + `.reflect.json` 직접 소비** (`push_constant ≤ 128B`, `mat3` 16B 정렬) |
| **6. `≤ 600 LOC` & 단방향 DAG** | 엔진 크레이트 + 게임 크레이트 | 단일 `.hs` 파일 `≤ 600 LOC`. `ubuntunux-engine-hs`(Git Submodule) → 호스트 게임 단방향 `cabal.project` 멀티 패키지 빌드. 신규 모듈은 **2-Stage Type-First Spec-First**(`AGENTS.md` §1.5)로 타입/배선 스텁 선행 승인 후 구현 |

### Haskell 실시간 게임 엔진 3대 런타임 규약
1. **Non-Moving Concurrent GC 고정:** 실행 바이너리(`ubx-cli`, `game-next`, `dlv-app`)에 `-threaded -rtsopts "-with-rtsopts=-N --nonmoving-gc -A32m"`을 기본 적용해 Major GC 프레임 스터터를 억제합니다.
2. **제로-할당 2-Frame 렌더 링:** 정점·65-본 팔레트(`65 × Mat4`)·인스턴스 행렬은 `Data.Vector.Storable.Mutable` 기반 `StorableFrameRing` 2-Frame 고정 버퍼에 덮어써 프레임당 힙 할당을 최소화합니다.
3. **결정론적 병렬화 (`parallelGatherApply`):** `Control.Parallel.Strategies.parListChunk` (`rdeepseq`)로 읽기 전용 병렬 평가 → `(EntityId, Delta)`를 `Data.List.sortOn fst`로 정규 정렬 → 단일 스레드 `foldl'`로 반영해 **데이터 레이스 `0%`**와 **병렬/순차 `BLAKE3` 해시 `100%` 일치**를 보장합니다.

---

## 3. 크로스 컴파일 친화 빌드 & GHC 버전 정책

### 3.1 표준 `Cabal` 채택 (`Stack` 미사용)
- **구성:** `cabal-install 3.16.1.0` + `cabal.project` + **`cabal.project.freeze`** (Rust `Cargo.lock` 대응, 의존성 버전·플래그 잠금) + `cabal-version: 3.4` `common` 스탠자.
- **이유:** 공식 크로스 컴파일(`--with-ghc=<target>-ghc`, `--project-file=cabal.<target>.project`) 1급 지원, 서브모듈 단독/통합 빌드 무수정 호환, 향후 `haskell.nix` CI 레이어 추가 용이.

### 3.2 GHC 버전 우선 시도 및 단계적 폴백 전략
| 우선순위 | 버전 | 역할 및 전환 기준 |
| :---: | :--- | :--- |
| **1순위 (확정)** | **`GHC 9.14.2`** (`base-4.22`, latest) | **Phase 0~6 + 초기 통합 전 구간 검증 완료 (`allow-newer: 0`).** `vulkan-3.27`, `aeson-2.3.3.0`, `sdl2-2.5.6.1`, `JuicyPixels-3.3.10`, `crypton-2.3.6`, `tls-2.7.x`, `fsnotify-0.4.1`, `network`, `freetype2`, `libvorbis` 무수정 빌드 및 `cabal.project.freeze` 잠금 (`fourmolu 0.21.1.0`, `HLint v3.10`). *(참고: `hlint 3.10`의 `ghc-lib-parser 9.12` 호환을 위해 Layer 2 `Vk/{Context,Pipeline}.hs`는 `-Wno-pattern-namespace-specifier`와 `pattern` 임포트 사용)* |
| **2순위 (폴백)** | **`GHC 9.12.5`** (`base-4.21`, `GHC2024`) | `9.14.2`에서 생태계 호환성 이슈 발생 시 즉시 전환 |
| **3순위 (폴백)** | **`GHC 9.10.3`** (`base-4.20`, `recommended`) | `9.12.5`에서도 제3자 바인딩/HLS 제약 발생 시 최후 안정 고정선 |

### 3.3 크로스 컴파일 3대 빌드 설계 원칙
1. **`TemplateHaskell` (TH) 0% 전면 금지:** `lens` TH·`Data.Aeson.TH`를 배제하고 `GHC2024` + `DeriveGeneric` + `OverloadedRecordDot`만 사용합니다.
2. **암호학·압축·네트워크 C 라이브러리 의존성 최소화:** 순수 Haskell `BLAKE3`, `LZ4` 블록 코덱, 결정론적 SAH BVH + PBD/Impulse 물리, `crypton` Ed25519, `tls`/`Network.TLS` TLS 1.3을 사용합니다(OpenSSL은 TLS 1.3 루프백 테스트용 선택 연동). Hackage `vulkan`은 런타임 동적 로딩(`dlopen`/`LoadLibrary("vulkan-1.dll")`) 방식입니다.
3. **Layer 2 네이티브 C 경계 Cabal `flag` 격리:** `sdl2` (`flag native-window`: 스왑체인·`SDL.Audio` 스테레오 콜백·`SDL.Input.GameController`/마우스 델타), `freetype2` (`flag freetype-font`), `libvorbis` (`flag system-vorbis`)만 `ubx-render`/`ubx-runtime` 플래그 뒤로 격리합니다. 따라서 Layer 0/1과 헤드리스 CLI(`ubx-cli`, `dlv-cli`)는 **외부 C 의존성 0개**로 유지됩니다.

---

## 4. 확정 아키텍처 의사결정 기록 (`ADR-001 ~ ADR-014`)

| ID | 주제 | 결정 사항 (`v2.5` — Rust `ubuntunux-engine` 1:1 대칭) | 근거 및 영향 |
| :--- | :--- | :--- | :--- |
| **ADR-001** | 레포지토리 분리 & 읽기 전용 참조 | 독립 저장소 `ubuntunux-engine-hs`에서 개발. `/mnt/Workspace/StoneAge/resources`, `/mnt/Workspace/GoldenHammer`, `/mnt/Workspace/GoldenHammer/ubuntunux-engine`은 **읽기 전용** 참조 | 참조 프로젝트 안정성 보존 및 실전 3D/오디오/셰이더 픽스처 무복사 검증 |
| **ADR-002** | SPIR-V 셰이더 프론트엔드 (`v2.5` 개정) | **SPIR-V 단일 백엔드 + Slang-First(G-Buffer/반투명 서피스 및 신규, `slangc`) · Compute/라이팅/LUT/PostFX GLSL(`glslangValidator`) 병행** → `forge_cli cook-shd` 출력 **`.spv` + `.reflect.json`만 소비** | `Hybrid G-Buffer Deferred + Bindless` 서피스 규약을 Slang으로 통일하고, 검증된 Compute/GI/대기/바다/후처리 GLSL 수식을 재작성 없이 즉시 흡수 |
| **ADR-003** | 3D 공간 오디오 스택 & 하이브리드 `.bank` | **순수 Haskell `Data.Vector.Unboxed` 3D 패닝/감쇠 믹서 + 락프리 SPSC `Vector.Storable.Mutable` PCM 링 + `SDL.Audio` 스테레오 출력(`flag native-window`) + `libvorbis` 메모리 디코더(`flag system-vorbis`)** + Foley/`.scd` NRT `.bank` | 외부 `SDL2_mixer` DLL 배제, 헤드리스 CI 무디바이스 안전 폴백, Layer 0/1 C 의존성 `0%` 유지 |
| **ADR-004** | `SimWorld` 스토리지 기반 | 영속 불변 **`Columnar Persistent Hybrid SimWorld`** (`IntMap` 코어 컬럼 + `TypeRep` 기반 `DynamicColumn` + `-0.0 → +0.0` 정규화 `BLAKE3`) | `O(1)` 구조 공유 `clone`/`snapshot`/`restore`/`dryRun`, 바이트 단위 동일 `BLAKE3` 상태 해시 |
| **ADR-005** | 협업 및 브리핑 프로세스 | **AI 주도 구현·자동 검증 + 마일스톤 아키텍처 브리핑 & 리뷰** (에이전트 직접 `git commit`/`push` 금지) | 보일러플레이트 가속과 동시에 사용자의 아키텍처 장악력 유지 |
| **ADR-006** | 리소스 제작 3원화 & 10-패키지 토폴로지 | ① Blender 5.3(`blender_addon_v2`), ② 스키마 JSON + 웹 `Data Atlas`, ③ 선언형 `UiCore` + Python 텍스처 스크립트 및 4계층 10-패키지 통합 | 3D/공간/타임라인은 Blender 시각 뷰포트, 비공간 데이터는 텍스트+웹 시각화, UI는 선언형 코드/데이터로 이터레이션 극대화 |
| **ADR-007** | 네이티브 보안 스트리밍 & 멀티플레이 경계 | Vulkan 1.3 + `VirtualAssetIo`(`TLS 1.3` + `crypton` Ed25519 + `BLAKE3` 청크 + Data-Only 안전 디코더) + UDP `(Tick, PlayerId, InputFrame)` 롤백 경계 | 브라우저 제약 없이 무제약 용량·강한 보안·런타임 스트리밍·소규모 멀티플레이(3인 Co-op) 달성 |
| **ADR-008** | `Hybrid SimWorld` · 3단 멀티스레딩 · `Hybrid G-Buffer Deferred` (`v2.5` 개정) | **Hybrid `SimWorld`**, **3단 결정론 멀티스레딩(`StorableFrameRing` + `parallelGatherApply` + Dedicated Transfer `VkQueue`)**, **`Hi-Z GPU-Driven Indirect Draw + Bindless Set 0 + MaterialData SSBO + 4-MRT G-Buffer Deferred (Reversed-Z, Camera-Relative) + Slang 서피스 아키타입 7종 + Deferred Decal + Compute GTAO/SSR/SSGI + 동적 큐브맵 IBL + Compute Bruneton Sky + Froxel Fog + Compute FFT Ocean/통합 Water·Waterfall + Dual-Res TAAU+RCAS(`RenderUpscaler`) + Bokeh DoF/Motion Blur/CoD Tent Bloom/God-Rays/AgX·ACES+32³ LUT/Outline/16-Bit Retro + Forward Translucent`**, 3계층 범용 NPC AI, 5장르 공통 규약 | `StoneAge`/`RustEngine3D` 100% 그래픽스 패리티 이상과 `RPG/FPS/RTS/2D/Flight` 다장르를 단일 현대적 파이프라인으로 수용 |
| **ADR-009** | 확장성 & 런타임 동적 재구성 | 고정 8페이즈 `SimPlugin`/`SimSchedule`, `BehaviorRegistry` 전략 핫스왑, 선언형 `RenderFeature` 노드, 세대 캐시형 `TuningParam a` | 동적 `.so`/`.dll` 로딩 없이 런타임 시스템 ON/OFF, 전략 교체, 패스 재컴파일, 파라미터·`.spv` 핫리로드 달성 |
| **ADR-010** | 스트리밍 캐시 · 4-Lane 로딩 · 무튀김 LOD | `L3 Disk CAS` ↔ `L2 Epoch 취소·예측 큐` ↔ `L1 VRAM 블록 서브 할당 풀 + Mip-Tail-First DDS`, 4-Lane 로딩(바닥 안전 락), `SSE ±10%` + `STBN` 디더 + `CDLOD` 모핑 + `LOD0..3`/`HLOD`/Octahedral Impostor | 오픈월드 스트리밍 프레임 드랍 `0ms`, OOM/지형 낙하/LOD 팝핑 원천 차단 |
| **ADR-011** | AI 자가 검증 · 감각/재미 · 시간 여행 디버깅 | Black-Box `FlightRecorder` + `replay-debug` 1틱 Diff, `3×4`/`2×2` `TemporalFilmstrip` + 2D `EntityId` BBox, `ImpactSync`/`LocomotionFeel`, 4종 `PersonaPlaytestBot` & `FunProxyReport`, **`metric_integrity` 리터럴 감사** | 정적 테스트와 단일 스크린샷의 한계를 넘어 타이밍·손맛·페이싱·측정 정직성까지 자동 검증 |
| **ADR-012** | 무복사 에셋 레이어 오버레이 | `asset_layer.json` 기반 `[game, engine]` DFS 오버레이, `allowed_overrides` 엄격 검증, 배포 평탄화, `blender_addon_v2/asset_layer.py` 소유 레이어 익스포트 격리 | 파일 복사·git 중복 추적·`mtime` 왜곡 없이 엔진/게임 독립 관리 및 합성 |
| **ADR-013** | 폐루프 프로시저럴 오디오 | `supercollider-mcp`(Stage 0 오디션) → `.scd` NRT → Python Critic → `.scd` 전용 수정 → 레벨 보존 `polish_audio` → `forge_cli cook-audio` → `audit_audio.py` | 음향 결함을 후처리로 감추지 않고 `.scd` 단일 진실 원천에서 근본 수정 |
| **ADR-014** | 공용 에셋 매니저 분리 · 범용 프레임워크 경계 · 프로덕션 파이프라인 | **`ubuntunux_asset_manager` 단일 원천(Haskell 리더 전용 계약)** + **3계층 엄격 분리(`ubx-sim-kits` 라이프심/특정 게임 심볼 0%)** + **Layer 1 고정 틱 결정론 스켈레탈 애니(`Ubx.Sim.Kits.Anim`)** + **분리형 공유/리타게팅 `.gltf` 애니 클립(+단일 파일 겸용) & Blender 계층 추출** + **`Ubx.Runtime.SceneLoader`** | Rust↔Haskell 에셋 100% 상호 포팅성 보장 및 코드 하드코딩 없이 본편 게임 제작에 즉시 돌입 가능한 재사용 프레임워크 확립 |

---

## 5. 4계층 10-패키지 Cabal Workspace 토폴로지 & 이식 매핑

### 5.1 전체 워크스페이스 구조 (기반 구현 완료 + `v2.5` Phase 7~10 목표 모듈)

```text
ubuntunux-engine-hs/
├── cabal.project / cabal.project.freeze
├── asset_layer.json              # ADR-012: kind="engine", assets & shaders 마운트
├── AGENTS.md / fourmolu.yaml / .hlint.yaml
├── ubuntunux_asset_manager/      # Git Submodule (공용 리소스 파이프라인, 읽기 전용 공유)
├── assets/ & assets_src/         # 엔진 기본 에셋 9~10종 & 저작 소스
├── tools/
│   ├── build_engine_assets_blender.py
│   └── verify_engine.py          # run_test.sh 통합 검증 진입점
├── docs/
│   ├── ARCHITECTURE.md           # 본 문서 (v2.5)
│   └── IMPLEMENTATION_PLAN.md    # 상세 구현 계획서 (v2.5)
└── packages/
    ├── [Layer 0: Foundation — IO 0%, C FFI 0%, TH 0%]
    │   ├── ubx-core-ids/         # Handle a, HandleArena, AssetGuid, Pure BLAKE3
    │   ├── ubx-core-math/        # LH Y-Up, YZX Euler, Reversed-Z, Camera-Relative f64->f32, SeededRng
    │   └── ubx-core-schema/      # 27종 표준 DTO, Generic JsonSchema, AssetLayerManifest, AssetDocs, Gltf(스킨/애니 확장 예정: 8-A), VirtualAssetIo
    ├── [Layer 1: Pure Sim & Generic Gameplay Kits — IO 0%, GPU 0%, C FFI 0%]
    │   ├── ubx-sim-world/        # Columnar Persistent Hybrid SimWorld, 8-Phase Schedule, CosmeticWorld(파티클 확장: 9-B), parallelGatherApply, FlightRecorder
    │   └── ubx-sim-kits/         # 현재 8모듈 → v2.5 범용 프레임워크 완성:
    │       ├── Anim/             #   [8-B 신설] Skeleton, Clip, Blend(1D/2D), LayerMask, RootMotion, Ik, Notify
    │       ├── Spatial.hs        #   HeightField(Hole Mask), WorldCellStreamer, [8-C] SpatialBvh(평탄화 SAH AABB 트리)
    │       ├── Physics.hs        #   sweptSphereHitsAabb, 60틱 RewindBuffer, [8-C] Joint-Limited PBD Ragdoll & HitQuery
    │       ├── Motor.hs          #   CameraCutInputHold, [8-C] MotorKinematic(경사/계단/벽/액터 밀어내기)
    │       ├── Navigation.hs     #   NavGrid, A*, [9-A] NavAgent(코너 스무딩/회피/FlowField+Boids)
    │       ├── Action/           #   [9-A 신설] InputBuffer, ActionTimeline, StatModifierStack, CameraRig, TacticalAi, SpawnDirector
    │       ├── AgentAi.hs        #   [9-A 범용화] 게임 심볼(smCityDamagePct/GoalCombine) 제거, 6대 서브시스템 완결
    │       ├── ScenarioCoop.hs   #   [9-A/9-C] cibCombineReady 제거, .scenario 스플라인/ControlMode 실행기
    │       ├── ReplayDebug.hs    #   1틱 Diff 시간 여행 디버거
    │       ├── PlaytestEval.hs   #   4종 PersonaBot, ImpactSync, LocomotionFeel, FunProxyReport
    │       └── UiCore.hs         #   2-Pass, 둥근 ClipMask, 9-Slice, 포커스, [9-B] 줄바꿈/L10nCatalog
    ├── [Layer 2: Render & Runtime Shell — Vulkan 1.3 / Async IO / C FFI flag 격리]
    │   ├── ubx-render/           # Vulkan 1.3 DynamicRendering/Sync2, [7-A] RgExecutor/Allocator/Dedicated Transfer/Live AOV,
    │   │                         # [7-B] Arena/Bindless/Indirect/GBuffer 4-MRT/DynamicSurface, [7-C] ShadowCsm/Decal/SsGi/LightProbe/DeferredLight,
    │   │                         # [7-D] Atmosphere/FroxelFog/OceanWater/StylizedFx, [7-E] Upscaler(TAAU+RCAS)/MotionBlur/BokehDoF/BloomGodRays/TonemapGrade,
    │   │                         # [7-F] UiOverlay/DebugWire, [9-B] ParticlesFx, [10-B] FullGfx{Types,Setup,Defaults,Record,Present,Runtime}(present_srgb),
    │   │                         # SkinnedPipeline(65-Bone), Font(FreeType2 4×), Filmstrip, Turnaround
    │   └── ubx-runtime/          # Layered VFS/UBPK/L3 CAS/TLS 1.3(OpenSSL)/4-Lane, Watcher, LiveLink, StudioServer(WS),
    │                             # [7-F] SceneLoader, [9-B] AudioDevice(SPSC+SDL.Audio)/InputDevices(GameController+Mouse),
    │                             # [9-C] Persistence/ConsoleOverlay/Runner(PipelinedTwoFrameRing), [10-C] RunnerTypes(onPreRender/TextInput/확장 RuntimeKey), NetRollback, Watchdog
    └── [Layer 3: Pipeline, CLI & Reference Slice]
        ├── ubx-pipeline/         # Layered AssetDb(BLAKE3+Ed25519+DAG+UBPK), ForgeBridge(cook-shd --source 37쌍), Cook3d(LOD0..3/HLOD)
        ├── ubx-cli/              # engine_cli 1:1 서브커맨드 + phase7a..9c-verify + graph-exec-test + verify-golden-cross
        └── game-next/            # 범용성 교차 검증 슬라이스 (verify-e2e)
```

### 5.2 현행 코드베이스(`RustEngine3D` + `StoneAge`) → `ubuntunux-engine-hs` 이식 판정 매트릭스

| 도메인 | 원본 위치 | 판정 | Haskell 목적지 및 핵심 변화 |
| :--- | :--- | :---: | :--- |
| **수학 / 충돌 / 높이맵** | `utilities/{math,collision,height_map}.rs` | **이식** | `ubx-core-math`, `ubx-sim-kits::Spatial`/`SpatialBvh`(`8-C` 평탄화 SAH 트리, `Hole Mask`) |
| **물리 / 래그돌 / 본 히트박스** | `physics/{world,ragdoll,collision_shape}.rs` (`rapier3d`) | **순수 재구현** | `ubx-sim-kits::{Physics,HitQuery}` (`IO 0%`/`C FFI 0%`, 관절 제한 PBD, 3D 캡슐 스윕) |
| **네비게이션 / AI / 스토리렛** | `navigation/*`, `utility_brain/*`, `neural/*`, `storylet_director/*` | **분리 이식** | `ubx-sim-kits::{Navigation,AgentAi,Action}` (라이프심·`wardrobe`·게임 심볼 전면 제거) |
| **캐릭터 모터 / 카메라 / 입력** | `controller.rs`, `game_input.rs`, `game_option.rs` | **이식** | `ubx-sim-kits::{Motor,CameraRig}`, `ubx-runtime::InputDevices`(`SDL.Input.GameController`/마우스 델타) |
| **스켈레탈 애니 / 마스터 포즈 / 소켓** | `animation.rs`, `socket.rs` | **이식** | **`ubx-sim-kits::Anim`** (Layer 1 60Hz 결정론 권위, 분리형 공유 클립 + rest-delta 리타게팅) |
| **렌더링 파이프라인 전체** | `StoneAge/src/render_pass/*`, `RustEngine3D/src/render_*` | **승격 이식** | `ubx-render` (`Hybrid G-Buffer Deferred + Hi-Z Indirect + Bindless + Dual-Res TAAU+RCAS`, §9.6 참조) |
| **폰트 / 텍스처 / 오디오 파이프라인** | `dynamic_font_atlas.rs`, `texture_cooker.rs`, `.scd` | **공유/이식** | `ubx-render::Font`(`FreeType2` 메모리), 쿠킹·오디오·블렌더는 `ubuntunux_asset_manager` 직접 공유 |
| **UI 레이아웃 & 위젯** | `scene/ui/*`, `widgets/*` | **이식** | `ubx-sim-kits::UiCore` (2-Pass, 둥근 부모 마스크, 9-Slice, `L10nCatalog`) |
| **Vulkan / 오디오 / 영속 / 콘솔** | `vulkan_context/*`, `audio_manager.rs`, save/console | **재설계** | `ubx-render::Vk.*`, `ubx-runtime::{AudioDevice,SceneLoader,Persistence,ConsoleOverlay}` |
| **전역 로케이터 / 거대 매니저** | `*_service_locator.rs`, `engine_core.rs`, `scene_manager.rs` | **폐기** | `SimWorld` + `RenderFramePacket` + `Handle a` 구조로 완전 대체 |

### 5.3 핵심 기술 난점 5가지와 Haskell 전용 해법 / Hackage 매핑

1. **`Columnar Persistent Hybrid SimWorld` (`hecs` 대체):** `IntMap` 엄격 코어 컬럼 + `Map Text DynamicColumn` (`TypeRep` 기반 `IntMap Any`, `getComponent :: Typeable c => EntityId -> SimWorld -> Maybe c` `O(log N)` 무직렬화 조회)으로 `O(1)` 구조 공유 `clone`/`snapshot`/`restore`/`dryRun` 구현.
2. **순수 Haskell 결정론 3D 물리/애니 (`rapier3d` 대체):** `IO 0%`/`C FFI 0%`로 `HeightField`+SAH BVH+`MotorKinematic`+`HitQuery`+관절 제한 12-iter PBD 래그돌+60Hz `Ubx.Sim.Kits.Anim` 구현.
3. **`ubuntunux_asset_manager` 리더 전용 계약 (`ADR-014`):** `forge_cli`·`blender_addon_v2`·`tools/audio`를 중복 재구현하지 않고 `asset_layer.json`, `.spv`+`.reflect.json`, `148B` DX10 `.dds`/`.tail.dds`, `.hfield`, `.gltf+.bin`(탄젠트/스킨/애니), `.model`/`.fx`/`.scene`/`.scenario`/`.matinst`/`.bank`, `UBPK` v1 리더/검증기만 구현.
4. **한글 동적 폰트 아틀라스 & SPSC 3D 오디오:** `FreeType2` `FT_New_Memory_Face`(`VirtualAssetIo` 바이트 전용, 4× 슈퍼샘플 + S-커브 LUT, `flag freetype-font`); `Data.Vector.Unboxed` 3D 패닝/감쇠 믹서 + 락프리 SPSC `Vector.Storable.Mutable` PCM 링 + `SDL.Audio` 스테레오 콜백(`flag native-window`) + `libvorbis` 메모리 디코더(`flag system-vorbis`).
5. **핵심 Hackage ↔ Rust 의존성 매핑:**

| 영역 | Rust (`ubuntunux-engine`) | Haskell (`ubuntunux-engine-hs`) |
| :--- | :--- | :--- |
| 해시 / 서명 / TLS 1.3 | `blake3`, `ed25519-dalek`, `rustls` | 순수 Haskell `BLAKE3` + `crypton`(`Ed25519`) + `Network.TLS`/OpenSSL 3.0.15(TLS 1.3) |
| 압축 (`L3 CAS` / `UBPK`) | `lz4_flex`, `zstd` | 순수 Haskell `LZ4` 블록 코덱 + `zstd` |
| 직렬화 / JSON Schema | `serde`, `schemars` | `aeson`, `aeson-pretty`, `GHC.Generics` `HasJsonSchema` (`TH 0%`) |
| 병렬성 / 동시성 링 | `rayon`, `crossbeam`, `notify` | `parallel`(`Strategies`), `stm`(`TVar`), `Vector.Storable.Mutable` (`StorableFrameRing`), `fsnotify` |
| Vulkan 1.3 / VRAM / 창·입력 | `ash`, `gpu-allocator`, `winit`, `gilrs` | `vulkan` (동적 로딩), 순수 Haskell 블록 서브할당 `Vk.Allocator`, `sdl2` (`flag native-window`) |
| 오디오 / 폰트 | `cpal`/`kira`, `vorbis_rs`, `swash` | `SDL.Audio`+SPSC 링(`flag`), `libvorbis`(`flag`), `FreeType2`(`flag`) |
| glTF / PNG / CLI / WS | `gltf`, `image`, `clap`, HTTP/WS | `aeson`+`bytestring` glTF 2.0 파서, `JuicyPixels`, `optparse-applicative`, `network`+`crypton` SHA-1 |

---

## 6. 핵심 데이터·좌표계·프레임 추출 경계 규격 (`ASSET_FORMAT_SPEC.md`)

- **핸들 & GUID (`ubx-core-ids`):** `type role Handle nominal`, `newtype Handle a = Handle Word64`, 128-bit BLAKE3 `AssetGuid` (32자리 소문자 hex JSON 직렬화).
- **좌표계 (`ubx-core-math`):** Left-Handed Y-Up (`+X` Right, `+Y` Up, `+Z` Forward), Front-Face `CLOCKWISE`, Intrinsic **Y-Z-X** Euler, Vulkan Y-Flipped + **Reversed-Z** (`near = 1.0`, `far = 0.0`), glTF RH→LH (`F * M`, 본 TRS `F * M * F`).
- **`Camera-Relative` 정밀도 규약:** CPU(`extractRenderPacket`)에서 `Double`(`f64`)로 `(entity_pos - camera_pos)`를 먼저 감산한 뒤 `Float`(`f32`)로 변환 (`f32` 선변환 후 셰이더 감산 금지).
- **스키마 진화:** 동일 `schema_version` 내 **Additive-Only** (`aeson` 기본 unknown 키 무시, 알 수 없는 필드 거부 금지).

---

## 7. 리소스 제작 3원화 & 웹 브라우저 데이터 시각화 (`Data Atlas`)

| 도메인 | 포함 대상 | 저작 도구 (`ubuntunux_asset_manager`) | 시각화 · 검수 | AI 품질·안전장치 |
| :--- | :--- | :--- | :--- | :--- |
| **Domain 1: 3D · 공간 · 타임라인** | `mesh`, 분리형 공유 `animation_clips`, `model`(콜리전·소켓·재질 슬롯), `effect(fx)`, `game_scene`, `scenario` | **Blender 5.3.1** (`blender_addon_v2` + `blender-mcp`) | Blender 뷰포트 + **엔진 `LiveLink`** + 4방향 `1.75m` 턴어라운드 PNG | `re3d.inspect_blend_health`, `re3d.validate_humanoid_rig`, `mesh.ingest_raw`, `.hfield` 동시 추출, `LayerExportContext` |
| **Domain 2: 비공간 데이터 · 메타데이터 · 2D** | 스탯, 아키타입, `ai_profiles`, 스폰 테이블, 스토리렛, EN/KR `l10n`, `.matinst`, `.bank`(Foley+`.scd`), `asset_manifest`/태그, 2D 스프라이트/플립북 | **순수 JSON/TOML + PNG** + `supercollider-mcp` `.scd` | **`visualize_data.py` & `ubx-cli atlas`** (웹 `Data Atlas` 4대 뷰) | JSON Schema, `sim-balance` 병렬 몬테카를로, `sc_pipeline.py` & `audit_audio.py` |
| **Domain 3: UI** | 레이아웃, 위젯 트리, 스타일, UI 텍스처 | **`ubx-sim-kits::UiCore`** + Python 스크립트 | `queryUiTree` JSON + 라이브 핫리로드 창 | 2-Pass 레이아웃, 둥근 부모 마스크, FreeType2 4× 한글 아틀라스 |

- **웹 `Data Atlas` 4대 뷰:** ① 에셋 갤러리 & 역참조 DAG, ② 게임 데이터 · 밸런스 · NPC AI 커브/`AffectDrive`/`Volition` 인스펙터, ③ 오디오 `<audio>` 청음기·파형·`.scd` 레시피, ④ EN/KR `l10n` · `Diagnostic` · `FlightRecorder`/`ImpactSync`/`Tension Wave`/`TemporalFilmstrip` 뷰어.

---

## 8. SPIR-V 셰이더 파이프라인 규격 (`ADR-002` `v2.5` · `ubuntunux_asset_manager @ 3f27f99`)

- **단일 백엔드:** `ubx-render`는 `forge_cli cook-shd`가 출력한 **`.spv` + `.reflect.json`만 소비**합니다 (`ubuntunux_asset_manager/shaders/` **51종 파일** 이미 마운트 완료).
- **Slang-First (`shaders/slang/`):** `gbuffer_{standard,skinned,triplanar,landscape_cdlod,foliage_wind,character_face}`, `water_surface`, `forward_stylized_fx`, `fx_translucent`, `sprite_2d`, `debug_wire`, `static_pbr`, `skinned_pbr`, `landscape_cdlod`.
- **패스 독립형 Compute / 라이팅 / LUT / Post-FX GLSL (`shaders/glsl/`):** `generate_min_z`, `hiz_cull`, `deferred_decal`, `gtao_bent_normal`, `ssr_trace`, `ssgi_trace`, `{blend,convolve,prefilter}_cube_map`, `deferred_lighting`, **`deferred_lighting_hdr`**, `atmo_{transmittance,irradiance,scattering,sky_composite,deferred_composite}`, `froxel_{inject,integrate}`, `fft_ocean_spectrum`, `particle_sim`, `aov_inspector`, `taau_resolve`, `rcas_hdr`, `motion_blur`, `bokeh_dof`, `bloom_dual_filter`, `god_rays`, `auto_exposure`, `tonemap_grade`, `stylized_outline`, `retro_16bit`, `lookdev_postfx`.
- **실시간 `full_gfx/` 35종 번들링 & `forge_cli` 호출 규칙:** `forge_cli cook-shd --suite-dir`는 Phase 3 구 13종만 컴파일하므로, `Ubx.Pipeline.ForgeBridge` 및 `dlv-cli export-shaders`는 **`forge_cli cook-shd --source`** 개별 호출로 **`static_pbr.{vert,frag}` + `shaders/spirv/full_gfx/` 35종**(총 **37쌍 `.spv`+`.reflect.json`**)을 생성합니다.
- **공통 쿠킹 불변식:** PushConstant `≤ 128 bytes`, `mat3` 16B 정렬, `.reflect.json` 바인딩 자동 검증, `verify_cross_lang.py` 교차 검증.

---

## 9. 핵심 런타임 확장 규약 & `StoneAge` 그래픽스 파이프라인 100% 패리티 (`v2.5`)

### 9.1 `Columnar Persistent Hybrid SimWorld` & `Sim`/`Cosmetic` 분리
- 대량 공간/군집 객체는 엄격 `IntMap` 컬럼, 게임 확장 컴포넌트는 `Map Text DynamicColumn`, 전역 규칙은 명시적 타입 리소스, 계층/장착은 `RelationTable`, 파편·연기·발자국·리본 트레일은 `CosmeticWorld`로 분리해 `SimWorld`의 `EntityId` 할당기·`SeededRng`·`BLAKE3` 해시 오염을 차단합니다.

### 9.2 3단 결정론 멀티스레딩 규약
1. **`Sim ↔ Render` 파이프라이닝 (`StorableFrameRing` 2-Frame):** `Sim Thread`가 Tick `N+1`을 계산하는 동안 `Render Thread`가 불변 `RenderFramePacket(N)`으로 커맨드 버퍼 기록(Phase 9-C `PipelinedTwoFrameRing` 선택 모드).
2. **로직 내부 병렬화 (`parallelGatherApply`):** 읽기 전용 `parListChunk rdeepseq` → `sortOn fst` 정규 정렬 → 단일 스레드 `foldl'` 반영.
3. **비동기 IO & GPU 업로드:** `VirtualAssetIo` 백그라운드 디코드 → **Vulkan Dedicated Transfer `VkQueue` + `VkTimelineSemaphore`**(`Phase 7-A`) → Bindless 슬롯 원자적 스왑.

### 9.3 네이티브 보안 스트리밍 · 업로드 · 멀티플레이 경계 (`ADR-007`)
- 직접 파일 시스템 접근을 금지하고 `VirtualAssetIo` 경계만 통과합니다.
- `TLS 1.3`(`Network.TLS` / OpenSSL 3.0.15 실전송 검증 완료, TLS 1.2 차단) + `crypton` Ed25519 서명 매니페스트 + `BLAKE3` 청크 검증 + Data-Only 크기/해상도/재귀 한도 + 평면 Content-Addressed 캐시.
- `(Tick, PlayerId, InputFrame)` 기반 UDP 2/3인 롤백(`NetRollback`) 지원.

### 9.4 현대적 렌더링 파이프라인 (`Hybrid G-Buffer Deferred + Indirect + Bindless + Dual-Res TAAU+RCAS`)

```mermaid
flowchart LR
    subgraph InternalRes["InternalRenderExtent (0.5x~1.0x + Halton Jitter + Negative Mip Bias)"]
        Cull["Hi-Z Cull Compute (vkCmdDrawIndexedIndirectCount)"] --> GBuf["G-Buffer Base Pass (4-MRT, Slang, Bindless Set 0)"]
        GBuf --> Decal["Deferred Decal Pass"]
        Shadow["Camera-Relative CSM / DPSM + Contact Shadows"] --> Light["Tiled/Clustered Deferred Lighting (5 ShadingModelId)"]
        Decal --> Light
        IBL["Dynamic Cubemap LightProbe (Convolve/Prefilter/Blend)"] --> Light
        SSGI["Compute GTAO / Hi-Z SSR / SSGI (opt ray_query/DDGI-lite)"] --> Light
        Light --> Sky["Bruneton Atmosphere Sky (Compute 6-LUT + Aerial Perspective)"]
        Sky --> Fog["Clustered 3D Froxel Fog"]
        Fog --> Trans["Forward Translucent (FFT Ocean/Water/Waterfall, Stylized FX, GPU Particles/Flipbook)"]
        Trans --> PostIn["Internal Post-FX (Velocity Motion Blur + Physical Bokeh DoF)"]
    end
    PostIn --> Up["TAAU + HDR-Safe AMD RCAS (RenderUpscaler trait)"]
    subgraph DisplayRes["DisplayOutputExtent (1.0x Native)"]
        Up --> FinalPost["CoD Tent Bloom / God-Rays / Auto-Exposure / AgX & ACES / 32^3 LUT / Film / Outline / 16-Bit Retro"]
        FinalPost --> UI["Native UI (FreeType2 4x Font) / Sprite2D / DebugWire & Live AOV Inspector"]
    end
```

- **컴팩트 4-MRT G-Buffer + Reversed-Z Depth (`near=1.0`, `far=0.0`):**
  - `RT0` (`SceneAlbedo`): BaseColor RGB + 압축 Emissive
  - `RT1` (`SceneMaterial`): Roughness, Metallic, Octahedral Vertex Normal
  - `RT2` (`SceneNormal`): World Normal + `ShadingModelId`(`DefaultLit`, `Subsurface/Face`, `Foliage`, `Stylized/Toon`, `Unlit`)
  - `RT3` (`SceneVelocity`, `RG16F`): CPU `f64` `Camera-Relative` 차분 + 이전 프레임 본/바람 변위 기반 정밀 2D 모션 벡터
  - `SceneDepth` (`D32_SFLOAT`): Reversed-Z 깊이
- **통합 실시간 `FullGraphicsRuntime` & `present_srgb` (`StoneAge Ultra` · `Phase 10-B`):** `windowed`/`headless` 모두 단일 `FullGraphicsRuntime` (`FullGfx{Types,Handles,Meshes,Uniforms,Setup,Record,RecordStages,Runtime}` + `ShadowAtlasPass` + `IfftOceanPass` + `PostFx{Setup,Record}` + `ParticlesOverlay{Types,Pass}` + `OverlayHudPass`) 경로로 13단계 `StoneAge Ultra` 프리셋(PCSS 4-Cascade CSM, 4-Light DPSM, Hi-Z Indirect, 2D IFFT Ocean/Caustics/Waterfall, Bruneton Multi-Scattering/Clouds, GTAO/SSR/SSGI, 3D Froxel Fog, AutoExp/GodRays/Bokeh DoF/TAAU+RCAS/Bloom/MotionBlur/AgX Punchy·ACES+`32³` LUT/Tokusatsu Film, `1.0x` 한글 HUD/DebugWire)을 구동하며, **`VK_FORMAT_B8G8R8A8_SRGB` 스왑체인 이중 감마 방지용 `present_srgb`**를 거칩니다. `resetFullGfxTemporalHistory`는 TAA/노출/파티클뿐 아니라 `pfrHistoryValid` 게이팅으로 Froxel Fog·Hi-Z 히스토리까지 결정론적으로 초기화합니다. `RuntimeApp::onPreRender` 라이브 게임 훅은 `Phase 10-C`에서 연결합니다.
- **이중 해상도 & 업스케일러 경계:** `InternalRenderExtent`(`0.5x~1.0x`) → `TAAU + RCAS` (`Ubx.Render.Upscaler` 경계로 `FSR 2/3`/`XeSS`/`DLSS` 플러그형 확장) → `DisplayOutputExtent`(`1.0x` 네이티브 한글 UI/폰트 블러 `0%`).
- **전역 `Set 0` Bindless & `MaterialData` SSBO:** 128B PushConstant 한계를 돌파하고 드로우별 DescriptorSet 폭발을 제거.
- **모듈형 Compute Post-FX 체인:** `Velocity Motion Blur`, 5-tap 오토포커스+수동/`.scenario`/틸트시프트 + 12-tap Vogel `Bokeh DoF`, Karis + CoD Dual-Filter 5-Mip Tent `Bloom`, 방사형 `God-Rays`, 로그 루마 `Auto-Exposure`, `AgX Punchy`/`ACES Filmic`, `32³` LUT, Vignette, Sobel `Stylized Ink Outline`, `16-Bit Retro Pixel-Art`, 및 호스트 특촬 옵션(할로겐 색온도/할레이션/Wang 35mm 그레인/플래시 감소 클램프).
- **3계층 NPC AI:** ① 60Hz 결정론 반사(`UtilityBrain`/소형 시냅스), ② 1~5Hz 전술/서사(`NpcMind`+`StoryletDirector`), ③ 오프라인 LLM 생성 후 정적 데이터화(런타임 월드 밖 비동기 `EngineCommand` 제안 격리).

### 9.5 5대 장르(`RPG`, `FPS`, `RTS`, `2D Sprite`, `Flight Sim`) 공통 유연성 규약
1. `Controller (PlayerId) ↔ Pawn/Entity` 분리
2. 6-DoF 쿼터니언 회전 적분(짐벌락 방지)
3. CPU `f64 → f32` `Camera-Relative Rendering`
4. `SpriteBatch`/`TileChunk` + 직교 Reversed-Z 카메라 1급 지원(순수 2D 게임은 G-Buffer 자동 컬링 `0ms`)

### 9.6 `StoneAge` / `RustEngine3D` 그래픽스 파이프라인 100% 패리티 & 차세대 확장 매핑표 (`v2.5`)

| 도메인 | `StoneAge` + `RustEngine3D` 원본 | `ubuntunux-engine-hs` (`v2.5`) 이식 및 차세대 고도화 명세 | 단계 |
| :--- | :--- | :--- | :---: |
| **1. 컬링 & 가시성** | `depth_prepass.rs` + `generate_min_z.comp` + CPU 드로우 루프 | 통합 지오메트리 아레나 + `InstanceData` SSBO + Reversed-Z `Hi-Z` 피라미드 + **`hiz_cull.comp` GPU-Driven Indirect Draw(`vkCmdDrawIndexedIndirectCount`)** + **`STBN` 무튀김 LOD(`LOD0..3`/`HLOD`/Impostor)** | `7-B` |
| **2. 서피스 도메인 전체** | `Standard`(+Emissive), `TriplanarBasic`, `render_landscape`, `Vegetation`/`grass`, `character_face`, `stylized_fx`, `cave_wall_mural` | **보일러플레이트 0줄 데이터 드리븐 Slang 서피스 아키타입 7종 + `MaterialData` SSBO + 전역 `Set 0 Bindless`:** `gbuffer_standard`, `gbuffer_skinned`(65-bone), `gbuffer_triplanar`, `gbuffer_landscape_cdlod`(5레이어 Stochastic+`CDLOD`+`Hole Mask`), `gbuffer_foliage_wind`(캔틸레버 바람+모션벡터), `gbuffer_character_face`(`Subsurface`), `forward_stylized_fx`, 범용 `DynamicSurfaceStampFeature` | `7-B`, `7-D` |
| **3. G-Buffer & 데칼** | 4-MRT + Reversed-Z, 레거시 `VkRenderPass` (데칼 없음) | VK 1.3 **`DynamicRendering`(`LOAD_OP_CLEAR`, `VkRenderPass` 0개)** + `Vk.Allocator` Transient 앨리어싱 + **신규 `Deferred Decal` 패스** | `7-A`~`7-C` |
| **4. 그림자 (`CSM`+`DPSM`)** | 4-Cascade `CSM` + 최대 4포인트 `DPSM` | **`Camera-Relative` 텍셀 스냅 안정화 4-Cascade `CSM`** + Indirect 다중 로컬 광원 **`DPSM`/Spot Atlas** + **Screen-Space Contact Shadows** (+ 선택형 `VK_KHR_ray_query`) | `7-C` |
| **5. AO·GI·반사·IBL·라이팅** | `GTAO`, `SSR`, `SSGI`, 동적 큐브맵 `LightProbe`, `composite_gbuffer` | 전 과정 **Compute 승격**(`GTAO Bent Normal`, 시간축 `Hi-Z SSR`, `SSGI`, 동적 큐브맵 IBL) + **`Tiled/3D-Clustered Deferred Lighting`**(5 `ShadingModelId`) + 선택형 `DDGI-lite`/`ray_query` | `7-C` |
| **6. 하늘·대기·볼류메트릭 포그** | Bruneton 6종 LUT + 스카이 돔 + `volumetric_fog` | Bruneton 6종 LUT **Compute 베이커**(`studio_web` 실시간 연동) + `Aerial Perspective` + **클러스터 로컬 광원 산란 통합 3D `Froxel Volumetric Fog`** | `7-D` |
| **7. 바다(`FFT Ocean`) & 통합 `Water`** | `fft_ocean/*` + `render_water`/`ocean_water_shading`(폭포 포함) | Shared-Memory Compute **`FFT Ocean`(`fft_ocean.comp`)** + 바다·호수·강·**폭포 유속**·동굴 수면 단일 **`water_surface.slang`**(굴절/Beer-Lambert/SSS/포말/SSR·IBL) | `7-D` |
| **8. GPU 파티클 & 반투명 VFX** | `update_gpu_particle.comp` + `render_particle` + `render_forward` | **`CosmeticWorld` 격리(Sim 해시 오염 0%)** + `particle_sim.comp` & **`vkCmdDrawIndirect` GPU 파티클/무기 리본 트레일** + 12~15fps 플립북 통합 | `9-B` |
| **9. 업스케일러 & Post-FX** | `render_taa` + `motion_blur` + `render_final`(874줄 단일 패스) | **이중 해상도(`0.5x~1.0x ↔ 1.0x`)** + 모듈형 Compute 체인: **`TAAU`+HDR `RCAS`(`Ubx.Render.Upscaler`)**, `Motion Blur`, **`Physical Bokeh DoF`**, **`CoD Tent Bloom`**, **`God-Rays`**, **`Auto-Exposure`+`AgX`/`ACES`+`32³` LUT+Vignette**, **`Stylized Ink Outline`**, **`16-Bit Retro`**, 특촬 필름 노드 | `7-A`, `7-E` |
| **10. 네이티브 오버레이 & AOV** | `render_ui`, `render_font`, `render_debug_line`, `bound_box`, `debug_target_overlay` | **네이티브 `1.0x`** `UI 2D` + `FreeType2` 4× 한글 폰트 + `Sprite2D`/`TileChunk`, 3D 와이어/캡슐/AABB/선택 외곽선, **`Live RenderGraph AOV Inspector`**(`2D`/`2DArray`/`3D`/`Cube`) | `7-A`, `7-F` |

---

## 10. 확장성 및 런타임 동적 재구성 (`ADR-009`)
1. 고정 8페이즈 `SimPlugin`/`SimSchedule` (`Ubx.Sim.Schedule`): 시스템별 런타임 ON/OFF & CPU 타이밍.
2. `BehaviorRegistry` + 세대 캐시형 `TuningParam a`: 이동·카메라·AI 전략 핫스왑 및 `studio_web` 즉시 튜닝.
3. 선언형 `RenderFeature` 플러그인 노드 (`Ubx.Render.RenderGraph`): 패스 토글·`.spv` 핫리로드 시 서브-ms 재컴파일 및 Transient RT 회수.

---

## 11. 스트리밍 월드 캐시 · 4-Lane 로딩 · 무튀김 LOD (`ADR-010`)
- **`L3` Disk CAS** (`Ed25519`+`BLAKE3`+`LZ4`/`Zstd`+핀/LRU) ↔ **`L2` RAM 우선순위/Epoch 취소 큐** ↔ **`L1` VRAM 블록 서브 할당 풀**(`Vk.Allocator` `64~256MB` 블록 + 프레임 업로드 예산 + 지연 해제 + `Mip-Tail-First DDS` 원자적 Bindless 스왑).
- **4-Lane 파이프라인:** ① `NetIO`(`TLS 1.3` 이어받기/선점), ② `Decode Pool`(백프레셔), ③ **Dedicated Transfer `VkQueue` + `VkTimelineSemaphore`**, ④ `WorldCellStreamer`(물리 바닥 안전 락).
- **무튀김 LOD 4대 기법:** `SSE ±10%` 히스테리시스 + `STBN` 블루노이즈 디더 + `CDLOD` 정점 지오모핑 + `meshopt` 시임 잠금 `LOD0..3`/`HLOD`/Octahedral Impostor.

---

## 12. 범용 진화형 NPC AI 6대 서브시스템 (`Ubx.Sim.Kits.AgentAi`)
`Phase 9-A`에서 기존 축약본(`AgentAi.hs` `101 LOC`)을 확장하며 게임 특화 심볼(`smCityDamagePct`, `GoalCombine`, `wardrobe`)을 완전히 제거합니다:
1. `AgentDna` (선천 기질/생리/학습률, JSON 상속)
2. `NeuralMemoryGraph` (8대 `AffectDrive` + 부호 있는 시냅스 + 습관화/가지치기/`LTP`)
3. `SelfMonitor` (원심 복사 기대 완화량 피드백)
4. `VolitionEvaluator` (`AcceptWarm | AcceptReluctant | Refuse` + 이유 설명)
5. `UtilityScorer` (5중 곱셈 융합 + 리듬/관성 + `PlayPatternTracker`)
6. `NpcMind` + `StoryletDirector` + `Somatic` (전역 기억/오프맵/`AmbientBeat` vs `ScenarioEpisode`/시선·표정)

---

## 13. AI 자가 검증 · 감각/재미 텔레메트리 · 시간 여행 디버깅 (`ADR-011`)
- **`FlightRecorder` & `replay-debug`:** 최근 `N`틱 인과 링버퍼 + 최소 재현 번들 + 실제 시뮬레이션 1틱 Diff (`ubx-sim-kits` / `dlv-cli`).
- **`TemporalFilmstrip` & 2D BBox:** 연속 프레임 격자 PNG + `EntityId`/`AssetGuid` 픽셀 좌표 역매핑 + 디버그 AOV.
- **`ImpactSyncReport` & `LocomotionFeelReport`:** 히트↔히트스톱↔사운드↔VFX↔임펄스 `±16~33ms` 동기화, `foot_skate_cm_per_sec`, 카메라 각속도 스파이크.
- **`PersonaPlaytestBot` 4종 & `FunProxyReport`:** `Action Entropy`, `Tension Wave`, `offscreen_hit_rate`, 스턴락, `dead_walk_sec` + `scripts/audit_metric_literals.py`(`metric_integrity`) 고정값 자동 감사.

---

## 14. 에셋 레이어 오버레이 (`ADR-012`) & 폐루프 프로시저럴 오디오 (`ADR-013`)
- **`ADR-012`:** `asset_layer.json`(`dino_lancer_v → ubuntunux-engine-hs`) 무복사 DFS 오버레이, `allowed_overrides` 엄격 검증(`--strict`), `UBPK` v1 병합, `blender_addon_v2/asset_layer.py` `LayerExportContext` 소유 레이어 격리, `deploy.py` 평탄화 + 사전 컴파일 SPIR-V 번들링.
- **`ADR-013`:** `supercollider-mcp`(Stage 0) → `.scd` NRT(`SC_OUT_WAV`/`SC_PARAMS_JSON`) → Python Critic(`dsp_core.py`) → `.scd` 전용 수정 → 레벨 보존 `polish_audio` → `forge_cli cook-audio`(LUFS/OGG/`.bank`) → `audit_audio.py`(사후 코덱 감사, `--allow-tonal`은 `vocal`/`ui` 한정, 3D 원샷 드라이 유지).

---

## 15. 범용 프레임워크 경계 & 프로덕션 런타임 파이프라인 (`ADR-014`)
1. **3계층 엄격 분리 (`Zero Game-Specific Leakage`):**
   - **엔진 코어 (`ubuntunux_asset_manager`, `ubx-render`, `ubx-runtime`):** 장르 불변 `100%`. G-Buffer/Indirect/Bindless/Dual-Res 렌더러, `VirtualAssetIo`, `SDL.Audio`/`SDL.Input.GameController`, `SceneLoader`, `ConsoleOverlay`, `Persistence`.
   - **범용 게임플레이 프레임워크 (`ubx-sim-world`, `ubx-sim-kits`, `IO/GPU 0%`):** `Anim`, `SpatialBvh`, `Physics`/`Ragdoll`, `MotorKinematic`, `HitQuery`, `InputBuffer`/`ActionTimeline`/`StatModifierStack`/`CameraRig`, `NavAgent`/`FlowField`/`Boids`, `TacticalAi`/`AgentAi`, `SpawnDirector`, `ScenarioCoop`, `UiCore`/`L10nCatalog`.
   - **이식/혼입 금지:** `StoneAge` 라이프심(`fishing`, `wardrobe`, `cave_mural`, `living_home` 등) 및 `dino-lancer-v` 고유 규칙(`MechaTag`, `DinoMorph`, `Combine`, `smCityDamagePct`, `GoalCombine`, `cibCombineReady`, 도시 피해율/시청률/CRT UI)은 호스트 `dlv-domain`에만 격리합니다.
2. **Layer 1 고정 틱 결정론 스켈레탈 애니메이션 권위 (`Ubx.Sim.Kits.Anim`):**
   - 포즈 평가·크로스페이드·1D/2D 블렌드·상/하체 본 마스크·루트모션 델타·2-Bone 발/에임 IK·제네릭 태그 `AnimNotify`·동적 본 소켓 행렬은 **Layer 1(`60 Hz`)**에서 계산하고, Layer 2는 `skinMatrices`/`prevSkinMatrices`만 소비해 GPU 스키닝과 `SceneVelocity` 모션 벡터를 기록합니다.
3. **Blender 이중 모드 `.gltf` 애니메이션 & 실계층 추출 (`blender_addon_v2`):**
   - **기본(분리형 공유/리타게팅):** 캐릭터 메쉬/리그 `.gltf`(MikkTSpace 탄젠트) + Action/NLA 애니메이션 클립 `.gltf` + 타임라인 이벤트 마커 JSON.
   - **겸용(단일 파일 내장형):** 단순 프롭/단일 보스용 내장 `.gltf`.
   - **실계층 추출:** 자식 콜라이더(`UCX_*/UBX_*/USP_*/UCP_*` + `_camera_collision`), 본 소켓 Empty, 씬 TRS/라이트/스폰, `.fx`, `.scenario`(`LayerExportContext` 유지, 스키마 **Additive-Only**).
4. **런타임 데이터 로더 (`Ubx.Runtime.SceneLoader`):**
   - `.scene`(+ `.hfield`), `.model`, `.matinst`, `.fx`, `.scenario`를 `VirtualAssetIo`로 읽어 `SimWorld`·`SpatialBvh`·`VkRenderer`에 즉시 인스턴스화하며, 코드 하드코딩 없이 `AutoCookWatcher`로 GPU 에셋까지 실시간 핫리로드합니다.
