# ubuntunux-engine-hs 아키텍처 설계서 (v1.0)

본 문서는 Rust 레퍼런스 엔진(`ubuntunux-engine`)과 동일한 설계 철학·포맷 계약·검증 기준을 갖는 **AI-Native Haskell 3D 게임 엔진**의 아키텍처 설계서입니다. 핵심 의사결정(**ADR-001 ~ ADR-014**), **4계층 10-패키지 토폴로지**, **크로스 컴파일 친화 빌드 구조**, **5대 기술 난점과 Haskell 전용 해법**, **`ubuntunux_asset_manager` 언어 중립 포맷 계약 연동**을 정의합니다.

> **핵심 설계 대원칙: 이중 닫힌 루프 (Dual Closed-Loop)**
> AI 에이전트가 코드와 리소스를 추측으로 생성하지 않도록, **① 공용 리소스 제작·쿠킹·시각화 루프(`ubuntunux_asset_manager`의 `forge_cli` / `blender_addon_v2` / `Data Atlas`)**와 **② 결정론적 Haskell 시뮬레이션·렌더링 실행 루프(`ubx-cli` / `HotReloadBridge` / `AutoCookWatcher`)** 양쪽에서 **정량 지표(JSON) + 시각/청각 산출물 + 롤백 안전장치**를 즉시 되돌려받도록 설계합니다.

> [!NOTE]
> 구현 현황(2026-12-28 Phase 7-A~7-G 완료): `StorableFrameRing`, `MeshCache`+`AssetDocs`, `GraphExec` 코어 6패스+옵션 4패스(`1280×720` `0.028 ms` GPU, PostFX `SSIM=0.99995`), `SkinnedPipeline` 65-Bone SSBO(`SSIM=0.8625`), `SDL.openAudioDevice`, `Studio` 실시간 반영, 2-프로세스 UDP 롤백, OpenSSL `TLSv1.3` 실전송까지 **34/34 PASS · VVL `0/0`** 완료. 상세는 [IMPLEMENTATION_PLAN.md](IMPLEMENTATION_PLAN.md) 참조.

---

## 1. 전체 3-Project 통합 아키텍처

```mermaid
flowchart TD
    subgraph Shared["ResourceManagerProject: ubuntunux_asset_manager (Submodule)"]
        SPEC["spec/ (ASSET_FORMAT_SPEC.md, 27 JSON Schemas, golden_fixtures)"]
        SHD["shaders/ (8 Slang + 5 GLSL)"]
        FORGE["forge_cli (cook-shd, cook-tex, cook-audio, MCP 8 Tools)"]
        TOOLS["blender_addon_v2 (ADR-012) + tools/audio (ADR-013) + visualize_data.py + studio_web"]
    end

    subgraph Engine["EngineProject: ubuntunux-engine-hs (Submodule)"]
        L0["Layer 0 (IO 0%, C FFI 0%): ubx-core-ids, ubx-core-math, ubx-core-schema"]
        L1["Layer 1 (IO/GPU 0%, C FFI 0%): ubx-sim-world, ubx-sim-kits"]
        L2R["Layer 2: ubx-render (Vulkan 1.3, RenderGraph, PostFX, Font, Filmstrip)"]
        L2T["Layer 2: ubx-runtime (Layered VFS, UBPK, TLS 1.3, 4-Lane, Audio, Studio WS)"]
        L3E["Layer 3-A: ubx-pipeline (Layered AssetDb/DAG), ubx-cli, game-next"]
    end

    subgraph Game["GameProject: dino-lancer-v (Host Living Testbed)"]
        GDOM["dlv-domain (IO/GPU 0%): Mecha Tag, Dino Morph, Combine, CameraRig, EpisodeSim, CRT UI"]
        GCLI["dlv-cli: Schema Dump, Sim, Balance, Playtest, Look-Dev, Filmstrip, Phase5"]
        GAPP["dlv-app: Windowed / Headless Ep.1 Vertical Slice"]
    end

    SPEC --> L0
    SHD --> L2R
    FORGE --> L3E
    TOOLS --> Game
    L0 --> L1
    L1 --> L2R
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

Rust에서 `clippy.toml`과 코딩 규율로 유지하던 핵심 제약이 Haskell에서는 **타입 시스템**으로 강제됩니다. 대신 Haskell 고유의 GC 스터터와 Lazy Space Leak 위험은 아래 규약으로 원천 차단합니다.

| 불변식 | Rust 원본 (`ubuntunux-engine`) | Haskell 승격 설계 및 방어 기제 |
| :--- | :--- | :--- |
| **1. 무전역 & 핸들 안전성** | `unsafe_code = "forbid"`, `Handle<T>`, 128-bit `AssetGuid` | `unsafePerformIO` 전역 `IORef` 금지. `type role Handle nominal` 팬텀 `newtype Handle a = Handle Word64` (`idx :: Word32`, `gen :: Word32`) + `AssetGuid Word64 Word64`. `Ptr`/`Foreign` FFI는 Layer 2 내부 모듈에만 한정 |
| **2. World-as-Value & Sim/IO 분리** | `clippy.toml` 시계 금지, `hecs` `Clone` | **타입에 `IO`가 없음 = GPU·파일·시계·네트워크 의존성 물리적 `0%`**. 영속 불변 `IntMap`/`Map` 구조 공유 덕분에 **`clone` / `snapshot` / `restore` / `dryRun`이 `O(1)`**. 전 모듈 `StrictData` + `UNPACK` + `NFData`(`deepseq`) 강제 |
| **3. CPU-First 공간 권위** | `.hfield`(Hole Mask) + `CollisionBvh` | `Data.Vector.Unboxed` 기반 불변 `HeightField`(`Vector Float` + `Vector Word8` `holeMask`) 및 평탄화 `Vector BvhNode`로 헤드리스 전투·네비게이션·카메라 충돌 100% 일치 |
| **4. 단일 진실 스키마 & 버스** | `serde` + `schemars::JsonSchema` | `TemplateHaskell 0%`. `GHC.Generics` 기반 단일 타입 클래스(`HasJsonSchema`)로 **하나의 ADT에서 `ToJSON`/`FromJSON`(unknown 키 무시)과 Draft 2020-12 JSON Schema 27종+를 동시 생성** |
| **5. 선언형 RenderGraph & SPIR-V** | `ash` Vulkan 1.3 + `slangc`/`glslangValidator` + `spirq` | Hackage **`vulkan`** (`DynamicRendering`, `Synchronization2`, `TimelineSemaphore`, Bindless) + `forge_cli cook-shd` 출력 **`.spv` + `.reflect.json` 직접 소비** (`push_constant ≤ 128B`, `mat3` 16B 정렬) |
| **6. `≤ 600 LOC` & 단방향 DAG** | 엔진 크레이트 + 게임 크레이트 | 단일 `.hs` 파일 `≤ 600 LOC`. `ubuntunux-engine-hs`(Git Submodule) → 호스트 게임 단방향 `cabal.project` 멀티 패키지 빌드 |

### Haskell 실시간 게임 엔진 3대 런타임 규약
1. **Non-Moving Concurrent GC 고정:** 실행 앱(`ubx-cli`, `game-next`, `dlv-app`)에 `-threaded -rtsopts "-with-rtsopts=-N --nonmoving-gc -A32m"`을 기본 적용해 Major GC 정지 시간을 서브-밀리초로 억제합니다.
2. **제로-할당 2-Frame 렌더 링:** 정점·본 팔레트(`65 × Mat4`)·인스턴스 행렬은 `Data.Vector.Storable.Mutable` 2-Frame Ring 고정 버퍼에 덮어써 프레임당 힙 할당을 최소화합니다.
3. **결정론적 병렬화 (`parallelGatherApply`):** `Control.Parallel.Strategies.parListChunk` (`rdeepseq`)로 읽기 전용 병렬 평가 → `(EntityId, Delta)`를 `Data.List.sortOn fst`로 정규 정렬 → 단일 스레드 `foldl'`로 반영해 **데이터 레이스 `0%`**와 **병렬/순차 `BLAKE3` 해시 `100%` 일치**를 보장합니다.

---

## 3. 크로스 컴파일 친화 빌드 & GHC 버전 정책

### 3.1 표준 `Cabal` 채택 (`Stack` 미사용)
- **구성:** `cabal-install 3.16.1+` + `cabal.project` + **`cabal.project.freeze`** (Rust `Cargo.lock` 대응, 의존성 버전·플래그 잠금) + `cabal-version: 3.4` `common` 스탠자.
- **이유:** 공식 크로스 컴파일(`--with-ghc=<target>-ghc`, `--project-file=cabal.<target>.project`) 1급 지원, 서브모듈 단독/통합 빌드 무수정 호환, 향후 `haskell.nix` CI 레이어 추가 용이.

### 3.2 GHC 버전 우선 시도 및 단계적 폴백 전략
| 우선순위 | 버전 | 역할 및 전환 기준 |
| :---: | :--- | :--- |
| **1순위 (확정)** | **`GHC 9.14.2`** (`base-4.22`, latest) | **Phase 0~6 전 구간 검증 완료 (`allow-newer: 0`).** `vulkan-3.27`, `aeson-2.3.3.0`, `sdl2-2.5.6.1`, `JuicyPixels-3.3.10`, `crypton-2.3.6`, `tls-2.7.x`, `fsnotify-0.4.1`, `network`, `freetype2`, `libvorbis` 무수정 빌드 및 `cabal.project.freeze` 잠금 완료 (`fourmolu 0.21.1.0`, `HLint v3.10`). *(참고: `hlint 3.10`의 `ghc-lib-parser 9.12` 호환을 위해 Layer 2 `Vk/{Context,Pipeline}.hs`는 `-Wno-pattern-namespace-specifier`와 `pattern` 임포트 사용)* |
| **2순위 (폴백)** | **`GHC 9.12.5`** (`base-4.21`, `GHC2024`) | `9.14.2`에서 생태계 호환성 이슈 발생 시 즉시 전환. 패치 릴리스가 성숙해 안정성·크로스 툴체인 호환성 우수 |
| **3순위 (폴백)** | **`GHC 9.10.3`** (`base-4.20`, `recommended`) | `9.12.5`에서도 제3자 바인딩 또는 HLS(`2.14`) 제약이 발생할 경우 최후 안정 고정선 |

### 3.3 크로스 컴파일 3대 빌드 설계 원칙
1. **`TemplateHaskell` (TH) 0% 전면 금지:** 타겟 `iserv`/에뮬레이터 실행 의존성을 제거하기 위해 `lens` TH·`Data.Aeson.TH`를 배제하고 `GHC2024` + `DeriveGeneric` + `OverloadedRecordDot`만 사용합니다.
2. **암호학·압축·네트워크 C 라이브러리 의존성 최소화:** 순수 Haskell `BLAKE3`, `LZ4` 블록 코덱(`lz4_flex` 호환), 결정론적 PBD/Impulse 물리, 순수 Haskell `tls >= 2.0`을 사용합니다. Hackage `vulkan`도 빌드 타임 C 링크가 아닌 런타임 동적 로딩(`dlopen` / `LoadLibrary("vulkan-1.dll")`) 방식입니다.
3. **Layer 2 네이티브 C 경계 Cabal `flag` 격리:** `sdl2` (`flag native-window`), `freetype2` (`flag freetype-font`), `libvorbis` (`flag system-vorbis`)만 `ubx-render`/`ubx-runtime` 플래그 뒤로 격리합니다. 따라서 Layer 0/1과 헤드리스 CLI(`ubx-cli`, `dlv-cli`)는 **외부 C 의존성 0개**로 크로스 컴파일됩니다.

---

## 4. 확정 아키텍처 의사결정 기록 (`ADR-001 ~ ADR-014`)

| ID | 주제 | 결정 사항 |
| :--- | :--- | :--- |
| **ADR-001** | 레포지토리 분리 & 읽기 전용 참조 | 독립 저장소 `ubuntunux-engine-hs`에서 개발. `/mnt/Workspace/StoneAge/resources` 및 `/mnt/Workspace/GoldenHammer`는 읽기 전용 참조 |
| **ADR-002** | SPIR-V 셰이더 파이프라인 | `ubuntunux_asset_manager/shaders/`의 Slang(서피스/신규) + GLSL(Compute/LUT/PostFX)을 `forge_cli cook-shd`로 컴파일해 `.spv` + `.reflect.json`만 소비 |
| **ADR-003** | 3D 공간 오디오 스택 | 순수 Haskell `Data.Vector.Unboxed` 3D 패닝/감쇠 믹서 + `libvorbis` 메모리 버퍼 디코더(`VirtualAssetIo` 준수) + 하이브리드 `.bank` |
| **ADR-004** | `SimWorld` 스토리지 기반 | 영속 불변 `Columnar Persistent Hybrid SimWorld` (`IntMap` 코어 컬럼 + `TypeRep` 기반 `DynamicColumn` + `-0.0 → +0.0` 정규화 `BLAKE3`) |
| **ADR-005** | 협업 및 브리핑 프로세스 | AI 주도 구현·검증 + 마일스톤 브리핑(직접 `git commit`/`push` 금지, 사용자 확인 후 커밋) |
| **ADR-006** | 리소스 제작 3원화 | ① Blender 5.3(`blender_addon_v2`), ② 스키마 JSON + 웹 `Data Atlas`, ③ 선언형 `UiCore` + Python 텍스처 스크립트 |
| **ADR-007** | 네이티브 보안 스트리밍 & 롤백 | Vulkan 1.3 + `VirtualAssetIo`(`tls >= 2.0` TLS 1.3 + `crypton` Ed25519 + `BLAKE3` + Data-Only) + UDP `(Tick, PlayerId, InputFrame)` 롤백 경계 |
| **ADR-008** | Hybrid `SimWorld` & 다장르 | 3단 결정론 멀티스레딩(2-Frame Ring + `parallelGatherApply` + Async Transfer), `Hi-Z + Clustered Forward+`, CPU `Camera-Relative`, 6대 NPC AI, 5장르 대응 |
| **ADR-009** | 확장성 & 런타임 핫스왑 | 고정 8페이즈 `SimPlugin`/`SimSchedule`, `BehaviorRegistry` 전략 교체, 선언형 `RenderFeature`, 세대 캐시형 `TuningParam a` |
| **ADR-010** | 스트리밍 캐시 & 무튀김 LOD | `L3 Disk CAS` ↔ `L2 Epoch 취소·예측 큐` ↔ `L1 VRAM + Mip-Tail-First DDS`, 4-Lane 로딩(바닥 안전 락), `SSE ±10%` + `STBN` + `CDLOD` + `LOD0..3`/`HLOD`/Impostor |
| **ADR-011** | AI 자가 플레이 & 시간 여행 디버깅 | `FlightRecorder` + `replay-debug` 1틱 Diff, `3×4` `TemporalFilmstrip` + 2D BBox, `ImpactSync`/`LocomotionFeel`, 4종 `PersonaPlaytestBot` & `FunProxyReport` |
| **ADR-012** | 무복사 에셋 레이어 오버레이 | `asset_layer.json` 기반 `[game, engine]` DFS 오버레이, `allowed_overrides` 엄격 검증, 배포 평탄화, `blender_addon_v2/asset_layer.py` 격리 익스포트 |
| **ADR-013** | 폐루프 프로시저럴 오디오 | `supercollider-mcp` 오디션 → `.scd` NRT → Python Critic → `.scd` 수정 → `polish_audio` → `forge_cli cook-audio` → `audit_audio.py` |
| **ADR-014** | 공용 에셋 매니저 분리 & 리더 전용 계약 | `ubuntunux_asset_manager` 서브모듈을 단일 진실 원천으로 공유하고, Haskell 엔진은 `ASSET_FORMAT_SPEC.md`의 **읽기·검증 계약만 구현**하여 Rust 엔진과 100% 에셋 포팅 호환성 유지 |

---

## 5. 4계층 10-패키지 토폴로지

```text
ubuntunux-engine-hs/
├── cabal.project                 # 단독 빌드용 멀티 패키지 정의
├── asset_layer.json              # ADR-012: kind="engine", assets & shaders 마운트
├── AGENTS.md / fourmolu.yaml / .hlint.yaml
├── ubuntunux_asset_manager/      # Git Submodule (공용 리소스 파이프라인)
├── assets/                       # 엔진 기본 에셋 9종 (assets/<domain>/engine/...)
├── assets_src/                   # 엔진 레이어 Blender/SC 소스 안내
├── tools/
│   ├── build_engine_assets_blender.py
│   └── verify_engine.py          # run_test.sh 통합 검증 진입점
├── docs/
│   ├── ARCHITECTURE.md
│   └── IMPLEMENTATION_PLAN.md
└── packages/
    ├── [Layer 0: Foundation — IO 0%, C FFI 0%]
    │   ├── ubx-core-ids/         # Handle a, HandleArena, AssetGuid, Pure BLAKE3
    │   ├── ubx-core-math/        # LH Y-Up, YZX Euler, Reversed-Z, Camera-Relative f64->f32, SeededRng
    │   └── ubx-core-schema/      # 27종 표준 DTO, Generic JsonSchema, AssetLayerManifest, VirtualAssetIo
    ├── [Layer 1: Pure Sim & Kits — IO 0%, GPU 0%, C FFI 0%]
    │   ├── ubx-sim-world/        # Columnar Persistent Hybrid SimWorld, 8-Phase SimSchedule, FlightRecorder, ReplayDiff
    │   └── ubx-sim-kits/         # Spatial(.hfield/BVH), Pure PBD Physics/Ragdoll/Rewind, Nav, Motor(+InputHold), AgentAI(6), ScenarioCoop, PlaytestEval, UiCore
    ├── [Layer 2: Render & Runtime Shell — Vulkan 1.3 / Async IO]
    │   ├── ubx-render/           # Vulkan 1.3 DynamicRendering/Sync2, .reflect.json RenderGraph, Zero-Pop LOD, 65-Bone/Socket, Sprite2d/Flipbook, Font, LookDevPostFx, SSIM, Filmstrip
    │   └── ubx-runtime/          # Layered VFS/UBPK/L3 CAS/TLS 1.3/4-Lane, Watcher, Bridge, LiveLink(TCP), StudioServer(WS), 2-Frame Ring(STM), 3D Audio, Net, Watchdog, Runner
    └── [Layer 3: Pipeline, CLI & Reference Slice]
        ├── ubx-pipeline/         # Layered AssetDb(BLAKE3+Ed25519+DAG+UBPK), forge_cli 브릿지, Cook3d(LOD0..3/HLOD)
        ├── ubx-cli/              # engine_cli 1:1 서브커맨드 + verify-golden-cross
        └── game-next/            # 범용성 교차 검증 슬라이스 (verify-e2e)
```

---

## 6. 핵심 기술 난점 5가지와 Haskell 전용 해법

### 6.1 `Columnar Persistent Hybrid SimWorld` (`hecs` + `ComponentRegistry` 대체)
- 뮤터블 ECS(`IO`/`ST` 기반) 대신 영속 불변 자료구조로 **`O(1)` 구조 공유 `clone` / `snapshot` / `restore` / `dryRun`**을 보장합니다.
- 코어 공간 컴포넌트(`Transform`, `PrevTransform`, `LinearVelocity`, `ActorMeta`)는 엄격한 `IntMap` 컬럼 필드로 유지합니다.
- 게임 확장 컴포넌트는 `Map Text DynamicColumn`에 등록하며, 각 `DynamicColumn`은 `TypeRep` 기반 `IntMap Any`(타입 안전 `getComponent :: Typeable c => EntityId -> SimWorld -> Maybe c` 무직렬화 `O(log N)` 조회)와 JSON 직렬화/부분 패치/`-0.0 → +0.0` 정규화 함수를 함께 보유합니다.

### 6.2 순수 Haskell 결정론적 3D 물리 & 래그돌 (`rapier3d` 대체)
- C++ 물리 FFI의 뮤터블 상태를 배제하고, `Ubx.Sim.Kits.{Physics, Ragdoll, Hitbox}`로 순수 함수형 결정론 솔버를 구현합니다(`IO 0%`, `C FFI 0%`):
  - `LH Y-Up` 직접 연산(`HeightField` 이중선형 높이/법선 + `holeMask` 동굴 통과)
  - 회전 복합 콜라이더(Sphere/Capsule/OBB), 레이어 마스크(`_camera_collision`), 속도 게이트 Swept-Sphere CCD
  - 정규화 레이캐스트 및 **60틱 본-캡슐 히트박스 리와인드 링버퍼**(선분-선분 최단거리)
  - 적응형 12-이터레이션 PBD 래그돌 솔버(속도 변화량 클램프, CoM 토크, 슬립 동결)

### 6.3 `ubuntunux_asset_manager` 리더 전용 계약 연동 (`ADR-014`)
- 쿠킹 도구(`cook-shd`, `cook-tex`, `cook-audio`, `ingest-raw`)를 Haskell로 재구현하지 않고 `ubuntunux_asset_manager/target/release/forge_cli` 및 Python 도구를 공유합니다.
- Haskell 런타임이 직접 구현하는 `ASSET_FORMAT_SPEC.md` 읽기·검증 모듈:
  1. `asset_layer.json` VFS (`aeson`, 알 수 없는 JSON 키 무시, DFS 부모 상속, `allowed_overrides` 검사)
  2. `forge_cli cook-shd` 출력 `.spv` + `.reflect.json` 파이프라인 레이아웃 빌더(별도 SPIR-V 리플렉터 불필요)
  3. `148B` DX10 헤더 `.dds` / `.tail.dds` (`BC7`/`BC5`/`BC4`/`RGBA8`) 로더
  4. `.hfield`(Hole Mask), `.gltf + .bin`(`GLTF_SEPARATE`), `.model`/`.fx`/`.scene`/`.scenario`/`.matinst`/`.bank` 파서
  5. `UBPK` v1 아카이브(`blake3`, `lz4`/`zstd`, `Ed25519` 서명 검증) 패커/리더

### 6.4 한글 동적 폰트 아틀라스 & 3D 공간 오디오 믹서
- **폰트 (`Ubx.Render.Font`):** 호스트 `freetype2`의 `FT_New_Memory_Face`(파일 직접 접근 없이 `VirtualAssetIo` 바이트만 입력, `.ttc` 지원)를 얇게 바인딩해 **4× 슈퍼샘플 팽창 + `sCurveAlphaLut` + Shelf-Packing RGBA8 아틀라스**를 생성합니다.
- **오디오 (`Ubx.Runtime.Audio`):** ITU-R 믹싱·3D 공간 패닝·거리 감쇠·(옵션) 무전 밴드패스 필터는 **순수 Haskell `Data.Vector.Unboxed`**로 구현하고, `.ogg` 메모리 디코드만 `libvorbis`/`libvorbisfile` 얇은 C FFI(`flag system-vorbis` 격리)로 처리합니다.

### 6.5 핵심 Hackage 의존성 매핑표

| 영역 | Rust 레퍼런스 | Haskell 패키지 / 구현 전략 |
| :--- | :--- | :--- |
| 해시 / 서명 / TLS 1.3 | `blake3`, `ed25519-dalek`, `rustls` | 순수 Haskell `BLAKE3` + `crypton`(`Ed25519`) + 순수 Haskell `tls >= 2.0` |
| 압축 (`L3 CAS` / `UBPK`) | `lz4_flex`, `zstd` | 순수 Haskell `LZ4` 블록 코덱 + `zstd` |
| 직렬화 / JSON Schema | `serde`, `serde_json`, `schemars` | `aeson`, `aeson-pretty`, `GHC.Generics` `HasJsonSchema` (`TH 0%`) |
| 병렬성 / 동시성 링 | `rayon`, `crossbeam-channel`, `notify` | `parallel`(`Strategies`), `stm`(`TBQueue`/`TVar`), `fsnotify` |
| Vulkan 1.3 / 윈도우 | `ash`, `gpu-allocator`, `winit` | `vulkan` (런타임 동적 로딩), 순수 Haskell `L1VramPool`, `sdl2` (`flag`) |
| glTF / PNG / CLI | `gltf`, `image`, `clap` | `aeson`+`bytestring` glTF 2.0 파서, `JuicyPixels`, `optparse-applicative` |
| HTTP / WebSocket (`studio`) | 순수 Rust HTTP/WS | `network` + `bytestring` + `crypton` SHA-1 (RFC 6455 경량 서버) |

---

## 7. 공통 데이터·좌표계 경계 규격 (`ASSET_FORMAT_SPEC.md`)

| 항목 | 규범 값 |
| :--- | :--- |
| **좌표계** | Left-Handed, `+Y Up`, `+Z Forward`, `+X Right` (`Blender RH Z-Up (x,y,z) → (x,z,y)`) |
| **회전 / 깊이 / 와인딩** | Intrinsic `Y-Z-X` Euler, Reversed-Z (`near = 1.0`, `far = 0.0`), Outward `CW`, Column-major `4×4` |
| **정밀도** | CPU(`extractRenderPacket`)에서 `f64`로 `(entity_pos - camera_pos)` 선감산 후 `f32` 변환 (`Camera-Relative`) |
| **스키마 진화** | 동일 `schema_version` 내 Additive-Only (`aeson` 기본 unknown 키 무시, `deny_unknown_fields` 금지) |
