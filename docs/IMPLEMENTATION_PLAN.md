# ubuntunux-engine-hs 상세 구현 계획서 (v1.0)

본 문서는 [`ARCHITECTURE.md`](ARCHITECTURE.md)의 **4계층 10-패키지 토폴로지 · `ubuntunux_asset_manager` 리더 전용 계약(`ADR-014`) · 크로스 컴파일 친화 `Cabal` 빌드**를 **Tracer Bullet + Always-Green** 전략으로 구현하기 위한 단계별 계획과 완료 검증 게이트를 정의합니다.

동반 실전 검증 게임(Living Testbed)은 호스트 저장소 **`dino-lancer-v` (초합체! 다이노 랜서 V)**이며, 엔진 Phase 순서에 맞춰 더미 리소스 → 정식 Blender 5.3.1 / SuperCollider NRT 에셋으로 단계적 검증합니다.

---

## 1. 구현 원칙 & 전체 로드맵

- **항상 초록불(Always-Green):** 코드 구현 착수 이후 모든 단계는 `fourmolu --mode check packages`, `hlint packages`, `cabal test all --enable-tests --ghc-options="-Wall -Werror"` 경고/실패 `0건`, 전 `.hs` 파일 `≤ 600 LOC`를 만족해야 합니다.
- **크로스-엔진 에셋 무변환 호환:** 모든 에셋·`game_data`·`asset_layer.json`은 `ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md`를 따르며, Rust `ubuntunux-engine`에서도 그대로 로드·렌더링되어야 합니다.
- **양쪽 문서 동시 갱신:** 각 Phase 완료 시 본 문서/`ARCHITECTURE.md`/`README.md`와 호스트 게임 `dino-lancer-v` 문서를 함께 갱신합니다.
- **측정 정직성:** 실측 표기는 실행 경로에서 계산된 값만 허용하며, 고정값·합성 입력은 명시한다.

```mermaid
flowchart LR
    S0["Step 0: Toolchain (GHC 9.14.2 -> 9.12.5)"] --> P0A["Phase 0-A: Pure Kernel & CLI"]
    P0A --> P0B["Phase 0-B: SPIR-V .reflect.json & Vulkan 1.3"]
    P0B --> P1["Phase 1: Layered AssetDb, VFS, Atlas, HotReload"]
    P1 --> P2["Phase 2: Pure CPU sim-kits & Replay Debug"]
    P1 --> P3["Phase 3: RenderGraph, Tokusatsu/Clean PostFX"]
    P2 --> P4["Phase 4: Blender v2, Live-Link & SC NRT Audio"]
    P3 --> P4
    P4 --> P5["Phase 5: UiCore, Korean Font, 3D Audio, Watchdog"]
    P5 --> P6["Phase 6: studio_web WS, game-next & Cross-Engine"]
    P6 --> P7["Phase 7: 게임 통합 & 실측 정직화"]
```

---

## 2. Step 0: 개발 환경 및 GHC 툴체인 구성 (**완료**)

- **확정 결과:** `GHC 9.14.2` (`allow-newer: 0`), `Cabal 3.16.1.0`, `fourmolu 0.21.1.0`, `HLint v3.10`, `forge_cli` 릴리스 빌드 완료 및 `cabal.project.freeze` 생성.
- **완료 게이트 결과:** `forge_cli verify-golden` & `python3 ubuntunux_asset_manager/spec/verify_cross_lang.py` PASS (`shaders_checked: 2`, `dds: 16x16 BC7 sRGB`, `hfield_sample_1_5: 3.0`, `ubpk_entries: 2`).

---

## 3. Phase별 구현 항목 및 완료 검증 게이트

### Phase 0-A: 순수 커널 · `Columnar Persistent SimWorld` · `ubx-cli` (**완료**)
- **패키지:** `ubx-core-ids`, `ubx-core-math`, `ubx-core-schema`, `ubx-sim-world` 최소판, `ubx-cli` (`dump-schemas`, `headless-sim`, `verify-golden-cross`, `asset-layers`).
- **핵심 구현:**
  - `Handle a` (`type role Handle nominal`), `HandleArena`, 128-bit `AssetGuid`, 순수 Haskell `BLAKE3`.
  - LH Y-Up, Intrinsic Y-Z-X Euler(역분해 검증 포함), Reversed-Z 투영, `Camera-Relative` `f64 → f32`, `SeededRng`.
  - `GHC.Generics` 기반 `HasJsonSchema` (`TH 0%`, 코어 12종) + `AssetLayerManifest` (`asset_layer.json`) 파서 + `VirtualAssetIo` 추상 경계.
  - `IntMap` 코어 컬럼 + `TypeRep` 기반 `DynamicColumn` 영속 불변 `SimWorld` (`O(1)` 구조 공유 `clone`/`snapshot`/`restore`/`dryRun`, `-0.0 → +0.0` 정규화 `BLAKE3`).
- **Exit Gate (실측):**
  - `fourmolu`/`hlint`/`-Wall -Werror` 경고 `0건`, 전 `.hs` `≤ 600 LOC`(최대 `388 LOC`), `TH 0%`, `unsafePerformIO 0%`.
  - `ubx-core-ids` 5/5, `ubx-core-math` 4/4, `ubx-core-schema` 4/4, `ubx-sim-world` 2/2 PASS.
  - `50 액터 × 10,000틱` 쌍둥이 `BLAKE3` 일치 (`89.3 ms`, `12b71fa1d526bd3de4db4c62158a6f546e5a421bcc634f687e5ae15b801baab7`).
  - `ubx-cli verify-golden-cross` PASS (`dds 16×16 DXGI 99`, `hfield` 보간+홀마스크, `ubpk_entries: 2`).

### Phase 0-B: `.spv`+`.reflect.json` 로더 · 헤드리스 Vulkan 1.3 · `Runner` (**완료**)
- **패키지:** `ubx-render` 최소판(`Vk/{Context,Resources,Pipeline,Offscreen,Swapchain}`), `ubx-runtime` 최소판(`LayerVfs`, `Shutdown`), `tools/build_engine_assets_blender.py` 실행(엔진 기본 에셋 3메시 + 재질/모델/FX 생성).
- **핵심 구현:**
  - `forge_cli cook-shd` 출력 `.spv` + `.reflect.json` 소비(PushConstant `≤ 128B`, `mat3` 정렬 확인, 별도 SPIR-V 리플렉터 미구현).
  - Vulkan 1.3 (`DynamicRendering`, `Synchronization2`), `.gltf+.bin` 로더(`VirtualAssetIo` 경유), GPU 타임스탬프, PNG 리드백, 2D `EntityId` 스크린 BBox 역매핑, SDL2 스왑체인(`flag native-window`).
  - 5단계 생명주기(`PhaseInitializing → PhaseRunning → PhaseDraining → PhaseShuttingDown → PhaseTerminated`).
- **Exit Gate (실측):**
  - `ubx-cli offscreen-shot`: `640×360`, `1 draw / 12 tris`, `0.044 ms` (`NVIDIA GeForce RTX 4080 SUPER`), `forge_cli_cooked_spirv`, **VVL `0/0`**.
  - 호스트 게임 `dino-lancer-v` 통합 검증(`./run_test.sh --profile full --static`) **13/13 PASS**, `dlv-app` headless/windowed 5단계 안전 종료 & **VVL `0/0`**.

### Phase 1 (`1-A` / `1-B` / `1-C`): 레이어 `AssetDb` · 보안 VFS/4-Lane · `Data Atlas` · 핫리로드 (**완료 (앱 핫리로드 반영 제외)**)
- **구현 완료:** `ubx-runtime` (`Lz4`, `SecurityCache`/`L3DiskCache`/`TLS 1.3`/`Ed25519`, `FourLane`, `Watcher`), `ubx-pipeline` (`AssetDb`/DAG/Ed25519/Rollback, `UbpkPack`, `ForgeBridge`), `ubx-render` (`Filmstrip` `4×3` AOV), `ubx-cli {asset-db-scan, pack-ubpk, watch-smoke, atlas}`.
- **Exit Gate (실측):** `ubx-runtime-test` 6/6, `ubx-pipeline-test` 4/4 PASS, `StoneAge/resources` 500파일 읽기 전용 `BLAKE3` 스캔, `TLS 1.3` 정책 검증·LZ4 폭탄·Ed25519 변조 차단 PASS, `watch-smoke` fsnotify 감지 `0.284 ms`, `4×3` 필름스트립 `0.0164 ms`/VVL `0/0`.
- **미달 / 이관:** 실행 앱 에셋 재업로드 미구현(`dlv-app` 핫리로드 세대 `0`, → 7-E). `TLS 1.3`은 정책·파라미터 검증만 수행(실 네트워크 스트리밍 미구현 → 7-G).

### Phase 2: 순수 CPU `ubx-sim-kits` · `Local`/`Input Hold` 카메라 리그 · 시간 여행 디버거 (**부분 완료(라이브러리 수준)**)
- **구현 완료:** `ubx-sim-world` (`Ubx.Sim.Schedule`: 8페이즈 `SimPhase`, `SimPlugin`, `BehaviorRegistry`, 세대 캐시 `TuningParam`, `RelationTable`, `CosmeticWorld`, `parallelGatherApply`), `ubx-sim-kits` 8모듈(`Spatial`, `Physics`, `Navigation`, `Motor`/`CameraCutInputHold`, `AgentAi`, `ScenarioCoop`, `ReplayDebug`, `PlaytestEval`), `ubx-cli parallel-sim`.
- **Exit Gate (확인됨):** `ubx-sim-world-test` 3/3, `ubx-sim-kits-test` 6/6 PASS, `50×1,000틱` 병렬/순차 `BLAKE3` 일치(`af81fdab...`), `Input Hold` 단위 로직(컷 이탈 `0`).
- **미달 / 이관:** `PlaytestEval`의 페르소나 결과·`ImpactSync`는 고정값, `ReplayDebug` CLI는 합성 문자열 타임라인 비교, `sim-balance`는 합성 난수 공식, 물리·내비·래그돌 게임 미연결 → 7-A, 7-D.

### Phase 3: 선언형 `RenderGraph` · 특촬/클린 `LookDevPostFx` · Zero-Pop LOD · 65-Bone 소켓 (**부분 완료(라이브러리 수준)**)
- **구현 완료:** `ubx-render` (`RenderGraph` 11피처/자동 배리어/`L1VramPool`/`SSE ±10%` `ZeroPopLod`, `Skinning` 65-Bone/소켓, `SpriteFlipbook` 12~15fps 양자화, `LookDevPostFx` 필름↔클린/Wang 해시 그레인/플래시 클램프/`SSIM`), `ubx-cli cook-shd-suite`.
- **Exit Gate (확인됨):** `ubx-render-test` 5/5 PASS, `13` `.reflect.json` 진단 `0건`, CPU 포스트FX `SSIM` 실측(`golden_ssim: 1.0`, `film_vs_clean_ssim: 0.974~0.975`, `socket_swap_ssim: 0.977~0.988`), 유기적 35mm 그레인 시각 확인, **VVL `0/0`**.
- **미달 / 이관:** `RenderGraph.compileRenderGraph`는 Vulkan 실행 미연결(실제 패스는 `static_pbr` 1개, aliasing 수는 `length active - 3` 임의 공식), `Skinning`은 소켓 변환 계산만, `SpriteFlipbook`은 양자화 함수만, 포스트FX는 CPU 오프스크린 전용 → 7-A, 7-C, 7-G.

### Phase 4: Blender 5.3.1(`blender_addon_v2`) 연동 · `ingest-raw` · `LiveLink` (**완료(에셋 제작·LiveLink 서버) / 게임 반영 미완**)
- **구현 완료:** `ubx-cli ingest-raw` (4방향 `1.75m` 턴어라운드 시트 PNG), `Ubx.Runtime.LiveLink` TCP NDJSON 서버(`object_transform_update`, `light_update`, `fx_param_update`, `asset_exported`), **`Ubx.Core.Schema.Gltf` 멀티-primitive 병합 수정**.
- **Exit Gate (확인됨):** `42/42` 단위 테스트, `27/27` 러너 PASS, `75 .hs`/`10,395 LOC`(최대 `518 LOC`), 4방향 턴어라운드 PNG 시각 확인(`0.012 ms`, **VVL `0/0`**), Live-Link 4메시지 왕복, Rust `engine_cli --strict` `entry_count: 60`/깨진 참조 `0`, `audit_audio.py` `banks=4 failed=0`.
- **미달 / 이관:** 단일 메시 렌더러(`Vk/Offscreen.hs` VB/IB 1개)로 멀티 메시 씬 미지원, `.scene`/`.hfield`/`.scenario`/`.fx`/`.model` 런타임 소비 코드 없음, LiveLink 메시지 씬 반영 없음 → 7-B, 7-E.

### Phase 5: `UiCore` · 한글 TTF 아틀라스 · 3D 공간 오디오 · 2-Frame Ring · 4-Lane 스트레스 & 워치독 (**부분 완료(라이브러리 수준)**)
- **구현 완료:** `Ubx.Sim.Kits.UiCore`(2-Pass/둥근 `ClipMask`/9-Slice/포커스/`queryUiTree`), `Ubx.Render.Font` + `cbits/ubx_ft_shim.c`(`flag freetype-font`, `FT_New_Memory_Face` 4× S-커브 LUT), `Ubx.Runtime.Audio` + `cbits/ubx_vorbis_shim.c`(`flag system-vorbis`, 3D 패닝/1970s 무전 필터), `Ubx.Runtime.{RenderRing, NetRollback, Watchdog}`.
- **Exit Gate (확인됨):** `47/47` 단위 테스트, `28/28` 러너 PASS, `freetype2_memory_4x_scurve`(`59` 글리프), `libvorbis` `12,352`샘플(`44100 Hz`), 한글 UI/CRT 합성 PNG(CLI 오프스크린) 시각 확인, UDP 3인 루프백 롤백 `tick 114`/오버사이즈·잘못된 플레이어 차단, `dlv-app --mode windowed` 30프레임 5단계 안전 종료(`OutcomeOngoing`), **VVL `0/0`**.
- **미달 / 이관:** 워치독 fps/프레임 시간/`floor_falls`는 고정값, `rrsTransferStallMs`는 측정 코드 없음(항상 0), 4-Lane 스트레스는 요청 2건, 오디오 장치 출력 없음, `dlv-app`에 UI·폰트·오디오 미통합 → 7-A, 7-C, 7-E, 7-F.

### Phase 6 & Post-Phase 6: `studio_web` WS · `game-next` · 크로스-엔진 호환 · `deploy.py` (**부분 완료**)
- **구현 완료:** `Ubx.Runtime.StudioServer`(경량 HTTP/1.1 + RFC 6455 WS, `studio_web/index.html` 서빙), `ubx-cli studio --self-test`, `packages/game-next`(`verify-e2e`), `tools/verify_engine.py`, 호스트 `dino-lancer-v/deploy.py`(결정론적 `dist/DinoLancerV.zip`, 사전 컴파일 SPIR-V).
- **Exit Gate (확인됨):** `48/48` 단위 테스트, `30/30` 통합 러너 PASS(`tmp/20261228_030428_audit/summary.json`), `verify_engine.py` `3/3` PASS, `85 .hs`/`12,696 LOC`(최대 `530 LOC`, `TH 0%`, `unsafePerformIO 0%`), `studio --self-test` WS 왕복(`http_200`, `gen 2`), `game-next` 3패스 `SSIM = 1.0`, Rust `engine_cli offscreen-shot`으로 `dino-lancer-v` 단일 메시+텍스처 무변환 로드·렌더 PASS(`0.051 ms`, VVL `0/0`), `deploy.py` 바이트 동일 SHA-256 `5a894624...` & Linux 압축 해제 실행 PASS(`precompiled_spirv`, **VVL `0/0`**).
- **미달 / 이관:** Studio `reports`는 고정값이며 `set_param` 튜닝 값이 게임에 반영되지 않음, Windows 빌드 미실시(호스트에 `x86_64-w64-mingw32-ghc` 미설치) → 7-A, 7-E, 7-G.

### Phase 7: 게임 통합 & 실측 정직화 (통합 확정 계획)
진행 순서: **7-A → 7-B → 7-C → 7-D → 7-E → 7-F → 7-G** (기존 Phase 1~6 미구현 항목 통합; **Windows `.exe` 크로스 빌드만 `x86_64-w64-mingw32-ghc` 미설치로 제외**). 게임 측 상세 항목은 호스트 [`dino-lancer-v/docs/IMPLEMENTATION_PLAN.md`](../../docs/IMPLEMENTATION_PLAN.md) §4.1을 따릅니다.

- **7-A (계측 정직화 & 제로-할당 렌더 링):**
  - `RenderRing`: monotonic clock `rrsTransferStallMs` 실측 + **`Vector.Storable.Mutable` 2-Frame 고정 버퍼 덮어쓰기 & Async Transfer 제출 경로**(`ARCHITECTURE.md` 규약 충족).
  - `Watchdog`: `sampleFromFrameTimes`(평균 fps·최대·p99) 추가.
  - `StudioServer`: `reports`를 최신 `tmp/<run>/summary.json`·`asset_db.json`·`dlv_lookdev_shot.json`에서 읽고 미존재 시 `null`.
  - `RenderGraph`: aliasing을 리소스 수명 구간 비중첩 분석으로 계산.
  - `PlaytestEval`: 실제 봇 행동 Shannon 엔트로피 & 이벤트 시각 차 `ImpactSync` 계산.
  - `metric_integrity` 러너 연동(`scripts/audit_metric_literals.py`).
  - **Exit Gate:** `metric_integrity` PASS(고정 리터럴 `0`), 실제 시뮬레이션 리플레이 버그 격리, 2-Frame 고정 버퍼 테스트 PASS.
- **7-B (멀티 메시·머티리얼 렌더러 & 전 포맷 런타임 로더 — 완료):**
  - `Ubx.Render.Vk.MeshCache` (`diMeshPath`별 VB/IB 캐시, `.dds` DX10/BC7 실 `vkCmdCopyBufferToImage` 업로드, `L1VramPool` 예산 집행, `mCol3` 실거리 기반 `ZeroPopLod` 히스테리시스).
  - `Ubx.Core.Schema.AssetDocs` (`.scene`/`.matinst`/`.model`/`.fx`/`.hfield` 순수 파서 및 VFS 로더), `parseDdsDx10` 페이로드 보존 수정.
  - **Exit Gate (실측):** `31/31` 러너 PASS(`tmp/20261228_035920_phase7b`), `9 draws / 1,236 tris`, `9/9` BBox `visible`, `0.048 ms`, **VVL `0/0`**, Rust `engine_cli` `ptera_wing`/`kaiju_bargas` 교차 렌더 PASS.
- **7-C (`RenderGraph` 전체 실행 연결 & GPU 패스 — 완료):**
  - `Ubx.Render.Vk.Graph{Assets,Pipes,Exec,OptLand,ExecOpt}` (전 파일 `≤ 598 LOC`), 코어 6패스 + 범용 옵션 4패스 `Synchronization2` 실행, `LookDevComputeParams` CPU 정밀 기준 추가.
  - **Exit Gate (실측):** `32/32` 러너 PASS(`tmp/20261228_041631_phase7c`), `1280×720` **`0.028 ms` GPU / `0.698 ms` wall**, GPU vs CPU PostFX **`SSIM = 0.99995`**, 옵션 4패스(`hiz=4`, ocean/froxel/landscape `true`), **VVL `0/0`**.
- **7-D (도메인 완성 + `Physics`/`Navigation`/`AgentAi` 실연동 — 완료):** `CameraRig`, `MechaSkills`, `EpisodeFlow` 신설(`IO 0%`, `≤ 474 LOC`), CCD/60틱 리와인드/12-iter PBD/`aStarGrid`/`AgentAi`/`BuildingState`+`CosmeticWorld` 실연동, `dlv-domain` **`8/8` PASS**, `ep01_full_episode.json` `BLAKE3` 결정론 일치.
- **7-E (런타임 서비스 통합 — 완료):** `dlv-app` `App/{Audio,Live,Loop,Render,Ui}` 분리, `SDL.openAudioDevice`, `--watch-layers`/`--studio-port`/`--live-link-port`/`--telemetry-out`/`--input-script` 통합.
  - **Exit Gate (실측):** headless **`346.3 fps` / `2.89 ms` CPU / `0.032 ms` GPU**, GC `2회`(5.52 ms), `postfx_film_vs_clean_ssim: 0.994`, windowed 30프레임 5단계 안전 종료, **VVL `0/0`**.
- **7-F (완결 자동 플레이테스트 & 최종 재검증 — 완료 / 사용자 실플레이 대기):** `dlv_app_full_episode`(`ZoneCompleted` / `OutcomeVictory`, 진행 필름스트립 시각 확인), `deploy.py`(`dist/DinoLancerV.zip`, `20,764,551 B`, `precompiled_spirv`, VVL `0/0`).
- **7-G (엔진 확장 기능 완결 — 완료):** `tyranno_lancer_rigged.gltf` + `SkinnedPipeline`(`SSIM=0.8625`, VVL `0/0`), 2-프로세스 UDP 롤백(`rollback_tick: 8`, 해시 수렴), OpenSSL `TLSv1.3` 실전송/`TLS 1.2` 거부(`rc13=0, rc12=1`).
  - 스킨드 PBR(`skinned_pbr.slang`, glTF `JOINTS_0`/`WEIGHTS_0`, `Ubx.Render.Vk.SkinnedPipeline` 65-Bone SSBO) 다중 포즈 렌더·`SSIM`·**VVL `0/0`**.
  - 3인 Co-op 로컬 3슬롯 + 2-프로세스 실제 UDP 롤백 해시 수렴 검증.
  - 실 `TLS 1.3` 루프백 에셋 스트리밍(`openssl` 임시 인증서 + `Network.TLS` 서버/클라이언트, TLS 1.2 와이어 레벨 거부).
  - **제외(환경 불가):** Windows `.exe` 크로스 빌드(`x86_64-w64-mingw32-ghc` 미설치).
