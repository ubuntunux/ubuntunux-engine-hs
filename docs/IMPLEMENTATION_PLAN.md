# ubuntunux-engine-hs 상세 구현 계획서 (v1.0)

본 문서는 [`ARCHITECTURE.md`](ARCHITECTURE.md)의 **4계층 10-패키지 토폴로지 · `ubuntunux_asset_manager` 리더 전용 계약(`ADR-014`) · 크로스 컴파일 친화 `Cabal` 빌드**를 **Tracer Bullet + Always-Green** 전략으로 구현하기 위한 단계별 계획과 완료 검증 게이트를 정의합니다.

동반 실전 검증 게임(Living Testbed)은 호스트 저장소 **`dino-lancer-v` (초합체! 다이노 랜서 V)**이며, 엔진 Phase 순서에 맞춰 더미 리소스 → 정식 Blender 5.3.1 / SuperCollider NRT 에셋으로 단계적 검증합니다.

---

## 1. 구현 원칙 & 전체 로드맵

- **항상 초록불(Always-Green):** 코드 구현 착수 이후 모든 단계는 `fourmolu --mode check packages`, `hlint packages`, `cabal test all --enable-tests --ghc-options="-Wall -Werror"` 경고/실패 `0건`, 전 `.hs` 파일 `≤ 600 LOC`를 만족해야 합니다.
- **크로스-엔진 에셋 무변환 호환:** 모든 에셋·`game_data`·`asset_layer.json`은 `ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md`를 따르며, Rust `ubuntunux-engine`에서도 그대로 로드·렌더링되어야 합니다.
- **양쪽 문서 동시 갱신:** 각 Phase 완료 시 본 문서/`ARCHITECTURE.md`/`README.md`와 호스트 게임 `dino-lancer-v` 문서를 함께 갱신합니다.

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
```

---

## 2. Step 0: 개발 환경 및 GHC 툴체인 구성

- **목표:** `ghcup` 기반 표준 `Cabal` 멀티 패키지 환경을 준비하고 GHC 버전을 확정합니다.
- **실행 절차 (확정 폴백 정책):**
  1. `ghcup install cabal 3.16.1.0 && ghcup set cabal 3.16.1.0` (또는 최신 권장안)
  2. `ghcup install ghc 9.14.2 && ghcup set ghc 9.14.2`로 **1순위 시도**.
  3. 핵심 의존성(`vulkan`, `aeson`, `crypton`, `tls`, `sdl2`, `JuicyPixels`, `fsnotify`, `stm`, `parallel`) 대상 `cabal build all --dry-run` 수행.
  4. `base < 4.22` 단순 상한은 `allow-newer`로 최소 해소하되, 실제 API/컴파일러/바인딩 호환 결함이 발생하면 즉시 **`GHC 9.12.5`** → **`GHC 9.10.3` (`recommended`)** 순으로 폴백 후 `cabal.project.freeze` 생성.
  5. `fourmolu`, `hlint` 설치 확인.
  6. `cargo build --release --manifest-path ubuntunux_asset_manager/Cargo.toml -p forge_cli` 빌드 확인.
- **완료 게이트:** `ghc --version`, `cabal --version`, `fourmolu --version`, `hlint --version`, `forge_cli verify-golden --spec-dir ubuntunux_asset_manager/spec`, `python3 ubuntunux_asset_manager/spec/verify_cross_lang.py` 모두 PASS.

---

## 3. Phase별 구현 항목 및 완료 검증 게이트

### Phase 0-A: 순수 커널 · `Columnar Persistent SimWorld` · `ubx-cli`
- **패키지:** `ubx-core-ids`, `ubx-core-math`, `ubx-core-schema`, `ubx-sim-world` 최소판, `ubx-cli` (`dump-schemas`, `headless-sim`, `verify-golden-cross`).
- **핵심 구현:**
  - `Handle a` (`type role Handle nominal`), `HandleArena`, 128-bit `AssetGuid`, 순수 Haskell `BLAKE3`.
  - LH Y-Up, Intrinsic Y-Z-X Euler, Reversed-Z 투영, `Camera-Relative` `f64 → f32`, `SeededRng`.
  - `GHC.Generics` 기반 `HasJsonSchema` (`TH 0%`) + `AssetLayerManifest` (`asset_layer.json`) 파서 + `VirtualAssetIo` 추상 경계.
  - `IntMap` 코어 컬럼 + `TypeRep` 기반 `DynamicColumn` 영속 불변 `SimWorld` (`O(1)` 구조 공유 `clone`/`snapshot`/`restore`/`dryRun`, `-0.0 → +0.0` 정규화 `BLAKE3`).
- **Exit Gate:**
  - `fourmolu`/`hlint`/`-Wall -Werror` 경고 `0건`, 전 `.hs` `≤ 600 LOC`.
  - `50 액터 × 10,000틱` 쌍둥이 `BLAKE3` 해시 바이트 단위 일치.
  - `ubx-cli verify-golden-cross`로 `ubuntunux_asset_manager/spec/golden_fixtures/` 전 항목 호환 통과.

### Phase 0-B: `.spv`+`.reflect.json` 로더 · 헤드리스 Vulkan 1.3 · `Runner`
- **패키지:** `ubx-render` 최소판, `ubx-runtime` 최소판(`AssetLayerStack`, `Runner`, 5단계 `ShutdownController`, `FlightRecorder`), `tools/build_engine_assets_blender.py` 실행(엔진 기본 에셋 9종 생성).
- **핵심 구현:**
  - `forge_cli cook-shd` 출력 `.spv` + `.reflect.json` 소비(PushConstant `≤ 128B`, `mat3` 정렬 확인, 별도 SPIR-V 리플렉터 미구현).
  - Vulkan 1.3 (`DynamicRendering`, `Synchronization2`), `148B` DX10 `.dds`/`.gltf+.bin` 로더(`VirtualAssetIo` 경유), `GpuProfiler`, PNG 리드백, 2D `EntityId` 스크린 BBox 역매핑.
  - 5단계 생명주기(`initializing → running → draining → shutting_down → terminated` + `SIGINT`/`ESC`/`Q`).
- **Exit Gate:**
  - 오프스크린 PNG 시각 검증 + 2D BBox JSON(`visible: true`) + GPU 타임스탬프 JSON 출력.
  - **Vulkan Validation Layer(VVL) 에러 `0` / 경고 `0`**.

### Phase 1 (`1-A` / `1-B` / `1-C`): 레이어 `AssetDb` · 보안 VFS/4-Lane · `Data Atlas` · 핫리로드
- **1-A (`AssetDb` & 보안 VFS):** 병렬 `BLAKE3` 스캐너, 역참조 DAG(`--impact`), `crypton` Ed25519 서명, `allowed_overrides` 엄격 검사(`ubx-cli asset-layers --strict`), 서명 `UBPK` v1 패커/프로바이더, `L3DiskCache`(순수 Haskell LZ4/Zstd + 핀 LRU/LFU), 순수 Haskell `tls >= 2.0` TLS 1.3 전용 CDN 캐시, STM `FourLaneLoader` + Placeholder 원자적 스왑.
- **1-B (쿠킹 브릿지 & MCP):** `ubx-pipeline`에서 `forge_cli` (`cook-tex`, `cook-audio`, `cook-shd`, `mcp-asset` 8도구) 및 `sc_pipeline.py bank`/`audit_audio.py` (`ADR-013`) 연동 확인.
- **1-C (시각화 & 핫리로드):** `ubuntunux_asset_manager/tools/visualize_data.py` 연동 `ubx-cli atlas`, `fsnotify` 기반 `< 300ms` `AutoCookWatcher`(`--watch-layers`) + 무중단 텍스처/셰이더/데이터 핫리로드, `3×4` `TemporalFilmstrip` (`wireframe_bbox`/`entity_id_mask`/`depth`/`lit` AOV).
- **Exit Gate:** `StoneAge/resources` 읽기 전용 1만+ 파일 고속 스캔, TLS 1.3 변조/압축폭탄 차단 테스트 통과, `asset-layers --strict` 깨진 참조 `0` / 비허용 덮어쓰기 `0`, 핫리로드 `< 300ms`, `3×4` 필름스트립 시각 확인(VVL `0/0`).

### Phase 2: 순수 CPU `ubx-sim-kits` · `Local`/`Input Hold` 카메라 리그 · 시간 여행 디버거
- **패키지:** `ubx-sim-world` 확장(8페이즈 `SimPlugin`/`SimSchedule`, `BehaviorRegistry`, 세대 캐시 `TuningParam a`, `RelationTable`, `CosmeticWorld`, `parallelGatherApply`), `ubx-sim-kits`.
- **핵심 구현:**
  - `Spatial` (`.hfield` Hole Mask, `CollisionBvh`, `ChunkCoord`, `WorldCellStreamer` 바닥 안전 락).
  - `Physics` (순수 Haskell 결정론적 복합 콜리전, CCD, 60틱 본-캡슐 히트박스 리와인드, 적응형 12-iter PBD 래그돌 — `C FFI 0%`).
  - `Navigation` (`NavGrid`, A*, `NAV_ISLAND_DETECTED`, `FlowField`, Boids).
  - `Motor` (6-DoF 쿼터니언, 코요테/선입력, `SpringArmCamera`, **호스트 게임 검증 요구 반영: 시네마틱 컷 급전환 대응 `Local` 기체 기준 제어 및 `0.4~0.6s Input Hold` 방향 벡터 캐싱 리그**).
  - `AgentAi` 6대 모듈(`Dna`, `Synapse`/`LTP`, `SelfMonitor`, `Volition`, `Utility`/`PlayPattern`/`Wardrobe`, `Mind`/`Storylet`/`Somatic`).
  - `ScenarioCoop` (타임라인 트랙 및 다자간 협동 입력 슬롯), `ReplayDebug` (1틱 컴포넌트 Diff), `PlaytestEval` (4종 `PersonaPlaytestBot`, `ImpactSync`, `LocomotionFeel`, `FunProxyReport`).
- **Exit Gate:** `50 NPC × 100,000틱` 병렬/순차 `BLAKE3` 100% 일치, 카메라 급전환 직후 `LocomotionFeel` 방향 이탈 스파이크 `0건`, `ImpactSync ≤ 16.67ms`, 의도 주입 버그 1틱 정확 격리(`bug_isolated_exact_tick: true`).

### Phase 3: 선언형 `RenderGraph` · 특촬/클린 `LookDevPostFx` · Zero-Pop LOD · 65-Bone 소켓
- **핵심 구현:**
  - 11개 `RenderFeature` 선언형 `RenderGraph`(서브-ms 컴파일, 자동 `Synchronization2` 배리어, Transient 앨리어싱, 토글 시 패스 컬링), `L1VramPool`, 공용 13모듈 셰이더 스위트(8 Slang + 5 GLSL) 연동.
  - `SSE ±10%` + `STBN` 디더 + `CDLOD`, `Cook3d`(`LOD0..3`/`HLOD`/Octahedral Impostor), 65-Bone 스키닝/MasterPose/동적 본 소켓, `SSIM` 계측기.
  - **호스트 게임 검증 요구 반영:**
    - `Sprite2d` 내 **12~15fps 시간 양자화 플립북 VFX** 지원(게임플레이 60fps와 완전 분리).
    - `LookDevPostFxSettings` Additive 파라미터 확장: **`필름/특촬 모드`(4000K 할로겐 색온도·할레이션·35mm 필름 그레인·틸트시프트 DoF·플래시 감소 클램프)** ↔ **`클린 3D 미니어처 모드`** 실시간 토글.
- **Exit Gate:** 13모듈 리플렉션 진단 `0건`, 반복 골든 `SSIM = 1.0000`, 필름/클린 토글 및 소켓 스왑 `SSIM` 변화 실측, **VVL `0/0`**.

### Phase 4: Blender 5.3.1(`blender_addon_v2`) 연동 · `ingest-raw` · `LiveLink`
- **핵심 구현:** `ubx-cli ingest-raw` (정규화 + 4방향 `1.75m` 턴어라운드 시트 PNG), `Ubx.Runtime.LiveLink` TCP NDJSON 서버(`object_transform_update`, `light_update`, `fx_param_update`, `asset_exported` 실시간 반영).
- **Exit Gate:** 4방향 턴어라운드 PNG 시각 확인(VVL `0/0`), Live-Link 왕복 수 ms 이내, 호스트 게임 정식 5종 에셋 및 SC NRT `.bank` `audit_audio.py` PASS.

### Phase 5: `UiCore` · 한글 TTF 아틀라스 · 3D 공간 오디오 · 2-Frame Ring · 4-Lane 스트레스 & 워치독
- **핵심 구현:**
  - `UiCore` (2-Pass 레이아웃, 둥근 부모 `ClipMask`, 9-Slice, 게임패드/마우스 포커스, `queryUiTree`).
  - FreeType2(`FT_New_Memory_Face`, `flag freetype-font`) 한글 TTF 4× 슈퍼샘플 + S-커브 LUT 동적 폰트 아틀라스.
  - 순수 Haskell 3D 공간 오디오 믹서 + `libvorbis`(`flag system-vorbis`) `.bank`/`.ogg` VFS 디코더 + 무전 밴드패스 필터 옵션.
  - STM `TwoFrameRenderRing` + Dedicated Transfer Queue, UDP `(Tick, PlayerId, InputFrame)` 롤백 어댑터(최대 3인 Co-op 대응) & 보안 업로드 검증기, `PlaytestWatchdog`.
- **Exit Gate:** 4-Lane 스트레스(`floor_falls: 0`, `transfer_stall_ms: 0.0`, `ram_backpressure_violations: 0`), UDP 롤백 트리거 성공, 한글 UI 시각 확인, 실행 앱 `60+ fps`(Non-Moving GC 스파이크 억제) 및 **VVL `0/0`**.

### Phase 6 & Post-Phase 6: `studio_web` WS · `game-next` · 크로스-엔진 호환 · `deploy.py`
- **핵심 구현:**
  - 경량 HTTP + RFC 6455 WebSocket `StudioServer` (`ubuntunux_asset_manager/studio_web/index.html` 서빙, `TuningStore` 세대 카운터 실시간 동기화).
  - `packages/game-next` 범용성 버티컬 슬라이스 (`verify-e2e`).
  - **`ubuntunux-engine`(Rust) ↔ `ubuntunux-engine-hs`(Haskell) 교차 에셋 호환 검증:** 양쪽이 동일 `asset_layer.json`, `.gltf`, `.dds`, `.hfield`, `.bank`, `UBPK`, `golden_fixtures/`를 변환 없이 상호 로드·렌더링.
  - 통합 검증 러너(`tools/verify_engine.py`, `run_test.sh`, `cleanup_tmp_runs.py` 자동 정리) 및 Windows/Linux 크로스 빌드 `deploy.py` 검증.
- **Exit Gate:** `ubx-cli studio --self-test` WebSocket 왕복 성공, `game-next verify-e2e` 통과, 크로스-엔진 에셋 상호 로드 PASS, **VVL `0/0`**.
