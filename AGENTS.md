# ubuntunux-engine-hs 에이전트 작업 규칙 (`AGENTS.md`)

이 저장소는 Rust 레퍼런스 엔진(`ubuntunux-engine`)과 동일한 설계 철학·에셋 계약·검증 기준을 갖는 **AI-Native Haskell 3D 게임 엔진**입니다. 모든 작업은 아래 **4단계 완료 게이트**와 **6대 핵심 불변식**, **Haskell 실시간 3대 런타임 규약**을 반드시 준수합니다.

상세 설계 및 로드맵 기준 문서:
- 아키텍처 설계서: [`docs/ARCHITECTURE.md`](docs/ARCHITECTURE.md) (`ADR-001 ~ ADR-014`)
- 상세 구현 계획서: [`docs/IMPLEMENTATION_PLAN.md`](docs/IMPLEMENTATION_PLAN.md)
- 공용 에셋 포맷 명세: [`ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md`](ubuntunux_asset_manager/spec/ASSET_FORMAT_SPEC.md)

---

## 0. 업스트림 및 Rust 레퍼런스 대조 게이트 (Pre-Port Audit)

`ubuntunux-engine-hs`는 `ubuntunux-engine` (Rust)과 **기능·CLI·에셋 포맷·검증 게이트 대칭**을 유지합니다.

1. **읽기 전용 레퍼런스 원칙:**
   - `/mnt/Workspace/GoldenHammer/ubuntunux-engine`, `/mnt/Workspace/GoldenHammer`, `/mnt/Workspace/StoneAge`는 **읽기 전용 레퍼런스 및 픽스처**로만 참조하며 절대 수정하지 않습니다.
2. **이식 전 재분석:**
   - 새 Phase나 모듈을 구현하기 전에 대응 Rust 크레이트(`sim_world`, `sim_kits`, `engine_render`, `engine_runtime`, `engine_cli`) 및 `ubuntunux_asset_manager/spec/` 최신 상태를 확인합니다.
   - 스키마나 포맷 차이가 발견되면 `docs/ARCHITECTURE.md`와 `docs/IMPLEMENTATION_PLAN.md`를 먼저 동기화한 뒤 코드를 작성합니다.
- **현재 감사 기준선 (`2026-12-29`, `v2.5`):** `RustEngine3D @ 33629d9` (`67,081 LOC`) · `StoneAge @ d2b7a9ab` (`175,566 LOC`) · `ubuntunux-engine @ cb9c137` (`GoldenHammer @ abb9e6e` 풀스택 완료) · `ubuntunux_asset_manager @ 3f27f99` (51종 셰이더 · `export_anim.py` · `core_schema/src/anim.rs` 완료)

3. **공용 에셋 매니저 단일 원천 (`ADR-014`) & 동기화 게이트:**
   - `ubuntunux_asset_manager/`는 언어 중립 공용 서브모듈입니다. 쿠커·익스포터·오디오 파이프라인을 Haskell로 중복 재작성하지 않고 `forge_cli` 및 Python 도구를 그대로 공유하며, Haskell 런타임은 `ASSET_FORMAT_SPEC.md`의 읽기·검증 계약만 구현합니다.
   - 수정/셰이더 추가 전 반드시 [`ubuntunux_asset_manager/AGENTS.md`](ubuntunux_asset_manager/AGENTS.md) §0에 따라 호스트 루트에서 `python3 scripts/audit_submodule_sync.py --fetch --strict`를 통과시키고, 기존 공용 셰이더 바인딩/레이아웃을 덮어쓰지 않고 **Additive-Only**로 확장하며 **`ubuntunux_asset_manager` → `ubuntunux-engine-hs` → `dino-lancer-v`** 상향(Bottom-Up) 순서로 반영합니다.

---

## 1. 작업 완료 4단계 게이트 (Mandatory Task Completion Gate)

모든 구현/수정 작업은 완료 보고 전 반드시 아래 4단계를 순서대로 통과해야 합니다.

1. **의도 대조 & 정적 검증 (Static Verification)**
   - 아래 6대 불변식(`≤ 600 LOC`, `TemplateHaskell 0%`, `unsafePerformIO` 금지, Layer 0/1 순수성 등)을 변경 코드와 대조합니다.
   - 코드 구현이 시작된 시점부터 아래 정적 게이트를 경고 0건·실패 0건으로 통과시킵니다 (호스트 게임 루트에서 `audit_metric_literals.py`·`audit_spec_stubs.py`·`audit_invariants.py` 병행):
     ```bash
     fourmolu --mode check packages
     hlint packages
     cabal test all --enable-tests --ghc-options="-Wall -Werror"
     ```
     (`audit_spec_stubs.py`는 `TODO(spec)` / `error "TODO|FIXME|unimplemented|not implemented|stub"` / 타입 증인(`undefined :: T`) 외 맨몸 `undefined` 잔존 `0건`, `audit_invariants.py`는 `≤ 600 LOC`·`TH`/`QuasiQuotes 0%`·허용 외 `OPTIONS_GHC` 차단·계층 FFI/순수성 경계를 강제합니다.)
2. **실행 / 플레이 테스트 (Phase-Appropriate Playtest)**
   - 단위 테스트만으로 끝내지 않고 현재 Phase에 맞는 실제 CLI/오프스크린/필름스트립/실입력 워치독 검증을 수행합니다.
   - **Phase 0-A:** `ubx-cli dump-schemas`, `headless-sim`, `verify-golden-cross` (`BLAKE3` 결정론 및 `golden_fixtures/` 바이트 호환).
   - **Phase 0-B ~ Phase 4:** `ubx-cli offscreen-shot` (PNG + 2D `EntityId` BBox JSON + Vulkan Validation Layer 에러/경고 `0/0`), `capture-filmstrip`, `atlas`, `livelink-test`, `audit_audio.py`.
   - **Phase 5 ~ Phase 6 / Post-Phase 6-B:** 인터랙티브 실행, 4-Lane 스트레스, 2/3인 Co-op UDP 롤백, `studio --self-test`, `game-next verify-e2e`, `TLS 1.3` 루프백, `metric_integrity`, Rust `ubuntunux-engine` 교차 에셋 호환 테스트.
   - **Phase 7-A ~ Phase 10-C (`v2.5` 프로덕션 엔진 · `FullGraphicsRuntime` · 풀스택 완료선):** `Dual-Res RenderGraph`, `Hybrid 4-MRT G-Buffer Deferred + Hi-Z Indirect + Bindless + MaterialData SSBO`, Slang 서피스 7종, `Decal`/`CSM`/`DPSM`/`GTAO`/`SSR`/`SSGI`/동적 IBL, Compute `Bruneton Sky`/`Froxel Fog`/`FFT Ocean`·통합 `Water`/`Waterfall`, `TAAU+RCAS`(`Upscaler`)/`Bokeh DoF`/`Motion Blur`/`Bloom`/`God-Rays`/`AgX`·`ACES`+`32³` LUT/`16-Bit Retro`, `1.0x` 네이티브 UI/디버그 와이어 & `SceneLoader`, 분리형 공유 `.gltf` 애니 & Layer 1 `Ubx.Sim.Kits.Anim`, 8-bin SAH `SpatialBvh`/`MotorKinematic`/`HitQuery`, `CosmeticWorld` GPU 파티클/`SDL.Audio`/`SDL.Input.GameController`, `.scenario` v2/`PersistenceStore`/`DebugConsoleOverlay`/`PipelinedTwoFrameRing`, **`Phase 10-A`(`dlv-cli phase10-sandbox`) → `Phase 10-B`(`FullGraphicsRuntime` + `present_srgb` + `full_gfx/` 35종 SPIR-V) → `Phase 10-C`(`dlv-app` 풀스택 + `onPreRender`/`TextInput` 훅 + `deploy.py` `full_graphics_enabled`/`phase10_stack_active`)** (**VVL `0/0`**).
   - 모든 검증 산출물은 Git 무시 대상인 로컬 `tmp/<YYYYMMDD_HHMMSS>_<tag>/`에 보관하고, `ubuntunux_asset_manager/tools/cleanup_tmp_runs.py`로 자동 정리합니다(기본: `7일` / `20개` / `500 MB`, 최소 `1개` 유지).
3. **변경 점검 · 문서 국소 동기화 · 커밋 초안 작성 (`git commit` / `git push` 직접 실행 금지)**
   - 코딩 시 대형 마크다운 대신 호스트의 `python3 scripts/dump_api_header.py --scope engine` (또는 `--package ...`) 자동 시그니처 헤더를 우선 참조합니다.
   - 설계(`What`) 또는 마일스톤 서브-Phase 완료 상태가 바뀐 경우에만 **모든 검증 통과 후 맨 마지막에 1회**, 관련 섹션만 국소 패치합니다(일상 작업에서 변동 `LOC`/테스트 수 하드코딩 갱신 면제).
   - `git status` 및 `git diff --stat`으로 의도하지 않은 변경이나 임시 파일 혼입 여부를 점검합니다.
   - **에이전트는 절대 직접 `git commit` 또는 `git push`를 실행하지 않습니다.**
   - **engine, asset-manager, game project 저장소 상관없이 여러 저장소를 함께 수정한 경우에도 통합된 단일 커밋 메시지 초안(Conventional Commit 제목 + 핵심 불릿 3~5줄) 1개만 남깁니다.** (커밋과 push는 사용자가 직접 수행합니다.)
4. **마일스톤 브리핑 (Review Briefing)**
   - 클릭 가능한 파일 링크, 핵심 계약·불변식, 정적/실행 검증 실측 수치, 제안 커밋 메시지 초안을 간결하게 보고합니다.

---

## 1.5 Type-First 3-진입 파이프라인 (2-Stage Spec-First) & 로드맵 보호 원칙

별도의 비실행 슈퍼 헤더 파일로 이중 관리(Drift)하지 않고, **실행 가능한 Haskell 소스(`.hs`) 자체의 강타입 시그니처/ADT + 호스트 `scripts/dump_api_header.py` 자동 추출 헤더**를 단일 진실 원천으로 운용합니다.

1. **현 로드맵 보호 원칙:** 현재 진행 중인 **`Phase 7-E ~ Phase 10-C` 완주**가 최우선입니다. 완료된 `Phase 0 ~ Phase 7-D` 모듈은 소급 리팩토링하지 않으며, **신규 Phase 및 본편 도메인 모듈부터** 점진적으로 적용합니다.
2. **3-진입 파이프라인 (`진입 A / B / C`) & `What`/`How` 라우팅:**
   - **진입 A (자연어 요청):**
     - *`What` 변경 (신규 모듈·상태 전이·공개 타입/시그니처 변경):* `dump_api_header.py` 참조 → **Stage 1**(실제 `.hs`에 닫힌 ADT·시그니처·상위 배선 + **`_arg` 접두사** `error "TODO(spec): ..."` 스텁 작성 & `cabal build all --ghc-options="-Wall -Werror"` 통과 → 사용자 리뷰·승인) → **Stage 2**(본문 구현 + 정적/런타임 테스트·피드백 반영) → **맨 끝에 `What` 변경 섹션만 마크다운 1회 국소 패치**.
     - *`How` 전용 소규모 변경 (상수 튜닝·내부 최적화·국소 버그 수정):* **Fast-Path**(Stage 1 생략) → 바로 구현·검증, 마크다운 수정 생략.
   - **진입 B (사용자가 직접 시그니처/ADT 스텁 수정):** `git diff`의 사용자 식별자·타입 변경을 새 설계 의도로 **절대 우선 존중**(옛 이름으로 복원 금지) → 순수 문법·타입 오류만 최소 교정 → 본문 외과적 패치 + 테스트/피드백 루프 → 맨 끝에 `What` 변경 섹션만 마크다운 1회 국소 패치.
   - **진입 C (사용자가 직접 구현 본문 수정):** 오류·정적/런타임 테스트 점검 → `git diff` 기반 `What`/`How` 자동 분기:
     - *`How`만 변경:* 시그니처·마크다운 역반영 생략 후 즉시 종료.
     - *`What` 변경:* 공개 시그니처/export 정합성 점검 → 맨 끝에 마크다운 관련 섹션 1회 국소 패치.
   - **`-Wall -Werror` Stage 1 스텁 관용구:** 미사용 인자 에러(`-Werror=unused-matches`) 재시도를 막기 위해 반드시 `_` 접두사 사용 (`myFunc _a _b = error "TODO(spec): ..."`).
3. **양쪽 엔진 공용 스펙 대비 (`ADR-014`):** `ubuntunux_asset_manager` 공용 계약과 엔진 코어(`ubx-*`) vs 게임 도메인 단방향 경계를 엄격히 유지하여 향후 `ubuntunux-engine`(Rust)과의 공용 계약화 가능성을 보존합니다.

---

## 2. 6대 핵심 아키텍처 불변식 & Haskell 3대 런타임 규약

### 6대 핵심 불변식
1. **무전역 & 강타입 핸들 안전성:** `unsafePerformIO` 전역 `IORef`/`MVar` 로케이터 금지. `type role Handle nominal` 팬텀 `newtype Handle a = Handle Word64` (`idx :: Word32`, `gen :: Word32`) 및 128-bit BLAKE3 `AssetGuid` 사용. `Ptr`/`Foreign` FFI는 Layer 2(`ubx-render`, `ubx-runtime` 오디오 코덱) 내부 경계 모듈에만 한정합니다.
2. **World-as-Value & 엄격한 Sim/IO 분리:** Layer 0(`ubx-core-*`)과 Layer 1(`ubx-sim-*`) 타입에는 `IO`가 물리적으로 존재하지 않습니다(GPU·파일·시계·네트워크 의존성 `0%`). 전 모듈에 `StrictData` + 핵심 수치 `UNPACK` + `NFData`를 적용해 Lazy Thunk 누수를 차단합니다.
3. **CPU-First Spatial Authority:** GPU 높이맵 캡처 의존 없이 `.hfield` (`hole_mask` 포함) + 평탄화 `CollisionBvh` 사이드카 위에서 헤드리스 시뮬레이션·네비게이션·카메라 충돌이 동일하게 동작합니다.
4. **단일 진실 스키마 & Additive-Only (`TemplateHaskell 0%`):** `TemplateHaskell`을 전면 금지하고 `GHC2024` + `GHC.Generics` + `OverloadedRecordDot`만으로 `aeson` 직렬화(알 수 없는 키 무시)와 Draft 2020-12 `JsonSchema` 27종 이상을 단일 ADT에서 동시 생성합니다.
5. **선언형 Dual-Res RenderGraph & `.spv`/`.reflect.json` 소비 (`v2.5`):** Vulkan 1.3(`DynamicRendering`, `Synchronization2`, `TimelineSemaphore`, `Hybrid 4-MRT G-Buffer Deferred + Reversed-Z + Camera-Relative + Hi-Z GPU-Driven Indirect Draw + Bindless Set 0 + MaterialData SSBO + Forward Translucent`) 런타임은 `forge_cli cook-shd`가 출력한 `.spv`와 `.reflect.json`만 소비해 파이프라인 레이아웃을 구성합니다(`push_constant ≤ 128B`, `mat3` 16B 정렬 검증).
6. **소형 파일(`≤ 600 LOC`) & 4계층 단방향 DAG:** 모든 `.hs` 모듈은 `600줄 이하`를 유지하며, `Layer 0 → Layer 1 → Layer 2 → Layer 3` 단방향 패키지 의존성만 허용합니다.

### Haskell 실시간 게임 엔진 3대 런타임 규약
1. **Non-Moving Concurrent GC 고정:** 실행 바이너리(`ubx-cli`, `game-next`, 호스트 게임 앱)는 `-threaded -rtsopts "-with-rtsopts=-N --nonmoving-gc -A32m"`을 기본 적용해 Major GC 프레임 스터터를 억제합니다.
2. **제로-할당 2-Frame 렌더 링:** 정점·65-본 팔레트·인스턴스 행렬은 `Data.Vector.Storable.Mutable` 2-Frame Ring 고정 버퍼에 덮어써 프레임당 힙 할당을 최소화합니다.
3. **결정론적 병렬화 (`parallelGatherApply`):** `parListChunk rdeepseq`로 읽기 전용 병렬 계산 → `(EntityId, Delta)`를 `sortOn fst`로 정규 정렬 → 단일 스레드 `foldl'`로 반영하여 컴파일 타임에 데이터 레이스 `0%`와 병렬/순차 `BLAKE3` 해시 `100%` 일치를 보장합니다.

---

## 3. 확정 툴체인 & ADR 포인터

### GHC · 빌드 도구 정책
- **빌드 도구:** 표준 **`Cabal 3.16.1+` (`cabal.project` + `cabal.project.freeze`, `cabal-version: 3.4` `common` 스탠자)** 고정 (`Stack` 미사용).
- **GHC 버전 폴백 정책:** **`GHC 9.14.2` (`base-4.22`, `GHC2024`, latest)를 1순위로 시도**하되, 핵심 패키지(`vulkan`, `sdl2`, `JuicyPixels`, `fsnotify` 등)에서 해결하기 어려운 호환성 문제가 발생하면 **`GHC 9.12.5` → `GHC 9.10.3` (`recommended`)** 순으로 단계적 하위 안정 버전으로 폴백합니다.

### 확정 ADR-001 ~ ADR-014 포인터
- **ADR-001:** 독립 저장소 + `/mnt/Workspace/StoneAge/resources` 및 `/mnt/Workspace/GoldenHammer` **읽기 전용** 참조
- **ADR-002:** SPIR-V 단일 백엔드 (`v2.5` 개정) + Slang-First(`slangc`, G-Buffer 4-MRT/반투명 서피스 및 신규) / Compute·라이팅·LUT·PostFX GLSL(`glslangValidator`) 병행 (`forge_cli cook-shd` 출력 `.spv`+`.reflect.json` 소비)
- **ADR-003:** 순수 Haskell `Vector.Unboxed` 3D 공간 오디오 믹서 + 락프리 SPSC `Vector.Storable.Mutable` PCM 링 + `SDL.Audio` 스테레오 출력(`flag native-window`) + `libvorbis` 메모리 디코더(`flag system-vorbis`) + 하이브리드 `.bank`
- **ADR-004:** 영속 불변 `Columnar Persistent Hybrid SimWorld` (`IntMap` 컬럼 + `TypeRep` 기반 `DynamicColumn` + `-0.0 → +0.0` 정규화 `BLAKE3`)
- **ADR-005:** AI 주도 구현·검증 + 마일스톤 아키텍처 브리핑 & 리뷰
- **ADR-006:** 리소스 제작 3원화(Blender `blender_addon_v2` / 스키마 JSON + 웹 `Data Atlas` / 선언형 `UiCore`) 및 4계층 10-패키지 토폴로지
- **ADR-007:** 네이티브 Vulkan 1.3 우선 + `VirtualAssetIo`(`Network.TLS`/OpenSSL 3.0.15 TLS 1.3 + `crypton` Ed25519 + `BLAKE3` + Data-Only) + UDP `(Tick, PlayerId, InputFrame)` 롤백 경계
- **ADR-008:** Hybrid `SimWorld` + 3단 결정론 멀티스레딩(`StorableFrameRing` + `parallelGatherApply` + Dedicated Transfer `VkQueue`) + **`Hybrid 4-MRT G-Buffer Deferred (Reversed-Z, Camera-Relative) + Hi-Z Indirect + Bindless Set 0 + MaterialData SSBO + Slang 서피스 7종 + Deferred Decal + Compute GTAO/SSR/SSGI + 동적 큐브맵 IBL + Compute Bruneton Sky + Froxel Fog + Compute FFT Ocean/통합 Water·Waterfall + Dual-Res TAAU+RCAS(Upscaler) + Bokeh DoF/Motion Blur/CoD Tent Bloom/God-Rays/AgX·ACES+32³ LUT/Outline/16-Bit Retro + Forward Translucent`** + 6대 범용 NPC AI + 5장르 공통 규약
- **ADR-009:** 고정 8페이즈 `SimPlugin`/`SimSchedule`, `BehaviorRegistry` 전략 핫스왑, 선언형 `RenderFeature` 노드, 세대 캐시형 `TuningParam a`
- **ADR-010:** 3계층 스트리밍 캐시(`L3 Disk CAS` ↔ `L2 Epoch 큐` ↔ `L1 VRAM 블록 서브할당 풀 + Mip-Tail-First DDS`) + 4-Lane 로딩(바닥 안전 락) + 무튀김 LOD(`SSE ±10%`, `STBN`, `CDLOD`, `LOD0..3`/`HLOD`/Impostor)
- **ADR-011:** AI 자가 검증 · 감각/재미 텔레메트리(`ImpactSync`, `LocomotionFeel`, `FunProxyReport`) · `TemporalFilmstrip` + 2D BBox · `FlightRecorder` 1틱 시간 여행 Diff · `metric_integrity`
- **ADR-012:** `asset_layer.json` 기반 무복사 `[game, engine]` 오버레이 스택 + `allowed_overrides` + 배포 평탄화 + `blender_addon_v2/asset_layer.py` 익스포트 격리
- **ADR-013:** 폐루프 프로시저럴 오디오(`supercollider-mcp` 오디션 → `.scd` NRT → Python Critic → `.scd` 수정 → `polish_audio` → `forge_cli cook-audio` → `audit_audio.py`)
- **ADR-014:** **`ubuntunux_asset_manager` 공용 서브모듈 단일 원천(Haskell 리더 전용 계약) · 범용 프레임워크 분리 & 프로덕션 파이프라인** — 특정 게임/라이프심 심볼 `ubx-sim-kits` 유입 차단, Layer 1 고정 틱 결정론 `Ubx.Sim.Kits.Anim`, 분리형 공유/리타게팅 `.gltf` 애니 클립(+단일 파일 겸용) & Blender 실계층 추출, `Ubx.Runtime.SceneLoader`
