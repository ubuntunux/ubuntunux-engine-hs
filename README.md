# ubuntunux-engine-hs

Rust 레퍼런스 엔진(`ubuntunux-engine`)과 동일한 설계 철학·포맷 계약·검증 기준을 공유하는 **AI-Native Haskell 3D 게임 엔진**입니다. 언어 중립 에셋 계약 및 제작/쿠킹 도구 모음인 [`ubuntunux_asset_manager`](https://github.com/ubuntunux/ubuntunux_asset_manager)를 서브모듈로 마운트하며, 호스트 게임 [`dino-lancer-v`](https://github.com/ubuntunux/dino-lancer-v)를 실전 검증 프로젝트(Living Testbed)로 삼아 단계적으로 구현·고도화합니다.

## 문서
- **[에이전트 작업 규칙 (`AGENTS.md`)](AGENTS.md)** — 4단계 완료 게이트, 6대 핵심 불변식, Haskell 3대 런타임 규약, `ADR-001 ~ ADR-014` 포인터
- **[아키텍처 설계서 (`docs/ARCHITECTURE.md`)](docs/ARCHITECTURE.md)** — `v2.5`: 3-Project 통합 구조, 4계층 10-패키지 토폴로지, `Hybrid G-Buffer Deferred + Indirect + Bindless + Dual-Res TAAU+RCAS`, `StoneAge` 10대 그래픽스 패리티 매핑표, `ADR-001 ~ ADR-014`
- **[상세 구현 계획서 (`docs/IMPLEMENTATION_PLAN.md`)](docs/IMPLEMENTATION_PLAN.md)** — `v2.5`: Step 0 ~ Post-Phase 6-B 기반 완료 감사표 & **Phase 7-A ~ Phase 10-C (15개 서브-Phase: `FullGraphicsRuntime` + `dlv-app` 풀스택 포함) 로드맵**

## 핵심 설계 축
- **GHC & 빌드 정책:** 표준 `Cabal 3.16.1.0` (`cabal.project` + `cabal.project.freeze`, `TemplateHaskell 0%`). **`GHC 9.14.2` 확정** (`allow-newer: 0`, 폴백 후보: `9.12.5` → `9.10.3`).
- **업스트림/레퍼런스 기준선 (`2026-12-29`):** `RustEngine3D @ 33629d9` · `StoneAge @ d2b7a9ab` · `ubuntunux-engine @ cb9c137` (`GoldenHammer @ abb9e6e` 풀스택 완료) · `ubuntunux_asset_manager @ 3f27f99` (**51종 셰이더 · `export_anim.py` · `core_schema/src/anim.rs` 완료**).
- **진행 현황 (Step 0 ~ Post-Phase 6-B 완료 + `Phase 7-A`·`7-B`·`7-C`·`7-D` 완료 + Type-First 선행작업 완료):** `Phase 7-A`(Dual-Res/Aliasing/Dedicated Transfer/AOV) + `Phase 7-B`(`14/14` 셰이더, `Bindless`, `1,024` Indirect `0.865 ms`, 4-MRT `G-Buffer`) + `Phase 7-C`(`8+1` 셰이더 `≤ 32B`, 4데칼 `SSIM 0.9867`, 128라이트 `SSIM 0.8627`, `GTAO`/`SSR`/`SSGI`/동적 IBL `1.085 ms`, `repeat SSIM 1.0`) + **`Phase 7-D`**(`11+1` 셰이더 `≤ 64B`, `deferred_atmo_ready`, Bruneton 3-LUT Sky/3D Froxel Fog/FFT Ocean/Water·Waterfall/Stylized FX `0.948 ms`, `repeat 1.0`, `twilight 0.5701`, `night 0.3690`, `fog 0.4569`) + **Type-First 선행작업**(`RenderResourceId` 닫힌 ADT, `AGENTS.md` §1.5 2-Stage Spec-First 규칙) 완료(`9 suites / 61 tests`, `137 .hs / 27,871 LOC`, `verify_engine.py 7/7`, `quick --static 38/38`, **VVL `0/0`**). *(Windows `.exe` 크로스 빌드만 `x86_64-w64-mingw32-ghc` 미설치로 제외)*
- **다음 로드맵 (`v2.5` `Phase 7-A ~ Phase 10-C`, 15개 서브-Phase):** `Dual-Res RenderGraph`, `Hybrid 4-MRT G-Buffer Deferred + Hi-Z Indirect + Bindless + MaterialData SSBO`, Slang 서피스 7종, `Decal`/`CSM`/`DPSM`/`GTAO`/`SSR`/`SSGI`/동적 IBL, Compute `Bruneton Sky`/`Froxel Fog`/`FFT Ocean`·통합 `Water`/`Waterfall`, `TAAU+RCAS`(`Upscaler`)/`Bokeh DoF`/`Motion Blur`/`Bloom`/`God-Rays`/`AgX`·`ACES`+`32³` LUT/`16-Bit Retro`, `1.0x` 네이티브 UI/디버그 와이어 & `SceneLoader`, 분리형 공유 `.gltf` 애니 & Layer 1 `Ubx.Sim.Kits.Anim`, 8-bin SAH `SpatialBvh`/`MotorKinematic`/`HitQuery`, `CosmeticWorld` GPU 파티클/`SDL.Audio`/`SDL.Input.GameController`, `.scenario` v2/`PersistenceStore`/`DebugConsoleOverlay`/`PipelinedTwoFrameRing` 완성 후 **`Phase 10-A`(`dlv-cli phase10-sandbox`) → `Phase 10-B`(`FullGraphicsRuntime` + `present_srgb` + `full_gfx/` 35종 SPIR-V) → `Phase 10-C`(`dlv-app` 풀스택 통합 + `onPreRender`/`TextInput` 훅 + `deploy.py`)**를 통과해 즉시 본편 제작에 돌입합니다.
- **6대 불변식 + Haskell 3대 런타임 규약:** `World-as-Value`(`IO 0%`), `StrictData`/`NFData`, Non-Moving Concurrent GC, 제로-할당 2-Frame `StorableFrameRing`, 결정론적 `parallelGatherApply`, 전 모듈 `≤ 600 LOC`.
- **공용 에셋 파이프라인 (`ADR-014`):** `ubuntunux_asset_manager`의 쿠커·익스포터·오디오 파이프라인을 공유하고, Haskell 런타임은 `ASSET_FORMAT_SPEC.md` 읽기·검증 계약만 구현해 Rust 엔진과 에셋 100% 상호 포팅성을 보장합니다.

## 클론 및 공용 에셋 파이프라인 (`ubuntunux_asset_manager`)

```bash
git clone --recurse-submodules https://github.com/ubuntunux/ubuntunux-engine-hs.git
# 이미 클론한 경우
git submodule update --init --recursive
```

- **레이어 매니페스트 (`ADR-012`):** [`asset_layer.json`](asset_layer.json) (`kind: "engine"`, `mounts: assets -> assets, shaders -> ubuntunux_asset_manager/shaders`).
- **Blender 익스포터 (`blender_addon_v2`):** `assets_src/`의 `.blend`에서 익스포트하면 `LayerExportContext`가 `assets/` 내부로만 출력합니다.
- **폐루프 프로시저럴 오디오 (`ADR-013`):**
  ```bash
  cargo build --release --manifest-path ubuntunux_asset_manager/Cargo.toml -p forge_cli
  python3 ubuntunux_asset_manager/tools/audio/sc_pipeline.py bank \
    --spec assets_src/audio/<bank_id>.bank.json --out-logical assets/audio
  python3 ubuntunux_asset_manager/tools/audio/audit_audio.py --project-root .
  ```
- **크로스-언어 골든 픽스처 검증:**
  ```bash
  ubuntunux_asset_manager/target/release/forge_cli verify-golden --spec-dir ubuntunux_asset_manager/spec
  python3 ubuntunux_asset_manager/spec/verify_cross_lang.py --spec-dir ubuntunux_asset_manager/spec
  ```

## 워크스페이스 구조 (기반 구현 완료 → `v2.5` Phase 7~10 확장 예정)

```text
ubuntunux-engine-hs/
├── cabal.project / cabal.project.freeze
├── asset_layer.json              # ADR-012 엔진 레이어 매니페스트
├── ubuntunux_asset_manager/      # 공용 서브모듈 (spec, shaders, forge_cli, blender_addon_v2, tools/audio, studio_web)
├── assets/ & assets_src/         # 엔진 기본 에셋 9종 & 저작 소스
├── docs/                         # ARCHITECTURE.md, IMPLEMENTATION_PLAN.md
└── packages/
    ├── ubx-core-ids/             # Layer 0: Handle, AssetGuid, Pure BLAKE3
    ├── ubx-core-math/            # Layer 0: LH Y-Up, Reversed-Z, Camera-Relative
    ├── ubx-core-schema/          # Layer 0: 27종 DTO, Generic JsonSchema, VirtualAssetIo
    ├── ubx-sim-world/            # Layer 1: Hybrid SimWorld, 8-Phase Schedule, FlightRecorder
    ├── ubx-sim-kits/             # Layer 1: Spatial, Pure Physics/Ragdoll, Nav, Motor(+InputHold), AgentAI, PlaytestEval, UiCore
    ├── ubx-render/               # Layer 2: Vulkan 1.3, RenderGraph, LookDevPostFx, Flipbook, Font, Filmstrip
    ├── ubx-runtime/              # Layer 2: Layered VFS/UBPK/TLS 1.3/4-Lane, Watcher, LiveLink, Studio WS, Audio, Net
    ├── ubx-pipeline/             # Layer 3: Layered AssetDb/DAG/UBPK, forge_cli 브릿지, Cook3d
    ├── ubx-cli/                  # Layer 3: engine_cli 1:1 서브커맨드
    └── game-next/                # Layer 3: 범용성 교차 검증 슬라이스
```

## 라이선스

BSD 2-Clause License — [LICENSE](LICENSE)
