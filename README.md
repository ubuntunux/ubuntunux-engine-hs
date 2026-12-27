# ubuntunux-engine-hs

Rust 레퍼런스 엔진(`ubuntunux-engine`)과 동일한 설계 철학·포맷 계약·검증 기준을 공유하는 **AI-Native Haskell 3D 게임 엔진**입니다. 언어 중립 에셋 계약 및 제작/쿠킹 도구 모음인 [`ubuntunux_asset_manager`](https://github.com/ubuntunux/ubuntunux_asset_manager)를 서브모듈로 마운트하며, 호스트 게임 [`dino-lancer-v`](https://github.com/ubuntunux/dino-lancer-v)를 실전 검증 프로젝트(Living Testbed)로 삼아 단계적으로 구현·고도화합니다.

## 문서
- **[에이전트 작업 규칙 (`AGENTS.md`)](AGENTS.md)** — 4단계 완료 게이트, 6대 핵심 불변식, Haskell 3대 런타임 규약, `ADR-001 ~ ADR-014` 포인터
- **[아키텍처 설계서 (`docs/ARCHITECTURE.md`)](docs/ARCHITECTURE.md)** — 3-Project 통합 구조, 4계층 10-패키지 토폴로지, `Cabal`/`GHC 9.14.2` 폴백 정책, 5대 기술 난점 해법
- **[상세 구현 계획서 (`docs/IMPLEMENTATION_PLAN.md`)](docs/IMPLEMENTATION_PLAN.md)** — Step 0 툴체인 세팅 ~ Phase 6 및 크로스-엔진 에셋 호환 검증 게이트

## 핵심 설계 축
- **GHC & 빌드 정책:** 표준 `Cabal 3.16.1.0` (`cabal.project` + `cabal.project.freeze`, `TemplateHaskell 0%`). **`GHC 9.14.2` 확정** (`allow-newer: 0`, 폴백 후보: `9.12.5` → `9.10.3`).
- **현재 상태 (Step 0 ~ Phase 6 패키지 구현·게이트 통과, 일부 기능은 라이브러리 수준 / 게임 통합은 Phase 7):** 4계층 10-패키지(`ubx-core-{ids,math,schema}`, `ubx-sim-world`, `ubx-sim-kits`, `ubx-render`, `ubx-runtime`, `ubx-pipeline`, `ubx-cli`, `game-next`) 패키지 구현 및 정적·자동 게이트 통과 (`fourmolu`/`hlint`/`-Wall -Werror` 경고 0, 호스트 `dino-lancer-v` 통합 `48/48` 단위 테스트 · `30/30` 러너 · `verify_engine.py` `3/3` PASS, `85 .hs` / `12,696 LOC`, 최대 `530 LOC`, `TH 0%`, `unsafePerformIO 0%`, **VVL `0/0`**). Rust `ubuntunux-engine`과 단일 메시+텍스처 무변환 로드·렌더(`0.051 ms`, VVL `0/0`) 검증 완료. 실행 경로 통합 및 계측 정직화는 [`docs/IMPLEMENTATION_PLAN.md`](docs/IMPLEMENTATION_PLAN.md) Phase 7에서 진행합니다.
- **6대 불변식 + Haskell 3대 런타임 규약:** `World-as-Value`(`IO 0%`), `StrictData`/`NFData`, Non-Moving Concurrent GC, 제로-할당 2-Frame 렌더 링, 결정론적 `parallelGatherApply`, 전 모듈 `≤ 600 LOC`.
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

## 목표 워크스페이스 구조 (Phase 0-A ~ Phase 6)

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
