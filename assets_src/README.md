# ubuntunux-engine-hs `assets_src/`

- **Blender `.blend` 소스:** `assets_src/blender/` (익스포트 대상은 `ubuntunux_asset_manager/blender_addon_v2.asset_layer.LayerExportContext`가 `assets/` 내부로만 격리, `ADR-012`)
- **SuperCollider `.scd` 및 `.bank.json` 레시피:** `assets_src/audio/` (템플릿: `../ubuntunux_asset_manager/tools/audio/templates/_template_nrt.scd`, `ADR-013`)
- **공용 오디오 규칙:** 3D 원샷 SFX는 드라이(dry) 출력을 유지하고, `--allow-tonal`은 `vocal`/`ui`에만 허용합니다.
