"""Build default engine-layer assets under `ubuntunux-engine-hs/assets/` via Blender 5.3.1 (`ADR-012`).

Run headlessly:
  /snap/bin/blender --background --factory-startup --python-exit-code 1 \
    --python ubuntunux-engine-hs/tools/build_engine_assets_blender.py
"""

from __future__ import annotations

import json
from pathlib import Path
import sys

ENGINE_ROOT = Path(__file__).resolve().parent.parent
ASSET_MANAGER_ROOT = ENGINE_ROOT / "ubuntunux_asset_manager"
sys.path.insert(0, str(ASSET_MANAGER_ROOT))

import bpy  # type: ignore
from blender_addon_v2.asset_layer import LayerExportContext
from blender_addon_v2.export_fx import export_fx_json
from blender_addon_v2.export_mesh import export_mesh_gltf
from blender_addon_v2.export_model import export_model_json


def reset_scene() -> None:
    bpy.ops.wm.read_factory_settings(use_empty=True)


def make_default_material() -> object:
    mat = bpy.data.materials.new(name="engine_default_lit")
    mat.use_nodes = True
    bsdf = mat.node_tree.nodes.get("Principled BSDF")
    if bsdf:
        bsdf.inputs["Base Color"].default_value = (0.72, 0.72, 0.74, 1.0)
        bsdf.inputs["Roughness"].default_value = 0.6
        bsdf.inputs["Metallic"].default_value = 0.0
    return mat


def prepare_and_export(obj, name: str, logical_path: str, ctx: LayerExportContext) -> dict:
    from mathutils import Vector  # type: ignore

    obj.name = name
    obj.data.materials.append(make_default_material())
    bpy.ops.object.transform_apply(location=True, rotation=True, scale=True)
    bpy.context.view_layer.update()

    # Align pivot cleanly at bottom-center (0, 0, 0) (Blender Z-up).
    pts = [obj.matrix_world @ Vector(c) for c in obj.bound_box]
    xs, ys, zs = [p.x for p in pts], [p.y for p in pts], [p.z for p in pts]
    cx, cy, z0 = (min(xs) + max(xs)) * 0.5, (min(ys) + max(ys)) * 0.5, min(zs)
    for v in obj.data.vertices:
        v.co.x -= cx
        v.co.y -= cy
        v.co.z -= z0
    obj.data.update()

    if len(obj.data.uv_layers) == 0:
        obj.data.uv_layers.new(name="UVMap")

    info = export_mesh_gltf(obj, ctx.export_path(logical_path))
    assert info["gltf_exists"] and info["bin_exists"], f"export failed for {name}: {info}"
    assert info["health"]["ok"], f"health check failed for {name}: {info['health']}"
    return info


def main() -> None:
    ctx = LayerExportContext.from_path(Path(__file__))
    assert ctx.layer.kind == "engine", f"expected engine layer, got {ctx.layer.kind}"

    reset_scene()
    bpy.ops.mesh.primitive_cube_add(size=1.0, location=(0.0, 0.0, 0.5))
    cube_info = prepare_and_export(
        bpy.context.active_object, "unit_cube", "assets/meshes/engine/unit_cube.gltf", ctx
    )

    reset_scene()
    bpy.ops.mesh.primitive_uv_sphere_add(segments=16, ring_count=8, radius=0.5, location=(0.0, 0.0, 0.5))
    sphere_info = prepare_and_export(
        bpy.context.active_object, "unit_sphere", "assets/meshes/engine/unit_sphere.gltf", ctx
    )

    reset_scene()
    bpy.ops.mesh.primitive_plane_add(size=10.0, location=(0.0, 0.0, 0.0))
    plane_info = prepare_and_export(
        bpy.context.active_object, "ground_plane", "assets/meshes/engine/ground_plane.gltf", ctx
    )

    matinst_payload = {
        "material_name": "slang/passes/static_pbr",
        "material_parameters": {},
        "dummy_placeholder": False,
        "exporter": "blender_addon_v2",
        "shader": "passes/static_pbr",
    }
    matinst_path = Path(ctx.export_path("assets/material_instances/engine/default_lit.matinst"))
    matinst_path.write_text(json.dumps(matinst_payload, indent=2) + "\n", encoding="utf-8")

    model_info = export_model_json(
        "unit_cube",
        "assets/meshes/engine/unit_cube.gltf",
        [
            {
                "slot": "body",
                "material_path": "assets/material_instances/engine/default_lit.matinst",
            }
        ],
        [{"shape": "box", "extents": [0.5, 0.5, 0.5], "layer": "static"}],
        [],
        None,
        ctx.export_path("assets/models/engine/unit_cube.model"),
    )

    fx_info = export_fx_json(
        "default_impact",
        {
            "rate_per_sec": 30.0,
            "burst_count": 16,
            "lifetime_sec": 0.4,
            "initial_speed_mps": 4.0,
            "color_start_rgba": [0.95, 0.95, 0.95, 1.0],
            "color_end_rgba": [0.6, 0.6, 0.6, 0.0],
            "emissive_intensity": 1.0,
        },
        ctx.export_path("assets/effects/engine/default_impact.fx"),
    )

    for logical in (
        "assets/meshes/engine/unit_cube.gltf",
        "assets/meshes/engine/unit_cube.bin",
        "assets/meshes/engine/unit_sphere.gltf",
        "assets/meshes/engine/unit_sphere.bin",
        "assets/meshes/engine/ground_plane.gltf",
        "assets/meshes/engine/ground_plane.bin",
        "assets/material_instances/engine/default_lit.matinst",
        "assets/models/engine/unit_cube.model",
        "assets/effects/engine/default_impact.fx",
    ):
        owner = ctx.require(logical)
        assert owner == "ubuntunux-engine-hs", f"unexpected owner {owner} for {logical}"

    summary = {
        "layer_id": ctx.layer.layer_id,
        "meshes": 3,
        "matinsts": 1,
        "models": 1,
        "effects": 1,
        "tri_counts": {
            "unit_cube": cube_info["health"]["metrics"]["triangle_count"],
            "unit_sphere": sphere_info["health"]["metrics"]["triangle_count"],
            "ground_plane": plane_info["health"]["metrics"]["triangle_count"],
        },
        "model_bytes": model_info["bytes"],
        "fx_bytes": fx_info["bytes"],
    }
    print("ENGINE_EXPORT_SUMMARY:" + json.dumps(summary))


if __name__ == "__main__":
    main()
