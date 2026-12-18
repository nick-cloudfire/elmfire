#!/usr/bin/env python3
"""
Standalone barrier-file generator.

Given a single GeoTIFF defining the area of interest (its grid, CRS and extent),
rasterise rivers, roads and waterways as barrier widths (m) onto a matching grid.

Rivers
------
Rivers wider than ~30 m come from GRWL (Global River Widths from Landsat,
Allen & Pavelsky 2018, https://doi.org/10.5281/zenodo.1297434), passed with
``--grwl``: each ~30 m centreline segment carries its own measured wetted
width.  OpenStreetMap waterways (below) are used only for rivers GRWL
does not represent, so a GRWL river is never baked in twice:

1. the parts of every OSM water line inside the GRWL channel (half width +
   ``--grwl-tol``) are cut away;
2. what is left of a river / canal (or backup river) is dropped where it never
   strays more than ``--grwl-dedup-dist`` from that channel: the same river,
   digitised more coarsely in OSM (straight chords across meanders).
   Tributaries leave the channel and are kept whole.

Without ``--grwl`` every river gets its nominal OSM class width.

Roads and other waterways
-------------------------
Two data sources are supported (``--source``):

* ``osm``   – fetch roads and waterways on demand from the OpenStreetMap
              Overpass API.  Works anywhere on Earth with no local data; this
              is the default.
* ``local`` – clip from local national datasets.  Uses a primary waterway
              dataset plus a backup river dataset where the primary has no
              coverage.  Suited to offline / HPC runs.

Each road / waterway class has a nominal width.

Unlike the validation pipeline's getBarrierFile.py, this script is not tied to
the per-case folder layout: point it at any raster and it writes a barrier.tif
aligned to that raster.

Output
------
A float32 GeoTIFF on the template grid; pixel value = effective barrier width
in metres (0 where no barrier feature is present); where features overlap the
widest wins.

Every feature is burned in two passes: its width footprint (line buffered by
width/2) in the cells whose centre it covers, so it takes up about its real
width rather than every cell it grazes; and its line in every cell the line
passes through (disable with ``--no-all-touched``), so a barrier narrower than
a cell, or crossing the grid diagonally, stays an unbroken chain of cells.

Usage
-----
    # global, API-driven roads/waterways (default) + GRWL rivers
    python makeBarrierFile.py AREA.tif --grwl grwl.gpkg [-o barrier.tif]

    # local national datasets
    python makeBarrierFile.py AREA.tif --source local --grwl grwl.gpkg \
        [--roads roads.gpkg] [--roads-layer lines] \
        [--water water.gpkg] [--water-layer lines] \
        [--backup-water rivers.gpkg]

``--grwl`` is the merged GeoPackage built by the validation pipeline's
tools/mergeGRWL.py (or any one merged vector file), or the unzipped
GRWL_vector_V01.01 directory of per-tile shapefiles (only the tiles touching
the area are opened).

Data-source and width defaults are read from pipelineConfig.py when it is
importable (i.e. when run from the repo); otherwise pass them explicitly.
"""

from __future__ import annotations

import argparse
import math
import os
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple

import geopandas as gpd
import numpy as np
import pandas as pd
import rasterio
import shapely
from rasterio.features import rasterize
from rasterio.warp import transform_bounds


# ---------------------------------------------------------------------------
# Defaults (overridable on the command line). Pulled from pipelineConfig when
# available so the script "just works" inside the repo.
# ---------------------------------------------------------------------------

def _load_config_defaults() -> dict:
    """Best-effort import of pipelineConfig for sensible defaults."""
    defaults = {
        "roads_gpkg": None,
        "roads_layer": "lines",
        "water_gpkg": None,
        "water_layer": "lines",
        "backup_water_gpkg": None,
        "grwl_path": None,
        "grwl_lake_flags": (0, 2, 3),
        "grwl_match_tol_m": 30.0,
        "grwl_dedup_dist_m": 500.0,
        "grwl_dedup_classes": ("river", "canal"),
        "road_class_field": "highway",
        "water_class_field": "waterway",
        "all_touched": True,
        "dtype": "float32",
        "nodata": -9999.0,
        "backup_width_m": 5.0,
        "backup_match_tol_m": 1.0,
        "road_widths_m": {
            "motorway": 30.0, "trunk": 25.0, "primary": 16.0, "secondary": 12.0,
            "tertiary": 10.0, "residential": 8.0, "service": 6.0, "track": 4.0,
            "path": 2.0,
        },
        "water_widths_m": {
            "river": 30.0, "stream": 6.0, "canal": 10.0, "ditch": 3.0, "drain": 2.0,
        },
        "overpass_url": "https://overpass-api.de/api/interpreter",
        "overpass_timeout": 180,
    }
    # Allow `import pipelineConfig` to resolve relative to the repo root (parent
    # of this script's directory).
    repo_root = Path(__file__).resolve().parent.parent
    if str(repo_root) not in sys.path:
        sys.path.insert(0, str(repo_root))
    try:
        import pipelineConfig as cfg  # type: ignore
    except Exception:
        return defaults

    def g(name, key):
        if hasattr(cfg, name):
            defaults[key] = getattr(cfg, name)

    g("ROADS_GPKG", "roads_gpkg")
    g("ROADS_LAYER", "roads_layer")
    g("WATER_GPKG", "water_gpkg")
    g("WATER_LAYER", "water_layer")
    g("BACKUP_WATER_GPKG", "backup_water_gpkg")
    g("GRWL_PATH", "grwl_path")
    g("GRWL_LAKE_FLAGS", "grwl_lake_flags")
    g("BARRIER_GRWL_MATCH_TOL_M", "grwl_match_tol_m")
    g("BARRIER_GRWL_DEDUP_DIST_M", "grwl_dedup_dist_m")
    g("BARRIER_GRWL_DEDUP_CLASSES", "grwl_dedup_classes")
    g("ROAD_CLASS_FIELD", "road_class_field")
    g("WATER_CLASS_FIELD", "water_class_field")
    g("ALL_TOUCHED", "all_touched")
    g("RASTER_DTYPE", "dtype")
    g("RASTER_NODATA", "nodata")
    g("BARRIER_BACKUP_WATER_WIDTH_M", "backup_width_m")
    g("BARRIER_BACKUP_MATCH_TOL_M", "backup_match_tol_m")
    g("ROAD_WIDTHS_M", "road_widths_m")
    g("WATER_WIDTHS_M", "water_widths_m")
    g("OVERPASS_URL", "overpass_url")
    g("OVERPASS_TIMEOUT_S", "overpass_timeout")
    return defaults


# ---------------------------------------------------------------------------
# ogr2ogr clipping (fast spatial pre-filter of the big national datasets)
# ---------------------------------------------------------------------------

def _ogr2ogr_exists() -> bool:
    try:
        subprocess.run(["ogr2ogr", "--version"], check=True, capture_output=True)
        return True
    except Exception:
        return False


def _clip_with_ogr2ogr(
    template_bounds,
    template_crs,
    in_path: str,
    in_layer: Optional[str],
    out_path: str,
    where: Optional[str] = None,
) -> None:
    if not _ogr2ogr_exists():
        raise RuntimeError(
            "ogr2ogr not found on PATH. Install GDAL (conda gdal) or run from OSGeo4W shell."
        )

    epsg = template_crs.to_epsg()
    spat_srs = ["-spat_srs", f"EPSG:{epsg}"] if epsg else ["-spat_srs", template_crs.to_wkt()]
    spat = [
        "-spat",
        str(template_bounds.left), str(template_bounds.bottom),
        str(template_bounds.right), str(template_bounds.top),
    ]

    cmd = ["ogr2ogr", "-f", "GPKG", out_path, in_path]
    if in_layer:
        cmd.append(in_layer)
    cmd += spat + spat_srs
    if where:
        cmd += ["-where", where]

    if os.path.exists(out_path):
        os.remove(out_path)
    subprocess.run(cmd, check=True)


def _read_and_clip(
    path: str,
    layer: Optional[str],
    crs,
    bounds,
    tmp_dir: Optional[Path] = None,
    where: Optional[str] = None,
) -> gpd.GeoDataFrame:
    """Spatially load *path* restricted to *bounds*.

    The default barrier sources are nationwide datasets (the OSM roads gpkg is
    ~20 GB), so reading the whole file is not viable.  When ogr2ogr is
    available we clip to the template extent first; otherwise we fall back to a
    full read.
    """
    if tmp_dir is not None and _ogr2ogr_exists():
        safe = "".join(c if c.isalnum() else "_" for c in Path(path).stem)
        clip = tmp_dir / f"clip_{safe}.gpkg"
        _clip_with_ogr2ogr(bounds, crs, path, layer, str(clip), where=where)
        if not clip.exists():
            return gpd.GeoDataFrame(geometry=[], crs=crs)
        gdf = gpd.read_file(clip)
    else:
        gdf = gpd.read_file(path, layer=layer) if layer else gpd.read_file(path)
    if gdf.empty:
        return gdf
    return _clip_to_bounds(gdf.to_crs(crs), bounds)


def _clip_to_bounds(gdf: gpd.GeoDataFrame, bounds) -> gpd.GeoDataFrame:
    """Cut features to the template extent (whole ways can run far outside it)."""
    if gdf.empty:
        return gdf
    gdf = gdf.clip(shapely.box(bounds.left, bounds.bottom, bounds.right, bounds.top))
    return gdf[gdf.geometry.notnull() & ~gdf.geometry.is_empty]


# ---------------------------------------------------------------------------
# OpenStreetMap Overpass API (global, no local data)
# ---------------------------------------------------------------------------

def _fetch_osm_overpass(
    crs,
    bounds,
    road_class_field: str,
    water_class_field: str,
    overpass_url: str,
    overpass_timeout: int,
) -> Tuple[gpd.GeoDataFrame, gpd.GeoDataFrame]:
    """Fetch highway + waterway ways from Overpass for the template extent.

    Returns ``(roads, water)`` GeoDataFrames in the template CRS, cut to the
    template extent.  The class tag is stored under *road_class_field* /
    *water_class_field* so the downstream buffer logic is identical to the
    local path.
    """
    import requests  # local import: only needed for the OSM source
    from shapely.geometry import LineString

    # Overpass works in lon/lat (EPSG:4326); densified reprojection of the
    # template bounds avoids clipping the query box for skewed projections.
    west, south, east, north = transform_bounds(
        crs, "EPSG:4326", bounds.left, bounds.bottom, bounds.right, bounds.top,
        densify_pts=21,
    )
    bbox = f"{south},{west},{north},{east}"
    query = (
        f"[out:json][timeout:{int(overpass_timeout)}];"
        "("
        f'way["{road_class_field}"]({bbox});'
        f'way["{water_class_field}"]({bbox});'
        ");"
        "out geom;"
    )

    resp = requests.post(
        overpass_url, data={"data": query}, timeout=overpass_timeout + 30,
        headers={"User-Agent": "elmfire-makeBarrierFile/1.0 (barrier raster generator)"},
    )
    resp.raise_for_status()
    elements = resp.json().get("elements", [])

    road_geoms, road_cls = [], []
    water_geoms, water_cls = [], []
    for el in elements:
        geom = el.get("geometry")
        if not geom or len(geom) < 2:
            continue
        line = LineString([(pt["lon"], pt["lat"]) for pt in geom])
        tags = el.get("tags", {})
        if tags.get(road_class_field):
            road_geoms.append(line)
            road_cls.append(tags[road_class_field])
        elif tags.get(water_class_field):
            water_geoms.append(line)
            water_cls.append(tags[water_class_field])

    def _to_template_crs(geoms, classes, field):
        if not geoms:
            return gpd.GeoDataFrame({field: [], "geometry": []}, geometry="geometry", crs=crs)
        gdf = gpd.GeoDataFrame(
            {field: classes, "geometry": geoms}, geometry="geometry", crs="EPSG:4326",
        )
        return _clip_to_bounds(gdf.to_crs(crs), bounds)

    roads = _to_template_crs(road_geoms, road_cls, road_class_field)
    water = _to_template_crs(water_geoms, water_cls, water_class_field)
    print(f"  Overpass: {len(roads)} road, {len(water)} waterway features.")
    return roads, water


# ---------------------------------------------------------------------------
# GRWL (Global River Widths from Landsat)
# ---------------------------------------------------------------------------

def _grwl_tiles(west: float, south: float, east: float, north: float) -> List[str]:
    """GRWL tile names (4 deg lat x 6 deg lon, e.g. NK10 = 40-44N, 126-120W) covering a lon/lat box."""
    names = []
    for lat0 in range(math.floor(south / 4) * 4, math.ceil(north / 4) * 4, 4):
        hemi, band = ("N", lat0 // 4) if lat0 >= 0 else ("S", -lat0 // 4 - 1)
        for zone in range(int((west + 180) // 6) + 1, int((east + 180) // 6) + 2):
            names.append(f"{hemi}{chr(ord('A') + band)}{min(max(zone, 1), 60):02d}")
    return sorted(set(names))


def _check_grwl_path(path: Path) -> None:
    """Fail loudly on a GRWL path that can't be right (a folder without tiles
    would otherwise just read as "no rivers anywhere")."""
    if not path.exists():
        raise FileNotFoundError(f"GRWL data not found: {path}")
    if path.is_dir() and not any(path.glob("[NS][A-Z][0-9][0-9].shp")):
        gpkgs = sorted(path.glob("*grwl*.gpkg"))
        hint = f"; did you mean {gpkgs[0]}?" if gpkgs else (
            "; pass the merged grwl.gpkg or the unzipped GRWL_vector_V01.01 tile folder")
        raise FileNotFoundError(f"{path} is a folder with no GRWL tile shapefiles (NK10.shp, ...){hint}")


def _read_grwl(
    grwl_path: Path,
    crs,
    bounds,
    margin_m: float,
    lake_flags: Sequence[int],
) -> gpd.GeoDataFrame:
    """GRWL centreline segments around the template (+ margin): columns width_m + geometry."""
    wide = (bounds.left - margin_m, bounds.bottom - margin_m,
            bounds.right + margin_m, bounds.top + margin_m)
    bbox = transform_bounds(crs, "EPSG:4326", *wide, densify_pts=21)
    if grwl_path.is_dir():
        files = [grwl_path / f"{t}.shp" for t in _grwl_tiles(*bbox)]
    else:
        files = [grwl_path]
    parts = [gpd.read_file(f, bbox=bbox) for f in files if f.exists()]  # missing tile = no rivers there
    parts = [p for p in parts if not p.empty]
    if not parts:
        return gpd.GeoDataFrame({"width_m": []}, geometry=[], crs=crs)
    gdf = pd.concat(parts, ignore_index=True)
    cols = {c.lower(): c for c in gdf.columns}  # readme says lakeflag, the files say lakeFlag
    keep = (gdf[cols["lakeflag"]].round().astype(int).isin(list(lake_flags))
            & (gdf[cols["width_m"]] > 0))
    gdf = gdf.loc[keep, [cols["width_m"], "geometry"]].rename(columns={cols["width_m"]: "width_m"})
    return gdf.to_crs(crs)


def _grwl_buffers(grwl: gpd.GeoDataFrame, extra_m: float = 0.0) -> np.ndarray:
    """Each GRWL segment buffered by half its measured width (+ extra_m)."""
    return shapely.buffer(grwl.geometry.values, grwl["width_m"].to_numpy(float) / 2.0 + extra_m)


def _grwl_lines(grwl: gpd.GeoDataFrame) -> Tuple[np.ndarray, np.ndarray]:
    """(segments, measured widths) for _burn."""
    return grwl.geometry.values, grwl["width_m"].to_numpy(float)


def _drop_grwl_rivers(gdf: gpd.GeoDataFrame, channel, near, dedup) -> gpd.GeoDataFrame:
    """Remove the OSM / backup water GRWL already represents.

    channel: GRWL wetted channel + match tolerance; parts inside it are cut away.
    near:    channel + dedup distance; a remaining piece of a row where *dedup*
             is True that lies entirely inside it is the same river digitised
             differently and is dropped.
    """
    if gdf is None or gdf.empty or channel is None:
        return gdf
    geoms = gdf.geometry.values
    dedup = np.asarray(dedup, dtype=bool)
    touched = shapely.intersects(geoms, channel) | (dedup & shapely.intersects(geoms, near))
    if not touched.any():
        return gdf
    out = gdf.copy()
    out.loc[touched, out.geometry.name] = shapely.difference(geoms[touched], channel)
    out["_dedup"] = dedup
    out = out.explode(index_parts=False)
    out = out[~out.geometry.is_empty]
    same_river = out["_dedup"].to_numpy() & shapely.within(out.geometry.values, near)
    return out.loc[~same_river].drop(columns="_dedup")


# ---------------------------------------------------------------------------
# Widths and rasterisation
# ---------------------------------------------------------------------------

_NONE = (np.empty(0, dtype=object), np.empty(0))


def _fixed_width(gdf: gpd.GeoDataFrame, width_m: float) -> Tuple[np.ndarray, np.ndarray]:
    """(lines, widths) giving every feature of gdf the same width."""
    if gdf is None or gdf.empty or width_m <= 0:
        return _NONE
    return gdf.geometry.values, np.full(len(gdf), float(width_m))


def _width_by_class(
    gdf: gpd.GeoDataFrame,
    class_field: str,
    width_map: Dict[str, float],
) -> Tuple[np.ndarray, np.ndarray]:
    """(lines, widths) for the features of a class listed in width_map; others are ignored."""
    if gdf is None or gdf.empty or class_field not in gdf.columns:
        return _NONE
    w = gdf[class_field].astype(str).map(width_map).to_numpy(float)  # NaN for unlisted classes
    keep = ~np.isnan(w)
    return gdf.geometry.values[keep], w[keep]


def _burn(layers, shape, transform, dtype: str, all_touched: bool) -> np.ndarray:
    """Barrier-width raster from [(lines, widths), ...]; the widest feature wins a cell.

    1. footprint (line buffered by width/2): cells whose centre it covers, so a
       43 m river on a 30 m grid takes ~43 m, not the ~85 m of every cell it touches;
    2. the line itself: every cell it passes through (all_touched), so barriers
       narrower than a cell, or running diagonally, have no gaps fire can slip through.
    """
    arr = np.zeros(shape, dtype=dtype)
    geoms = np.concatenate([np.asarray(g, dtype=object) for g, _ in layers])
    widths = np.concatenate([np.asarray(w, dtype=float) for _, w in layers])
    keep = ~shapely.is_missing(geoms) & ~shapely.is_empty(geoms) & (widths > 0)
    if not keep.any():
        return arr
    order = np.argsort(widths[keep], kind="stable")  # rasterize: later overwrites -> widest wins
    geoms, widths = geoms[keep][order], widths[keep][order]
    for shapes, touched in ((zip(shapely.buffer(geoms, widths / 2.0), widths), False),
                            (zip(geoms, widths), all_touched)):
        np.maximum(arr, rasterize(shapes, out_shape=shape, transform=transform, fill=0,
                                  dtype=dtype, all_touched=touched), out=arr)
    return arr


def _backup_rivers_not_in_primary(
    primary: gpd.GeoDataFrame,
    backup: gpd.GeoDataFrame,
    tol_m: float,
) -> gpd.GeoDataFrame:
    """Return backup features with no primary feature within tol_m."""
    if backup is None or backup.empty or primary is None or primary.empty:
        return backup
    near_primary, _ = primary.sindex.query(backup.geometry, predicate="dwithin", distance=float(tol_m))
    return backup[~np.isin(np.arange(len(backup)), near_primary)].copy()


# ---------------------------------------------------------------------------
# Core
# ---------------------------------------------------------------------------

def make_barrier_file(
    template_tif: Path,
    output_tif: Path,
    *,
    source: str = "osm",
    roads_gpkg: Optional[str] = None,
    roads_layer: Optional[str] = None,
    water_gpkg: Optional[str] = None,
    water_layer: Optional[str] = None,
    backup_water_gpkg: Optional[str] = None,
    grwl_path: Optional[str] = None,
    grwl_lake_flags: Sequence[int] = (0, 2, 3),
    grwl_match_tol_m: float = 30.0,
    grwl_dedup_dist_m: float = 500.0,
    grwl_dedup_classes: Sequence[str] = ("river", "canal"),
    overpass_url: str = "https://overpass-api.de/api/interpreter",
    overpass_timeout: int = 180,
    road_class_field: str = "highway",
    water_class_field: str = "waterway",
    road_widths_m: Optional[Dict[str, float]] = None,
    water_widths_m: Optional[Dict[str, float]] = None,
    backup_width_m: float = 5.0,
    backup_match_tol_m: float = 1.0,
    all_touched: bool = True,
    dtype: str = "float32",
    nodata: float = -9999.0,
    overwrite: bool = False,
) -> Path:
    road_widths_m = road_widths_m or {}
    water_widths_m = water_widths_m or {}
    if source == "local" and not roads_gpkg and not water_gpkg:
        raise RuntimeError("source=local requires at least one of --roads / --water.")
    grwl_dir = Path(grwl_path).expanduser() if grwl_path else None
    if grwl_dir is not None:
        _check_grwl_path(grwl_dir)   # before any (slow) download

    if output_tif.exists() and not overwrite:
        print(f"  Skipped — {output_tif} already exists (use --overwrite to replace).")
        return output_tif

    with rasterio.open(template_tif) as src:
        meta = src.meta.copy()
        transform = src.transform
        crs = src.crs
        shape = (src.height, src.width)
        bounds = src.bounds

    if crs is None:
        raise ValueError(f"Template raster has no CRS: {template_tif}")
    if crs.is_geographic:
        raise ValueError(
            f"Template CRS is geographic (degrees) for {template_tif}. "
            "Barrier buffering requires a projected CRS (metres)."
        )

    roads = gpd.GeoDataFrame(geometry=[], crs=crs)
    water = gpd.GeoDataFrame(geometry=[], crs=crs)
    backup = gpd.GeoDataFrame(geometry=[], crs=crs)

    if source == "osm":
        roads, water = _fetch_osm_overpass(
            crs, bounds, road_class_field, water_class_field,
            overpass_url, overpass_timeout,
        )
        # OSM waterways already cover the backup-river classes globally, so no
        # separate backup dataset is needed in this mode.
    elif source == "local":
        backup_path = Path(backup_water_gpkg) if backup_water_gpkg else None
        has_backup = backup_path is not None and backup_path.exists()
        with tempfile.TemporaryDirectory(prefix="barrier_clip_") as td:
            tmp_dir = Path(td)
            if roads_gpkg:
                roads = _read_and_clip(
                    str(roads_gpkg), roads_layer, crs, bounds, tmp_dir,
                    where=f"{road_class_field} IS NOT NULL",
                )
            if water_gpkg:
                water = _read_and_clip(
                    str(water_gpkg), water_layer, crs, bounds, tmp_dir,
                    where=f"{water_class_field} IS NOT NULL",
                )
            if has_backup:
                backup = _read_and_clip(str(backup_path), None, crs, bounds, tmp_dir)
        backup = _backup_rivers_not_in_primary(water, backup, backup_match_tol_m)
    else:
        raise ValueError(f"Unknown source {source!r} (expected 'osm' or 'local').")

    # GRWL rivers at their measured width; OSM / backup water only where GRWL
    # does not represent the river.  Rivers just outside the area still decide
    # what inside it is a GRWL river, hence the margin.
    grwl = gpd.GeoDataFrame({"width_m": []}, geometry=[], crs=crs)
    if grwl_dir is not None:
        grwl = _read_grwl(grwl_dir, crs, bounds, grwl_dedup_dist_m + 1000.0, grwl_lake_flags)
        n_water, n_backup = len(water), len(backup)
        if not grwl.empty:
            channel = shapely.union_all(_grwl_buffers(grwl, grwl_match_tol_m))
            near = shapely.union_all(_grwl_buffers(grwl, grwl_match_tol_m + grwl_dedup_dist_m))
            shapely.prepare(channel)
            shapely.prepare(near)
            if not water.empty and water_class_field in water.columns:
                dedup = water[water_class_field].astype(str).isin(list(grwl_dedup_classes)).to_numpy()
                water = _drop_grwl_rivers(water, channel, near, dedup)
            backup = _drop_grwl_rivers(backup, channel, near, np.ones(len(backup), dtype=bool))
        print(f"  GRWL: {len(grwl)} river segments; OSM water {n_water}->{len(water)}, "
              f"backup {n_backup}->{len(backup)} pieces after de-duplication.")
    else:
        print("  WARNING: no --grwl given; rivers use nominal OSM class widths only.")

    arr = _burn([_grwl_lines(grwl),
                 _width_by_class(roads, road_class_field, road_widths_m),
                 _width_by_class(water, water_class_field, water_widths_m),
                 _fixed_width(backup, backup_width_m)],
                shape, transform, dtype, all_touched)

    output_tif.parent.mkdir(parents=True, exist_ok=True)
    meta.update(count=1, dtype=dtype, nodata=nodata, compress="deflate", tiled=True)
    with rasterio.open(output_tif, "w", **meta) as dst:
        dst.write(arr.astype(dtype), 1)

    n_barrier = int(np.count_nonzero(arr))
    print(f"  Wrote {output_tif}  ({n_barrier} barrier pixels of {arr.size})")
    return output_tif


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def _parse_args(argv=None) -> argparse.Namespace:
    d = _load_config_defaults()
    p = argparse.ArgumentParser(
        description="Generate a barrier-width raster aligned to a template GeoTIFF.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter,
    )
    p.add_argument("template", type=Path,
                   help="Template GeoTIFF defining the area, grid and projected CRS.")
    p.add_argument("-o", "--output", type=Path, default=None,
                   help="Output barrier GeoTIFF (default: barrier.tif next to template).")

    p.add_argument("--source", choices=("osm", "local"), default="osm",
                   help="Road / waterway source: 'osm' = global Overpass API; "
                        "'local' = clip from local national datasets.")

    grwl = p.add_argument_group("GRWL rivers (measured widths)")
    grwl.add_argument("--grwl", default=d["grwl_path"],
                      help="Merged GRWL GeoPackage (or other single vector file), or the "
                           "GRWL_vector_V01.01 directory of tile shapefiles.  Without it "
                           "rivers get nominal OSM widths.")
    grwl.add_argument("--grwl-lake-flags", type=int, nargs="+", default=list(d["grwl_lake_flags"]),
                      help="GRWL lakeFlag values kept: 0 river, 1 lake/reservoir, 2 tidal river, "
                           "3 canal.  Lakes are left out by default: their width is the lake's, "
                           "which buffered around the centreline spills onto the shore.")
    grwl.add_argument("--grwl-tol", type=float, default=d["grwl_match_tol_m"],
                      help="OSM water within GRWL half width + this (m) is cut away.")
    grwl.add_argument("--grwl-dedup-dist", type=float, default=d["grwl_dedup_dist_m"],
                      help="A remaining OSM river/canal piece never farther than this (m) from "
                           "the GRWL channel is the same river digitised differently: dropped.")
    grwl.add_argument("--grwl-dedup-classes", nargs="+", default=list(d["grwl_dedup_classes"]),
                      help="OSM waterway classes the distance rule applies to "
                           "(backup rivers always); other classes are only cut.")

    osm = p.add_argument_group("osm source")
    osm.add_argument("--overpass-url", default=d["overpass_url"],
                     help="Overpass API endpoint.")
    osm.add_argument("--overpass-timeout", type=int, default=d["overpass_timeout"],
                     help="Overpass server-side timeout (s).")

    loc = p.add_argument_group("local source")
    loc.add_argument("--roads", default=d["roads_gpkg"],
                     help="Roads vector dataset (OSM lines).")
    loc.add_argument("--roads-layer", default=d["roads_layer"],
                     help="Layer name within the roads dataset.")
    loc.add_argument("--water", default=d["water_gpkg"],
                     help="Primary waterway vector dataset (OSM lines).")
    loc.add_argument("--water-layer", default=d["water_layer"],
                     help="Layer name within the water dataset.")
    loc.add_argument("--backup-water", default=d["backup_water_gpkg"],
                     help="Backup river dataset, used where primary water has no coverage.")

    p.add_argument("--road-class-field", default=d["road_class_field"],
                   help="Attribute field holding the road class.")
    p.add_argument("--water-class-field", default=d["water_class_field"],
                   help="Attribute field holding the waterway class.")
    p.add_argument("--backup-width", type=float, default=d["backup_width_m"],
                   help="Fixed width (m) applied to backup river features.")
    p.add_argument("--backup-tol", type=float, default=d["backup_match_tol_m"],
                   help="Tolerance (m) for treating primary/backup features as overlapping.")
    p.add_argument("--no-all-touched", dest="all_touched", action="store_false",
                   default=d["all_touched"],
                   help="Burn each barrier line only in cells along a thin (8-connected) "
                        "path instead of every cell it passes through.  The width "
                        "footprint always takes only the cells whose centre it covers.")
    p.add_argument("--dtype", default=d["dtype"], help="Output raster dtype.")
    p.add_argument("--nodata", type=float, default=d["nodata"], help="Output nodata value.")
    p.add_argument("--overwrite", action="store_true",
                   help="Overwrite the output if it already exists.")

    args = p.parse_args(argv)
    args._road_widths_m = d["road_widths_m"]
    args._water_widths_m = d["water_widths_m"]
    return args


def main(argv=None) -> int:
    args = _parse_args(argv)

    template = args.template
    if not template.exists():
        print(f"ERROR: template raster not found: {template}", file=sys.stderr)
        return 1

    output = args.output or (template.parent / "barrier.tif")

    print(f"Template: {template}  (source: {args.source}, GRWL: {args.grwl or 'none'})")
    make_barrier_file(
        template, output,
        source=args.source,
        roads_gpkg=args.roads,
        roads_layer=args.roads_layer,
        water_gpkg=args.water,
        water_layer=args.water_layer,
        backup_water_gpkg=args.backup_water,
        grwl_path=args.grwl,
        grwl_lake_flags=args.grwl_lake_flags,
        grwl_match_tol_m=args.grwl_tol,
        grwl_dedup_dist_m=args.grwl_dedup_dist,
        grwl_dedup_classes=args.grwl_dedup_classes,
        overpass_url=args.overpass_url,
        overpass_timeout=args.overpass_timeout,
        road_class_field=args.road_class_field,
        water_class_field=args.water_class_field,
        road_widths_m=args._road_widths_m,
        water_widths_m=args._water_widths_m,
        backup_width_m=args.backup_width,
        backup_match_tol_m=args.backup_tol,
        all_touched=args.all_touched,
        dtype=args.dtype,
        nodata=args.nodata,
        overwrite=args.overwrite,
    )
    print("[barrier] Done.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
