"""Source identifiers and unmerged MODIS IGBP legend for spatial packages."""
IGBP_LABELS = [
    "Evergreen needleleaf forest", "Evergreen broadleaf forest",
    "Deciduous needleleaf forest", "Deciduous broadleaf forest", "Mixed forest",
    "Closed shrubland", "Open shrubland", "Woody savanna", "Savanna",
    "Grassland", "Permanent wetland", "Cropland", "Urban and built-up",
    "Cropland natural vegetation mosaic", "Permanent snow and ice", "Barren", "Water",
]
IGBP_COLORS = [
    "#05450a", "#086a10", "#54a708", "#78d203", "#009900", "#c6b044",
    "#dcd159", "#dade48", "#fbff13", "#b6ff05", "#27ff87", "#c24f44",
    "#a5a5a5", "#ff6d4c", "#69fff8", "#f9ffa4", "#1c0dff",
]


def igbp_metadata(year: int) -> dict:
    """Retain source codes; names are identical in all three class tables."""
    return {
        "product": "modis_igbp", "asset": "MODIS/061/MCD12Q1", "band": "LC_Type1",
        "year": year, "filename": "landcover_MODIS_IGBP.tif",
        "classes": [{"code": code, "label": label,
                     "column": f"IGBP_{code}_{label.replace(' ', '_').replace('-', '_')}",
                     "color": color}
                    for code, (label, color) in enumerate(zip(IGBP_LABELS, IGBP_COLORS), 1)],
        "nonvegetated_codes": [15, 16, 17],
        "zero_LAI_assumption": "Snow/ice, barren and water use structural LAI zero; urban does not.",
        "qc": "Fill 255 and unclassified land/water QC 1/3 are missing, not barren.",
        "time_method": "Fixed reference-year classes and fractions throughout simulation",
    }
