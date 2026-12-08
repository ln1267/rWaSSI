"""Download regional source extracts for a supplied watershed GeoJSON.

Requires earthengine-api and existing Earth Engine authentication. See ../DATA_SOURCES.md.
Raw satellite retrievals/QC are retained; monthly preparation is a separate step.
"""
import argparse
import calendar
import json
from pathlib import Path
import shutil

import ee
from functools import partial
from earthengine_download import download_region
import sys
sys.path.insert(0, str(Path(__file__).resolve().parents[3] / 'apps/gee_extractor'))
from gee_extractor.landcover import igbp_metadata

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('--boundary', required=True)
parser.add_argument('--output', required=True)
parser.add_argument('--first-year', type=int, default=2003)
parser.add_argument('--last-year', type=int, default=2025)
parser.add_argument('--precipitation', choices=['chirps', 'era5'], default='chirps')
parser.add_argument('--land-cover-product', choices=['worldcover_3class', 'modis_igbp'], default='worldcover_3class')
parser.add_argument('--land-cover-year', type=int)
parser.add_argument('--project')
parser.add_argument('--service-account')
parser.add_argument('--key-file')
parser.add_argument('--elevation-raster', help='Local georeferenced elevation GeoTIFF in metres, for replacing MERIT')
args = parser.parse_args()
assert 2003 <= args.first_year <= args.last_year, 'Use complete calendar years from 2003 onward for MCD15A3H.'
credentials = ee.ServiceAccountCredentials(args.service_account, args.key_file) if args.service_account else None
ee.Initialize(credentials=credentials or 'persistent', **({'project': args.project} if args.project else {}))
root = Path(args.output).resolve()
source = root / 'source'; source.mkdir(parents=True, exist_ok=True)
rasters = root / 'rasters'; rasters.mkdir(exist_ok=True)
path = Path(args.boundary).resolve()
geo = json.loads(path.read_text())
assert geo['type'] == 'FeatureCollection' and geo['features'], 'Supply a WGS84 GeoJSON FeatureCollection'
basin = ee.FeatureCollection(geo['features']).geometry()
extent = basin.bounds().coordinates().getInfo()[0]
latitudes = [x[1] for x in extent]
if not args.elevation_raster:
    assert min(latitudes) >= -60 and max(latitudes) <= 84, 'MERIT DEM coverage is 60S–84N; use --elevation-raster outside that domain.'
if args.precipitation == 'chirps':
    assert min(latitudes) >= -50 and max(latitudes) <= 50, 'Outside CHIRPS coverage: explicitly select --precipitation era5.'
if path != source / 'boundary.geojson':
    target = source / 'boundary.geojson'
    if target.exists():
        assert target.read_bytes() == path.read_bytes(), 'Existing boundary differs; use a new output directory.'
    else:
        shutil.copy2(path, target)
region = basin.bounds().buffer(1500).bounds()
settings = dict(first_year=args.first_year,last_year=args.last_year,precipitation=args.precipitation,
    land_cover_year=2021,impervious_proxy_year=2020,
    assets=dict(precipitation='UCSB-CHG/CHIRPS/DAILY' if args.precipitation=='chirps' else 'ECMWF/ERA5_LAND/MONTHLY_AGGR',
        temperature='ECMWF/ERA5_LAND/MONTHLY_AGGR',LAI='MODIS/061/MCD15A3H',
        land_cover='ESA/WorldCover/v200',impervious_proxy='JRC/GHSL/P2023A/GHS_BUILT_S/2020',elevation='MERIT/DEM/v1_0_3'))
metadata = source / 'download_settings.json'
if args.land_cover_product == 'modis_igbp':
    year = args.land_cover_year or args.first_year
    settings.update(land_cover_product='modis_igbp', land_cover_year=year)
    settings['assets']['land_cover'] = 'MODIS/061/MCD12Q1'
    (source/'land_cover.json').write_text(json.dumps(igbp_metadata(year), indent=2)+'\n')
if args.elevation_raster:
    settings['assets']['elevation']='User-supplied elevation GeoTIFF; document product citation in source/'
    settings['elevation_filename']='elevation_supplied.tif'
if metadata.exists():
    assert json.loads(metadata.read_text()) == settings, 'Existing settings differ; use a new output directory.'
else:
    metadata.write_text(json.dumps(settings,indent=2)+'\n')

download = partial(download_region,region=region,source=source)

if args.land_cover_product == 'modis_igbp':
    collection = ee.ImageCollection('MODIS/061/MCD12Q1').filterDate(f'{year}-01-01', f'{year+1}-01-01')
    assert collection.size().getInfo() == 1, f'MCD12Q1 reference year {year} unavailable; choose an available year explicitly.'
    cover = collection.first().select(['LC_Type1', 'QC', 'LW'])
    download(cover.unmask(255).toInt16(), f'MCD12Q1_{year}_native.tif', cover.select('LC_Type1').projection())
else:
    cover = ee.ImageCollection('ESA/WorldCover/v200').first().select('Map')
    download(cover,'WorldCover_2021_native.tif',cover.projection())
ghsl = ee.Image('JRC/GHSL/P2023A/GHS_BUILT_S/2020').select('built_surface')
# Earth Engine's GHSL Mollweide metadata cannot currently be written as a
# GeoTIFF by its download service. Sample the native 100 m cell values using
# nearest neighbours on a documented geographic grid (100 m nominal at equator).
# Values still represent m2 in the ORIGINAL 10,000 m2 cell, not the export cell.
(source/'GHSL_native_projection.json').write_text(json.dumps(ghsl.projection().getInfo(),indent=2)+'\n')
download(ghsl.unmask(-9999).toFloat(),'GHSL_2020_built_surface_100m.tif',ee.Projection('EPSG:4326').atScale(100))
if args.elevation_raster:
    target=source/'elevation_supplied.tif'
    if target.exists():
        assert target.read_bytes()==Path(args.elevation_raster).read_bytes(), 'Existing supplied DEM differs'
    else:
        shutil.copy2(args.elevation_raster,target)
else:
    dem = ee.Image('MERIT/DEM/v1_0_3').select('dem')
    download(dem.unmask(-9999),'MERIT_DEM_native.tif',dem.projection())
era = ee.ImageCollection('ECMWF/ERA5_LAND/MONTHLY_AGGR')
chirps = ee.ImageCollection('UCSB-CHG/CHIRPS/DAILY').select('precipitation')
lai = ee.ImageCollection('MODIS/061/MCD15A3H')
native = lai.first().select('Lai').projection()
counts = []
start_period=f'{args.first_year}-01-01'; end_period=f'{args.last_year+1}-01-01'
def month_counts(collection):
    return collection.filterDate(start_period,end_period).map(lambda image:
        image.set('month_key',ee.Date(image.get('system:time_start')).format('YYYY-MM'))
        ).aggregate_histogram('month_key').getInfo()
era_counts=month_counts(era)
precip_counts=month_counts(chirps) if args.precipitation=='chirps' else era_counts
for year in range(args.first_year,args.last_year+1):
    p_months=[];t_months=[]
    for month in range(1,13):
        start=ee.Date.fromYMD(year,month,1);end=start.advance(1,'month')
        e=era.filterDate(start,end)
        key=f'{year}-{month:02d}'
        e_count=era_counts.get(key,0)
        assert e_count==1, f'Incomplete ERA5 month: {year}-{month:02d}'
        image=ee.Image(e.first())
        t_months.append(image.select('temperature_2m').subtract(273.15).rename(f'{year}_{month:02d}'))
        if args.precipitation=='chirps':
            p=chirps.filterDate(start,end)
            count=precip_counts.get(key,0)
            assert count==calendar.monthrange(year,month)[1], f'Incomplete CHIRPS month: {year}-{month:02d}'
            p_months.append(p.sum().rename(f'{year}_{month:02d}'))
        else:
            count=e_count
            p_months.append(image.select('total_precipitation_sum').multiply(1000).rename(f'{year}_{month:02d}'))
        counts.append(dict(Year=year,Month=month,precipitation_records=count,era5_records=e_count))
    p_grid=chirps.first().projection() if args.precipitation=='chirps' else era.first().select('total_precipitation_sum').projection()
    download(ee.ImageCollection(p_months).toBands(),f'precipitation_{year}_mm.tif',p_grid)
    download(ee.ImageCollection(t_months).toBands(),f'temperature_{year}_C.tif',era.first().select('temperature_2m').projection())
    annual=lai.filterDate(f'{year}-01-01',f'{year+1}-01-01').select(['Lai','FparLai_QC','FparExtra_QC']).sort('system:time_start')
    info=source/f'MODIS_{year}_bands.json'
    if not info.exists():
        info.write_text(json.dumps(dict(ids=annual.aggregate_array('system:index').getInfo(),
            dates=annual.aggregate_array('system:time_start').getInfo(),bands=annual.toBands().bandNames().getInfo()),indent=2)+'\n')
    download(annual.map(lambda image:image.clip(region)).toBands().unmask(255).toInt16(),f'MODIS_{year}_raw.tif',native)
(source/'climate_record_counts.json').write_text(json.dumps(counts,indent=2)+'\n')
print('All selected source years downloaded.',flush=True)
