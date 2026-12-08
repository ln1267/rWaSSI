"""Download regional images in native-aligned tiles, then join without interpolation."""
import math
import json
import http.client
from pathlib import Path
import subprocess
import time
import urllib.error
import urllib.request

def download_region(image, name, projection, region, source, tile_side=None):
    target = source / name
    if target.exists():
        return
    p = projection.getInfo()
    (source/(name+'.projection.json')).write_text(json.dumps(p,indent=2)+'\n')
    crs=p.get('crs',p.get('wkt')); transform=p['transform']
    assert transform[1]==0 and transform[3]==0, 'Rotated source grids need a different tiling adapter.'
    corners=region.bounds(1,projection).coordinates().getInfo()[0]
    # Geometry coordinates in an EE Projection include its affine transform:
    # these bounds are already native pixel coordinates, not CRS map units.
    cols=[x for x,y in corners]
    rows=[y for x,y in corners]
    c0,c1=math.floor(min(cols)),math.ceil(max(cols))
    r0,r1=math.floor(min(rows)),math.ceil(max(rows))
    bands=image.bandNames().size().getInfo()
    # Conservative 8 bytes/band keeps direct exports below the 32 MB API cap.
    side=min(2048,math.floor(math.sqrt(24*1024*1024/(8*bands))))
    if tile_side is not None: side=min(side,tile_side)
    def transfer(col,row,width,height,path):
        temporary=path.with_suffix(path.suffix+'.part')
        # Specify one exact native pixel window for every band. Geometry-based
        # clipping can round a thin edge tile differently across MODIS bands,
        # causing EE's "inconsistent bounding boxes" error. Pixel sizes and
        # alignment stay unchanged; only the affine origin moves to this tile.
        tile_transform=transform.copy()
        tile_transform[2]=transform[2]+col*transform[0]
        tile_transform[5]=transform[5]+row*transform[4]
        # Retry transient HTTP/transport failures with a fresh signed URL.
        # Only a successful transfer is renamed to a completed tile.
        for attempt in range(3):
            url=image.getDownloadURL(dict(dimensions=[width,height],crs=crs,crs_transform=tile_transform,
                format='GEO_TIFF',filePerBand=False))
            try:
                urllib.request.urlretrieve(url,temporary)
                temporary.replace(path)
                return
            except urllib.error.HTTPError as error:
                if error.code not in {429,502,503,504} or attempt==2:
                    raise
                print(f'Temporary HTTP {error.code} for {name}; retry {attempt+1}/2',flush=True)
                time.sleep(2*(attempt+1))
            except (urllib.error.URLError, ConnectionError, TimeoutError,
                    http.client.IncompleteRead) as error:
                if attempt==2:
                    raise
                print(f'Temporary connection failure for {name}: {error}; retry {attempt+1}/2',flush=True)
                time.sleep(2*(attempt+1))
    if c1-c0<=side and r1-r0<=side:
        transfer(c0,r0,c1-c0,r1-r0,target)
    else:
        tiles=source/(name+'_tiles');tiles.mkdir(exist_ok=True)
        paths=[]
        for row in range(r0,r1,side):
            for col in range(c0,c1,side):
                path=tiles/f'tile_{row}_{col}.tif';paths.append(path)
                if not path.exists(): transfer(col,row,min(side,c1-col),min(side,r1-row),path)
        listing=tiles/'tiles.txt';listing.write_text('\n'.join(p.name for p in paths)+'\n')
        # An interrupted mosaic must not look like a completed source on resume.
        temporary=target.with_name(target.stem+'.part.tif')
        subprocess.run(['Rscript',str(Path(__file__).with_name('mosaic_tiles.R')),
            str(listing),str(temporary)],check=True)
        temporary.replace(target)
    print('Downloaded',name,flush=True)
