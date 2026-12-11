## v03 units: fetch HydroBASINS (Lehner & Grill 2013, v1c, Africa) levels 5-9 for the central Congo peat window from GEE,
## to inform the boundary between Predominantly River Fed (East) [north/east] and Predominantly Rain Fed (East) [south/west].
import ee, os, json
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
out = os.path.join(os.environ.get("CONGO_RLE_DIR", "."), "Data/peat_units_v03")
box = ee.Geometry.Rectangle([15, -4.6, 23.5, 3.4])
for lev in [5, 6, 7, 8, 9]:
    fc = ee.FeatureCollection(f"WWF/HydroSHEDS/v1/Basins/hybas_{lev}").filterBounds(box) \
           .map(lambda f: f.simplify(100))
    gj = fc.getInfo()
    with open(os.path.join(out, f"hybas_af_lev{lev:02d}.geojson"), "w") as fh: json.dump(gj, fh)
    print(lev, len(gj["features"]))
