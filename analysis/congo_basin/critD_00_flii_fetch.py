## Criterion D: annual Forest Landscape Integrity Index v9 (300 m; 0-10), 2018-2025, for the window covering the draft units,
## on the native FLII grid. Stored as UInt16 = FLII x 1000; 65535 = no FLII value (masked).
import ee, os, sys, math
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
out = sys.argv[1]
src = 'projects/flii-pipeline/assets/FLII_OUTPUTS_V9/final_metric/FLII_flii_300m_v9_%d'
im0 = ee.Image(src % 2018); pj = im0.projection().getInfo(); sx, _, x0, _, sy, y0 = pj['transform']
c0 = math.floor((14.95 - x0) / sx); c1 = math.ceil((23.45 - x0) / sx); r0 = math.floor((3.36 - y0) / sy); r1 = math.ceil((-4.57 - y0) / sy)
W, H = c1 - c0, r1 - r0; tr = [sx, 0, x0 + c0 * sx, 0, sy, y0 + r0 * sy]
grid = {'dimensions': {'width': W, 'height': H}, 'affineTransform': dict(zip(['scaleX','shearX','translateX','shearY','scaleY','translateY'], tr)), 'crsCode': pj['crs']}
print('grid', W, H, tr)
for y in range(2018, 2026):
    im = ee.Image(src % y).multiply(1000).round().unmask(65535).toUint16()
    b = ee.data.computePixels({'expression': im, 'fileFormat': 'GEO_TIFF', 'grid': grid})
    fn = os.path.join(out, 'flii_v9_%d.tif' % y); open(fn, 'wb').write(b); print(fn, len(b))
