## Why the 2024 TMF loss spike? Overlap of annual TMF forest loss (AnnualChanges classes 1-2 -> other) inside Crezee peat and the
## 2 km buffer with: MODIS MCD64A1 burned area (same year), FIRMS active fire (same year, 1 km), JRC GSW monthly water (any water
## observation in the same year). Area grouped by code = burned*1 + firms*2 + water*4, years 2020-2025. Plus burn month for 2024.
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
cz   = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/Crezee_2022_Unsmoothed_Classification_Most_likely_class')
peat = cz.eq(4).Or(cz.eq(5)).unmask(0); buf = peat.focalMax(2000, 'circle', 'meters').reproject(cz.projection())
reg  = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
c    = ee.ImageCollection('projects/JRC/TMF/v1_2025/AnnualChanges'); ac = c.mosaic().setDefaultProjection(c.first().projection())
fo   = lambda y: ac.select('Dec%d' % y).eq(1).Or(ac.select('Dec%d' % y).eq(2))
yr   = lambda col, y: ee.ImageCollection(col).filterDate('%d-01-01' % y, '%d-01-01' % (y + 1))
feats = []
for y in range(2020, 2026):
    loss = fo(y - 1).And(fo(y).Not()).And(buf)
    ba   = yr('MODIS/061/MCD64A1', y).select('BurnDate').max().gt(0).unmask(0)
    fi   = yr('FIRMS', y).select('T21').count().gt(0).unmask(0)
    wa   = yr('JRC/GSW1_4/MonthlyHistory', y).map(lambda i: i.eq(2)).max().unmask(0) if y <= 2021 else ee.Image(0)
    code = ba.add(fi.multiply(2)).add(wa.multiply(4)).add(peat.multiply(10)).rename('code')
    r = ee.Image.pixelArea().divide(1e6).addBands(code).updateMask(loss) \
          .reduceRegion(ee.Reducer.sum().group(1, 'code'), reg, 30, maxPixels=1e13, tileScale=16)
    feats.append(ee.Feature(None, {'year': y, 'groups': ee.List(r.get('groups'))}))
bm = yr('MODIS/061/MCD64A1', 2024).select('BurnDate').max().add(peat.multiply(1000)).rename('bd')
h  = bm.updateMask(fo(2023).And(fo(2024).Not()).And(buf)).reduceRegion(ee.Reducer.frequencyHistogram(), reg, 30, maxPixels=1e13, tileScale=16)
feats.append(ee.Feature(None, {'year': 'burnday2024', 'groups': h.get('bd')}))
t = ee.batch.Export.table.toDrive(collection=ee.FeatureCollection(feats), description='spike2024_fire_flood', folder='congo_peat_RLE_A',
                                  fileNamePrefix='spike2024_fire_flood', fileFormat='GeoJSON')
t.start(); print(t.id)
