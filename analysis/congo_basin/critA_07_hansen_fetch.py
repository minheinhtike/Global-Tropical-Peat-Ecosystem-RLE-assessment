## Criterion A sensitivity check (workshop recommendation): Hansen Global Forest Change v1.13 (2000-2025).
## Forest in year y = treecover2000 >= 30% and no stand-replacing loss recorded in 2001..y.
## Exported exactly like the TMF layer used in critA_03: % forest per Crezee (~50 m) cell, 2000-2025,
## masked to Crezee peat + 2 km buffer, to Google Drive folder congo_peat_RLE_A (prefix congo_peatbuf_hansen30_forestpct).
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
cz   = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/Crezee_2022_Unsmoothed_Classification_Most_likely_class')
proj = cz.projection()
CT   = [0.00044444000000000005, 0, 15, 0, -0.00044443999999999994, 3.30533333]
reg  = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
peat = cz.eq(4).Or(cz.eq(5)).unmask(0)
buf  = peat.focalMax(2000, 'circle', 'meters').reproject(proj)
gfc  = ee.Image('UMD/hansen/global_forest_change_2025_v1_13')
tc   = gfc.select('treecover2000').gte(30)
ly   = gfc.select('lossyear').unmask(0)           # 0 = no loss, 1..25 = 2001..2025
yrs  = list(range(2000, 2026))
fr   = ee.Image.cat([tc.And(ly.eq(0).Or(ly.gt(y - 2000))).rename('f%d' % y) for y in yrs])
fr   = fr.setDefaultProjection(gfc.projection()).reduceResolution(ee.Reducer.mean(), False, 64) \
         .reproject(proj).multiply(100).round().toUint8().updateMask(buf)
nm = 'congo_peatbuf_hansen30_forestpct_2000_2025'
t = ee.batch.Export.image.toDrive(image=fr, description=nm, folder='congo_peat_RLE_A', fileNamePrefix=nm, region=reg,
                                  crs='EPSG:4326', crsTransform=CT, maxPixels=1e11, fileDimensions=[9472, 9472])
t.start(); print(nm, t.id)
