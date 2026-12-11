## Criterion D (conditional forest-transition D1, after Min's 09_Criterion_D.R section 7): JRC TMF v1_2025
## TransitionMap_Subtypes sampled at the centres of the ~50 m Crezee grid (nearest 30 m pixel; Min's scripts also use
## centre lookup), masked to Crezee peat (classes 4+5). 0 = outside peat / no data. Drive export to $CONGO_RLE_GEE_DIR.
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
cz = ee.Image(os.environ.get('CREZEE_ASSET', 'projects/ee-pelsen-wcs/assets/ROC/Forest_properties/Crezee_2022_Unsmoothed_Classification_Most_likely_class'))
CT = [0.00044444000000000005, 0, 15, 0, -0.00044443999999999994, 3.30533333]
reg = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
peat = cz.eq(4).Or(cz.eq(5))
col = ee.ImageCollection('projects/JRC/TMF/v1_2025/TransitionMap_Subtypes')
st = col.mosaic().setDefaultProjection(col.first().projection()).unmask(0).toUint8()
img = st.updateMask(peat).unmask(0).toUint8().rename('subtype')
nm = 'congo_peat_tmf_transition_subtypes'
t = ee.batch.Export.image.toDrive(image=img, description=nm, folder='congo_peat_RLE_A', fileNamePrefix=nm, region=reg,
                                  crs='EPSG:4326', crsTransform=CT, maxPixels=1e11, fileDimensions=[9472, 9472])
t.start(); print(nm, t.id)
