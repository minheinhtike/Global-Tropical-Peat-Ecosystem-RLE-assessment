## One-off: export the potential peat forest extent (Crezee peat + 2 km buffer minus terra firme > 3.3 m above the local peat
## surface, rebuilt in GEE after critA_02_terra_firme.R) as an asset for the interactive viewer gee_viewer_A_D_loss_by_extent.js.
## Values: 1 = Crezee peat, 2 = potential extent outside Crezee peat. Also band relh_dm = height above local peat surface (dm).
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
cz   = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/Crezee_2022_Unsmoothed_Classification_Most_likely_class')
proj = cz.projection()
CT   = [0.00044444000000000005, 0, 15, 0, -0.00044443999999999994, 3.30533333]
reg  = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
peat = cz.eq(4).Or(cz.eq(5)).unmask(0)
buf  = peat.focalMax(2000, 'circle', 'meters').reproject(proj)
dem  = ee.ImageCollection('projects/sat-io/open-datasets/FABDEM').mosaic().setDefaultProjection('EPSG:4326', None, 30)
p540 = proj.scale(11, 11)
ref  = dem.updateMask(peat).reduceResolution(ee.Reducer.median(), False, 1024).reproject(p540) \
          .focalMedian(3, 'square', 'pixels').reproject(p540)
for i in range(8):
    ref = ref.unmask(ref.focalMean(1, 'square', 'pixels').reproject(p540)).reproject(p540)
relh = dem.subtract(ref.resample('bilinear'))
pot  = buf.And(peat.Or(relh.lte(3.3)).Or(relh.mask().Not()))
cls  = ee.Image(0).where(pot, 2).where(peat, 1).selfMask().rename('extent').toUint8()
img  = cls.addBands(relh.multiply(10).round().clamp(-32000, 32000).toInt16().rename('relh_dm')).updateMask(buf)
aid  = 'projects/ee-pelsen-wcs/assets/ROC/Forest_properties/congo_peat_potential_extent_tf3p3'
t = ee.batch.Export.image.toAsset(image=img, description='congo_peat_potential_extent_tf3p3', assetId=aid, region=reg,
                                  crs='EPSG:4326', crsTransform=CT, maxPixels=1e11,
                                  pyramidingPolicy={'extent': 'mode', 'relh_dm': 'mean'})
t.start(); print(aid, t.id)
