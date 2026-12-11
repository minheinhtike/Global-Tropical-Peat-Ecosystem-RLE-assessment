## Criterion D (revised after the workshop, consistent with Criterion A): annual cumulative forest degradation from
## JRC TMF v1_2025 AnnualChanges (1 = undisturbed, 2 = degraded, 3 = deforested, 4 = regrowth, 5 = water, 6 = other), Dec of each year.
## Degradation episode in year y = class 2 in y and not class 2 in y-1 (class 2 in Dec 1990 = episode already present in 1990).
## Per year y, two bands (% of each ~50 m Crezee cell, 30 m pixels averaged), restricted to pixels still forest (class 1-2) in y:
##   d1_y = forest with >= 1 degradation episode up to y        d2_y = forest with >= 2 episodes up to y (repeated degradation)
## Masked to Crezee peat + 2 km buffer, same grid and Drive folder as the critA TMF forest export.
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
cz   = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/Crezee_2022_Unsmoothed_Classification_Most_likely_class')
proj = cz.projection()
CT   = [0.00044444000000000005, 0, 15, 0, -0.00044443999999999994, 3.30533333]
reg  = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
peat = cz.eq(4).Or(cz.eq(5)).unmask(0)
buf  = peat.focalMax(2000, 'circle', 'meters').reproject(proj)
col  = ee.ImageCollection('projects/JRC/TMF/v1_2025/AnnualChanges')
tmf  = col.mosaic().setDefaultProjection(col.first().projection())
yrs  = list(range(1990, 2026))
cnt  = ee.Image(0); bands = []
for i, y in enumerate(yrs):
    c   = tmf.select('Dec%d' % y)
    ep  = c.eq(2) if i == 0 else c.eq(2).And(tmf.select('Dec%d' % (y - 1)).neq(2))
    cnt = cnt.add(ep)
    fo  = c.eq(1).Or(c.eq(2))
    bands += [fo.And(cnt.gte(1)).rename('d1_%d' % y), fo.And(cnt.gte(2)).rename('d2_%d' % y)]
img = ee.Image.cat(bands).setDefaultProjection(col.first().projection()) \
        .reduceResolution(ee.Reducer.mean(), False, 64).reproject(proj).multiply(100).round().toUint8().updateMask(buf)
nm = 'congo_peatbuf_tmf_degradation_cum_1990_2025'
t = ee.batch.Export.image.toDrive(image=img, description=nm, folder='congo_peat_RLE_A', fileNamePrefix=nm, region=reg,
                                  crs='EPSG:4326', crsTransform=CT, maxPixels=1e11, fileDimensions=[9472, 9472])
t.start(); print(nm, t.id)
