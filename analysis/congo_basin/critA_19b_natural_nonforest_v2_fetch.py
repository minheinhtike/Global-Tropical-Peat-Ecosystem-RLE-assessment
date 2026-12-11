## Criterion A: conservative natural non-forest mask for the potential peat forest extent.
## Candidates: pixels in the potential extent (asset from gee_export_potential_extent_asset.py) that JRC TMF never saw as forest
## (TransitionMap_MainClasses 60 water or 70 other land cover, 1990-2025). TMF imagery starts ~1982, so class 70 mixes natural
## savanna / herbaceous wetland with land cleared before then. A candidate is masked only with independent evidence that it is
## naturally non-forest and no sign of human use; everything else stays in (possible pre-1990 forest).
## Evidence layers
##   water      JRC GSW occurrence (1984-2021) >= 50%, or TMF class 60
##   MSS        Landsat 1-3 MSS 1972-1980 (Collection 2, Tier 2), TOA, cloud bit masked, median composite; random forest
##              forest vs non-forest trained on unambiguous pixels (forest: TMF undisturbed 1990-2025 + Crezee forest/swamp +
##              GLC_FCS30D 1985 closed forest; non-forest: TMF class 70 + Crezee savanna + GLC 1985 grass/shrub, 300 m from
##              forest; water: GSW >= 90%). P(forest) evaluated over 3x3 MSS pixels (~180 m) to absorb Tier-2 misregistration.
##   GLC 1985   GLC_FCS30D 1985 natural non-forest (120-122 shrub, 130 grass, 150-153 sparse, 182 marsh, 183 flooded flat, 210 water);
##              human (10-20 cropland, 190 impervious). 181 "swamp" includes swamp forest, so it is not used as evidence.
##   Crezee     classes 1 water, 2 savanna
##   clearing   within 500 m of TMF deforestation or regrowth (main classes 30, 41-43)
## Categories (candidates only; 0 = not a candidate)
##   1 open water                                         -> masked (conservative and moderate)
##   2 natural non-forest confirmed by MSS 1972-80         -> masked (conservative and moderate)
##        MSS non-forest (max P(forest) in 3x3 <= 0.3, >= 2 clear obs) and (GLC 1985 natural or Crezee savanna/water),
##        not GLC 1985 human, not near clearing
##   3 natural non-forest from maps only (no clear MSS)  -> masked in the moderate mask only
##        GLC 1985 natural and Crezee savanna/water, not human, not near clearing, MSS not forest
##   4 evidence of former forest or human use (MSS forest, mean P >= 0.7; GLC 1985 human; near clearing) -> kept
##   5 uncertain                                           -> kept
## v2 (9 Dec 2026, after viewer check): GLC_FCS30D 1985 labels ~85% of the SW (Bateke-margin) savannas as closed deciduous
## forest, so it is no longer required as natural evidence (kept only as alternative evidence and for cropland / built-up);
## MSS thresholds set against the forest reference (TMF undisturbed forest: P(forest) p10 = 0.53, median 0.89): non-forest =
## 3x3 mean P <= 0.5, former forest = 3x3 mean P >= 0.8; "near clearing" (any TMF deforestation/regrowth within 500 m, which
## caught natural savanna-forest edges) replaced by >= 5% TMF deforestation (41-43) within 300 m.
##   2 = (Crezee savanna/water or GLC 1985 natural) and MSS non-forest and no human use      -> conservative + moderate mask
##   3 = (Crezee savanna/water or GLC 1985 natural), MSS ambiguous or no data, no human use   -> moderate mask
##   4 = MSS former forest or human use (kept); 5 = uncertain (kept); 1 = water
import ee, os
ee.Initialize(project=os.environ.get('EE_PROJECT', 'ee-pelsen-wcs'))
reg  = ee.Geometry.Rectangle([15, -4.52, 23.4, 3.306], None, False)
CT   = [0.00044444000000000005, 0, 15, 0, -0.00044443999999999994, 3.30533333]
AF   = 'projects/ee-pelsen-wcs/assets/ROC/Forest_properties/'
cz   = ee.Image(AF + 'Crezee_2022_Unsmoothed_Classification_Most_likely_class')
ext  = ee.Image(AF + 'congo_peat_potential_extent_tf3p3').select('extent')
mcC  = ee.ImageCollection('projects/JRC/TMF/v1_2025/TransitionMap_MainClasses'); mc = mcC.mosaic().setDefaultProjection(mcC.first().projection())
gsw  = ee.Image('JRC/GSW1_4/GlobalSurfaceWater').select('occurrence').unmask(0)
glc  = ee.ImageCollection('projects/sat-io/open-datasets/GLC-FCS30D/five-years-map').mosaic().select('b1')
inl  = lambda img, vals: img.remap(vals, [1] * len(vals), 0)
cand = ext.gte(1).And(mc.eq(60).Or(mc.eq(70)))
water = gsw.gte(50).Or(mc.eq(60))
glc_nat = inl(glc, [120, 121, 122, 130, 150, 152, 153, 182, 183, 210])
glc_hum = inl(glc, [10, 11, 12, 20, 190])
cz_nf = cz.eq(1).Or(cz.eq(2)).unmask(0)
clear = inl(mc, [30, 41, 42, 43]).focalMax(500, 'circle', 'meters')

## MSS composite 1972-1980
def prep(i):
    t = ee.Algorithms.Landsat.TOA(i)
    qa = i.select('QA_PIXEL')
    ok = qa.bitwiseAnd(1).eq(0).And(qa.bitwiseAnd(8).eq(0)).And(t.select('B4').lt(0.25))
    return t.select(['B4', 'B5', 'B6', 'B7']).updateMask(ok)
mss = ee.ImageCollection('LANDSAT/LM01/C02/T2').merge(ee.ImageCollection('LANDSAT/LM02/C02/T2')) \
        .merge(ee.ImageCollection('LANDSAT/LM03/C02/T2')).filterBounds(reg).filterDate('1972-01-01', '1981-01-01').map(prep)
med  = mss.median()
feat = med.addBands(med.normalizedDifference(['B7', 'B5']).rename('ndvi')).addBands(med.normalizedDifference(['B6', 'B4']).rename('ndgi'))
nobs = mss.select('B4').count().unmask(0).rename('mss_n')
p60  = ee.Projection('EPSG:4326').atScale(60)
lab_f = mc.eq(10).And(cz.gte(3)).And(inl(glc, [51, 52, 61, 62]))
nfcore = mc.eq(70).And(cz.eq(2)).And(inl(glc, [120, 130])).focalMin(300, 'circle', 'meters')
lab = ee.Image(0).where(nfcore, 1).where(gsw.gte(90), 2).where(lab_f, 3).selfMask().rename('lab')   # 1 nonforest, 2 water, 3 forest
smp = feat.addBands(lab).updateMask(nobs.gte(2)).stratifiedSample(numPoints=2500, classBand='lab', region=reg, scale=60,
                                                                     seed=7, geometries=False, tileScale=16)
smp = smp.map(lambda f: f.set('forest', ee.Number(f.get('lab')).eq(3))).randomColumn('rnd', 11)
train = smp.filter(ee.Filter.lt('rnd', 0.7)); test = smp.filter(ee.Filter.gte('rnd', 0.7))
bands = ['B4', 'B5', 'B6', 'B7', 'ndvi', 'ndgi']
rf  = ee.Classifier.smileRandomForest(150).setOutputMode('PROBABILITY').train(train, 'forest', bands)
rfc = ee.Classifier.smileRandomForest(150).train(train, 'forest', bands)
cm  = test.classify(rfc).errorMatrix('forest', 'classification')
pf  = feat.classify(rf).rename('pforest').updateMask(nobs.gte(2)).setDefaultProjection(p60)
pmax = pf.reduceNeighborhood(ee.Reducer.max(), ee.Kernel.square(1)).reproject(p60)
pmean = pf.reduceNeighborhood(ee.Reducer.mean(), ee.Kernel.square(1)).reproject(p60)
mss_nf = pmean.lte(0.5).unmask(0); mss_f = pmean.gte(0.8).unmask(0)
defor = inl(mc, [41, 42, 43]).reduceNeighborhood(ee.Reducer.mean(), ee.Kernel.circle(300, 'meters'))
human = glc_hum.Or(defor.gte(0.05))
natural = cz_nf.Or(glc_nat)
cat = ee.Image(5) \
    .where(natural.And(human.Not()).And(mss_f.Not()), 3) \
    .where(natural.And(mss_nf).And(human.Not()), 2) \
    .where(mss_f.Or(human), 4) \
    .where(water, 1) \
    .updateMask(cand).unmask(0).updateMask(ext.gte(1)).toUint8().rename('cat')
out = cat.addBands(nobs.min(255).toUint8()).addBands(pf.multiply(100).round().unmask(255).toUint8().rename('mss_pforest'))

t1 = ee.batch.Export.image.toAsset(image=out, description='congo_peat_natural_nonforest_v2', assetId=AF + 'congo_peat_natural_nonforest_v2',
        region=reg, crs='EPSG:4326', crsTransform=CT, maxPixels=1e11, pyramidingPolicy={'cat': 'mode', 'mss_n': 'mean', 'mss_pforest': 'mean'})
t2 = ee.batch.Export.image.toDrive(image=cat, description='congo_peatbuf_natural_nonforest_cat_v2', folder='congo_peat_RLE_A',
        fileNamePrefix='congo_peatbuf_natural_nonforest_cat_v2', region=reg, crs='EPSG:4326', crsTransform=CT, maxPixels=1e11,
        fileDimensions=[9472, 9472])
acc = ee.FeatureCollection([ee.Feature(None, {'matrix': cm.array(), 'accuracy': cm.accuracy(), 'kappa': cm.kappa(),
        'n_train': train.size(), 'n_test': test.size(), 'n_scenes': mss.size()})])
t3 = ee.batch.Export.table.toDrive(collection=acc, description='natural_nonforest_v2_mss_rf_accuracy', folder='congo_peat_RLE_A',
        fileNamePrefix='natural_nonforest_v2_mss_rf_accuracy', fileFormat='GeoJSON')
for t in (t1, t2, t3): t.start(); print(t.id)
