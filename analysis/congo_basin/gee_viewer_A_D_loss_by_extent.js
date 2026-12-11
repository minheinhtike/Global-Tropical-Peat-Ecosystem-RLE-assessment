// Interactive viewer: TMF and Hansen forest loss (and TMF degradation) inside the potential peat forest extent vs Crezee peat.
// Paste into https://code.earthengine.google.com and press Run. Click anywhere to inspect a pixel.
//
// Potential extent = Crezee peat (classes 4-5) + 2 km buffer, minus terra firme: FABDEM height above the local peat surface
// > 3.3 m (local surface = median FABDEM of peat pixels in ~540 m cells, 7x7 median smoothed, gap-filled ~4 km beyond peat),
// rebuilt in GEE following critA_02_terra_firme.R (close re-implementation for viewing, not the exact raster behind the numbers).
// Note the analysis uses % forest per ~50 m cell; here loss is shown at native 30 m.

// Extent asset made by gee_export_potential_extent_asset.py: band extent (1 = Crezee peat, 2 = potential extent outside
// Crezee peat), band relh_dm (height above local peat surface, decimetres; 2 km buffer only).
var ext  = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/congo_peat_potential_extent_tf3p3');
var potential = ext.select('extent').gte(1).selfMask();
var peatM  = ext.select('extent').eq(1).selfMask();
var fringe = ext.select('extent').eq(2).selfMask();
var relh   = ext.select('relh_dm').divide(10);

// ---- forest change products ----
var tmfC  = function(n) { var c = ee.ImageCollection('projects/JRC/TMF/v1_2025/' + n); return c.mosaic().setDefaultProjection(c.first().projection()); };
var defY  = tmfC('DeforestationYear').select(0).selfMask();      // year of first deforestation
var degY  = tmfC('DegradationYear').select(0).selfMask();        // year of first degradation
// Forest loss year as counted in the analysis: first year a pixel leaves TMF AnnualChanges classes 1-2 (undisturbed/degraded)
var ac    = tmfC('AnnualChanges');
var isF   = function(y) { var c = ac.select('Dec' + y); return c.eq(1).or(c.eq(2)); };
var lossY = ee.Image(0);
for (var y = 2025; y >= 1991; y--) { lossY = lossY.where(isF(y - 1).and(isF(y).not()), y); }
lossY = lossY.selfMask();
var to24  = ac.select('Dec2024').updateMask(isF(2023).and(isF(2024).not()));   // class the 2024 loss went to
var gfc   = ee.Image('UMD/hansen/global_forest_change_2025_v1_13');
var hanY  = gfc.select('lossyear').updateMask(gfc.select('treecover2000').gte(30)).selfMask().add(2000);

var yrPal = ['ffffb2', 'fed976', 'feb24c', 'fd8d3c', 'f03b20', 'bd0026', '67000d'];
var yrVis = {min: 1990, max: 2025, palette: yrPal};
var hVis  = {min: 2001, max: 2025, palette: yrPal};
var in_   = function(img, m) { return img.updateMask(m); };

Map.setOptions('SATELLITE');
Map.setCenter(18.2, -0.6, 8);
Map.addLayer(peatM, {palette: ['2c7fb8']}, 'Crezee peat (ecosystem extent)', true, 0.35);
Map.addLayer(fringe, {palette: ['a6dba0']}, 'Potential extent outside Crezee peat (buffer, not terra firme)', true, 0.45);
// Natural non-forest screen (critA_19b, v2 rules): categories for pixels TMF never saw as forest. 1 water, 2 natural non-forest confirmed
// by Landsat MSS 1972-80, 3 natural non-forest from maps only, 4 former forest / human use (kept), 5 uncertain (kept).
var nnf = ee.Image('projects/ee-pelsen-wcs/assets/ROC/Forest_properties/congo_peat_natural_nonforest_v2');
// Proposed revised potential extent: current potential extent minus pixels with independent evidence of natural non-forest.
//   conservative = remove categories 1-2 (water; natural non-forest confirmed by MSS 1972-80)
//   moderate     = also remove category 3 (natural non-forest on GLC 1985 and Crezee, no clear MSS view)
var nc = nnf.select('cat').unmask(0);
var potCons = potential.updateMask(nc.lt(1).or(nc.gt(2)));
var potMod  = potential.updateMask(nc.lt(1).or(nc.gt(3)));
Map.addLayer(potCons, {palette: ['ffd92f']}, 'PROPOSED potential extent - conservative (removes water + MSS-confirmed natural non-forest)', false, 0.55);
Map.addLayer(potMod, {palette: ['fc8d62']}, 'PROPOSED potential extent - moderate (also removes map-only natural non-forest)', false, 0.55);
Map.addLayer(nnf.select('cat').selfMask(), {min: 1, max: 5, palette: ['3182bd', 'e6ab02', 'fdd0a2', 'd95f02', '969696']},
             'Never-forest screen: water / natural-MSS / natural-maps / former forest-human / uncertain', false);
Map.addLayer(nnf.select('cat').gte(1).and(nnf.select('cat').lte(2)).selfMask(), {palette: ['000000']}, 'Conservative mask (removed from extent)', false, 0.6);
Map.addLayer(nnf.select('mss_pforest').updateMask(nnf.select('mss_pforest').lt(255)), {min: 0, max: 100, palette: ['f6e8c3', 'c7eae5', '01665e']},
             'Landsat MSS 1972-80: probability of forest (%)', false);
Map.addLayer(relh.updateMask(ext.select('extent').neq(1)), {min: -2, max: 10, palette: ['f7fcb9', '78c679', '006837', '3f007d']},
             'Height above local peat surface, buffer only (m)', false);

Map.addLayer(in_(lossY, potential), yrVis, 'TMF forest loss year (as in analysis) - potential extent', true);
Map.addLayer(in_(lossY, peatM), yrVis, 'TMF forest loss year (as in analysis) - Crezee peat only', false);
Map.addLayer(in_(to24, potential), {min: 3, max: 6, palette: ['e41a1c', '4daf4a', '377eb8', '984ea3']},
             'TMF 2024 loss: became 3 deforested (red), 4 regrowth (green), 5 water (blue), 6 other (purple)', false);
Map.addLayer(in_(defY, potential), yrVis, 'TMF DeforestationYear product - potential extent', false);
Map.addLayer(in_(degY, potential), yrVis, 'TMF degradation year - potential extent', false);
Map.addLayer(in_(degY.eq(2024).selfMask(), potential), {palette: ['00ffff']}, 'TMF degradation in 2024 (potential extent)', false);
Map.addLayer(in_(hanY, potential), hVis, 'Hansen loss year (>=30% cover) - potential extent', false);
Map.addLayer(in_(hanY, peatM), hVis, 'Hansen loss year (>=30% cover) - Crezee peat only', false);
Map.addLayer(in_(hanY.eq(2024).selfMask(), potential), {palette: ['ff00ff']}, 'Hansen loss in 2024 (potential extent)', false);

// ---- legend ----
var legend = ui.Panel({style: {position: 'bottom-left', padding: '6px 8px'}});
legend.add(ui.Label('Year of loss / degradation', {fontWeight: 'bold'}));
legend.add(ui.Thumbnail({image: ee.Image.pixelLonLat().select(0), params: {bbox: [0, 0, 1, 0.1], dimensions: '180x12', format: 'png', min: 0, max: 1, palette: yrPal}}));
legend.add(ui.Panel([ui.Label('1990 (Hansen 2001)', {fontSize: '10px'}), ui.Label('2025', {fontSize: '10px', margin: '0 0 0 60px'})], ui.Panel.Layout.flow('horizontal')));
legend.add(ui.Label('Blue = Crezee peat; green = potential extent outside peat', {fontSize: '10px'}));
legend.add(ui.Label('Magenta/cyan = 2024 loss/degradation (toggle in Layers)', {fontSize: '10px'}));
Map.add(legend);

// ---- click inspector ----
var info = ui.Panel({style: {position: 'top-right', width: '290px'}});
info.add(ui.Label('Click the map to inspect a pixel', {fontWeight: 'bold'}));
Map.add(info);
Map.onClick(function(c) {
  info.clear(); info.add(ui.Label('Loading...'));
  var pt = ee.Geometry.Point([c.lon, c.lat]);
  var stack = ee.Image.cat([peatM.unmask(0).rename('crezee_peat'), potential.unmask(0).rename('potential_extent'),
    potCons.unmask(0).rename('proposed_conservative'), potMod.unmask(0).rename('proposed_moderate'),
    relh.rename('height_above_peat_m'), lossY.unmask(0).rename('tmf_loss_year'), defY.unmask(0).rename('tmf_deforestation_year'),
    ac.select('Dec2025').rename('tmf_class_2025'),
    degY.unmask(0).rename('tmf_degradation_year'), hanY.unmask(0).rename('hansen_loss_year'),
    gfc.select('treecover2000'), nnf.select('cat').rename('nnf_cat'), nnf.select('mss_pforest'), nnf.select('mss_n')]);
  stack.reduceRegion(ee.Reducer.first(), pt, 30).evaluate(function(r) {
    info.clear();
    info.add(ui.Label(c.lat.toFixed(4) + ', ' + c.lon.toFixed(4), {fontWeight: 'bold'}));
    if (!r) { info.add(ui.Label('No data')); return; }
    var lab = function(k, v) { info.add(ui.Label(k + ': ' + v, {margin: '1px 8px'})); };
    lab('In Crezee peat', r.crezee_peat ? 'yes' : 'no');
    lab('In potential extent (current)', r.potential_extent ? 'yes' : 'no');
    lab('In proposed extent: conservative / moderate', (r.proposed_conservative ? 'yes' : 'no') + ' / ' + (r.proposed_moderate ? 'yes' : 'no'));
    lab('Height above peat surface (m)', r.height_above_peat_m === null ? 'n/a' : r.height_above_peat_m.toFixed(1));
    lab('TMF forest loss year (analysis)', r.tmf_loss_year || 'none');
    lab('TMF DeforestationYear product', r.tmf_deforestation_year || 'none');
    lab('TMF class Dec 2025', {1: '1 undisturbed', 2: '2 degraded', 3: '3 deforested', 4: '4 regrowth', 5: '5 water', 6: '6 other'}[r.tmf_class_2025] || r.tmf_class_2025);
    lab('TMF degradation year', r.tmf_degradation_year || 'none');
    lab('Hansen tree cover 2000 (%)', r.treecover2000);
    lab('Never-forest screen', ['not a candidate', '1 water', '2 natural (MSS)', '3 natural (maps)', '4 former forest/human', '5 uncertain'][r.nnf_cat] || 'n/a');
    lab('MSS 1972-80 P(forest) %, clear obs', (r.mss_pforest === 255 || r.mss_pforest === null ? 'no data' : r.mss_pforest) + ', ' + r.mss_n);
    lab('Hansen loss year (>=30% cover)', r.hansen_loss_year || 'none');
  });
});
