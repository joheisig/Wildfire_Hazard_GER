// map.js
document.addEventListener("DOMContentLoaded", function () {

    // 1. Initialize Map
    const map = L.map('map', {
        center: [51.1657, 10.4515],
        zoom: 6,
        fadeAnimation: false
    });

    // 2. Basemaps
    const osmLayer = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
        attribution: '© OpenStreetMap'
    }).addTo(map);

    const satelliteLayer = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}', {
        attribution: 'Tiles © Esri'
    });

    const terrainLayer = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/World_Shaded_Relief/MapServer/tile/{z}/{y}/{x}', {
        attribution: 'Tiles &copy; Esri &mdash; Source: Esri',
        maxZoom: 13
    });

    const BASEMAPS = { osm: osmLayer, satellite: satelliteLayer, terrain: terrainLayer };

    // 3. State
    let activeVariable = 'WildFireHazard';
    let isContinuous = false;
    let activeMoisture = 'D1L1';
    let activeWind = '97';
    let currentOpacity = 0.7;
    let hideUnburnable = false;
    let germanyBounds = null;

    // Continuous variables: raw COG integers * scale = true value.
    //   Burn probability: raw 0–100  -> 0–1
    //   Flame length:     raw 0–762  -> 0–7.62 m
    const CONTINUOUS_RANGES = {
        CondBurnProbability_continuous: { min: 0, max: 1,    scale: 0.01 },
        CondFlameLength_continuous:     { min: 0, max: 7.62, scale: 0.01 }
    };

    const CONTINUOUS_LABELS = {
        CondBurnProbability_continuous: 'Burn Probability',
        CondFlameLength_continuous: 'Flame Length (m)'
    };

    // Categorical legend definitions — exact colors & labels from index.qmd
    const HAZARD_ITEMS = [
        { color: '#4ADCFF', label: 'Lowest' },
        { color: '#93FFBC', label: 'Lower' },
        { color: '#FAF96A', label: 'Medium' },
        { color: '#F4853B', label: 'Higher' },
        { color: '#E0001B', label: 'Highest' },
        { color: '#7A7A7A', label: 'Unburned' },
        { color: '#CCCCCC', label: 'Unburnable' }
    ];

    const CATEGORICAL_LEGENDS = {
        WildFireHazard:            { title: 'Wildfire Hazard & Burn Probability', items: HAZARD_ITEMS },
        CondBurnProbability_class: { title: 'Wildfire Hazard & Burn Probability', items: HAZARD_ITEMS },
        CondFlameLength_class: {
            title: 'Flame Length',
            items: [
                { color: '#4ADCFF', label: '<0.6 m' },
                { color: '#93FFBC', label: '0.6-1.2 m' },
                { color: '#A4E758', label: '1.2-1.8 m' },
                { color: '#FAF96A', label: '1.8-2.4 m' },
                { color: '#F4853B', label: '2.4-3.6 m' },
                { color: '#E0001B', label: '>3.6 m' },
                { color: '#7A7A7A', label: 'Unburned' },
                { color: '#CCCCCC', label: 'Unburnable' }
            ]
        }
    };

    // The single currently-displayed layer and its georaster
    let activeLayer = null;
    let activeGeoraster = null;

    // Cache of parsed georaster PROMISES by filename (instant re-selection).
    const georasterCache = new Map();

    // Monotonic token: async results with token != requestId are stale -> discarded.
    let requestId = 0;

    // 4. Helpers
    function fileNameFor(variable) {
        // WildFireHazard has no suffix in the radio value -> default to the class raster.
        // FIX: the underscore before "class" was missing ("WildFireHazardclass_...").
        const base = /_(class|continuous)$/.test(variable) ? variable : `${variable}_class`;
        return `${base}_${activeMoisture}_p_${activeWind}.tif`;
    }

    function createColorFn(georaster) {
        return function (pixelValues) {
            const val = pixelValues[0];
            if (val === georaster.noDataValue || val === 0 || (hideUnburnable && val === 8)) return null;
            if (georaster.palette && georaster.palette[val]) {
                const c = georaster.palette[val];
                return `rgba(${c[0]}, ${c[1]}, ${c[2]}, ${c[3] / 255})`;
            }
            return `rgba(255, 0, 0, 1.0)`;
        };
    }

    // White -> Orange (#ff8000) -> Red (#ff0000), matching the legend gradient.
    // Precomputed into a 256-step lookup table (much faster than per-pixel string building).
    const CONTINUOUS_LUT = (() => {
        const lut = new Array(256);
        for (let i = 0; i < 256; i++) {
            const t = i / 255;
            let r, g, b;
            if (t <= 0.5) {                 // white (255,255,255) -> orange (255,128,0)
                const s = t / 0.5;
                r = 255;
                g = Math.round(255 - 127 * s);
                b = Math.round(255 * (1 - s));
            } else {                        // orange (255,128,0) -> red (255,0,0)
                const s = (t - 0.5) / 0.5;
                r = 255;
                g = Math.round(128 * (1 - s));
                b = 0;
            }
            lut[i] = `rgb(${r}, ${g}, ${b})`;
        }
        return lut;
    })();

    function createContinuousColorFn(georaster, variable) {
        const { min, max, scale } = CONTINUOUS_RANGES[variable] || { min: 0, max: 1, scale: 1 };
        const span = max - min;
        const noData = georaster.noDataValue;

        return function (pixelValues) {
            const raw = pixelValues[0];
            if (raw === null || raw === undefined || Number.isNaN(raw) || raw === noData) return null;

            const val = raw * scale;                // FIX: was raw / scale (x100 too large)

            // Anything outside the valid range is a nodata sentinel (e.g. -9999, 65535)
            if (val < min || val > max * 1.01) return null;

            const t = Math.min(1, Math.max(0, (val - min) / span));
            return CONTINUOUS_LUT[Math.round(t * 255)];
        };
    }

    function getGeoraster(fileName) {
        if (!georasterCache.has(fileName)) {
            const url = new URL(`data/cog/${fileName}`, window.location.href).href;
            const promise = parseGeoraster(url).catch(err => {
                // FIX: don't cache failures forever — allow a retry on next selection
                georasterCache.delete(fileName);
                throw err;
            });
            georasterCache.set(fileName, promise);
        }
        return georasterCache.get(fileName);
    }

    function buildLayer(georaster, variable, continuous) {
        const layer = new GeoRasterLayer({
            georaster: georaster,
            resolution: 128,
            opacity: currentOpacity,
            pixelValuesToColorFn: continuous
                ? createContinuousColorFn(georaster, variable)
                : createColorFn(georaster),
            keepBuffer: 0,            // don't retain tiles from other zoom levels (no zoom-back ghosting)
            updateWhenZooming: false
        });
        layer.on('tileerror', e => console.warn('Tile error', fileNameFor(variable), e.coords, e.error));
        return layer;
    }

    function removeLayerSafe(layer) {
        if (layer && map.hasLayer(layer)) map.removeLayer(layer);
    }

    function updateMap() {
        const token = ++requestId;

        // Snapshot state NOW, so a slow load can't pick up a later click's settings
        const variable = activeVariable;
        const continuous = isContinuous;
        const fileName = fileNameFor(variable);

        getGeoraster(fileName).then(georaster => {
            if (token !== requestId) return;          // stale -> discard

            const oldLayer = activeLayer;
            const newLayer = buildLayer(georaster, variable, continuous);

            newLayer.addTo(map);

            // Instant paint without pan/zoom: force the tile pyramid to reposition
            if (typeof newLayer._resetView === 'function') {
                newLayer._resetView();
            } else {
                map._resetView(map.getCenter(), map.getZoom());
            }

            activeLayer = newLayer;
            activeGeoraster = georaster;
            if (!germanyBounds) germanyBounds = newLayer.getBounds();

            // Remove previous layer once the new one has drawn, with a safety net
            const cleanup = () => {
                if (oldLayer && oldLayer !== activeLayer) removeLayerSafe(oldLayer);
            };
            newLayer.once('load', cleanup);
            setTimeout(cleanup, 1200);

        }).catch(err => {
            if (token !== requestId) return;
            console.error(`Error loading COG "${fileName}":`, err);
            // FIX: never leave the PREVIOUS variable on screen when the new one failed
            removeLayerSafe(activeLayer);
            activeLayer = null;
            activeGeoraster = null;
        });
    }

    // 6. Controls (unchanged)
    const ActionButtons = L.Control.extend({
        options: { position: 'topleft' },
        onAdd: function () {
            const container = L.DomUtil.create('div', 'leaflet-bar leaflet-control');
            const zoomBtn = L.DomUtil.create('a', '', container);
            zoomBtn.innerHTML = '🔍';
            zoomBtn.title = 'Zoom to Extent';
            L.DomEvent.on(zoomBtn, 'click', (e) => { L.DomEvent.stop(e); if (germanyBounds) map.fitBounds(germanyBounds); });

            const fsBtn = L.DomUtil.create('a', '', container);
            fsBtn.innerHTML = '⛶';
            fsBtn.title = 'Fullscreen';
            L.DomEvent.on(fsBtn, 'click', (e) => {
                L.DomEvent.stop(e);
                if (!document.fullscreenElement) document.getElementById('map').requestFullscreen();
                else document.exitFullscreen();
            });
            return container;
        }
    });
    map.addControl(new ActionButtons());

    const DashboardControl = L.Control.extend({
        options: { position: 'topright' },
        onAdd: function () {
            const container = L.DomUtil.create('div', 'custom-dashboard-control');
            container.style.background = '#6b6b6bd3';
            container.style.color = '#f4f4f4';
            container.style.padding = '12px';
            container.style.borderRadius = '5px';
            container.style.width = '180px';
            container.innerHTML = `
                <div style="font-weight: bold; margin-bottom: 5px;">Variable</div>
                <label><input type="radio" name="var-group" value="WildFireHazard" checked> Wildfire Hazard</label><br>
                <label><input type="radio" name="var-group" value="CondBurnProbability_class"> Burn Probability</label><br>
                <label><input type="radio" name="var-group" value="CondBurnProbability_continuous"> Burn Probability (cont.)</label><br>
                <label><input type="radio" name="var-group" value="CondFlameLength_class"> Flame Length</label><br>
                <label><input type="radio" name="var-group" value="CondFlameLength_continuous"> Flame Length (cont.)</label><br>

                <div style="font-weight: bold; margin-top: 10px;">Moisture</div>
                <label><input type="radio" name="moisture-group" value="D1L1" checked> D1L1</label>
                <label><input type="radio" name="moisture-group" value="D2L2"> D2L2</label>
                <label><input type="radio" name="moisture-group" value="D3L3"> D3L3</label>

                <div style="font-weight: bold; margin-top: 10px;">Wind Percentile</div>
                <label><input type="radio" name="wind-group" value="80"> 80th</label>
                <label><input type="radio" name="wind-group" value="90"> 90th</label>
                <label><input type="radio" name="wind-group" value="97" checked> 97th</label>

                <hr/>

                <div style="margin-top: 10px;"><input type="checkbox" id="hide-unburnable"> Hide Unburnable</div>

                <div style="font-weight: bold; margin-top: 10px;">Opacity</div>
                <div style="margin-top: 5px;"> <input type="range" id="opacity-slider" min="0" max="1" step="0.1" value="0.7"></div>

                <div style="font-weight: bold; margin-top: 10px;">Basemap</div>
                <label><input type="radio" name="basemap-group" value="osm" checked> OpenStreetMap</label><br>
                <label><input type="radio" name="basemap-group" value="satellite"> Satellite</label><br>
                <label><input type="radio" name="basemap-group" value="terrain"> Terrain</label>

                <div style="font-weight: bold; margin-top: 10px;">Legend</div>
                <div id="colorbar-container" style="margin-top: 6px;"></div>
                `;
            L.DomEvent.disableClickPropagation(container);
            return container;
        }
    });
    map.addControl(new DashboardControl());

    // Legend (continuous color bar OR categorical swatches)
    function updateColorBar() {
        const el = document.getElementById('colorbar-container');
        if (!el) return;

        if (isContinuous) {
            const label = CONTINUOUS_LABELS[activeVariable] || '';
            const range = CONTINUOUS_RANGES[activeVariable] || { min: 0, max: 1 };
            const mid = +((range.min + range.max) / 2).toFixed(2);
            const gradient = 'linear-gradient(to right, #ffffff, #ff8000, #ff0000)';
            el.innerHTML = `
                <div style="font-weight: bold; font-size: 11px; margin-bottom: 3px;">${label}</div>
                <div style="width: 100%; height: 14px; border-radius: 2px; background: ${gradient}; border: 1px solid #ccc;"></div>
                <div style="display: flex; justify-content: space-between; font-size: 10px; margin-top: 2px;">
                    <span>${range.min}</span>
                    <span>${mid}</span>
                    <span>${range.max}</span>
                </div>
            `;
        } else {
            const legend = CATEGORICAL_LEGENDS[activeVariable];
            if (!legend) { el.innerHTML = ''; return; }
            const items = hideUnburnable
                ? legend.items.filter(it => it.label !== 'Unburnable')
                : legend.items;
            const rows = items.map(it => `
                <div style="display: flex; align-items: center;">
                    <span style="display: inline-block; width: 16px; height: 16px; background: ${it.color}; margin-right: 8px; border: 1px solid #bbb; border-radius: 3px;"></span>
                    <span style="font-size: 11px;">${it.label}</span>
                </div>
            `).join('');
            el.innerHTML = `
                <div style="font-weight: bold; font-size: 11px; margin-bottom: 6px;">${legend.title}</div>
                <div style="display: grid; grid-template-columns: 1fr 1fr; gap: 6px 10px;">${rows}</div>
            `;
        }
    }

    // 7. Event Listeners
    document.querySelectorAll('input[name="var-group"]').forEach(r => r.addEventListener('change', (e) => {
        activeVariable = e.target.value;
        isContinuous = activeVariable.endsWith('_continuous');
        updateColorBar();
        updateMap();
    }));
    document.querySelectorAll('input[name="moisture-group"]').forEach(r => r.addEventListener('change', (e) => { activeMoisture = e.target.value; updateMap(); }));
    document.querySelectorAll('input[name="wind-group"]').forEach(r => r.addEventListener('change', (e) => { activeWind = e.target.value; updateMap(); }));

    document.getElementById('hide-unburnable').addEventListener('change', (e) => {
        hideUnburnable = e.target.checked;
        updateColorBar();   // legend drops/restores the "Unburnable" swatch
        updateMap();        // rebuild -> no stale-zoom tiles survive
    });

    document.getElementById('opacity-slider').addEventListener('input', (e) => {
        currentOpacity = parseFloat(e.target.value);
        if (activeLayer) activeLayer.setOpacity(currentOpacity);
    });

    document.querySelectorAll('input[name="basemap-group"]').forEach(r => r.addEventListener('change', (e) => {
        const selected = BASEMAPS[e.target.value];
        Object.values(BASEMAPS).forEach(layer => {
            if (layer !== selected && map.hasLayer(layer)) map.removeLayer(layer);
        });
        if (selected && !map.hasLayer(selected)) selected.addTo(map);
        if (activeLayer) activeLayer.bringToFront();   // keep raster above the basemap
    }));

    // Initial Load
    updateColorBar();
    updateMap();
});