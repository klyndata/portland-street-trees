// Draws the street trees on a canvas layer over the Leaflet map, and reports clicks and
// drag boxes to Shiny. R decides each tree's color; see tree_message() in R/mod_map.R.
(function () {
  'use strict';

  const SELECTED = 254, HIDDEN = 255;         // codes set by encode_trees() in R
  const GRID = 512;                           // trees are indexed in GRID x GRID cells
  const TILE = 256;
  const PICK_MIN_ZOOM = 14;                   // below this, clicks pick areas, not trees
  const PICK_SLACK = 5;                       // pixels a click may miss a dot by
  const CLICK_AFTER_DRAG_MS = 300;
  const METERS_PER_CSS_PIXEL = 0.00028;       // OGC standard pixel, for the scale readout
  const EARTH_CIRCUMFERENCE = 40075016.686;

  let map, layer, trees = null, pendingPaint = null, tool = 'identify';
  const byId = id => document.getElementById(id);

  // ---- Tree positions ----------------------------------------------------------
  // trees.bin: x then y as uint32 fractions of the Web Mercator square, then trunk
  // diameters in tenths of an inch as uint16. Written by data-raw/prep.R.
  async function loadTrees() {
    const response = await fetch('trees.bin');
    if (!response.ok) throw new Error(`trees.bin: HTTP ${response.status}`);
    const buffer = await response.arrayBuffer();
    const n = buffer.byteLength / 10;
    const toFraction = v => v / 2 ** 32;
    const x = Float64Array.from(new Uint32Array(buffer, 0, n), toFraction);
    const y = Float64Array.from(new Uint32Array(buffer, 4 * n, n), toFraction);
    return buildIndex(x, y, new Uint16Array(buffer, 8 * n, n));
  }

  // Counting sort into grid cells: cell c holds order[start[c] .. start[c + 1]).
  function buildIndex(x, y, diameter) {
    const n = x.length;
    let west = 1, east = 0, north = 1, south = 0;
    for (let i = 0; i < n; i++) {
      west = Math.min(west, x[i]); east = Math.max(east, x[i]);
      north = Math.min(north, y[i]); south = Math.max(south, y[i]);
    }
    const width = (east - west) * 1.000001, height = (south - north) * 1.000001;
    const cell = new Uint32Array(n), start = new Uint32Array(GRID * GRID + 1);
    for (let i = 0; i < n; i++) {
      const column = Math.floor((x[i] - west) / width * GRID);
      const row = Math.floor((y[i] - north) / height * GRID);
      cell[i] = row * GRID + column;
      start[cell[i] + 1]++;
    }
    for (let c = 0; c < GRID * GRID; c++) start[c + 1] += start[c];
    const next = start.slice(), order = new Uint32Array(n);
    for (let i = 0; i < n; i++) order[next[cell[i]]++] = i;
    return { x, y, diameter, west, north, width, height, start, order };
  }

  // Calls visit(i) for every tree in the cells touching a box.
  function eachTreeNear(west, north, east, south, visit) {
    const t = trees;
    if (east < t.west || west > t.west + t.width || south < t.north || north > t.north + t.height) return;
    const clamp = v => Math.max(0, Math.min(GRID - 1, Math.floor(v)));
    const firstColumn = clamp((west - t.west) / t.width * GRID);
    const lastColumn = clamp((east - t.west) / t.width * GRID);
    const lastRow = clamp((south - t.north) / t.height * GRID);
    for (let row = clamp((north - t.north) / t.height * GRID); row <= lastRow; row++) {
      const end = t.start[row * GRID + lastColumn + 1];
      for (let k = t.start[row * GRID + firstColumn]; k < end; k++) visit(t.order[k]);
    }
  }

  // ---- Canvas layer --------------------------------------------------------------
  // Dot radius in pixels for zooms below each step. Small across the city, where bigger dots
  // would merge and hide the gaps between trees.
  const RADII = [
    [11, .7], [12, 1], [13, 2.3], [14, 4.3], [15, 5.8], [16, 7.5], [17, 9.5], [18, 12], [Infinity, 15]
  ];
  const SMALLEST = .55, LARGEST = 2;          // limits on scaling a dot by trunk diameter
  const MAX_RADIUS = LARGEST * RADII[RADII.length - 1][1];
  const baseRadius = zoom => RADII.find(([below]) => zoom < below)[1];
  function treeRadius(i, zoom, paint) {
    const radius = baseRadius(zoom);
    if (!paint.scale || zoom < PICK_MIN_ZOOM) return radius;
    const relative = Math.sqrt(trees.diameter[i] / 100);      // 1 at ten inches
    return radius * Math.max(SMALLEST, Math.min(LARGEST, relative));
  }

  const TreeLayer = L.GridLayer.extend({
    paint: null,

    createTile(coords) {
      const tile = document.createElement('canvas');
      const size = this.getTileSize().x;
      const density = Math.min(2, window.devicePixelRatio || 1);
      tile.width = tile.height = size * density;
      if (!this.paint || !trees) return tile;

      const context = tile.getContext('2d');
      context.scale(density, density);
      context.lineWidth = 1;
      this.drawTrees(context, coords, size);
      return tile;
    },

    drawTrees(context, coords, size) {
      const paint = this.paint, world = TILE * 2 ** coords.z;
      const left = coords.x * size, top = coords.y * size;
      const margin = MAX_RADIUS + 2;                          // dots reaching in from next door
      const selected = [];
      let fill = null;

      const draw = (i, color) => {
        const radius = treeRadius(i, coords.z, paint);
        const x = trees.x[i] * world - left, y = trees.y[i] * world - top;
        if (color !== fill) context.fillStyle = fill = color;
        if (radius < 1.6) {                                   // squares are much faster
          context.fillRect(x - radius, y - radius, 2 * radius, 2 * radius);
          return;
        }
        context.beginPath();
        context.arc(x, y, radius, 0, 2 * Math.PI);
        context.fill();
        if (radius > 3) context.stroke();
      };

      context.strokeStyle = 'rgba(255, 255, 255, .9)';
      eachTreeNear(
        (left - margin) / world, (top - margin) / world,
        (left + size + margin) / world, (top + size + margin) / world,
        i => {
          const code = paint.codes[i];
          if (code === SELECTED) selected.push(i);
          else if (code !== HIDDEN) draw(i, paint.colors[code]);
        }
      );
      context.strokeStyle = '#3a3a3a';
      selected.forEach(i => draw(i, '#ffe600'));
    }
  });

  function paintTrees(message) {
    if (!map || !trees) { pendingPaint = message; return; }
    if (!message.on) { layer.paint = null; layer.remove(); return; }
    const bytes = atob(message.codes.replace(/\s/g, ''));
    layer.paint = {
      codes: Uint8Array.from(bytes, c => c.charCodeAt(0)),
      colors: [].concat(message.colors),
      scale: message.scale
    };
    layer.setOpacity(message.opacity);
    if (map.hasLayer(layer)) layer.redraw(); else layer.addTo(map);
  }

  // Index of the visible tree under a click, or -1.
  function treeAt(latlng) {
    const zoom = map.getZoom();
    if (!trees || !layer.paint || zoom < PICK_MIN_ZOOM) return -1;
    const world = TILE * 2 ** zoom, point = map.project(latlng, zoom);
    const r = MAX_RADIUS + PICK_SLACK;
    let best = -1, bestDistance = Infinity;
    eachTreeNear((point.x - r) / world, (point.y - r) / world, (point.x + r) / world, (point.y + r) / world, i => {
      if (layer.paint.codes[i] === HIDDEN) return;
      const distance = Math.hypot(trees.x[i] * world - point.x, trees.y[i] * world - point.y);
      if (distance < bestDistance && distance <= treeRadius(i, zoom, layer.paint) + PICK_SLACK) {
        best = i; bestDistance = distance;
      }
    });
    return best;
  }

  // ---- Tools ----------------------------------------------------------------------
  function enableDragBox(onBox) {
    const style = { color: '#b89b00', weight: 1.5, fillColor: '#ffe600', fillOpacity: .2, interactive: false };
    let from = null, box = null;
    map.on('mousedown', e => {
      if (tool !== 'select') return;
      from = e.latlng;
      L.DomEvent.preventDefault(e.originalEvent);
    });
    map.on('mousemove', e => {
      if (!from) return;
      const bounds = L.latLngBounds(from, e.latlng);
      if (box) box.setBounds(bounds); else box = L.rectangle(bounds, style).addTo(map);
    });
    document.addEventListener('mouseup', () => {            // the drag may end off the map
      from = null;
      if (!box) return;
      const bounds = box.getBounds();
      box.remove(); box = null;
      onBox(bounds);
    });
  }

  function showScale() {
    const metersPerPixel = EARTH_CIRCUMFERENCE * Math.cos(map.getCenter().lat * Math.PI / 180) /
      (TILE * 2 ** map.getZoom());
    const scale = Math.round(metersPerPixel / METERS_PER_CSS_PIXEL / 100) * 100;
    byId('status-scale').textContent = `1:${scale.toLocaleString('en-US')}`;
  }

  window.TreeMap = {
    // Called once Leaflet has drawn the map. `inputs` are the ids of the Shiny inputs to set.
    init(leafletMap, inputs) {
      map = leafletMap;
      const pane = map.createPane('trees');
      pane.style.zIndex = 420;
      pane.style.pointerEvents = 'none';
      layer = new TreeLayer({ pane: 'trees', updateWhenZooming: false, maxZoom: 20 });

      const send = (input, value) => Shiny.setInputValue(input, value, { priority: 'event' });
      let boxedAt = 0;
      enableDragBox(b => {
        boxedAt = Date.now();
        send(inputs.box, { west: b.getWest(), east: b.getEast(), south: b.getSouth(), north: b.getNorth() });
      });
      map.on('click', e => {
        if (tool !== 'identify' || Date.now() - boxedAt < CLICK_AFTER_DRAG_MS) return;
        send(inputs.click, { lng: e.latlng.lng, lat: e.latlng.lat, tree: treeAt(e.latlng) });
      });
      map.on('mousemove', e => {
        byId('status-coordinate').textContent = `${e.latlng.lng.toFixed(4)}, ${e.latlng.lat.toFixed(4)}`;
      });
      map.on('zoomend moveend', showScale);
      showScale();
      new ResizeObserver(() => map.invalidateSize({ pan: false })).observe(map.getContainer());

      Shiny.setInputValue(inputs.ready, true);
      loadTrees().then(index => {
        trees = index;
        if (pendingPaint) paintTrees(pendingPaint);
        pendingPaint = null;
        document.body.dataset.trees = 'ready';
      }).catch(error => console.error('Could not load the street trees.', error));
    },

    setTool(name) {
      tool = name;
      map.dragging[name === 'select' ? 'disable' : 'enable']();
      map.getContainer().classList.toggle('selecting', name === 'select');
    },

    zoomBy(step) { map.setZoom(map.getZoom() + step); },
    paint: paintTrees,
    get map() { return map; }
  };
})();
