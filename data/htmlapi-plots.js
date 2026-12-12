function loadCss(href, integrity) {
  return new Promise((resolve, reject) => {
    if (document.querySelector(`link[href="${href}"]`)) {
      resolve();
      return;
    }
    const link = document.createElement("link");
    link.rel = "stylesheet";
    link.type = "text/css";
    link.href = href;
    if (integrity) link.integrity = integrity;
    link.crossOrigin = "";
    link.onload = resolve;
    link.onerror = reject;
    document.head.appendChild(link);
  });
}

function loadScript(src, integrity) {
  return new Promise((resolve, reject) => {
    if (document.querySelector(`script[src="${src}"]`)) {
      resolve();
      return;
    }
    const script = document.createElement("script");
    script.src = src;
    // `async=false` keeps downloads parallel but forces execution in insertion order
    script.async = false;
    if (integrity) script.integrity = integrity;
    script.crossOrigin = "";
    script.onload = resolve;
    script.onerror = reject;
    document.head.appendChild(script);
  });
}

async function loadPlotLibraries() {
  const timelinePresent = !!(document.getElementById("timelineid"));
  const mapPresent = !!(document.getElementById("mapid"));

  // only fetch the libraries that are actually needed on this page
  const neededCss = [];
  const neededScripts = [];
  if (mapPresent) {
    neededCss.push(
      ["https://unpkg.com/leaflet@1.9.4/dist/leaflet.css",
        "sha256-p4NxAoJBhIIN+hmNHrzRCf9tD/miZyoHS5obTRR9BMY="],
      ["https://unpkg.com/leaflet.markercluster@1.5.3/dist/MarkerCluster.css",
        "sha256-YU3qCpj/P06tdPBJGPax0bm6Q1wltfwjsho5TR4+TYc="],
      ["https://unpkg.com/leaflet.markercluster@1.5.3/dist/MarkerCluster.Default.css",
        "sha256-YSWCMtmNZNwqex4CEw1nQhvFub2lmU7vcCKP+XVwwXA="]
    );
    neededScripts.push(
      ["https://unpkg.com/leaflet@1.9.4/dist/leaflet.js",
        "sha256-20nQCchB9co0qIjJZRGuk2/Z9VM+kNiyxNV1lvTlZBo="],
      ["https://unpkg.com/leaflet.markercluster@1.5.3/dist/leaflet.markercluster.js",
        "sha256-Hk4dIpcqOSb0hZjgyvFOP+cEmDXUKKNE/tT542ZbNQg="]
    );
  }
  if (timelinePresent) {
    neededScripts.push(
      ["https://cdn.jsdelivr.net/npm/vega@6.2.0/build/vega.min.js",
        "sha256-6mpZNjgdBvkSRmNU4raiDrZsTUHxyp3/HgI23+5u45I="],
      ["https://cdn.jsdelivr.net/npm/vega-lite@6.4.3/build/vega-lite.min.js",
        "sha256-NamCHfg4glsFpqc+lBS1h0ehsYMhWDhY7ZA8Zjk6XH4="],
      ["https://cdn.jsdelivr.net/npm/vega-embed@7.1.0/build/vega-embed.min.js",
        "sha256-w2JUJwIZ7uWPubHZVN7K2VT7B7/Jq3gMXUQBvURc1Qw="]
    );
  }

  // CSS first so the plots render correctly while their scripts initialize
  await Promise.all(neededCss.map(([href, integrity]) => loadCss(href, integrity)));
  // then all needed scripts - downloaded in parallel, but executed in the
  // insertion order (i.e. dependency order) via `script.async = false`
  await Promise.all(neededScripts.map(([src, integrity]) => loadScript(src, integrity)));
}

function formatYear(x) {
  if (x == null || Number.isNaN(Number(x))) { return 'unknown'; }
  x = Number(x);
  return x < 0 ? `${Math.abs(x).toLocaleString()} BC` : `${x.toLocaleString()} AD`;
}

function samplePopupHTML(s) {
  let age = s.mmAge;
  if (
    age == null &&
    s.mmAgeStart != null &&
    s.mmAgeStop != null &&
    Number.isFinite(s.mmAgeStart) &&
    Number.isFinite(s.mmAgeStop)
  ) {
    age = Math.round((s.mmAgeStart + s.mmAgeStop) / 2);
  }
  const lines = [];
  lines.push('<b>Poseidon ID:</b> ' + s.mmPoseidonID);
  lines.push('<b>Package:</b> ' + s.mmPackageName);
  lines.push('<b>Package version:</b> ' + s.mmPackageVersion);
  lines.push('<b>Archive:</b> ' + s.mmArchiveName);
  lines.push('<b>Location:</b> ' + s.mmLocation);
  lines.push('<b>Age:</b> ' + formatYear(age) + " (" + formatYear(s.mmAgeStart) + " - " + formatYear(s.mmAgeStop) + ")");
  const packageLink = '<a href="/explorer/' + encodeURIComponent(s.mmArchiveName) + '/' +
      encodeURIComponent(s.mmPackageName) + '/' +
      encodeURIComponent(s.mmPackageVersion || 'latest') + '/' + encodeURIComponent(s.mmPoseidonID) +
      '" style="text-decoration: underline; cursor: pointer;">Open sample</a>';
  lines.push('<b>' + packageLink + '</b>');
  return lines.join("<br>");
}

// load the popup metadata for a sample when it gets clicked
// (the sample is addressed by archive, package, package version and Poseidon ID)
function initialiseSamplePopup(marker, id, archiveName, pac) {
  let loaded = false;
  marker.on('click', function () {
    if (loaded) return;
    loaded = true;
    fetch('/plot-data/' + encodeURIComponent(archiveName) + '/' +
          encodeURIComponent(pac.name) + '/' +
          encodeURIComponent(pac.version || 'latest') + '/' +
          encodeURIComponent(id))
      .then(res => {
        if (!res.ok) throw new Error(res.status);
        return res.json();
      })
      .then(s => {
        marker.bindPopup(samplePopupHTML(s)).openPopup();
      })
      .catch(function () {
        marker.bindPopup('<b>Poseidon ID:</b> ' + id + '<br><i>Could not load sample details.</i>').openPopup();
      });
  });
}

async function initialisePlots() {
  await loadPlotLibraries();

  function readPlotJSON(id) {
    const el = document.getElementById(id);
    return el ? JSON.parse(el.textContent) : null;
  }
  const timelineData = readPlotJSON("samples-timeline-json");
  const mapData = readPlotJSON("samples-map-json");
  if (!timelineData && !mapData) return;

  // timeline plot with Vega-Lite
  if (timelineData && document.querySelector('#timelineid')) {
      const ages = timelineData.ages;
      const binWidth = 100;
      // bin data
      const bins = new Map();
      for (const age of ages) {
          const binStart = Math.floor(age / binWidth) * binWidth;
          const binEnd = binStart + binWidth;
          const key = `${binStart}:${binEnd}`;
          if (!bins.has(key)) {
              bins.set(key, {
                  binStart,
                  binEnd,
                  count: 0
              });
          }
          bins.get(key).count += 1;
      }
      const timelineBins = Array.from(bins.values())
          .sort((a, b) => a.binStart - b.binStart)
          .map(d => {
              return {
                  binStart: d.binStart,
                  binEnd: d.binEnd,
                  binMid: (d.binStart + d.binEnd) / 2,
                  count: d.count
              };
          });
      const maxCount = Math.max(...timelineBins.map(d => d.count));
      const yMax = Math.ceil(maxCount * 1.15);
      const dataMin = Math.min(...ages);
      const dataMax = Math.max(...ages);
      const domainStart = dataMin - 2000;
      const domainEnd = dataMax + 2000;
      const timelineSpec = {
          $schema: 'https://vega.github.io/schema/vega-lite/v6.json',
          width: 'container',
          height: 115, // less than the surrounding div, to show 1px border
          autosize: { type: 'fit', contains: 'padding' },
          data: { values: timelineBins },
          layer: [{
              // main histogram bars
              params: [
                  {
                      name: 'x_zoom',
                      select: { type: 'interval', encodings: ['x'] },
                      bind: 'scales'
                  }
              ],
              mark: { type: 'bar', orient: 'vertical', color: '#13171f' },
              encoding: {
                  x: {
                      field: 'binStart',
                      type: 'quantitative',
                      bin: 'binned',
                      title: null,
                      scale: {
                          domain: [domainStart, domainEnd],
                          nice: false
                      },
                      axis: {
                          grid: true,
                          tickCount: 12,
                          labelExpr: `
                              datum.value < 0
                                ? format(abs(datum.value), ',') + ' BC'
                                : format(datum.value, ',') + ' AD'
                          `
                      }
                  },
                  x2: { field: 'binEnd' },
                  y: {
                      field: 'count',
                      type: 'quantitative',
                      title: 'Samples',
                      scale: {
                          domain: [0, yMax],
                          nice: false
                      },
                      axis: { tickMinStep: 1, tickCount: 5 }
                  },
                  y2: { datum: 0 } // force bars to extend down to zero
              }
          },
          {
              // rug/presence ticks
              mark: {
                  type: 'point',
                  color: '#d94801',
                  size: 20,
                  shape: "triangle-down"
              },
              encoding: {
                  x: { field: 'binMid', type: 'quantitative' },
                  y: { field: 'count', type: 'quantitative' },
                  yOffset: { value: -5 } // move up by 5 pixels
              }
          }],
          resolve: { scale: { x: 'shared' } },
          config: {
              view: {
                  stroke: null
              },
              axis: {
                  labelFontSize: 11,
                  titleFontSize: 12
              }
          }
      };
      vegaEmbed('#timelineid', timelineSpec, {
          actions: false,
          renderer: 'canvas'
      });
  }

  // leaflet map
  if (mapData && document.querySelector('#mapid')) {
      var mymap = L.map('mapid').setView([35, 10], 1);
      L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
          maxZoom: 19,
          attribution: 'Map data <a href="https://www.openstreetmap.org/">OpenStreetMap</a> contributors'
      }).addTo(mymap);
      // add legend
      const missingAge = timelineData ? timelineData.missingAge : '?';
      var legend = L.control({position: 'bottomright'});
      legend.onAdd = function (map) {
          var div = L.DomUtil.create('div', 'info legend');
          div.innerHTML = mapData.total + ' samples loaded<br>' +
                          mapData.missingCoordinates + ' lat/lon missing<br>' +
                          missingAge + ' ages missing<br>';
          return div;
      };
      legend.addTo(mymap);
      // MarkerCluster's default circle is only 30px wide, so a count with 5+
      // digits wraps onto a second line. Enlarge it slightly so the sample
      // count always fits on one line.
      var clusterStyles = document.createElement('style');
      clusterStyles.textContent =
          '.marker-cluster { border-radius: 25px; }' +
          '.marker-cluster div { width: 40px; height: 40px; border-radius: 20px; }' +
          '.marker-cluster span { line-height: 40px; }';
      document.head.appendChild(clusterStyles);

      function makeClusterIcon(cluster) {
          var childCount = cluster.getChildCount();
          var c = ' marker-cluster-';
          if (childCount < 10) { c += 'small'; }
          else if (childCount < 100) { c += 'medium'; }
          else { c += 'large'; }
          return L.divIcon({
              html: '<div><span>' + childCount + '</span></div>',
              className: 'marker-cluster' + c,
              iconSize: [50, 50]
          });
      }

      var markers = L.markerClusterGroup({
          chunkedLoading: true,
          iconCreateFunction: makeClusterIcon,
      });
      const lats = mapData.lat;
      const lons = mapData.lon;
      const ids = mapData.id;
      const pacs = mapData.packages;
      const pacIdx = mapData.package;
      for (var i = 0; i < lats.length; i++) {
          // markers are cheap; their expensive popup metadata is loaded on demand
          const marker = L.marker([lats[i], lons[i]])
              .bindTooltip(ids[i], {
                  direction: 'right',
                  sticky: true,
                  opacity: 1,
                  className: 'poseidon-tooltip'
              });
          initialiseSamplePopup(marker, ids[i], mapData.archive, pacs[pacIdx[i]]);
          marker.addTo(markers);
      }
      mymap.addLayer(markers);
  }

}

document.addEventListener("DOMContentLoaded", function () {
  const hasPlots =
    document.getElementById("timelineid") &&
    document.getElementById("mapid") &&
    (document.getElementById("samples-timeline-json") ||
      document.getElementById("samples-map-json"));

  if (!hasPlots) return;

  const start = () => initialisePlots();

  if ("requestIdleCallback" in window) {
    requestIdleCallback(start, { timeout: 3000 });
  } else {
    setTimeout(start, 1500);
  }
});
