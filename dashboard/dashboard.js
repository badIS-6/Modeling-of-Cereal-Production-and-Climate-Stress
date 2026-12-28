(() => {
  "use strict";

  const DATA_URL = "https://raw.githubusercontent.com/badIS-6/Modeling-of-Cereal-Production-and-Climate-Stress/main/model_table.csv";
  const GEO_URL = "https://raw.githubusercontent.com/Alaa-Taieb/map-tunisia/v1.1.0/dist/geojson/tunisia-governorates-medium.geojson";

  const $ = id => document.getElementById(id);

  const fields = {
    production_1000_qt: {
      label: "Production", unit: "1,000 quintals", short: "TOTAL PRODUCTION", digits: 1,
      description: "Production is total durum-wheat output in 1,000 quintals, not yield per hectare."
    },
    temp_dec_c: {
      label: "December temperature", unit: "°C", short: "DECEMBER MEAN TEMPERATURE", digits: 1,
      description: "Mean 2 m air temperature for December, the winter-temperature indicator used in the climate-stress scenarios."
    },
    sm_oct_nov: {
      label: "Autumn soil moisture", unit: "m³/m³", short: "AUTUMN SOIL MOISTURE", digits: 3,
      description: "Mean volumetric soil water in the upper soil layer during October–November."
    },
    rain_oct_nov_mm: {
      label: "Rainfall · Oct–Nov", unit: "mm", short: "AUTUMN RAINFALL", digits: 1,
      description: "Accumulated precipitation during October–November before the harvest year."
    },
    rain_jan_mar_mm: {
      label: "Rainfall · Jan–Mar", unit: "mm", short: "LATE-WINTER RAINFALL", digits: 1,
      description: "Accumulated precipitation during January–March of the harvest year."
    },
    ndvi_mean: {
      label: "NDVI", unit: "index", short: "NDVI", digits: 3,
      description: "Seasonal MODIS NDVI mean for February–April. It indicates vegetation greenness, not crop production directly."
    },
    vci: {
      label: "VCI", unit: "index", short: "VEGETATION CONDITION INDEX", digits: 3,
      description: "VCI normalizes seasonal NDVI against its historical minimum and maximum. Values closer to 1 indicate better relative vegetation condition."
    },
    vhi: {
      label: "VHI", unit: "index", short: "VEGETATION HEALTH INDEX", digits: 3,
      description: "VHI combines VCI and temperature-condition information. Higher values indicate better vegetation health in this index."
    }
  };

  const metricNotes = {
    production_1000_qt: "Production is reported in 1,000 quintals; it is total production, not yield per hectare.",
    temp_dec_c: "December mean temperature (°C), derived from ERA5-Land daily air temperature.",
    sm_oct_nov: "October–November mean volumetric soil water in the upper soil layer.",
    rain_oct_nov_mm: "Accumulated October–November precipitation before the harvest year.",
    rain_jan_mar_mm: "Accumulated January–March precipitation during the harvest year.",
    ndvi_mean: "February–April MODIS NDVI seasonal mean. Higher values generally indicate greener vegetation.",
    vci: "VCI expresses NDVI relative to the observed seasonal minimum and maximum; it is scaled from 0 to 1.",
    vhi: "VHI combines vegetation and temperature condition indices; higher values indicate healthier vegetation."
  };

  const aliases = new Map();
  function normalizeName(value) {
    return String(value || "")
      .normalize("NFD")
      .replace(/[\u0300-\u036f]/g, "")
      .toLowerCase()
      .replace(/^(gouvernorat de |gouvernorat d'|wilaya de |wilaya d'|le )/, "")
      .replace(/[^a-z0-9]/g, "");
  }

  const aliasPairs = [
    ["Béja", ["Beja"]],
    ["Ben Arous", ["BenArous"]],
    ["Gabès", ["Gabes"]],
    ["Gafsa", []],
    ["Jendouba", []],
    ["Kairouan", []],
    ["Kasserine", []],
    ["Kébili", ["Kebili"]],
    ["Le Kef", ["El Kef", "Kef"]],
    ["Mahdia", ["El Mahdia"]],
    ["Manouba", ["La Manouba"]],
    ["Médenine", ["Medenine"]],
    ["Monastir", []],
    ["Nabeul", []],
    ["Sfax", []],
    ["Sidi Bouzid", ["SidiBouzid"]],
    ["Siliana", []],
    ["Sousse", []],
    ["Tataouine", []],
    ["Tozeur", []],
    ["Tunis", []],
    ["Zaghouan", []],
    ["Ariana", []]
  ];
  aliasPairs.forEach(([canonical, names]) => {
    [canonical, ...names].forEach(name => aliases.set(normalizeName(name), canonical));
  });

  function canonicalName(value) {
    const key = normalizeName(value);
    return aliases.get(key) || String(value || "").trim();
  }

  let rows = [];
  let governorates = [];
  let selectedGov = "Béja";
  let selectedYear = 2000;
  let mapMetric = "production_1000_qt";
  let chart = null;
  let forecastMode = null;
  let resizeTimer = null;

  const northGovs = new Set([
    "Béja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis"
  ].map(normalizeName));

  const scenarioGovs = new Set([
    "Béja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis",
    "Kairouan", "Kasserine", "Sidi Bouzid", "Sousse", "Gafsa", "Gabès", "Médenine"
  ].map(normalizeName));

  const val = (row, key) => (row && Number.isFinite(row[key]) ? row[key] : null);
  const fmt = (number, digits = 1) =>
    number === null || number === undefined || !Number.isFinite(+number)
      ? "—"
      : Number(number).toLocaleString("en-US", {
          maximumFractionDigits: digits,
          minimumFractionDigits: digits
        });

  function parseCSV(csvText) {
    if (!csvText || !csvText.includes("governorate")) {
      throw new Error("CSV response did not contain expected columns.");
    }
    return d3.csvParse(csvText, d => {
      const row = { ...d };
      [
        "harvest_year", "production_1000_qt", "rain_oct_nov_mm", "rain_jan_mar_mm",
        "temp_dec_c", "sm_oct_nov", "ndvi_mean", "vci", "vhi"
      ].forEach(key => {
        row[key] = d[key] === "" || d[key] == null ? null : +d[key];
      });
      row._canonical = canonicalName(row.governorate);
      row._key = normalizeName(row._canonical);
      return row;
    });
  }

  function propertyName(feature) {
    const props = feature && feature.properties ? feature.properties : {};
    const candidates = [
      props.gouv_fr, props.gouv, props.governorate, props.Gouvernorat,
      props.name_fr, props.NAME_1, props.NAME, props.name, props.nom
    ];
    return candidates.find(v => typeof v === "string" && v.trim()) || "";
  }

  function isValidRing(ring) {
    if (!Array.isArray(ring) || ring.length < 4) return false;
    return ring.every(pt =>
      Array.isArray(pt) &&
      pt.length >= 2 &&
      Number.isFinite(pt[0]) &&
      Number.isFinite(pt[1])
    );
  }

  function isValidPolygonCoords(poly) {
    if (!Array.isArray(poly) || !poly.length) return false;
    return poly.every(isValidRing);
  }

  function collectPolygonCoordinates(geometry, output) {
    if (!geometry) return;
    if (geometry.type === "Polygon") {
      if (isValidPolygonCoords(geometry.coordinates)) output.push(geometry.coordinates);
    } else if (geometry.type === "MultiPolygon") {
      (geometry.coordinates || []).forEach(poly => {
        if (isValidPolygonCoords(poly)) output.push(poly);
      });
    } else if (geometry.type === "GeometryCollection") {
      (geometry.geometries || []).forEach(g => collectPolygonCoordinates(g, output));
    }
  }

  function groupGovernorateFeatures(collection) {
    if (!collection || !Array.isArray(collection.features)) {
      throw new Error("The boundary source is not a valid GeoJSON FeatureCollection.");
    }

    const groups = new Map();
    collection.features.forEach(feature => {
      const rawName = propertyName(feature);
      if (!rawName) return;

      const name = canonicalName(rawName);
      const key = normalizeName(name);
      if (!key) return;

      if (!groups.has(key)) {
        groups.set(key, {
          type: "Feature",
          properties: { ...feature.properties, gouv_fr: name, _canonical: name },
          geometry: { type: "MultiPolygon", coordinates: [] }
        });
      }
      collectPolygonCoordinates(feature.geometry, groups.get(key).geometry.coordinates);
    });

    const result = [...groups.values()]
      .filter(feature => feature.geometry.coordinates.length)
      .map(feature => {
        const seen = new Set();
        feature.geometry.coordinates = feature.geometry.coordinates.filter(polygon => {
          const signature = JSON.stringify(polygon);
          if (seen.has(signature)) return false;
          seen.add(signature);
          return true;
        });
        return feature;
      });

    if (!result.length) {
      throw new Error("No governorate polygons could be grouped from the boundary source.");
    }

    return { type: "FeatureCollection", features: result };
  }

  function rowFor(governorate, year) {
    const key = normalizeName(canonicalName(governorate));
    return rows.find(row => row._key === key && row.harvest_year === +year) || null;
  }

  function availableGovernorates() {
    return [...new Set(rows.map(row => row._canonical || canonicalName(row.governorate)))]
      .filter(Boolean)
      .sort((a, b) => a.localeCompare(b, "fr"));
  }

  function initSelects() {
    const years = [...new Set(rows.map(row => row.harvest_year))]
      .filter(Number.isFinite)
      .sort((a, b) => a - b);

    if (years.length && !years.includes(selectedYear)) {
      selectedYear = years[years.length - 1];
    }

    ["yearSelect", "heatYear"].forEach(id => {
      const select = $(id);
      if (!select) return;
      select.innerHTML = years.map(year => `<option value="${year}">${year}</option>`).join("");
      select.value = String(selectedYear);
    });

    const governorateSelect = $("govSelect");
    const govList = availableGovernorates();
    if (governorateSelect) {
      governorateSelect.innerHTML = govList
        .map(name => `<option value="${name}">${name}</option>`)
        .join("");

      if (!govList.some(name => normalizeName(name) === normalizeName(selectedGov))) {
        selectedGov = govList[0] || "";
      }
      governorateSelect.value = selectedGov;
    }
  }

  function featureRegion(feature) {
    const key = normalizeName(feature.properties._canonical || propertyName(feature));
    if (!scenarioGovs.has(key)) return "NOT IN REGIONAL MODEL";
    return northGovs.has(key) ? "NORTH" : "CENTER / SOUTH";
  }

  function colorScale(key, entries) {
    const values = entries.map(entry => entry.value).filter(Number.isFinite);
    const extent = d3.extent(values);
    const palettes = {
      production_1000_qt: ["#eee0d5", "#d5b4a3", "#b17c6d", "#744a45"],
      temp_dec_c: ["#eee0d5", "#e1b99e", "#c98972", "#934e47"],
      sm_oct_nov: ["#eee0d5", "#d9bca9", "#b88e7c", "#80544d"],
      rain_oct_nov_mm: ["#eee0d5", "#d8b9aa", "#b58b80", "#805b57"],
      rain_jan_mar_mm: ["#eee0d5", "#d8b9aa", "#b58b80", "#805b57"],
      ndvi_mean: ["#eee0d5", "#d8b9aa", "#b58b80", "#805b57"],
      vci: ["#eee0d5", "#d9bba4", "#b98773", "#80514b"],
      vhi: ["#eee0d5", "#d9bba4", "#b98773", "#80514b"]
    };
    const colors = palettes[key] || palettes.production_1000_qt;
    const min = Number.isFinite(extent[0]) ? extent[0] : 0;
    const max = Number.isFinite(extent[1]) ? extent[1] : 1;
    if (min === max) return () => colors[2];
    return d3.scaleLinear()
      .domain([min, min + (max - min) * 0.55, max])
      .range([colors[0], colors[2], colors[3]])
      .clamp(true);
  }

  function mapEntries(year, key) {
    return governorates.map(feature => {
      const name = feature.properties._canonical;
      const row = rowFor(name, year);
      return {
        feature,
        name,
        row,
        value: val(row, key),
        region: featureRegion(feature)
      };
    });
  }

  function setTooltip(event, entry, key, forecast, small) {
    if (small) return;
    const tooltip = $("mapTooltip");
    const mapBox = $("tunisiaMap")?.parentElement?.getBoundingClientRect();
    if (!tooltip || !mapBox) return;

    tooltip.style.display = "block";
    tooltip.style.left = `${Math.max(8, Math.min(event.clientX - mapBox.left + 12, mapBox.width - 245))}px`;
    tooltip.style.top = `${Math.max(8, event.clientY - mapBox.top - 16)}px`;

    let detail;
    if (forecast) {
      if (entry.region === "NOT IN REGIONAL MODEL") {
        detail = "Outside the 15-governorate regional inference sample.";
      } else if (forecast === "temperature") {
        detail = entry.region === "NORTH"
          ? "North group: stronger negative production response to warmer December in two of three model comparisons."
          : "Center/South group: the estimated temperature response is less negative than in the North.";
      } else {
        detail = "The soil-moisture scenario shows an overall negative production response; regional heterogeneity was not consistently supported.";
      }
    } else if (entry.value === null) {
      detail = "No matching observation in the modelling table for this year.";
    } else {
      detail = `${fields[key].label}: ${fmt(entry.value, fields[key].digits)} ${fields[key].unit}`;
    }
    tooltip.innerHTML = `<strong>${entry.name}</strong>${detail}`;
  }

  function collectBounds(features) {
    let minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
    const visit = coords => {
      if (!Array.isArray(coords)) return;
      if (typeof coords[0] === "number" && typeof coords[1] === "number") {
        const [x, y] = coords;
        if (Number.isFinite(x) && Number.isFinite(y)) {
          if (x < minX) minX = x;
          if (y < minY) minY = y;
          if (x > maxX) maxX = x;
          if (y > maxY) maxY = y;
        }
        return;
      }
      for (let i = 0; i < coords.length; i++) visit(coords[i]);
    };
    features.forEach(f => visit(f.geometry?.coordinates));
    return { minX, minY, maxX, maxY };
  }

  function makePlanarPath(features, width, height, padding) {
    const { minX, minY, maxX, maxY } = collectBounds(features);
    const spanX = Math.max(1e-9, maxX - minX);
    const spanY = Math.max(1e-9, maxY - minY);
    const scale = Math.min((width - padding * 2) / spanX, (height - padding * 2) / spanY);
    const offsetX = (width - spanX * scale) / 2 - minX * scale;
    const offsetY = (height - spanY * scale) / 2 + maxY * scale;

    const project = ([x, y]) => [x * scale + offsetX, -y * scale + offsetY];

    const ringToD = ring =>
      ring
        .map((pt, i) => {
          const [px, py] = project(pt);
          return `${i === 0 ? "M" : "L"}${px.toFixed(1)},${py.toFixed(1)}`;
        })
        .join(" ") + " Z";

    const pathFn = feature => {
      const g = feature.geometry;
      if (!g) return "";
      const polys = g.type === "Polygon" ? [g.coordinates] : g.type === "MultiPolygon" ? g.coordinates : [];
      return polys.map(poly => poly.map(ringToD).join(" ")).join(" ");
    };

    pathFn.centroid = feature => {
      const { minX: fx0, minY: fy0, maxX: fx1, maxY: fy1 } = collectBounds([feature]);
      return project([(fx0 + fx1) / 2, (fy0 + fy1) / 2]);
    };

    return pathFn;
  }

  function buildFittedPath(collection, width, height, padding) {
    const mercator = d3.geoMercator().fitExtent(
      [[padding, padding], [width - padding, height - padding]],
      collection
    );
    const mercatorPath = d3.geoPath(mercator);
    const [[mx0, my0], [mx1, my1]] = mercatorPath.bounds(collection);
    const mercatorOk =
      Number.isFinite(mx1 - mx0) &&
      Number.isFinite(my1 - my0) &&
      (mx1 - mx0) > width * 0.25 &&
      (my1 - my0) > height * 0.25;

    return mercatorOk
      ? mercatorPath
      : makePlanarPath(collection.features, width, height, padding);
  }

  function renderMap(svgId, key, year, options = {}) {
    const { small = false, forecast = null } = options;
    const svgElement = $(svgId);
    if (!svgElement || !governorates.length) return;

    const svg = d3.select(svgElement);
    const rect = svgElement.getBoundingClientRect();
    const width = Math.max(240, rect.width || svgElement.clientWidth || (small ? 420 : 620));
    const height = Math.max(220, rect.height || svgElement.clientHeight || (small ? 300 : 480));

    svg.selectAll("*").remove();
    svg
      .attr("viewBox", `0 0 ${width} ${height}`)
      .attr("preserveAspectRatio", "xMidYMid meet")
      .style("display", "block")
      .style("width", "100%")
      .style("min-height", small ? "220px" : "420px");

    const collection = { type: "FeatureCollection", features: governorates };
    const padding = small ? 12 : 24;
    const path = buildFittedPath(collection, width, height, padding);

    const entries = mapEntries(year, key);
    const scale = colorScale(key, entries);
    const group = svg.append("g");

    const shapes = group.selectAll("path.gov-shape")
      .data(entries, d => normalizeName(d.name))
      .join("path")
      .attr("class", entry =>
        "gov-shape" + (!small && normalizeName(entry.name) === normalizeName(selectedGov) ? " selected" : "")
      )
      .attr("d", entry => path(entry.feature))
      .attr("stroke", "#765c55")
      .attr("stroke-width", small ? 0.8 : 1.15)
      .attr("stroke-linejoin", "round")
      .attr("vector-effect", "non-scaling-stroke")
      .attr("fill", entry => {
        if (forecast === "temperature") {
          if (entry.region === "NOT IN REGIONAL MODEL") return "#e8d8ce";
          return entry.region === "NORTH" ? "#a65e52" : "#c7a18e";
        }
        if (forecast === "soil") {
          return entry.region === "NOT IN REGIONAL MODEL" ? "#e8d8ce" : "#a65e52";
        }
        return entry.value === null ? "#deded1" : scale(entry.value);
      })
      .on("mousemove", (event, entry) => setTooltip(event, entry, key, forecast, small))
      .on("mouseleave", () => {
        if (!small && $("mapTooltip")) $("mapTooltip").style.display = "none";
      })
      .on("click", (event, entry) => {
        if (small || forecast) return;
        const matching = availableGovernorates().find(
          name => normalizeName(name) === normalizeName(entry.name)
        );
        if (!matching) return;
        selectedGov = matching;
        if ($("govSelect")) $("govSelect").value = selectedGov;
        updateProfile();
        updateChart();
        renderMap("tunisiaMap", mapMetric, selectedYear);
      });

    if (!small && !forecast) {
      const labels = group.selectAll("text.gov-label")
        .data(entries.filter(entry => entry.feature.geometry.coordinates.length), d => normalizeName(d.name))
        .join("text")
        .attr("class", "gov-label")
        .attr("text-anchor", "middle")
        .attr("dominant-baseline", "central")
        .attr("font-size", width < 520 ? 9 : 11)
        .attr("fill", "#3f2e2b")
        .attr("pointer-events", "none")
        .attr("transform", entry => {
          const point = path.centroid(entry.feature);
          return Number.isFinite(point[0]) && Number.isFinite(point[1])
            ? `translate(${point[0]},${point[1]})`
            : "translate(-100,-100)";
        })
        .text(entry => entry.name);

      const accepted = [];
      labels.each(function () {
        const node = this;
        const box = node.getBBox();
        const overlaps = accepted.some(other =>
          !(box.x + box.width < other.x || other.x + other.width < box.x ||
            box.y + box.height < other.y || other.y + other.height < box.y)
        );
        if (overlaps) {
          d3.select(node).attr("display", "none");
        } else {
          accepted.push({
            x: box.x - 3, y: box.y - 2,
            width: box.width + 6, height: box.height + 4
          });
        }
      });

      if ($("mapLoader")) $("mapLoader").style.display = "none";
      if ($("mapTitle")) {
        $("mapTitle").textContent = forecast === "temperature"
          ? "Forecast · Warmer December"
          : forecast === "soil" ? "Forecast · Lower soil moisture" : fields[key].label;
      }
      if ($("mapSubtitle")) {
        $("mapSubtitle").textContent = forecast
          ? "Modelled climate-stress pattern · Scenario analysis"
          : `Harvest year · ${year}`;
      }
      if ($("legendUnit")) $("legendUnit").textContent = forecast ? "SCENARIO PATTERN" : fields[key].unit.toUpperCase();
      if ($("legendLow")) $("legendLow").textContent = forecast ? "LOWER RELATIVE EXPOSURE" : "LOW";
      if ($("legendHigh")) $("legendHigh").textContent = forecast ? "HIGHER RELATIVE EXPOSURE" : "HIGH";

      const validValues = entries.map(d => d.value).filter(Number.isFinite);
      const minV = validValues.length ? d3.min(validValues) : 0;
      const maxV = validValues.length ? d3.max(validValues) : 1;
      const gradient = forecast === "temperature"
        ? "linear-gradient(90deg,#c7a18e,#a65e52)"
        : forecast === "soil"
          ? "linear-gradient(90deg,#a65e52,#a65e52)"
          : `linear-gradient(90deg,${scale(minV)},${scale(minV + (maxV - minV) / 2)},${scale(maxV)})`;
      const legend = document.querySelector(".legend-gradient");
      if (legend) legend.style.background = gradient;
    }

    return shapes;
  }

  function updateProfile() {
    const row = rowFor(selectedGov, selectedYear);
    if ($("profileName")) $("profileName").textContent = selectedGov;
    const feature = governorates.find(item =>
      normalizeName(item.properties._canonical) === normalizeName(selectedGov)
    );
    if ($("profileRegion")) $("profileRegion").textContent = `${feature ? featureRegion(feature) : "REGION"} · TUNISIA`;
    if ($("mainMetricLabel")) $("mainMetricLabel").textContent = fields.production_1000_qt.short;
    if ($("mainMetricValue")) $("mainMetricValue").textContent = fmt(val(row, "production_1000_qt"), 1);
    if ($("mainMetricUnit")) $("mainMetricUnit").textContent = "1,000 quintals";
    if ($("statTemp")) $("statTemp").textContent = fmt(val(row, "temp_dec_c"), 1);
    if ($("statSoil")) $("statSoil").textContent = fmt(val(row, "sm_oct_nov"), 3);
    if ($("statRain")) $("statRain").textContent = fmt(val(row, "rain_oct_nov_mm"), 1);
    if ($("statVhi")) $("statVhi").textContent = fmt(val(row, "vhi"), 3);
    if ($("vegNdvi")) $("vegNdvi").textContent = fmt(val(row, "ndvi_mean"), 3);
    if ($("vegVci")) $("vegVci").textContent = fmt(val(row, "vci"), 3);
    if ($("vegVhi")) $("vegVhi").textContent = fmt(val(row, "vhi"), 3);

    if ($("meterNdvi")) $("meterNdvi").style.width = `${Math.max(0, Math.min(100, (val(row, "ndvi_mean") || 0) * 100))}%`;
    if ($("meterVci")) $("meterVci").style.width = `${Math.max(0, Math.min(100, (val(row, "vci") || 0) * 100))}%`;
    if ($("meterVhi")) $("meterVhi").style.width = `${Math.max(0, Math.min(100, (val(row, "vhi") || 0) * 100))}%`;

    if ($("insightText")) {
      $("insightText").textContent = row
        ? `${selectedGov} recorded ${fmt(row.production_1000_qt, 1)} thousand quintals in ${selectedYear}. December temperature was ${fmt(row.temp_dec_c, 1)}°C, while autumn soil moisture averaged ${fmt(row.sm_oct_nov, 3)}. These are governorate-level seasonal indicators, not causal explanations of the harvest.`
        : "No matching governorate-year observation is available in the modelling dataset.";
    }
  }

  function updateChart() {
    const canvas = $("historyChart");
    if (!canvas || !window.Chart) return;
    const key = $("chartMetric")?.value || "production_1000_qt";
    const metadata = fields[key] || fields.production_1000_qt;
    const series = rows
      .filter(row => row._key === normalizeName(selectedGov))
      .sort((a, b) => a.harvest_year - b.harvest_year);

    if ($("chartTitle")) $("chartTitle").textContent = `${metadata.label} through time`;
    if ($("chartNote")) $("chartNote").textContent = metricNotes[key] || "";
    if ($("chartUnit")) $("chartUnit").textContent = metadata.unit.toUpperCase();

    if (chart) chart.destroy();
    chart = new Chart(canvas.getContext("2d"), {
      type: "line",
      data: {
        labels: series.map(row => row.harvest_year),
        datasets: [{
          data: series.map(row => val(row, key)),
          borderColor: "#986e65",
          backgroundColor: "rgba(169,119,108,.13)",
          fill: true,
          tension: 0.28,
          pointRadius: 2.8,
          pointHoverRadius: 5,
          pointBackgroundColor: "#986e65",
          borderWidth: 2,
          spanGaps: false
        }]
      },
      options: {
        responsive: true,
        maintainAspectRatio: false,
        plugins: {
          legend: { display: false },
          tooltip: {
            backgroundColor: "#49312f",
            padding: 11,
            callbacks: {
              label: context => `${fmt(context.parsed.y, metadata.digits)} ${metadata.unit}`
            }
          }
        },
        scales: {
          x: { grid: { display: false }, ticks: { color: "#89948a", maxTicksLimit: 8 } },
          y: { grid: { color: "#e9e8df" }, ticks: { color: "#89948a", maxTicksLimit: 5 } }
        }
      }
    });
  }

  function updateMaps() {
    if (forecastMode) {
      renderMap("tunisiaMap", mapMetric, selectedYear, { forecast: forecastMode });
      return;
    }
    renderMap("tunisiaMap", mapMetric, selectedYear);
    const heatYear = +($("heatYear")?.value || selectedYear);
    renderMap("tempHeatMap", "temp_dec_c", heatYear, { small: true });
    renderMap("soilHeatMap", "sm_oct_nov", heatYear, { small: true });
  }

  function setForecast(mode) {
    forecastMode = mode;
    mapMetric = mode === "temperature" ? "temp_dec_c" : "sm_oct_nov";
    if ($("mapMetric")) $("mapMetric").value = mapMetric;
    renderMap("tunisiaMap", mapMetric, selectedYear, { forecast: mode });

    if ($("insightText")) {
      $("insightText").textContent = mode === "temperature"
        ? "Scenario: +1°C in December. All three models estimate a negative production response. Two models identify a more negative response in the North than in the Center/South. Red marks the North in this regional pattern; it is not a forecast of actual future temperatures."
        : "Scenario: autumn soil moisture reduced by 0.5 standard deviations. All three models estimate a negative overall production response. The evidence does not establish a consistent North versus Center/South difference, so the map uses one uniform scenario colour.";
    }

    if ($("mainMetricLabel")) $("mainMetricLabel").textContent = "SCENARIO";
    if ($("mainMetricValue")) $("mainMetricValue").textContent = mode === "temperature" ? "+1°C" : "−0.5 SD";
    if ($("mainMetricUnit")) {
      $("mainMetricUnit").textContent = mode === "temperature"
        ? "December temperature change"
        : "Autumn soil moisture change";
    }
    if ($("profileName")) $("profileName").textContent = "Tunisia · scenario";
    if ($("profileRegion")) $("profileRegion").textContent = "MODEL-BASED STRESS PATTERN";
    if ($("statTemp")) $("statTemp").textContent = mode === "temperature" ? "+1°C" : "—";
    if ($("statSoil")) $("statSoil").textContent = mode === "soil" ? "−0.5 SD" : "—";
    if ($("statRain")) $("statRain").textContent = "—";
    if ($("statVhi")) $("statVhi").textContent = "—";
    ["vegNdvi", "vegVci", "vegVhi"].forEach(id => { if ($(id)) $(id).textContent = "—"; });
    ["meterNdvi", "meterVci", "meterVhi"].forEach(id => { if ($(id)) $(id).style.width = "0"; });

    if ($("chartTitle")) $("chartTitle").textContent = "Scenario summary";
    if ($("chartNote")) {
      $("chartNote").textContent = mode === "temperature"
        ? "North has a stronger negative production response in two of three model contrasts."
        : "All three models estimate a negative overall production response; regional heterogeneity is not consistently supported.";
    }

    const canvas = $("historyChart");
    if (canvas && window.Chart) {
      if (chart) chart.destroy();
      const values = mode === "temperature" ? [-4.47, -1.36, -1.23] : [-0.38, -3.50, -3.69];
      chart = new Chart(canvas.getContext("2d"), {
        type: "bar",
        data: {
          labels: ["GAM", "Quantile regression", "Mixed Effects"],
          datasets: [{
            data: values,
            backgroundColor: ["#b76b58", "#c9a38f", "#8d625a"],
            borderRadius: 2
          }]
        },
        options: {
          responsive: true,
          maintainAspectRatio: false,
          plugins: {
            legend: { display: false },
            tooltip: { callbacks: { label: context => `${context.parsed.y.toFixed(2)}% mean production change` } }
          },
          scales: {
            x: { grid: { display: false }, ticks: { color: "#89948a" } },
            y: { grid: { color: "#e9e8df" }, ticks: { color: "#89948a", callback: value => `${value}%` } }
          }
        }
      });
    }

    document.querySelector(".map-panel")?.scrollIntoView({ behavior: "smooth", block: "start" });
  }

  function restoreObservedView() {
    forecastMode = null;
    updateProfile();
    updateChart();
    updateMaps();
  }

  function bindControls() {
    $("yearSelect")?.addEventListener("change", event => {
      selectedYear = +event.target.value;
      if ($("heatYear")) $("heatYear").value = String(selectedYear);
      forecastMode = null;
      updateProfile();
      updateMaps();
    });

    $("heatYear")?.addEventListener("change", event => {
      renderMap("tempHeatMap", "temp_dec_c", +event.target.value, { small: true });
      renderMap("soilHeatMap", "sm_oct_nov", +event.target.value, { small: true });
    });

    $("govSelect")?.addEventListener("change", event => {
      selectedGov = event.target.value;
      forecastMode = null;
      updateProfile();
      updateChart();
      updateMaps();
    });

    $("mapMetric")?.addEventListener("change", event => {
      mapMetric = event.target.value;
      forecastMode = null;
      updateMaps();
      updateProfile();
    });

    $("chartMetric")?.addEventListener("change", updateChart);
    $("forecastTempBtn")?.addEventListener("click", () => setForecast("temperature"));
    $("forecastSoilBtn")?.addEventListener("click", () => setForecast("soil"));
    $("tunisiaMap")?.addEventListener("dblclick", restoreObservedView);

    window.addEventListener("resize", () => {
      clearTimeout(resizeTimer);
      resizeTimer = setTimeout(() => {
        if (governorates.length) updateMaps();
      }, 150);
    });
  }

  async function start() {
    const status = $("dataStatus");
    const loader = $("mapLoader");
    try {
      if (!window.d3) throw new Error("D3.js did not load.");
      if (!window.Chart) throw new Error("Chart.js did not load.");

      const results = await Promise.allSettled([
        d3.text(DATA_URL),
        d3.json(GEO_URL)
      ]);
      const failed = results
        .map((result, index) => ({ result, label: index === 0 ? "CSV modelling table" : "GeoJSON governorate boundaries" }))
        .filter(item => item.result.status === "rejected");
      if (failed.length) {
        const reason = failed.map(item => {
          const error = item.result.reason;
          return `${item.label}: ${error && error.message ? error.message : String(error)}`;
        }).join(" | ");
        throw new Error(reason);
      }

      rows = parseCSV(results[0].value);
      governorates = groupGovernorateFeatures(results[1].value).features;

      const dataNames = new Set(rows.map(row => row._key));
      const mapNames = new Set(governorates.map(feature => normalizeName(feature.properties._canonical)));
      const matched = [...mapNames].filter(name => dataNames.has(name)).length;

      if (!rows.length) throw new Error("The modelling table loaded but contains no observations.");
      if (!governorates.length) throw new Error("No governorate polygons were found in the GeoJSON.");

      initSelects();
      bindControls();

      if (status) status.textContent = `DATA READY · ${rows.length} RECORDS · ${matched}/${governorates.length} MAP MATCHES`;

      updateProfile();
      updateChart();
      updateMaps();
      if (loader) loader.style.display = "none";
    } catch (error) {
      console.error("Dashboard initialization failed:", error);
      if (status) status.textContent = `INITIALIZATION ERROR · ${error.message || error}`;
      if (loader) {
        loader.style.display = "flex";
        loader.textContent = `Dashboard could not initialize: ${error.message || error}.`;
      }
    }
  }

  start();
})();
