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
      label: "December temperature", unit: "Â°C", short: "DECEMBER MEAN TEMPERATURE", digits: 1,
      description: "Mean 2 m air temperature for December, the winter-temperature indicator used in the climate-stress scenarios."
    },
    sm_oct_nov: {
      label: "Autumn soil moisture", unit: "mÂ³/mÂ³", short: "AUTUMN SOIL MOISTURE", digits: 3,
      description: "Mean volumetric soil water in the upper soil layer during Octoberâ€“November."
    },
    rain_oct_nov_mm: {
      label: "Rainfall Â· Octâ€“Nov", unit: "mm", short: "AUTUMN RAINFALL", digits: 1,
      description: "Accumulated precipitation during Octoberâ€“November before the harvest year."
    },
    rain_jan_mar_mm: {
      label: "Rainfall Â· Janâ€“Mar", unit: "mm", short: "LATE-WINTER RAINFALL", digits: 1,
      description: "Accumulated precipitation during Januaryâ€“March of the harvest year."
    },
    ndvi_mean: {
      label: "NDVI", unit: "index", short: "NDVI", digits: 3,
      description: "Seasonal MODIS NDVI mean for Februaryâ€“April. It indicates vegetation greenness, not crop production directly."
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
    temp_dec_c: "December mean temperature (Â°C), derived from ERA5-Land daily air temperature.",
    sm_oct_nov: "Octoberâ€“November mean volumetric soil water in the upper soil layer.",
    rain_oct_nov_mm: "Accumulated Octoberâ€“November precipitation before the harvest year.",
    rain_jan_mar_mm: "Accumulated Januaryâ€“March precipitation during the harvest year.",
    ndvi_mean: "Februaryâ€“April MODIS NDVI seasonal mean. Higher values generally indicate greener vegetation.",
    vci: "VCI expresses NDVI relative to the observed seasonal minimum and maximum; it is scaled from 0 to 1.",
    vhi: "VHI combines vegetation and temperature condition indices; higher values indicate healthier vegetation."
  };

  // Canonical names and aliases keep the CSV and GeoJSON naming conventions aligned.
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
    ["Beja", ["BÃ©ja", "Beja"]],
    ["Ben Arous", ["Ben Arous", "BenArous"]],
    ["Gabes", ["GabÃ¨s", "Gabes"]],
    ["Gafsa", ["Gafsa"]],
    ["Jendouba", ["Jendouba"]],
    ["Kairouan", ["Kairouan"]],
    ["Kasserine", ["Kasserine"]],
    ["Kebili", ["KÃ©bili", "Kebili"]],
    ["Le Kef", ["Le Kef", "El Kef", "Kef"]],
    ["Mahdia", ["Mahdia", "El Mahdia"]],
    ["Manouba", ["Manouba", "La Manouba"]],
    ["Medenine", ["MÃ©denine", "Medenine"]],
    ["Monastir", ["Monastir"]],
    ["Nabeul", ["Nabeul"]],
    ["Sfax", ["Sfax"]],
    ["Sidi Bouzid", ["Sidi Bouzid", "SidiBouzid"]],
    ["Siliana", ["Siliana"]],
    ["Sousse", ["Sousse"]],
    ["Tataouine", ["Tataouine"]],
    ["Tozeur", ["Tozeur"]],
    ["Tunis", ["Tunis"]],
    ["Zaghouan", ["Zaghouan"]],
    ["Ariana", ["Ariana"]],
    ["Ben Arous", ["Ben Arous"]]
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
  let selectedGov = "BÃ©ja";
  let selectedYear = 2000;
  let mapMetric = "production_1000_qt";
  let chart = null;
  let forecastMode = null;

  const northGovs = new Set([
    "BÃ©ja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis"
  ].map(normalizeName));

  const scenarioGovs = new Set([
    "BÃ©ja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis",
    "Kairouan", "Kasserine", "Sidi Bouzid", "Sousse", "Gafsa", "GabÃ¨s", "Medenine"
  ].map(normalizeName));

  const val = (row, key) => row && Number.isFinite(row[key]) ? row[key] : null;
  const fmt = (number, digits = 1) =>
    number === null || number === undefined || !Number.isFinite(+number)
      ? "â€”"
      : Number(number).toLocaleString("en-US", {
          maximumFractionDigits: digits,
          minimumFractionDigits: digits
        });

  function parseCSV(csvText) {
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

  // Combine all polygons belonging to the same governorate into one GeoJSON feature.
  // This prevents repeated governorate labels and inconsistent styling of multipart areas.
  function collectPolygonCoordinates(geometry, output) {
    if (!geometry) return;
    if (geometry.type === "Polygon") {
      output.push(geometry.coordinates);
    } else if (geometry.type === "MultiPolygon") {
      output.push(...geometry.coordinates);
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
        // Drop repeated polygon coordinate arrays if the source contains duplicate records.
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
    return [...new Set(rows.map(row => row.governorate))].sort((a, b) => a.localeCompare(b, "fr"));
  }

  function initSelects() {
    const years = [...new Set(rows.map(row => row.harvest_year))]
      .filter(Number.isFinite)
      .sort((a, b) => a - b);

    ["yearSelect", "heatYear"].forEach(id => {
      const select = $(id);
      if (!select) return;
      select.innerHTML = years.map(year => `<option value="${year}">${year}</option>`).join("");
      select.value = String(selectedYear);
    });

    const governorateSelect = $("govSelect");
    governorateSelect.innerHTML = availableGovernorates()
      .map(name => `<option value="${name}">${name}</option>`)
      .join("");

    if (!availableGovernorates().some(name => normalizeName(name) === normalizeName(selectedGov))) {
      selectedGov = availableGovernorates()[0] || "";
    }
    governorateSelect.value = selectedGov;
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
    if (min === max) {
      return () => colors[2];
    }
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
    const mapBox = $("tunisiaMap").getBoundingClientRect();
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

  function renderMap(svgId, key, year, options = {}) {
    const { small = false, forecast = null } = options;
    const svgElement = $(svgId);
    if (!svgElement || !governorates.length) return;

    const svg = d3.select(svgElement);
    const width = svgElement.clientWidth || (small ? 420 : 620);
    const height = svgElement.clientHeight || (small ? 300 : 480);

    svg.selectAll("*").remove();
    svg.attr("viewBox", `0 0 ${width} ${height}`)
      .attr("preserveAspectRatio", "xMidYMid meet");

    const collection = { type: "FeatureCollection", features: governorates };
    const padding = small ? 12 : 24;
    // fitExtent computes both scale and translation. Do not overwrite its
    // translation afterwards: doing so shifts the fitted geometry and can
    // push parts of the map outside the SVG viewport.
    const projection = d3.geoMercator().fitExtent(
      [[padding, padding], [width - padding, height - padding]],
      collection
    );
    const path = d3.geoPath(projection);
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
      // Set boundary styling in JS so the governorate outlines remain visible
      // even if the site's CSS does not contain a .gov-shape rule.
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
        $("govSelect").value = selectedGov;
        updateProfile();
        updateChart();
        renderMap("tunisiaMap", mapMetric, selectedYear);
      });

    const renderedShapes = shapes.nodes().filter(node => {
      const d = node.getAttribute("d");
      return d && d !== "null" && !d.includes("NaN");
    }).length;
    if (renderedShapes === 0) {
      throw new Error("Governorate geometries loaded, but D3 could not project them into the map. Check the GeoJSON coordinate order and CRS.");
    }

    // Exactly one label per grouped governorate. Use one centroid for the complete
    // multipart geometry, rather than placing a label on every source polygon.
    if (!small && !forecast) {
      const labels = group.selectAll("text.gov-label")
        .data(entries.filter(entry => entry.feature.geometry.coordinates.length), d => normalizeName(d.name))
        .join("text")
        .attr("class", "gov-label")
        .attr("text-anchor", "middle")
        .attr("dominant-baseline", "central")
        .attr("font-size", width < 520 ? 9 : 11)
        .attr("pointer-events", "none")
        .attr("transform", entry => {
          const point = path.centroid(entry.feature);
          return Number.isFinite(point[0]) && Number.isFinite(point[1])
            ? `translate(${point[0]},${point[1]})`
            : "translate(-100,-100)";
        })
        .text(entry => entry.name);

      // Avoid a pile-up of labels in northern Tunisia: keep the larger-area label
      // when two label bounding boxes overlap. All governorates remain clickable.
      const accepted = [];
      labels.each(function(entry) {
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
    }

    if (!small) {
      $("mapLoader").style.display = "none";
      $("mapTitle").textContent = forecast === "temperature"
        ? "Forecast Â· Warmer December"
        : forecast === "soil" ? "Forecast Â· Lower soil moisture" : fields[key].label;
      $("mapSubtitle").textContent = forecast
        ? "Modelled climate-stress pattern Â· Scenario analysis"
        : `Harvest year Â· ${year}`;
      $("legendUnit").textContent = forecast ? "SCENARIO PATTERN" : fields[key].unit.toUpperCase();
      $("legendLow").textContent = forecast ? "LOWER RELATIVE EXPOSURE" : "LOW";
      $("legendHigh").textContent = forecast ? "HIGHER RELATIVE EXPOSURE" : "HIGH";
      const gradient = forecast === "temperature"
        ? "linear-gradient(90deg,#c7a18e,#a65e52)"
        : forecast === "soil"
          ? "linear-gradient(90deg,#a65e52,#a65e52)"
          : `linear-gradient(90deg,${scale( d3.min(entries, d => d.value) ?? 0)},${scale((d3.min(entries, d => d.value) ?? 0) + ((d3.max(entries, d => d.value) ?? 1) - (d3.min(entries, d => d.value) ?? 0)) / 2)},${scale(d3.max(entries, d => d.value) ?? 1)})`;
      const legend = document.querySelector(".legend-gradient");
      if (legend) legend.style.background = gradient;
    }

    return shapes;
  }

  function updateProfile() {
    const row = rowFor(selectedGov, selectedYear);
    $("profileName").textContent = selectedGov;
    const feature = governorates.find(item =>
      normalizeName(item.properties._canonical) === normalizeName(selectedGov)
    );
    $("profileRegion").textContent = `${feature ? featureRegion(feature) : "REGION"} Â· TUNISIA`;
    $("mainMetricLabel").textContent = fields.production_1000_qt.short;
    $("mainMetricValue").textContent = fmt(val(row, "production_1000_qt"), 1);
    $("mainMetricUnit").textContent = "1,000 quintals";
    $("statTemp").textContent = fmt(val(row, "temp_dec_c"), 1);
    $("statSoil").textContent = fmt(val(row, "sm_oct_nov"), 3);
    $("statRain").textContent = fmt(val(row, "rain_oct_nov_mm"), 1);
    $("statVhi").textContent = fmt(val(row, "vhi"), 3);
    $("vegNdvi").textContent = fmt(val(row, "ndvi_mean"), 3);
    $("vegVci").textContent = fmt(val(row, "vci"), 3);
    $("vegVhi").textContent = fmt(val(row, "vhi"), 3);

    $("meterNdvi").style.width = `${Math.max(0, Math.min(100, (val(row, "ndvi_mean") || 0) * 100))}%`;
    $("meterVci").style.width = `${Math.max(0, Math.min(100, (val(row, "vci") || 0) * 100))}%`;
    $("meterVhi").style.width = `${Math.max(0, Math.min(100, (val(row, "vhi") || 0) * 100))}%`;

    $("insightText").textContent = row
      ? `${selectedGov} recorded ${fmt(row.production_1000_qt, 1)} thousand quintals in ${selectedYear}. December temperature was ${fmt(row.temp_dec_c, 1)}Â°C, while autumn soil moisture averaged ${fmt(row.sm_oct_nov, 3)}. These are governorate-level seasonal indicators, not causal explanations of the harvest.`
      : "No matching governorate-year observation is available in the modelling dataset.";
  }

  function updateChart() {
    const key = $("chartMetric").value;
    const metadata = fields[key];
    const series = rows
      .filter(row => row._key === normalizeName(selectedGov))
      .sort((a, b) => a.harvest_year - b.harvest_year);

    $("chartTitle").textContent = `${metadata.label} through time`;
    $("chartNote").textContent = metricNotes[key];
    $("chartUnit").textContent = metadata.unit.toUpperCase();

    if (chart) chart.destroy();
    chart = new Chart($("historyChart").getContext("2d"), {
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
          x: {
            grid: { display: false },
            ticks: { color: "#89948a", maxTicksLimit: 8 }
          },
          y: {
            grid: { color: "#e9e8df" },
            ticks: { color: "#89948a", maxTicksLimit: 5 }
          }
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
    renderMap("tempHeatMap", "temp_dec_c", +$("heatYear").value, { small: true });
    renderMap("soilHeatMap", "sm_oct_nov", +$("heatYear").value, { small: true });
  }

  function setForecast(mode) {
    forecastMode = mode;
    mapMetric = mode === "temperature" ? "temp_dec_c" : "sm_oct_nov";
    $("mapMetric").value = mapMetric;
    renderMap("tunisiaMap", mapMetric, selectedYear, { forecast: mode });

    $("insightText").textContent = mode === "temperature"
      ? "Scenario: +1Â°C in December. All three models estimate a negative production response. Two models identify a more negative response in the North than in the Center/South. Red marks the North in this regional pattern; it is not a forecast of actual future temperatures."
      : "Scenario: autumn soil moisture reduced by 0.5 standard deviations. All three models estimate a negative overall production response. The evidence does not establish a consistent North versus Center/South difference, so the map uses one uniform scenario colour.";

    $("mainMetricLabel").textContent = "SCENARIO";
    $("mainMetricValue").textContent = mode === "temperature" ? "+1Â°C" : "âˆ’0.5 SD";
    $("mainMetricUnit").textContent = mode === "temperature"
      ? "December temperature change" : "Autumn soil moisture change";
    $("profileName").textContent = "Tunisia Â· scenario";
    $("profileRegion").textContent = "MODEL-BASED STRESS PATTERN";
    $("statTemp").textContent = mode === "temperature" ? "+1Â°C" : "â€”";
    $("statSoil").textContent = mode === "soil" ? "âˆ’0.5 SD" : "â€”";
    $("statRain").textContent = "â€”";
    $("statVhi").textContent = "â€”";
    ["vegNdvi", "vegVci", "vegVhi"].forEach(id => $(id).textContent = "â€”");
    ["meterNdvi", "meterVci", "meterVhi"].forEach(id => $(id).style.width = "0");

    $("chartTitle").textContent = "Scenario summary";
    $("chartNote").textContent = mode === "temperature"
      ? "North has a stronger negative production response in two of three model contrasts."
      : "All three models estimate a negative overall production response; regional heterogeneity is not consistently supported.";

    if (chart) chart.destroy();
    const values = mode === "temperature" ? [-4.47, -1.36, -1.23] : [-0.38, -3.50, -3.69];
    chart = new Chart($("historyChart").getContext("2d"), {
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

    document.querySelector(".map-panel").scrollIntoView({ behavior: "smooth", block: "start" });
  }

  function restoreObservedView() {
    forecastMode = null;
    updateProfile();
    updateChart();
    updateMaps();
  }

  function bindControls() {
    $("yearSelect").addEventListener("change", event => {
      selectedYear = +event.target.value;
      $("heatYear").value = String(selectedYear);
      forecastMode = null;
      updateProfile();
      updateMaps();
    });

    $("heatYear").addEventListener("change", event => {
      renderMap("tempHeatMap", "temp_dec_c", +event.target.value, { small: true });
      renderMap("soilHeatMap", "sm_oct_nov", +event.target.value, { small: true });
    });

    $("govSelect").addEventListener("change", event => {
      selectedGov = event.target.value;
      forecastMode = null;
      updateProfile();
      updateChart();
      updateMaps();
    });

    $("mapMetric").addEventListener("change", event => {
      mapMetric = event.target.value;
      forecastMode = null;
      updateMaps();
      updateProfile();
    });

    $("chartMetric").addEventListener("change", updateChart);
    $("forecastTempBtn").addEventListener("click", () => setForecast("temperature"));
    $("forecastSoilBtn").addEventListener("click", () => setForecast("soil"));

    // Double-click the main map to leave scenario mode and return to observed data.
    $("tunisiaMap").addEventListener("dblclick", restoreObservedView);

    window.addEventListener("resize", () => {
      if (governorates.length) updateMaps();
    });
  }

  async function start() {
    const status = $("dataStatus");
    const loader = $("mapLoader");
    try {
      if (!window.d3) {
        throw new Error("D3.js did not load. Check the CDN connection or browser network blocking.");
      }
      if (!window.Chart) {
        throw new Error("Chart.js did not load. Check the CDN connection or browser network blocking.");
      }

      // Resolve each remote source separately so a failed request identifies its source.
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

      const csvText = results[0].value;
      const boundaryData = results[1].value;
      rows = parseCSV(csvText);
      governorates = groupGovernorateFeatures(boundaryData).features;

      const dataNames = new Set(rows.map(row => row._key));
      const mapNames = new Set(governorates.map(feature =>
        normalizeName(feature.properties._canonical)
      ));
      const matched = [...mapNames].filter(name => dataNames.has(name)).length;

      if (!rows.length) throw new Error("The modelling table loaded but contains no observations.");
      if (!governorates.length) throw new Error("No governorate polygons were found in the GeoJSON.");

      initSelects();
      bindControls();

      status.textContent = `DATA READY Â· ${rows.length} RECORDS Â· ${matched}/${governorates.length} MAP MATCHES`;

      updateProfile();
      updateChart();
      updateMaps();
      loader.style.display = "none";

      if (matched < 15) {
        console.warn(
          "Only", matched, "governorates matched between CSV and GeoJSON.",
          "CSV names:", [...dataNames], "Map names:", [...mapNames]
        );
      }
    } catch (error) {
      console.error("Dashboard initialization failed:", error);
      if (status) status.textContent = `INITIALIZATION ERROR Â· ${error.message || error}`;
      if (loader) {
        loader.style.display = "flex";
        loader.textContent = `Dashboard could not initialize: ${error.message || error}. Open the browser console for details.`;
      }
    }
  }

  start();
})();
