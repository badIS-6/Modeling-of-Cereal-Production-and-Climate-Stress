(() => {
  "use strict";

  const DATA_URL = "https://raw.githubusercontent.com/badIS-6/Modeling-of-Cereal-Production-and-Climate-Stress/main/model_table.csv";
  const GEO_URL = "dashboard/geoBoundaries-TUN-ADM1_simplified.geojson";

  const $ = id => document.getElementById(id);

  const fields = {
    production_1000_qt: { label: "Production", unit: "1,000 quintals", short: "TOTAL PRODUCTION", digits: 1, description: "Production is total durum-wheat output in 1,000 quintals, not yield per hectare." },
    temp_dec_c: { label: "December temperature", unit: "°C", short: "DECEMBER MEAN TEMPERATURE", digits: 1, description: "Mean 2 m air temperature for December (the winter temperature indicator used in the climate-stress scenarios)." },
    sm_oct_nov: { label: "Autumn soil moisture", unit: "m³/m³", short: "AUTUMN SOIL MOISTURE", digits: 3, description: "Mean volumetric soil water in the upper soil layer during October–November." },
    rain_oct_nov_mm: { label: "Rainfall · Oct–Nov", unit: "mm", short: "AUTUMN RAINFALL", digits: 1, description: "Accumulated precipitation during October–November before the harvest year. This is an early-season rainfall indicator." },
    rain_jan_mar_mm: { label: "Rainfall · Jan–Mar", unit: "mm", short: "LATE-WINTER RAINFALL", digits: 1, description: "Accumulated precipitation during January–March of the harvest year. It captures rainfall later in the crop season." },
    ndvi_mean: { label: "NDVI", unit: "index", short: "NDVI", digits: 3, description: "Seasonal MODIS NDVI mean for February–April. It indicates vegetation greenness, not crop production directly." },
    vci: { label: "VCI", unit: "index", short: "VEGETATION CONDITION INDEX", digits: 3, description: "VCI normalizes seasonal NDVI against its historical minimum and maximum. Values closer to 1 indicate better relative vegetation condition." },
    vhi: { label: "VHI", unit: "index", short: "VEGETATION HEALTH INDEX", digits: 3, description: "VHI combines VCI and temperature-condition information. Higher values indicate better vegetation health in this index." }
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

  let rows = [];
  let geo = null;
  let selectedGov = "Béja";
  let selectedYear = 2000;
  let mapMetric = "production_1000_qt";
  let chart = null;
  let forecastMode = null;

  const featureName = f => {
    const p = f && f.properties ? f.properties : {};
    return p.shapeName || p.name_fr || p.name_en || p.gouv_fr || p.name || "";
  };

  const aliases = new Map([
    ["beja", "beja"],
    ["bja", "beja"],
    ["benaous", "benaous"],
    ["gabes", "gabes"],
    ["kebili", "kebili"],
    ["qibili", "kebili"],
    ["kef", "kef"],
    ["lekef", "kef"],
    ["elkef", "kef"],
    ["manouba", "manouba"],
    ["lamanouba", "manouba"],
    ["medenine", "medenine"],
    ["madanayn", "medenine"],
    ["sidibouzid", "sidibouzid"],
    ["sidibuzid", "sidibouzid"]
  ]);

  const normalize = s => {
    const cleaned = String(s || "")
      .normalize("NFD")
      .replace(/[\u0300-\u036f]/g, "")
      .toLowerCase()
      .replace(/\b(governorate|gouvernorat|wilaya|de|du|des|el|al|le|la)\b/g, "")
      .replace(/[^a-z0-9]/g, "");
    return aliases.get(cleaned) || cleaned;
  };

  const parseCSV = text => d3.csvParse(text, d => {
    const row = { ...d };
    ["harvest_year", "production_1000_qt", "rain_oct_nov_mm", "rain_jan_mar_mm", "temp_dec_c", "sm_oct_nov", "ndvi_mean", "vci", "vhi"]
      .forEach(k => { row[k] = d[k] === "" || d[k] == null ? null : +d[k]; });
    row._key = normalize(row.governorate);
    return row;
  });

  const govData = (gov, year) => rows.find(r => r._key === normalize(gov) && r.harvest_year === +year);
  const allGovs = () => [...new Set(rows.map(r => r.governorate))].filter(Boolean).sort((a, b) => a.localeCompare(b));
  const val = (r, k) => (r && Number.isFinite(r[k]) ? r[k] : null);
  const fmt = (n, d = 1) => (n === null || n === undefined || !Number.isFinite(+n)
    ? "—"
    : Number(n).toLocaleString("en-US", { maximumFractionDigits: d, minimumFractionDigits: d }));

  const northGovs = new Set(["Béja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis"].map(normalize));
  const scenarioGovs = new Set(["Béja", "Jendouba", "Le Kef", "Siliana", "Zaghouan", "Manouba", "Nabeul", "Tunis", "Kairouan", "Kasserine", "Sidi Bouzid", "Sousse", "Gafsa", "Gabès", "Medenine"].map(normalize));

  const isNorth = f => northGovs.has(normalize(featureName(f)));
  const inScenario = f => scenarioGovs.has(normalize(featureName(f)));
  const regionName = f => (!inScenario(f) ? "NOT IN REGIONAL MODEL" : (isNorth(f) ? "NORTH" : "CENTER / SOUTH"));

  const sanitizeGeo = rawGeo => {
    const features = (rawGeo?.features || []).filter(f => {
      if (!f || !f.geometry || !Array.isArray(f.geometry.coordinates)) return false;
      try {
        const b = d3.geoBounds(f);
        const lonSpan = b[1][0] - b[0][0];
        const latSpan = b[1][1] - b[0][1];
        return (
          Number.isFinite(lonSpan) &&
          Number.isFinite(latSpan) &&
          lonSpan > 0 &&
          latSpan > 0 &&
          lonSpan < 25 &&
          latSpan < 25 &&
          b[0][0] >= -180 &&
          b[1][0] <= 180 &&
          b[0][1] >= -90 &&
          b[1][1] <= 90
        );
      } catch {
        return false;
      }
    });
    return { type: "FeatureCollection", features };
  };

  const colorScale = (key, subset) => {
    const vals = subset.map(d => d.value).filter(v => v !== null && Number.isFinite(v));
    const extent = d3.extent(vals);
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
    const min = extent[0] ?? 0;
    const max = extent[1] ?? 1;
    const mid = extent[0] !== undefined && extent[1] !== undefined ? (extent[0] + extent[1]) / 2 : 1;
    return d3.scaleLinear().domain([min, mid, max]).range([colors[0], colors[2], colors[3]]).clamp(true);
  };

  function initSelects() {
    const years = [...new Set(rows.map(r => r.harvest_year))].filter(Number.isFinite).sort((a, b) => a - b);
    if (years.length && !years.includes(selectedYear)) {
      selectedYear = years[years.length - 1];
    }
    ["yearSelect", "heatYear"].forEach(id => {
      const el = $(id);
      if (!el) return;
      el.innerHTML = years.map(y => `<option value="${y}">${y}</option>`).join("");
      el.value = String(selectedYear);
    });
    const govs = allGovs();
    const govSelect = $("govSelect");
    if (govSelect) {
      govSelect.innerHTML = govs.map(g => `<option value="${g}">${g}</option>`).join("");
      if (!govs.some(g => normalize(g) === normalize(selectedGov))) {
        selectedGov = govs[0] || "";
      }
      govSelect.value = selectedGov;
    }
  }

  function drawMap(svgId, key, year, small = false, forecast = null) {
    if (!geo) return;
    const svg = d3.select("#" + svgId);
    const node = svg.node();
    if (!node) return;
    const parentBox = node.parentElement ? node.parentElement.getBoundingClientRect() : null;
    const width = Math.max(200, node.clientWidth || parentBox?.width || 600);
    const height = Math.max(160, node.clientHeight || parentBox?.height || 400);
    svg.attr("viewBox", `0 0 ${width} ${height}`).selectAll("*").remove();

    const cleanGeo = sanitizeGeo(geo);
    const features = cleanGeo.features.length ? cleanGeo.features : (geo.features || []);
    const geoForFit = { type: "FeatureCollection", features };

    let projection = d3.geoMercator().fitSize([width - 24, height - 20], geoForFit);
    let path = d3.geoPath(projection);

    // Fallback if a winding/bounds quirk still produces non-finite/collapsed projection
    const testBounds = path.bounds(geoForFit);
    const spanX = testBounds[1][0] - testBounds[0][0];
    const spanY = testBounds[1][1] - testBounds[0][1];
    if (!Number.isFinite(spanX) || !Number.isFinite(spanY) || spanX < 10 || spanY < 10) {
      projection = d3.geoMercator()
        .center([9.6, 33.8])
        .scale(Math.min(width, height) * 4.2)
        .translate([width / 2, height / 2]);
      path = d3.geoPath(projection);
    }

    const subset = features.map(f => {
      const name = featureName(f);
      const row = govData(name, year);
      return { feature: f, name, row, value: val(row, key) };
    });

    const scale = colorScale(key, subset);
    const all = svg.append("g");

    all.selectAll("path")
      .data(subset)
      .join("path")
      .attr("class", d => "gov-shape" + (!small && normalize(d.name) === normalize(selectedGov) ? " selected" : ""))
      .attr("d", d => path(d.feature) || "")
      .attr("fill", d => {
        if (forecast === "temperature") return !inScenario(d.feature) ? "#e8d8ce" : (isNorth(d.feature) ? "#a65e52" : "#c7a18e");
        if (forecast === "soil") return !inScenario(d.feature) ? "#e8d8ce" : "#a65e52";
        return d.value === null ? "#deded1" : scale(d.value);
      })
      .on("mousemove", (event, d) => {
        if (small) return;
        const tip = $("mapTooltip");
        const mapEl = $("tunisiaMap");
        if (!tip || !mapEl) return;
        const box = mapEl.getBoundingClientRect();
        tip.style.display = "block";
        tip.style.left = Math.min(event.clientX - box.left + 12, box.width - 225) + "px";
        tip.style.top = Math.max(8, event.clientY - box.top - 15) + "px";
        const message = forecast
          ? (!inScenario(d.feature)
            ? "Outside the 15-governorate regional inference sample."
            : forecast === "temperature"
              ? (isNorth(d.feature)
                ? "North group: stronger negative production response to warmer December in the regional comparison."
                : "Center/South group: the estimated temperature response is less negative than in the North.")
              : "The soil-moisture scenario shows an overall negative production response; cross-model regional heterogeneity was not consistently supported.")
          : d.value === null
            ? "No matching observation in the modelling table."
            : `${fields[key].label}: ${fmt(d.value, fields[key].digits)} ${fields[key].unit}`;
        tip.innerHTML = `<strong>${d.name}</strong>${message}`;
      })
      .on("mouseleave", () => {
        const tip = $("mapTooltip");
        if (tip) tip.style.display = "none";
      })
      .on("click", (event, d) => {
        if (small || forecast) return;
        const found = rows.find(r => r._key === normalize(d.name));
        if (found) {
          selectedGov = found.governorate;
          if ($("govSelect")) $("govSelect").value = selectedGov;
          updateProfile();
          updateChart();
          drawMap("tunisiaMap", mapMetric, selectedYear);
        }
      });

    if (!small && !forecast) {
      all.selectAll("text")
        .data(subset.filter(d => d.name))
        .join("text")
        .attr("class", "gov-label")
        .attr("transform", d => {
          const c = path.centroid(d.feature);
          return Number.isFinite(c[0]) && Number.isFinite(c[1]) ? `translate(${c[0]},${c[1]})` : "translate(-100,-100)";
        })
        .text(d => d.name);
    }

    if (!small) {
      if ($("mapLoader")) $("mapLoader").style.display = "none";
      if ($("mapTitle")) $("mapTitle").textContent = forecast === "temperature" ? "Forecast · Warmer December" : forecast === "soil" ? "Forecast · Lower soil moisture" : fields[key].label;
      if ($("mapSubtitle")) $("mapSubtitle").textContent = forecast ? "Modelled climate-stress pattern · Scenario analysis" : `Harvest year · ${year}`;
      if ($("legendUnit")) $("legendUnit").textContent = forecast ? "SCENARIO PATTERN" : fields[key].unit.toUpperCase();
      if ($("legendLow")) $("legendLow").textContent = forecast ? "LOWER RELATIVE EXPOSURE" : "LOW";
      if ($("legendHigh")) $("legendHigh").textContent = forecast ? "HIGHER RELATIVE EXPOSURE" : "HIGH";
      const gradEl = document.querySelector(".legend-gradient");
      if (gradEl) {
        const grad = forecast === "temperature"
          ? "linear-gradient(90deg,#c7a18e,#a65e52)"
          : forecast === "soil"
            ? "linear-gradient(90deg,#a65e52,#a65e52)"
            : `linear-gradient(90deg,${scale.range()[0]},${scale.range()[1]},${scale.range()[2]})`;
        gradEl.style.background = grad;
      }
    }
  }

  function updateProfile() {
    const r = govData(selectedGov, selectedYear);
    if ($("profileName")) $("profileName").textContent = selectedGov;
    const feature = geo?.features.find(f => normalize(featureName(f)) === normalize(selectedGov));
    if ($("profileRegion")) $("profileRegion").textContent = (feature ? regionName(feature) : "REGION") + " · TUNISIA";
    if ($("mainMetricLabel")) $("mainMetricLabel").textContent = fields.production_1000_qt.short;
    if ($("mainMetricValue")) $("mainMetricValue").textContent = fmt(val(r, "production_1000_qt"), 1);
    if ($("mainMetricUnit")) $("mainMetricUnit").textContent = "1,000 quintals";
    if ($("statTemp")) $("statTemp").textContent = fmt(val(r, "temp_dec_c"), 1);
    if ($("statSoil")) $("statSoil").textContent = fmt(val(r, "sm_oct_nov"), 3);
    if ($("statRain")) $("statRain").textContent = fmt(val(r, "rain_oct_nov_mm"), 1);
    if ($("statVhi")) $("statVhi").textContent = fmt(val(r, "vhi"), 3);
    if ($("vegNdvi")) $("vegNdvi").textContent = fmt(val(r, "ndvi_mean"), 3);
    if ($("vegVci")) $("vegVci").textContent = fmt(val(r, "vci"), 3);
    if ($("vegVhi")) $("vegVhi").textContent = fmt(val(r, "vhi"), 3);
    if ($("meterNdvi")) $("meterNdvi").style.width = Math.max(0, Math.min(100, (val(r, "ndvi_mean") || 0) * 100)) + "%";
    if ($("meterVci")) $("meterVci").style.width = Math.max(0, Math.min(100, (val(r, "vci") || 0) * 100)) + "%";
    if ($("meterVhi")) $("meterVhi").style.width = Math.max(0, Math.min(100, (val(r, "vhi") || 0) * 100)) + "%";
    const note = r
      ? `${selectedGov} recorded ${fmt(r.production_1000_qt, 1)} thousand quintals in ${selectedYear}. December temperature was ${fmt(r.temp_dec_c, 1)}°C, while autumn soil moisture averaged ${fmt(r.sm_oct_nov, 3)}. These are governorate-level seasonal indicators, not causal explanations of the harvest.`
      : "No matching governorate-year observation is available in the modelling dataset.";
    if ($("insightText")) $("insightText").textContent = note;
  }

  function updateChart() {
    const canvas = $("historyChart");
    if (!canvas || !window.Chart) return;
    const key = $("chartMetric")?.value || "production_1000_qt";
    const meta = fields[key];
    const series = rows.filter(r => r._key === normalize(selectedGov)).sort((a, b) => a.harvest_year - b.harvest_year);
    if ($("chartTitle")) $("chartTitle").textContent = meta.label + " through time";
    if ($("chartNote")) $("chartNote").textContent = metricNotes[key];
    if ($("chartUnit")) $("chartUnit").textContent = meta.unit.toUpperCase();
    const ctx = canvas.getContext("2d");
    if (chart) chart.destroy();
    chart = new Chart(ctx, {
      type: "line",
      data: {
        labels: series.map(r => r.harvest_year),
        datasets: [{
          data: series.map(r => val(r, key)),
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
            backgroundColor: "#172720",
            padding: 11,
            titleFont: { family: "DM Mono" },
            bodyFont: { family: "DM Sans" },
            callbacks: { label: c => `${fmt(c.parsed.y, meta.digits)} ${meta.unit}` }
          }
        },
        scales: {
          x: { grid: { display: false }, ticks: { color: "#89948a", font: { family: "DM Mono", size: 9 }, maxTicksLimit: 8 } },
          y: { grid: { color: "#e9e8df" }, ticks: { color: "#89948a", font: { family: "DM Mono", size: 9 }, maxTicksLimit: 5 } }
        }
      }
    });
  }

  function updateMaps() {
    if (forecastMode) {
      drawMap("tunisiaMap", mapMetric, selectedYear, false, forecastMode);
      return;
    }
    drawMap("tunisiaMap", mapMetric, selectedYear, false, null);
    const heatYear = +($("heatYear")?.value || selectedYear);
    drawMap("tempHeatMap", "temp_dec_c", heatYear, true);
    drawMap("soilHeatMap", "sm_oct_nov", heatYear, true);
  }

  function setForecast(mode) {
    forecastMode = mode;
    mapMetric = mode === "temperature" ? "temp_dec_c" : "sm_oct_nov";
    if ($("mapMetric")) $("mapMetric").value = mapMetric;
    updateMaps();
    if ($("insightText")) {
      $("insightText").textContent = mode === "temperature"
        ? "Scenario: +1°C in December. All three models estimate a negative production response. Two models identify a more negative response in the North than in the Center/South. Red marks the North in this regional pattern; it is not a forecast of actual future temperatures."
        : "Scenario: autumn soil moisture reduced by 0.5 standard deviations. All three models estimate a negative overall production response. The evidence does not establish a consistent North versus Center/South difference, so the map uses one uniform scenario colour.";
    }
    if ($("mainMetricLabel")) $("mainMetricLabel").textContent = "SCENARIO";
    if ($("mainMetricValue")) $("mainMetricValue").textContent = mode === "temperature" ? "+1°C" : "−0.5 SD";
    if ($("mainMetricUnit")) $("mainMetricUnit").textContent = mode === "temperature" ? "December temperature change" : "Autumn soil moisture change";
    if ($("profileName")) $("profileName").textContent = "Tunisia · scenario";
    if ($("profileRegion")) $("profileRegion").textContent = "MODEL-BASED STRESS PATTERN";
    if ($("statTemp")) $("statTemp").textContent = mode === "temperature" ? "+1°C" : "—";
    if ($("statSoil")) $("statSoil").textContent = mode === "soil" ? "−0.5 SD" : "—";
    if ($("statRain")) $("statRain").textContent = "—";
    if ($("statVhi")) $("statVhi").textContent = "—";
    if ($("vegNdvi")) $("vegNdvi").textContent = "—";
    if ($("vegVci")) $("vegVci").textContent = "—";
    if ($("vegVhi")) $("vegVhi").textContent = "—";
    if ($("meterNdvi")) $("meterNdvi").style.width = "0";
    if ($("meterVci")) $("meterVci").style.width = "0";
    if ($("meterVhi")) $("meterVhi").style.width = "0";
    if ($("chartTitle")) $("chartTitle").textContent = "Scenario summary";
    if ($("chartNote")) {
      $("chartNote").textContent = mode === "temperature"
        ? "North has a stronger negative production response in two of three model contrasts."
        : "All three models estimate a negative overall production response; regional heterogeneity is not consistently supported.";
    }
    const canvas = $("historyChart");
    if (canvas && window.Chart) {
      if (chart) chart.destroy();
      const vals = mode === "temperature" ? [-4.47, -1.36, -1.23] : [-0.38, -3.50, -3.69];
      chart = new Chart(canvas.getContext("2d"), {
        type: "bar",
        data: {
          labels: ["GAM", "Quantile regression", "Mixed Effects"],
          datasets: [{ data: vals, backgroundColor: ["#b76b58", "#c9a38f", "#8d625a"], borderRadius: 2 }]
        },
        options: {
          responsive: true,
          maintainAspectRatio: false,
          plugins: {
            legend: { display: false },
            tooltip: { callbacks: { label: c => `${c.parsed.y.toFixed(2)}% mean production change` } }
          },
          scales: {
            x: { grid: { display: false }, ticks: { color: "#89948a" } },
            y: { grid: { color: "#e9e8df" }, ticks: { color: "#89948a", callback: v => v + "%" } }
          }
        }
      });
    }
    document.querySelector(".map-panel")?.scrollIntoView({ behavior: "smooth", block: "start" });
  }

  async function start() {
    try {
      const [csv, boundaries] = await Promise.all([d3.text(DATA_URL), d3.json(GEO_URL)]);
      rows = parseCSV(csv);
      geo = boundaries;
      initSelects();
      if ($("dataStatus")) $("dataStatus").textContent = `DATA READY · ${rows.length} RECORDS`;
      updateProfile();
      updateChart();
      updateMaps();

      $("yearSelect")?.addEventListener("change", e => {
        selectedYear = +e.target.value;
        if ($("heatYear")) $("heatYear").value = String(selectedYear);
        forecastMode = null;
        updateProfile();
        updateMaps();
      });
      $("heatYear")?.addEventListener("change", e => {
        drawMap("tempHeatMap", "temp_dec_c", +e.target.value, true);
        drawMap("soilHeatMap", "sm_oct_nov", +e.target.value, true);
      });
      $("govSelect")?.addEventListener("change", e => {
        selectedGov = e.target.value;
        forecastMode = null;
        updateProfile();
        updateChart();
        drawMap("tunisiaMap", mapMetric, selectedYear);
      });
      $("mapMetric")?.addEventListener("change", e => {
        mapMetric = e.target.value;
        forecastMode = null;
        updateMaps();
      });
      $("chartMetric")?.addEventListener("change", updateChart);
      $("forecastTempBtn")?.addEventListener("click", () => setForecast("temperature"));
      $("forecastSoilBtn")?.addEventListener("click", () => setForecast("soil"));
      window.addEventListener("resize", () => updateMaps());
      $("tunisiaMap")?.addEventListener("dblclick", () => {
        forecastMode = null;
        updateProfile();
        updateChart();
        updateMaps();
      });
      if ($("mapLoader")) $("mapLoader").style.display = "none";
    } catch (err) {
      console.error("Load error:", err);
      if ($("dataStatus")) $("dataStatus").textContent = "DATA LOAD ERROR";
      if ($("mapLoader")) {
        $("mapLoader").style.display = "grid";
        $("mapLoader").textContent = `Could not load data (${err.message || err}). Check ${GEO_URL} and your connection.`;
      }
    }
  }

  start();
})();
