(() => {
  "use strict";
  const DATA_URL = "https://raw.githubusercontent.com/badIS-6/Modeling-of-Cereal-Production-and-Climate-Stress/main/model_table.csv";
  const GEO_URL = "https://raw.githubusercontent.com/riatelab/tunisie/master/data/TN-gouvernorats.geojson";
  const $ = id => document.getElementById(id);

  // Manual swap table: normalized raw GeoJSON name -> normalized CSV governorate key.
  // Note: TN-gouvernorats.geojson uses "Mannouba" (double n) and has repeated names across features.
  const GEO_NAME_MAP = new Map([
    ["mannouba", "bizerte"],
    ["manouba", "bizerte"],
    ["bizerte", "manouba"],
    ["ariana", "ariana"],
    ["beja", "beja"],
    ["benaarous", "benaarous"],
    ["benaous", "benaous"],
    ["gabes", "gabes"],
    ["gafsa", "gafsa"],
    ["jendouba", "jendouba"],
    ["kairouan", "kairouan"],
    ["kasserine", "kasserine"],
    ["kebili", "kebili"],
    ["kef", "kef"],
    ["mahdia", "mahdia"],
    ["medenine", "medenine"],
    ["monastir", "monastir"],
    ["nabeul", "nabeul"],
    ["sfax", "sfax"],
    ["sidibouzid", "sidibouzid"],
    ["siliana", "siliana"],
    ["sousse", "sousse"],
    ["tataouine", "tataouine"],
    ["tozeur", "tozeur"],
    ["tunis", "tunis"],
    ["zaghouan", "zaghouan"]
  ]);

  // Optional per-feature-index override (0..features.length-1) for split polygons sharing the same name.
  const FEATURE_INDEX_MAP = new Map([
    // Example: [0, "tunis"]
  ]);

  const KEY_TO_LABEL = new Map([
    ["ariana", "Ariana"],
    ["beja", "Béja"],
    ["benaarous", "Ben Arous"],
    ["benaous", "Ben Arous"],
    ["bizerte", "Bizerte"],
    ["gabes", "Gabès"],
    ["gafsa", "Gafsa"],
    ["jendouba", "Jendouba"],
    ["kairouan", "Kairouan"],
    ["kasserine", "Kasserine"],
    ["kebili", "Kébili"],
    ["kef", "Le Kef"],
    ["mahdia", "Mahdia"],
    ["manouba", "Manouba"],
    ["medenine", "Medenine"],
    ["monastir", "Monastir"],
    ["nabeul", "Nabeul"],
    ["sfax", "Sfax"],
    ["sidibouzid", "Sidi Bouzid"],
    ["siliana", "Siliana"],
    ["sousse", "Sousse"],
    ["tataouine", "Tataouine"],
    ["tozeur", "Tozeur"],
    ["tunis", "Tunis"],
    ["zaghouan", "Zaghouan"]
  ]);

  const fields = {
    production_1000_qt:{label:"Production",unit:"1,000 quintals",short:"TOTAL PRODUCTION",digits:1,description:"Production is total durum-wheat output in 1,000 quintals, not yield per hectare."},
    temp_dec_c:{label:"December temperature",unit:"°C",short:"DECEMBER MEAN TEMPERATURE",digits:1,description:"Mean 2 m air temperature for December (the winter temperature indicator used in the climate-stress scenarios)."},
    sm_oct_nov:{label:"Autumn soil moisture",unit:"m³/m³",short:"AUTUMN SOIL MOISTURE",digits:3,description:"Mean volumetric soil water in the upper soil layer during October–November."},
    rain_oct_nov_mm:{label:"Rainfall · Oct–Nov",unit:"mm",short:"AUTUMN RAINFALL",digits:1,description:"Accumulated precipitation during October–November before the harvest year. This is an early-season rainfall indicator."},
    rain_jan_mar_mm:{label:"Rainfall · Jan–Mar",unit:"mm",short:"LATE-WINTER RAINFALL",digits:1,description:"Accumulated precipitation during January–March of the harvest year. It captures rainfall later in the crop season."},
    ndvi_mean:{label:"NDVI",unit:"index",short:"NDVI",digits:3,description:"Seasonal MODIS NDVI mean for February–April. It indicates vegetation greenness, not crop production directly."},
    vci:{label:"VCI",unit:"index",short:"VEGETATION CONDITION INDEX",digits:3,description:"VCI normalizes seasonal NDVI against its historical minimum and maximum. Values closer to 1 indicate better relative vegetation condition."},
    vhi:{label:"VHI",unit:"index",short:"VEGETATION HEALTH INDEX",digits:3,description:"VHI combines VCI and temperature-condition information. Higher values indicate better vegetation health in this index."}
  };
  const metricNotes = {
    production_1000_qt:"Production is reported in 1,000 quintals; it is total production, not yield per hectare.",
    temp_dec_c:"December mean temperature (°C), derived from ERA5-Land daily air temperature.",
    sm_oct_nov:"October–November mean volumetric soil water in the upper soil layer.",
    rain_oct_nov_mm:"Accumulated October–November precipitation before the harvest year.",
    rain_jan_mar_mm:"Accumulated January–March precipitation during the harvest year.",
    ndvi_mean:"February–April MODIS NDVI seasonal mean. Higher values generally indicate greener vegetation.",
    vci:"VCI expresses NDVI relative to the observed seasonal minimum and maximum; it is scaled from 0 to 1.",
    vhi:"VHI combines vegetation and temperature condition indices; higher values indicate healthier vegetation."
  };
  let rows=[], geo=null, selectedGov="Béja", selectedYear=2000, mapMetric="production_1000_qt", chart=null, forecastMode=null;

  const rawNormalize = s => String(s||"")
    .normalize("NFD")
    .replace(/[\u0300-\u036f]/g,"")
    .toLowerCase()
    .replace(/^le\s+/,"")
    .replace(/[^a-z0-9]/g,"");

  const featureRawName = f => f?.properties?.gouv_fr || f?.properties?.name || f?.properties?.shapeName || "";

  const mapFeatureKey = (f, idx = -1) => {
    if (idx >= 0 && FEATURE_INDEX_MAP.has(idx)) return FEATURE_INDEX_MAP.get(idx);
    const key = rawNormalize(featureRawName(f));
    return GEO_NAME_MAP.get(key) || key;
  };

  const parseCSV = text => d3.csvParse(text, d => {
    const row={...d};
    ["harvest_year","production_1000_qt","rain_oct_nov_mm","rain_jan_mar_mm","temp_dec_c","sm_oct_nov","ndvi_mean","vci","vhi"]
      .forEach(k=>row[k]=d[k]===""?null:+d[k]);
    row._key=rawNormalize(row.governorate);
    return row;
  });

  const govDataByKey = (key, year) => rows.find(r=>r._key===key&&r.harvest_year===+year);
  const govData = (gov, year) => govDataByKey(rawNormalize(gov), year);
  const allGovs = () => [...new Set(rows.map(r=>r.governorate))].sort((a,b)=>a.localeCompare(b));
  const val = (r,k) => r && Number.isFinite(r[k]) ? r[k] : null;
  const fmt = (n,d=1) => n===null||n===undefined||!Number.isFinite(+n)?"—":Number(n).toLocaleString("en-US",{maximumFractionDigits:d,minimumFractionDigits:d});

  const northGovs = new Set(["Béja","Jendouba","Le Kef","Siliana","Zaghouan","Manouba","Nabeul","Tunis"].map(rawNormalize));
  const scenarioGovs = new Set(["Béja","Jendouba","Le Kef","Siliana","Zaghouan","Manouba","Nabeul","Tunis","Kairouan","Kasserine","Sidi Bouzid","Sousse","Gafsa","Gabès","Medenine"].map(rawNormalize));

  const isNorth = (f, idx) => northGovs.has(mapFeatureKey(f, idx));
  const inScenario = (f, idx) => scenarioGovs.has(mapFeatureKey(f, idx));
  const regionName = (f, idx) => !inScenario(f, idx)?"NOT IN REGIONAL MODEL":(isNorth(f, idx)?"NORTH":"CENTER / SOUTH");

  const colorScale = (key, subset) => {
    const vals=subset.map(d=>d.value).filter(v=>v!==null&&Number.isFinite(v));
    const extent=d3.extent(vals);
    const palettes={
      production_1000_qt:["#eee0d5","#d5b4a3","#b17c6d","#744a45"],
      temp_dec_c:["#eee0d5","#e1b99e","#c98972","#934e47"],
      sm_oct_nov:["#eee0d5","#d9bca9","#b88e7c","#80544d"],
      rain_oct_nov_mm:["#eee0d5","#d8b9aa","#b58b80","#805b57"],
      rain_jan_mar_mm:["#eee0d5","#d8b9aa","#b58b80","#805b57"],
      ndvi_mean:["#eee0d5","#d8b9aa","#b58b80","#805b57"],
      vci:["#eee0d5","#d9bba4","#b98773","#80514b"],
      vhi:["#eee0d5","#d9bba4","#b98773","#80514b"]
    };
    const colors=palettes[key]||palettes.production_1000_qt;
    const min = extent[0] ?? 0;
    const max = extent[1] ?? 1;
    const mid = extent[0] !== undefined && extent[1] !== undefined ? (extent[0] + extent[1]) / 2 : 1;
    return d3.scaleLinear().domain([min,mid,max]).range([colors[0],colors[2],colors[3]]).clamp(true);
  };

  function initSelects(){
    const years=[...new Set(rows.map(r=>r.harvest_year))].sort((a,b)=>a-b);
    ["yearSelect","heatYear"].forEach(id=>{
      $(id).innerHTML=years.map(y=>`<option value="${y}">${y}</option>`).join("");
      $(id).value=selectedYear;
    });
    $("govSelect").innerHTML=allGovs().map(g=>`<option value="${g}">${g}</option>`).join("");
    $("govSelect").value=selectedGov;
  }

  function drawMap(svgId,key,year,small=false,forecast=null){
    if(!geo)return;
    const svg=d3.select("#"+svgId), node=svg.node();
    const width=node.clientWidth||600, height=node.clientHeight||400;
    svg.attr("viewBox",`0 0 ${width} ${height}`).selectAll("*").remove();
    const projection=d3.geoMercator().fitSize([width-24,height-20],geo);
    const path=d3.geoPath(projection);

    const subset=geo.features.map((f, idx)=>{
      const rawName=featureRawName(f);
      const mappedKey=mapFeatureKey(f, idx);
      const name=KEY_TO_LABEL.get(mappedKey) || rawName;
      const row=govDataByKey(mappedKey,year);
      const area=Math.abs(d3.geoArea(f));
      return {feature:f,idx,rawName,mappedKey,name,row,area,value:val(row,key)};
    });

    const scale=colorScale(key,subset);
    const all=svg.append("g");

    all.selectAll("path").data(subset).join("path")
      .attr("class",d=>"gov-shape"+(!small&&d.mappedKey===rawNormalize(selectedGov)?" selected":""))
      .attr("d",d=>path(d.feature))
      .attr("fill",d=>{
        if(forecast==="temperature") return !inScenario(d.feature,d.idx)?"#e8d8ce":(isNorth(d.feature,d.idx)?"#a65e52":"#c7a18e");
        if(forecast==="soil") return !inScenario(d.feature,d.idx)?"#e8d8ce":"#a65e52";
        return d.value===null?"#deded1":scale(d.value);
      })
      .on("mousemove",(event,d)=>{
        if(small)return;
        const tip=$("mapTooltip"), box=$("tunisiaMap").getBoundingClientRect();
        tip.style.display="block";
        tip.style.left=Math.min(event.clientX-box.left+12,box.width-225)+"px";
        tip.style.top=Math.max(8,event.clientY-box.top-15)+"px";
        const message=forecast
          ? (!inScenario(d.feature,d.idx)?"Outside the 15-governorate regional inference sample."
            :forecast==="temperature"?(isNorth(d.feature,d.idx)?"North group: stronger negative production response to warmer December in the regional comparison.":"Center/South group: the estimated temperature response is less negative than in the North.")
            :"The soil-moisture scenario shows an overall negative production response; cross-model regional heterogeneity was not consistently supported.")
          : d.value===null?"No matching observation in the modelling table.":`${fields[key].label}: ${fmt(d.value,fields[key].digits)} ${fields[key].unit}`;
        tip.innerHTML=`<strong>${d.name}</strong>${message}`;
      })
      .on("mouseleave",()=>{$("mapTooltip").style.display="none";})
      .on("click",(event,d)=>{
        if(small||forecast)return;
        const found=rows.find(r=>r._key===d.mappedKey);
        if(found){selectedGov=found.governorate;$("govSelect").value=selectedGov;updateProfile();updateChart();drawMap("tunisiaMap",mapMetric,selectedYear);}
      });

    if(!small&&!forecast){
      // Pick only the largest polygon per mappedKey so split polygons don't duplicate labels.
      const primaryByKey = new Map();
      for (const item of subset) {
        if (!item.name) continue;
        const prev = primaryByKey.get(item.mappedKey);
        if (!prev || item.area > prev.area) primaryByKey.set(item.mappedKey, item);
      }
      all.selectAll("text").data([...primaryByKey.values()]).join("text")
        .attr("class","gov-label")
        .attr("transform",d=>{
          const c = path.centroid(d.feature);
          return Number.isFinite(c[0]) && Number.isFinite(c[1]) ? `translate(${c[0]},${c[1]})` : "translate(-100,-100)";
        })
        .text(d=>d.name);
    }

    if(!small){
      $("mapLoader").style.display="none";
      $("mapTitle").textContent=forecast==="temperature"?"Forecast · Warmer December":forecast==="soil"?"Forecast · Lower soil moisture":fields[key].label;
      $("mapSubtitle").textContent=forecast? "Modelled climate-stress pattern · Scenario analysis":`Harvest year · ${year}`;
      $("legendUnit").textContent=forecast?"SCENARIO PATTERN":fields[key].unit.toUpperCase();
      $("legendLow").textContent=forecast?"LOWER RELATIVE EXPOSURE":"LOW";
      $("legendHigh").textContent=forecast?"HIGHER RELATIVE EXPOSURE":"HIGH";
      const grad=forecast==="temperature"?"linear-gradient(90deg,#c7a18e,#a65e52)":forecast==="soil"?"linear-gradient(90deg,#a65e52,#a65e52)":`linear-gradient(90deg,${scale.range()[0]},${scale.range()[1]},${scale.range()[2]})`;
      document.querySelector(".legend-gradient").style.background=grad;
    }
  }

  function updateProfile(){
    const r=govData(selectedGov,selectedYear);
    $("profileName").textContent=selectedGov;
    const idx = geo?.features.findIndex(f=>mapFeatureKey(f)===rawNormalize(selectedGov)) ?? -1;
    const feature = idx >= 0 ? geo.features[idx] : null;
    $("profileRegion").textContent=(feature?regionName(feature, idx):"REGION")+" · TUNISIA";
    $("mainMetricLabel").textContent=fields.production_1000_qt.short;
    $("mainMetricValue").textContent=fmt(val(r,"production_1000_qt"),1);
    $("mainMetricUnit").textContent="1,000 quintals";
    $("statTemp").textContent=fmt(val(r,"temp_dec_c"),1);
    $("statSoil").textContent=fmt(val(r,"sm_oct_nov"),3);
    $("statRain").textContent=fmt(val(r,"rain_oct_nov_mm"),1);
    $("statVhi").textContent=fmt(val(r,"vhi"),3);
    $("vegNdvi").textContent=fmt(val(r,"ndvi_mean"),3);
    $("vegVci").textContent=fmt(val(r,"vci"),3);
    $("vegVhi").textContent=fmt(val(r,"vhi"),3);
    $("meterNdvi").style.width=Math.max(0,Math.min(100,(val(r,"ndvi_mean")||0)*100))+"%";
    $("meterVci").style.width=Math.max(0,Math.min(100,(val(r,"vci")||0)*100))+"%";
    $("meterVhi").style.width=Math.max(0,Math.min(100,(val(r,"vhi")||0)*100))+"%";
    const note=r?`${selectedGov} recorded ${fmt(r.production_1000_qt,1)} thousand quintals in ${selectedYear}. December temperature was ${fmt(r.temp_dec_c,1)}°C, while autumn soil moisture averaged ${fmt(r.sm_oct_nov,3)}. These are governorate-level seasonal indicators, not causal explanations of the harvest.`:"No matching governorate-year observation is available in the modelling dataset.";
    $("insightText").textContent=note;
  }

  function updateChart(){
    const key=$("chartMetric").value, meta=fields[key];
    const series=rows.filter(r=>r._key===rawNormalize(selectedGov)).sort((a,b)=>a.harvest_year-b.harvest_year);
    $("chartTitle").textContent=meta.label+" through time";
    $("chartNote").textContent=metricNotes[key];
    $("chartUnit").textContent=meta.unit.toUpperCase();
    const ctx=$("historyChart").getContext("2d");
    if(chart)chart.destroy();
    chart=new Chart(ctx,{type:"line",data:{labels:series.map(r=>r.harvest_year),datasets:[{data:series.map(r=>val(r,key)),borderColor:"#986e65",backgroundColor:"rgba(169,119,108,.13)",fill:true,tension:.28,pointRadius:2.8,pointHoverRadius:5,pointBackgroundColor:"#986e65",borderWidth:2,spanGaps:false}]},options:{responsive:true,maintainAspectRatio:false,plugins:{legend:{display:false},tooltip:{backgroundColor:"#172720",padding:11,titleFont:{family:"DM Mono"},bodyFont:{family:"DM Sans"},callbacks:{label:c=>`${fmt(c.parsed.y,meta.digits)} ${meta.unit}`}}},scales:{x:{grid:{display:false},ticks:{color:"#89948a",font:{family:"DM Mono",size:9},maxTicksLimit:8}},y:{grid:{color:"#e9e8df"},ticks:{color:"#89948a",font:{family:"DM Mono",size:9},maxTicksLimit:5}}}}});
  }

  function updateMaps(){
    if(forecastMode){drawMap("tunisiaMap",mapMetric,selectedYear,false,forecastMode);return;}
    drawMap("tunisiaMap",mapMetric,selectedYear,false,null);
    drawMap("tempHeatMap","temp_dec_c",+$("heatYear").value,true);
    drawMap("soilHeatMap","sm_oct_nov",+$("heatYear").value,true);
  }

  function setForecast(mode){
    forecastMode=mode;
    $("mapMetric").value=mode==="temperature"?"temp_dec_c":"sm_oct_nov";
    mapMetric=$("mapMetric").value;
    updateMaps();
    $("insightText").textContent=mode==="temperature"
      ?"Scenario: +1°C in December. All three models estimate a negative production response. Two models identify a more negative response in the North than in the Center/South. Red marks the North in this regional pattern; it is not a forecast of actual future temperatures."
      :"Scenario: autumn soil moisture reduced by 0.5 standard deviations. All three models estimate a negative overall production response. The evidence does not establish a consistent North versus Center/South difference, so the map uses one uniform scenario colour.";
    $("mainMetricLabel").textContent="SCENARIO";
    $("mainMetricValue").textContent=mode==="temperature"?"+1°C":"−0.5 SD";
    $("mainMetricUnit").textContent=mode==="temperature"?"December temperature change":"Autumn soil moisture change";
    $("profileName").textContent="Tunisia · scenario";
    $("profileRegion").textContent="MODEL-BASED STRESS PATTERN";
    $("statTemp").textContent=mode==="temperature"?"+1°C":"—";
    $("statSoil").textContent=mode==="soil"?"−0.5 SD":"—";
    $("statRain").textContent="—";$("statVhi").textContent="—";
    $("vegNdvi").textContent="—";$("vegVci").textContent="—";$("vegVhi").textContent="—";
    $("meterNdvi").style.width="0";$("meterVci").style.width="0";$("meterVhi").style.width="0";
    $("chartTitle").textContent="Scenario summary";
    $("chartNote").textContent=mode==="temperature"?"North has a stronger negative production response in two of three model contrasts.":"All three models estimate a negative overall production response; regional heterogeneity is not consistently supported.";
    if(chart)chart.destroy();
    const ctx=$("historyChart").getContext("2d");
    const vals=mode==="temperature"?[-4.47,-1.36,-1.23]:[-.38,-3.50,-3.69];
    chart=new Chart(ctx,{type:"bar",data:{labels:["GAM","Quantile regression","Mixed Effects"],datasets:[{data:vals,backgroundColor:["#b76b58","#c9a38f","#8d625a"],borderRadius:2}]},options:{responsive:true,maintainAspectRatio:false,plugins:{legend:{display:false},tooltip:{callbacks:{label:c=>`${c.parsed.y.toFixed(2)}% mean production change`}}},scales:{x:{grid:{display:false},ticks:{color:"#89948a"}},y:{grid:{color:"#e9e8df"},ticks:{color:"#89948a",callback:v=>v+"%"}}}}});
    document.querySelector(".map-panel").scrollIntoView({behavior:"smooth",block:"start"});
  }

  async function start(){
    try{
      const [csv, boundaries]=await Promise.all([d3.text(DATA_URL),d3.json(GEO_URL)]);
      rows=parseCSV(csv);geo=boundaries;
      window.__tnGeoNames = (geo.features || []).map((f, i) => ({ i, raw: featureRawName(f) }));
      initSelects();
      $("dataStatus").textContent=`DATA READY · ${rows.length} RECORDS`;
      updateProfile();updateChart();updateMaps();
      $("yearSelect").addEventListener("change",e=>{selectedYear=+e.target.value;$("heatYear").value=selectedYear;forecastMode=null;updateProfile();updateMaps();});
      $("heatYear").addEventListener("change",e=>{drawMap("tempHeatMap","temp_dec_c",+e.target.value,true);drawMap("soilHeatMap","sm_oct_nov",+e.target.value,true);});
      $("govSelect").addEventListener("change",e=>{selectedGov=e.target.value;updateProfile();updateChart();drawMap("tunisiaMap",mapMetric,selectedYear);});
      $("mapMetric").addEventListener("change",e=>{mapMetric=e.target.value;forecastMode=null;updateMaps();});
      $("chartMetric").addEventListener("change",updateChart);
      $("forecastTempBtn").addEventListener("click",()=>setForecast("temperature"));
      $("forecastSoilBtn").addEventListener("click",()=>setForecast("soil"));
      window.addEventListener("resize",()=>{updateMaps();});
      $("tunisiaMap").addEventListener("dblclick",()=>{forecastMode=null;updateProfile();updateChart();updateMaps();});
      $("mapLoader").style.display="none";
    }catch(err){
      console.error(err);
      $("dataStatus").textContent="DATA LOAD ERROR";
      $("mapLoader").textContent="Could not load data. Check the repository's public raw-file URLs and internet connection.";
    }
  }
  start();
})();
