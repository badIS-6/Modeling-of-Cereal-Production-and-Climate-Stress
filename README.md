# Modeling of Cereal Production and Climate Stress in Tunisia

## 1. Project Overview
Food security in Tunisia depends heavily on resilient cereal production and reliable climate-risk information. This project originated within the SmartSDG Tunisia initiative, particularly its Zero Hunger dimension (SDG 2), which promotes the use of Earth Observation to study agricultural data and trends. 

It brings together data analysis, machine learning, plant biology, local knowledge, remote sensing, and GIS to examine the relationship between durum-wheat production, climate conditions, and vegetation indicators, and to forecast the potential effects of climate stress.

Models were developed for 20 governorates, using data from 2000-2012 for training and 2013-2018 for testing. Scenarios involving increased winter temperatures and reduced autumn soil moisture were evaluated through governorate-cluster bootstrap resampling and leave-one-governorate-out analysis. The three best-performing models predicted lower production under both scenarios, while two indicated a stronger temperature response in the Northern governorates.
The findings highlight the potential of machine learning and environmental engineering to support agricultural risk assessment. The project could be further integrated into the SmartSDG Tunisia platform to help monitor and anticipate climate-related challenges to Tunisia's food security.


## 2. Objectives

The main objectives are to:

- Integrate agricultural, climatic and satellite-derived information into a consistent analytical framework.
- Develop a structured governorate-level dataset for agricultural and environmental analysis.
- Apply exploratory statistical techniques to investigate temporal, spatial and multivariable relationships.
- Design and compare predictive modelling approaches for agricultural production.
- Evaluate forecasting performance using chronological validation strategies.
- Investigate model behaviour and the stability of estimated relationships across geographical units.
- Establish a reproducible computational workflow for further research and development.

## 3. Study Scope
<img width="523" height="659" alt="image" src="https://github.com/user-attachments/assets/ba5c6015-2aa8-4d44-a8f4-07818569619d" />

Cereal cultivation, including durum-wheat, is an important part of the Tunisia's agricultural sector and is particularly concentrated in the northern and central regions.  
The production records are from the National Observatory of Agriculture (ONAGRI) open dataset [1], where the target variable is production_1000_qt, representing total durum-wheat production in units of 1,000 quintals. One unit equals therefore equals 1,000 quintals or 100,000 kg (10⁵ kg). It represents total production, not yield per hectare. 
The dataset covers all 24 governorates of Tunisia from 1980 to 2018, although not all regions are fully covered across all years. The analysis focuses on annual durum-wheat production at governorate level.

## 4. Data Sources

| Data category | Source |
|---|---|
| Agricultural production | National Observatory of Agriculture (ONAGRI) – Agridata |
| Climate and precipitation | ECMWF – ERA5-Land |
| Soil-moisture and environmental variables | ERA5-Land |
| Vegetation indicators | NASA MODIS/Terra |
| Geospatial processing | Google Earth Engine and GIS tools |

## 5. Technical Workflow

The project follows a structured analytical pipeline:

1. **Data acquisition:** Collect agricultural, climatic and satellite-derived information from different sources.
2. **Data engineering:** Clean, transform, harmonize and integrate datasets into a common analytical structure.
3. **Geospatial processing:** Work with administrative boundaries and aggregate environmental information at governorate level.
4. **Feature engineering:** Construct relevant temporal, climatic and environmental variables.
5. **Exploratory analysis:** Examine distributions, correlations, temporal patterns and geographical variability.
6. **Predictive modelling:** Develop and compare statistical and machine-learning approaches.
7. **Model evaluation:** Apply chronological validation and quantitative performance metrics.
8. **Inference:** Examine the consistency of model-based estimates across geographical units and alternative evaluation procedures.

## 6. Modeling Workflow
<img width="1070" height="567" alt="image" src="https://github.com/user-attachments/assets/b6fcf8bf-6848-497e-a9c5-fa34de1b4ae8" />


## 7. Technical Skills and Research Areas

This project demonstrates practical work across several technical and scientific domains:

- **Data Engineering** Multi-source data integration, preprocessing, feature construction and structured data management.
- **Programming and Statistical Computing:** R, Python, JS, VBA, and statistical analysis.
- **Machine Learning:** Predictive modelling, model comparison, validation and performance evaluation.
- **Geospatial Analysis:** GIS, GEE, administrative-boundary processing and spatial aggregation.
- **Remote Sensing:** Satellite-derived vegetation indicators and environmental monitoring.
- **Plant Ecophysiology and Environmental Engineering:** Interpretation of the climate stress, crop development and environmental volatility.
- **Statistical Inference:** Model-based assessment, resampling techniques and geographical robustness analysis.
- **Research Engineering:** Workflow design, computational reproducibility and integration of multidisciplinary methods.

## 8. Dashboard

Link: https://badis-6.github.io/Modeling-of-Cereal-Production-and-Climate-Stress/

<img width="1358" height="828" alt="image" src="https://github.com/user-attachments/assets/a2a71ecb-4d92-461c-bc68-355591c67952" />


## Intellectual Property and Attribution
**Authored by:** 
- Badis Zammouri
- Mohamed Chandoul
---
**Supervised by:**
- Dr. Olfa Charfi
---
**Manouba School of Engineering - 2026**

###### © Project authors. All rights reserved.

###### The original research design, data-processing workflows, engineered analytical components, model configurations, implementation and research outputs are the intellectual work of the project authors.

###### This repository description does not grant permission to reproduce, redistribute, commercially exploit or present original project materials as another party's work.

<img width="200" height="150" alt="image" src="https://github.com/user-attachments/assets/60a14520-db6c-4d06-9118-01574c83f6df" />

