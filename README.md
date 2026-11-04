# Forecasting Global Drought Exposure Reveals Biome-Specific Risk to Earth's Forests and Tallest Trees

This repository contains the data-processing, analysis, and figure-generation code associated with:

**Teresa Bohner, Laura Duncanson, Efthymios Nikolopoulos, Amy E. Frazier, Diogo S. A. Araujo, Cameryn Brock, César Hinojo-Hinojo, Joana M. Krieger, Brian Maitner, Cory Merow, Gabriel M. Moulatlet, Patrick R. Roehrdanz, Lei Song, and Brian J. Enquist**

## Overview

Forests play a critical role in regulating the global climate, supporting biodiversity, maintaining water cycles, and providing many other ecological and societal benefits. Tall, high-biomass forests are particularly important because they contain large existing stores of carbon that could take decades or centuries to recover if lost.

Forests face multiple interacting threats, including logging, wildfire, rising temperatures, and increasingly prolonged or severe drought. Large trees may be disproportionately vulnerable to drought compared with smaller trees growing under the same conditions. Because large trees also represent substantial carbon stores, identifying where tall forests may experience unprecedented drought is important for understanding future risks to the global carbon cycle.

Our goal is to characterize historical and projected drought exposure across the world's forests, with particular attention to regions containing the tallest and most carbon-dense forests.

This repository contains the code used to combine measurements of forest structure from NASA's [Global Ecosystem Dynamics Investigation (GEDI)](https://gedi.umd.edu/) with historical and projected drought metrics. The analysis compares drought exposure among forested biomes and biogeographic realms and evaluates how that exposure intersects with forest height and aboveground biomass.

## Research questions

1. How have forests across biomes historically experienced drought?
2. Within each biome, where are the taller forests, and do they exhibit elevated exposure to drought conditions?
3. How will future drought frequency and severity shift under a low- and a high-emissions divergent climate scenarios (SSP1-2.6 and SSP5-8.5)?
4. What proportion of global aboveground biomass, especially in tall, carbon-rich forests, will be at heightened risk? 

## Data

### GEDI forest height and aboveground biomass

We used two Version 2 products from NASA's Global Ecosystem Dynamics Investigation (GEDI):

- [GEDI Level 3 Gridded Land Surface Metrics, Version 2](https://doi.org/10.3334/ORNLDAAC/1952) for mean canopy height
- [GEDI Level 4B Gridded Aboveground Biomass Density, Version 2](https://doi.org/10.3334/ORNLDAAC/2017) for mean aboveground biomass density

Both products provide estimates within 1 km grid cells. The Level 3 canopy-height product was derived by aggregating footprint-level GEDI observations. The Level 4B product uses GEDI footprint-level biomass predictions to statistically estimate mean aboveground biomass density and its uncertainty within each grid cell.

GEDI is a full-waveform lidar instrument aboard the International Space Station. It measures canopy height, vertical structure, and ground elevation within approximately 25 m footprints. Because the ISS does not follow a systematic repeat orbit, GEDI samples rather than continuously maps the Earth's surface. Coverage is limited to approximately 52° N to 52° S, and some grid cells contain no valid observations.

### Historical and projected drought

We used the [Global Future Drought Layers Based on Multiple CMIP6 Models and Socioeconomic Pathways, Version 1](https://doi.org/10.7927/4ES0-1V73), developed by Nikolopoulos and Araujo (2024).

The source dataset provides monthly Standardized Precipitation Index (SPI) and Standardized Precipitation Evapotranspiration Index (SPEI) values from 1980 through 2100. It includes 23 downscaled CMIP6 global climate models, four Shared Socioeconomic Pathways, and 3-, 6-, and 12-month accumulation periods at a spatial resolution of 0.25°.

For this analysis, we selected SPEI calculated over a 12-month accumulation period from nine climate models. We analyzed historical conditions from 1981–2014 and future conditions under SSP1-2.6 and SSP5-8.5. The selected SPEI layers were resampled to a common 0.7° × 0.7° analysis grid before being matched with the GEDI-derived forest data.

SPEI incorporates both precipitation and potential evapotranspiration, allowing it to represent changes in atmospheric water demand associated with rising temperature. We defined an extreme drought month as one in which SPEI fell below −2.

### Terrestrial ecoregions

Forest biomes and biogeographic realms were assigned using the [Terrestrial Ecoregions of the World](https://databasin.org/datasets/68635d7c77f1475f9b6c1d1dbe0a4c4c/) dataset developed by Olson et al. (2001).

The original classification contains 14 terrestrial biomes and associated biogeographic realms. We restricted the analysis to seven forested biomes. Boreal forests were excluded because GEDI coverage is limited by the orbit of the International Space Station.

### Definition of tall forest

Within each combination of forest biome and biogeographic realm, we classified grid cells in the upper 10th percentile of canopy height as tall forest.

This relative definition accounts for major structural differences among forest types. A forest classified as tall within a dry woodland biome, for example, is not required to reach the same absolute height as a tall tropical forest.

## Repository contents

This repository contains the R scripts used to process the drought and GEDI data, conduct the analyses, produce summary statistics, and generate figures for the associated manuscript.

The source and intermediate data are not stored in this repository because the files exceed GitHub's storage limits. As a result, the repository documents the analytical workflow but does not currently provide all of the data products required to reproduce the analysis directly.

## Where to start

- [`1 drought metrics.R`](1%20drought%20metrics.R): run-length functions that turn monthly SPEI series into drought-event frequency, duration and severity for every grid cell and climate model
- [`3 summary tables and z scores.R`](3%20summary%20tables%20and%20z%20scores.R): biomass-weighted summaries by biome and realm, and standardized departures from historical drought conditions

## Analytical workflow

The scripts are organized according to the major stages of the analysis:

| Script or directory | Purpose | Primary outputs |
|---|---|---|
| `1 drought metrics.R` | Calculates drought metrics from the historical and projected SPEI time series | Derived drought metrics used in subsequent analyses |
| `2 gedi fine res.R` | Aligns the spatial grids for GEDI, drought, biome, and biogeographic-realm data | Matched analysis tables and spatial layers |
| `3 summary tables and z scores.R` | Summarizes historical and projected drought conditions and calculates standardized departures from historical conditions | Biome- and realm-level summaries, z-scores, and manuscript outputs |
| `figure generation/` | Generates manuscript figures from processed data and summary outputs | Final figures |

The general workflow is:

1. Calculate drought metrics from the historical and projected monthly SPEI time series.
2. Align the GEDI, drought, biome, and biogeographic-realm grids.
3. Create analysis-ready spatial layers and matched tables.
4. Summarize drought exposure by biome, realm, forest height, and biomass.
5. Generate the manuscript figures.

## Reproducing the analysis

The scripts depend on large source and intermediate data files that are not included in this GitHub repository. File paths may therefore need to be updated before the scripts can be run in a different computing environment.

The drought-metric script only needs to be rerun if the underlying SPEI time series, drought definitions, or future scenarios change. Similarly, the GEDI-matching workflow only needs to be rerun if an upstream spatial dataset or processing decision changes.

The summary and figure-generation scripts use the saved outputs from these upstream steps. They can therefore be modified and rerun independently when exploring alternative summaries or visualizations.

Because the scripts depend on outputs created during preceding stages, they should be run in the order shown above when reproducing the complete analysis from the original inputs.

## Interpreting the results

Under the high-emissions scenario, more than half of global forest biomass is projected to experience drought conditions exceeding two standardized deviations from historical conditions by the end of the century. Approximately one-third is projected to experience departures of at least 10 standardized deviations. Some of the largest departures occur in tall, carbon-dense forests in the Amazon, Congo Basin, and Mediterranean regions.

These projections are concerning because the affected forests contain large existing carbon stocks that could not be rapidly replaced if drought contributed to widespread tree mortality. Although reforestation and forest recovery can increase carbon sequestration, the near-term loss of established, carbon-dense forests could outweigh or substantially delay those gains.

The results should be interpreted as estimates of **drought exposure**, not direct predictions of tree mortality or carbon loss. Forest responses to drought also depend on species composition, local climate, soils, disturbance history, competition, acclimation, and interactions with wildfire, insects, and disease. In addition, the spatial resolution of the drought data is substantially coarser than that of the GEDI products and cannot take into account local microclimate variation. 

The standardized metrics identify where future drought conditions depart from each region's historical distribution. They allow comparisons across geographically and climatically distinct forests, but the same standardized departure may not produce the same ecological response in every biome.

## Data availability

This repository contains analytical scripts only. Source and intermediate data are not included because their file sizes exceed GitHub's storage limits.

The original source datasets are publicly available from their respective providers:

- **GEDI canopy height:** [GEDI Level 3 Gridded Land Surface Metrics, Version 2](https://doi.org/10.3334/ORNLDAAC/1952)
- **GEDI aboveground biomass:** [GEDI Level 4B Gridded Aboveground Biomass Density, Version 2](https://doi.org/10.3334/ORNLDAAC/2017)
- **Historical and projected drought:** [Global Future Drought Layers Based on Multiple CMIP6 Models and Socioeconomic Pathways, Version 1](https://doi.org/10.7927/4ES0-1V73)
- **Biomes and biogeographic realms:** [Terrestrial Ecoregions of the World](https://databasin.org/datasets/68635d7c77f1475f9b6c1d1dbe0a4c4c/)

The processing scripts document how these source datasets were transformed and combined. Intermediate data products generated during processing are not currently archived in a public repository.

## Dataset citations

Dubayah, R. O., Luthcke, S. B., Sabaka, T. J., Nicholas, J. B., Preaux, S., and Hofton, M. A. (2021). *GEDI L3 Gridded Land Surface Metrics, Version 2*. ORNL Distributed Active Archive Center. [https://doi.org/10.3334/ORNLDAAC/1952](https://doi.org/10.3334/ORNLDAAC/1952)

Dubayah, R. O., Armston, J., Healey, S. P., Yang, Z., Patterson, P. L., Saarela, S., Stahl, G., Duncanson, L., and Kellner, J. R. (2022). *GEDI L4B Gridded Aboveground Biomass Density, Version 2*. ORNL Distributed Active Archive Center. [https://doi.org/10.3334/ORNLDAAC/2017](https://doi.org/10.3334/ORNLDAAC/2017)

Nikolopoulos, E., and Stalin de Alcantara Araujo, D. (2024). *Global Future Drought Layers Based on Multiple CMIP6 Models and Socioeconomic Pathways, Version 1, 1981–2100*. NASA Socioeconomic Data and Applications Center. [https://doi.org/10.7927/4ES0-1V73](https://doi.org/10.7927/4ES0-1V73)

Olson, D. M., Dinerstein, E., Wikramanayake, E. D., Burgess, N. D., Powell, G. V. N., Underwood, E. C., D'Amico, J. A., Itoua, I., Strand, H. E., Morrison, J. C., Loucks, C. J., Allnutt, T. F., Ricketts, T. H., Kura, Y., Lamoreux, J. F., Wettengel, W. W., Hedao, P., and Kassem, K. R. (2001). Terrestrial ecoregions of the world: A new map of life on Earth. *BioScience, 51*(11), 933–938. [https://doi.org/10.1641/0006-3568(2001)051%5B0933:TEOTWA%5D2.0.CO;2](https://doi.org/10.1641/0006-3568(2001)051%5B0933:TEOTWA%5D2.0.CO;2)

## Manuscript status

The associated manuscript is currently under review:

> Bohner, T., Duncanson, L., Nikolopoulos, E., et al. *Forecasting Global Drought Exposure Reveals Biome-Specific Risk to Earth's Forests and Tallest Trees.* Manuscript under review.

The manuscript has not yet been published. Results may change in response to peer review and should not be cited as final findings.
