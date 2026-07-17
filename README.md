# MPAnalysisR


## Overview

**MPAnalysisR** is an R package developed for the analysis of satellite-derived environmental indicators in Marine Protected Areas (MPAs).

The package provides a simple workflow to:

- load raster datasets;
- load Marine Protected Area boundaries;
- crop and mask raster data;
- calculate descriptive statistics;
- compare environmental indicators across multiple years;
- visualize spatial patterns and temporal changes.

Although developed for the **Florida Keys National Marine Sanctuary** case study, the package is designed to be reusable with any Marine Protected Area and compatible raster dataset.

---

## Workflow

```
Raster → Crop to MPA → Statistics → Comparison → Visualization
```

---

## Functions

### Data import

| Function | Description |
|----------|-------------|
| `load_raster()` | Load raster data |
| `load_boundary()` | Load the MPA boundary |

### Spatial processing

| Function | Description |
|----------|-------------|
| `crop_to_mpa()` | Crop and mask raster using the MPA boundary |
| `project_data()` | Reproject spatial data |
| `mask_land()` | Remove land pixels |

### Analysis

| Function | Description |
|----------|-------------|
| `extract_indicator()` | Extract raster values |
| `compare_years()` | Compare indicator values among years |
| `calculate_change()` | Compute raster differences |

### Statistics

| Function | Description |
|----------|-------------|
| `summary_statistics()` | Descriptive statistics |
| `calculate_percent_change()` | Percentage change |

### Visualization

| Function | Description |
|----------|-------------|
| `plot_indicator()` | Raster map |
| `plot_change()` | Difference map |
| `plot_boxplot()` | Boxplot comparison |

---

## Case study

The package has been developed and tested using the **Florida Keys National Marine Sanctuary (USA)**.

Environmental indicators analysed:

- Sea Surface Temperature (SST)
- Chlorophyll-a
- Diffuse attenuation coefficient (Kd490)

Study years:

- 2000
- 2012
- 2024

---

## Example

```r
library(MPAnalysisR)

sst <- load_raster("SST_2024.tif")

boundary <- load_boundary("FloridaKeys.shp")

sst_crop <- crop_to_mpa(sst, boundary)

summary_statistics(sst_crop)

plot_indicator(sst_crop)
```

---

## Dependencies

- terra
- sf
- ggplot2
- viridis

---

## Author

Giada Orlando

Master's Degree in Science and Management of Nature

University of Bologna
