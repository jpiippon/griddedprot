# System Requirements and Package Versions

## Tested Operating Systems and Hardware:

- Operating System: Windows 10 64-bit
- Processor: 11th Gen Intel(R) Core(TM) i7-1185G7 @ 3.00GHz
- Installed RAM: 32 GB (31.7 GB usable)

## Non-Standard Hardware Requirements:

No special hardware is required. The analysis was performed using RStudio and Positron software.

- Recommended: At least 16 GB of RAM for large datasets. For crop mix calculation we used HPC server and allocated 128GB of memory.

## R Version and Installation Guide:

- R 4.6.0 or later

Search for "Download R" and "Download RStudio" online to find the official websites.

1. Follow the instructions on these websites to download and install R and RStudio.
2. Downloading and installing R and RStudio should take around 10 minutes, depending on internet speed, but generally less than 1 hour.

## Instructions for Use and Reproduction:

The R scripts (.R or .Rmd files) are numbered and include all relevant information on how to run the analysis.

### Repository structure

| Folder | Contents |
|--------|----------|
| `Codes/` | Main analysis scripts, numbered in run order (1 to 12) |
| `Data/` | Input data and intermediate outputs |
| `sensitivity_analysis/simulation_scripts` | Monte Carlo simulation scripts |
| `Extended_data_and_figs/`, `Supplementary_materials/` | Figures (Fig. 7 + Supplement Figures) and supplementary analyses |

### Data availability

Several input datasets are third-party and cannot be redistributed here (MODIS, SPAM, HYDE, GAEZ, GADM, FAOSTAT, etc.). There are two ways to use the repository:

- **Option A (quick):** use the shared intermediate data in `Data/Intermediate_input/` and skip the heavy processing steps.
- **Option B (full reproduction):** download the original inputs yourself (table below) and run all scripts from the beginning.

In both cases, open the project in RStudio (so `here()` resolves paths from the repository root) and run `Codes/1_packages_etc_run_this_first.R`. It installs and loads the packages and sets up paths and polygons. Place downloaded data under `Data/Input/` using the sub-folder names in the table.

### Option A: start from intermediate data

1. Download the intermediate data (Zenodo) and place the files in `Data/Intermediate_input/`.
2. Run `Codes/1_packages_etc_run_this_first.R`, then `Codes/get_intermediate_data.R`. The latter loads the key rasters (crop areas, crop and livestock protein, cropland and grazing land fractions).
3. Continue with scripts `9`, `11` and `12`, then the sensitivity scripts. Scripts 4 to 8 need raw inputs and are slow, so they are not required for this option. The same applies to `10_reality_check_map.Rmd`, which needs files from `Data/Input/other/`.

### Option B: full reproduction

Download the inputs, then run the scripts in numerical order (`2_input_data_processing.Rmd` to `12_figures.Rmd`).Two parts need special handling:

- **Crop mix (in script 8.2):** this step is slow and memory-intensive. We provide a script that can be used with CSC supercomputer: `cropmix_script.R` and `run_cropmix.sh`.
- **GHG results:** the numbers and masks in the GHG section come from the external workflow in (Zenodo), not from these scripts.

Earlier scripts write outputs to disk that later scripts read, so the order matters.

| Script(s) | Input data required | Folder in `Data/Input/` |
|-----------|---------------------|-------------------------|
| 1 | Natural Earth admin boundaries; regional polygons (`reg_mollw.gpkg`) | `Polygons/` |
| 2, 4.0 | MODIS MCD12 land cover and NPP, v061 (exported with Google Earth Engine) | `MODIS/` |
| 3, 5.0 | UNEP aridity classes; inputs for the AGB calculations | `puf_plus_aridity/`, `AGB/` |
| 4.0, 5.0 | HYDE 3.3 grazing land | `HYDE/HYDE3.3/` |
| 4.1, 6.0 | Zabel et al. suitability | `Zabel Suitability/` |
| 5.0, 6.0, 8.x | FAOSTAT Food Balance Sheets | `faostat/` |
| 5.0, 8.1 | Feed conversion ratios (FCR), by country and as a raster | `fromKajsa/` |
| 6.0 | MapSPAM 2020 v2.2 (physical area, production) | `mapspam/v2.2/` |
| 8.x | GAEZ v5 attainable yields; GADM 4.1 (gadm.org) | `gaez/`, `Polygons/` |
| 8.1, 9, 10, 12 | Grass yield, protein digestibility, other reference data | `other/` |

Run the supplementary and extended data scripts last; they depend on outputs from the main scripts.

### Sensitivity analysis (simulation scripts)

The scripts in `sensitivity_analysis/simulation_scripts/` test how robust the results are to uncertainty in yields and conversion factors. Run them in numerical order after the main analysis:

1. `1_compare_yield_spam_gaezv5.R`: compares yield datasets (SPAM and GAEZ).
2. `2_1_yield_simulate_crop_output.R`, `2_2_simulate_agb_prot_kcal.R`, `2_3_yield_simulate_att_yield_output.R`: simulate crop output, aboveground biomass (AGB) protein and energy, and attainable yield output.
3. `3_yield_final_boost_MC.R`: Monte Carlo analysis combining the simulations into the final results.

Simulations can take a long time to run; runtimes depend on the number of iterations set in each script.

## R Packages Used:

- tidyverse (version 2.0.0 or later)
- terra (version 1.9.27 or later)
- tmap (version 4.3 or later)
- scico (version 1.5.0 or later)
- sf (version 1.1.1 or later)
- here (version 1.0.2 or later)
- tictoc (version 1.2.1 or later)
- rmapshaper (version 0.6.1 or later)
- countrycode (version 1.8.0 or later)
- readxl (version 1.5.0 or later)
- broom (version 1.0.13 or later)
- tidyr (version 1.3.2 or later)
- flextable (version 0.9.12 or later)
- gridExtra (version 2.3 or later)
- Rfast (version 2.1.5.2 or later)
- matrixStats (version 1.5.0 or later)
- ggplot2 (version 4.0.3 or later)

# Software License

Run license() in R after installing the software. See https://www.r-project.org/Licenses/

This software is distributed under the terms of the GNU General Public License (GPL) Version 3 (June 2007).
