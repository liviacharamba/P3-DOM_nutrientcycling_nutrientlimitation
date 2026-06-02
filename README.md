# P3-DOM — Nutrient Cycling & Nutrient Limitation in Streams

R code and datasets for a publication investigating dissolved organic matter (DOM) composition and its role in nutrient limitation across headwater streams in Germany and Czechia. The repository contains two independent analysis pipelines: a **Py-GC/MS compound identification pipeline** and a set of **statistical visualization scripts** that produce all main and supplementary figures.

---

## Repository layout

```
Publication/
├── Dataset/          # Excel input files for the visualization scripts
├── Rcode/
│   ├── Py-GCMS pipeline/
│   │   ├── MS_01_NIST.r          # One-time NIST library pre-processing
│   │   ├── MS_02_Process_LIVIA.Rmd  # 8-step GC/MS identification pipeline
│   │   ├── functions_livia.R     # Custom helper functions (PeakIdentify, SearchNIST2, …)
│   │   └── PAH_list.xlsx         # Reference CAS list for PAH classification
│   ├── Fig.3-*.R                 # PO₄³⁻ vs DOP correlations (Spring & Summer)
│   ├── Fig.4-*.R                 # NO₃⁻ vs DON correlations (Spring & Summer)
│   ├── Fig.5-*.R                 # Pearson/Spearman correlation matrix heatmap
│   ├── Fig.S1–S3_*.R             # Supplementary correlations (DOC/DOP vs NO₃/PO₄)
│   ├── Fig.S4_PCA.R              # PCA biplot (18 DOM variables, 6 streams × 2 seasons)
│   ├── Fig.S5_Boxplot_*.R        # C:N ratio boxplot for nitrogenous compounds
│   └── Fig.S6_Correlation_*.R    # Scatter plots: regression slope vs stoichiometry/optics
└── LICENSE
```

---

## Prerequisites

**R ≥ 4.1** is recommended. Install packages once from the R console:

```r
# Core visualization packages (all figure scripts)
install.packages(c("readxl", "ggplot2", "ggpubr", "extrafont",
                   "scales", "dplyr", "reshape2", "patchwork"))

# PCA script (Fig.S4)
install.packages(c("FactoMineR", "factoextra", "ggrepel",
                   "ggbiplot", "ggarrow", "cowplot",
                   "usethis", "devtools", "plyr"))

# Py-GC/MS pipeline only
install.packages(c("openxlsx", "XLConnect", "RMySQL",
                   "stringdist", "qdapRegex", "baseline",
                   "OrgMassSpecR", "rJava", "zip"))

# Bioconductor packages (Py-GC/MS pipeline only)
if (!requireNamespace("BiocManager", quietly = TRUE))
  install.packages("BiocManager")
BiocManager::install(c("ChemmineR", "ChemmineOB", "xcms",
                       "MSnbase", "mzR"))
```

**Font note:** all scripts use *Century Gothic*. Install it on your system or replace `my_font <- "Century Gothic"` with any available font (e.g., `"Arial"`). After installing the font, run `extrafont::font_import()` once and then `extrafont::loadfonts(device = "win")` at the start of each session.

---

## Updating the hardcoded paths

Every script contains absolute paths pointing to the original `Z:/Projects/GACR-DFG/Paper/3/…` network drive. Before running anything locally, open each `.R` / `.Rmd` file and update the two or three path variables near the top:

| Variable | What it points to |
|---|---|
| `excel_path` / `file_path` | The Excel input file for that figure |
| `save_path` | The folder where the output image is saved |

**Example — Fig.3 Spring script:**

```r
# Original
excel_path <- "Z:/Projects/.../Fig.3- Correlation_Phosphate_Spring.xlsx"
save_path  <- "Z:/Projects/.../"

# Replace with local paths, e.g.:
excel_path <- "C:/Users/YourName/Publication/Dataset/Fig.3- Correlation_Phosphate_Spring.xlsx"
save_path  <- "C:/Users/YourName/Publication/Output/"
```

The Excel files for the visualization scripts are provided in the `Dataset/` folder. Make sure the `save_path` folder exists before running (R will error if it does not).

---

## Running the visualization scripts

Each script is standalone. Open it in RStudio and click **Source**, or run it with `Rscript` from the terminal.

| Script | Input sheet(s) per stream | X axis | Y axis | Output file |
|---|---|---|---|---|
| `Fig.3-Correlation_Phosphate_Spring.R` | `P_ugPL`, `DOP_ugPL` | PO₄³⁻-P | DOP | `PO4_DOP_Spring.jpg` |
| `Fig.3-Correlation_Phosphate_Summer.R` | same columns, 6 streams | PO₄³⁻-P | DOP | `PO4_DOP_Summer.jpg` |
| `Fig.4-Correlation_Nitrate_Spring.R` | `NO3_mgL`, `DON` | NO₃⁻-N | DON | `NO3_DON_Spring.jpg` |
| `Fig.4-Correlation_Nitrate_Summer.R` | same columns, 6 streams | NO₃⁻-N | DON | `NO3_DON_Summer.jpg` |
| `Fig.5-Correlation Matrix.R` | sheets *Correlation NO3* & *Correlation PO4* | — | Pearson/Spearman heatmap | `Combined_Matrix.tiff` |
| `Fig.S1_Correlation_DOC NO3_Spring.R` | `NO3_mgL`, `DOC` | NO₃⁻-N | DOC | `NO3_DOC_Spring.tiff` |
| `Fig.S1_Correlation_DOC NO3_Summer.R` | same, 6 streams | NO₃⁻-N | DOC | `NO3_DOC_Summer.tiff` |
| `Fig.S2_Correlation_DOC PO4_Spring.R` | `P_ugPL`, `DOC` | PO₄³⁻-P | DOC | `PO4_DOC_Spring.tiff` |
| `Fig.S2_Correlation_DOC PO4_Summer.R` | same, 6 streams | PO₄³⁻-P | DOC | `PO4_DOC_Summer.tiff` |
| `Fig.S3_Correlation_DOP NO3_Spring.R` | `NO3_mgL`, `DOP_mgPL` | NO₃⁻-N | DOP | `NO3_DOP_Spring.jpg` |
| `Fig.S3_Correlation_DOP NO3_Summer.R` | same, 6 streams | NO₃⁻-N | DOP | `NO3_DOP_Summer.jpg` |
| `Fig.S4_PCA.R` | sheet *PCA_Rstudio_background* | — | PCA biplot | `pca_all_plot.tiff` |
| `Fig.S5_Boxplot_C to N ratio.R` | hardcoded (66 nitrogenous compounds) | — | C:N ratio | `CN_ratio_boxplot.png` |
| `Fig.S6_Correlation_Linear Regression.R` | sheet *Correlation NO3* | DOM ratios & optical indices | Regression slope | `Slope_Ratios_Pearson.tiff` |

Stream color coding used consistently across all figures:

| Stream | Color |
|---|---|
| NDB2 | orange |
| KB1 | darkorchid / purple |
| LYS | red3 |
| PLB | lightblue |
| NAZ | pink |
| CEP | sienna / darkorange4 |

---

## Py-GC/MS pipeline

This pipeline identifies and classifies organic compounds from raw Pyrolysis GC/MS chromatograms. It requires additional infrastructure and is **not needed** to reproduce the publication figures.

### Additional requirements

- **MySQL server** running locally, with a database named `dom` (and `dom_new` for the NIST step). Update credentials (`user`, `password`) in the scripts if different.
- **NIST MS Library** files (`.MSP` and `.SDF` format) placed under `01Others/01MSP_NIST_MS_Library/msp/` and `.../sdf/`.
- **Java JDK 11** (required by `rJava` / `XLConnect`). Set `JAVA_HOME` at the top of `MS_02_Process_LIVIA.Rmd` to your installation path.
- **NIST MS Search** software installed at `C:/NISTDEMO/MSSEARCH/` (used by `SearchNIST2()`).
- Raw GC/MS chromatogram files in CSV format, placed under `02CSV/`.

### Step 0 — Build the NIST reference database (run once)

Open `MS_01_NIST.r` and update the `local` variable to point to your analysis folder. Then run the three sections in order:

1. **Major Peak extraction** — reads all `.MSP` files, extracts the top-10 fragment ions per compound, writes `NIST_peaks.txt`.
2. **Chemical structure extraction** — reads all `.SDF` files using ChemmineR, extracts atom counts / ring counts / molecular weight, writes `NIST_structure.txt`.
3. **Combine** — merges peaks and structures, saves `NIST.xlsx`, then loads the combined table into MySQL (`raw01NIST` table).

### Step 1–8 — Process samples

Open `MS_02_Process_LIVIA.Rmd` in RStudio. Update the `local1` and `local2` path variables at the top of the *Input the folders' name* chunk. Run each chunk in order:

| Chunk | What it does | Output folder / file |
|---|---|---|
| 1 | Baseline correction + NIST library search for each peak | `03NISTSearch/` |
| 2 | Assign best compound by highest match similarity | `04Chem1/`, `_rt_chem1.xlsx` |
| 3 | Validate the curated compound list against MySQL | — |
| 4 | Re-assign compounds using the curated compound list; integrate peak areas | `05Chem2/`, `_rt_chem2.xlsx` |
| 5 | Compare both methods; normalize areas to % | `_output1.xlsx`, `_output2.xlsx` |
| 6 | Mark peaks identified/unidentified; compute area percentages | `_ms.txt` |
| 7 | Classify each compound into functional groups (SaH, UnSaH, ArH, PAH, Carb, PhC, LgC, Ntg) via MySQL structure query | `_output3.xlsx` |
| 8 | Merge all data into final output with sheets: *chem*, *CompoundList*, *product*, *Classified*, *Identified* | `_output4.xlsx` |

The compound classification logic (Chunk 7) uses elemental composition and ring/aromaticity flags from the NIST structure database to assign each detected compound to one of eight organic functional-group classes, with PAH identity confirmed against `PAH_list.xlsx`.

---

## License

Apache License 2.0 — see [LICENSE](LICENSE).
