# PALAECO: Cova del Randero

Step-by-step palaeoeconomic comparison of lithic assemblages using nine functional activity categories. The workflow combines correspondence analysis (CA) of activity profiles with Ward hierarchical clustering on CA scores.

All analytical steps are kept in a **single R script**, divided into numbered sections with English explanations. Run the sections in order and inspect each table and plot before continuing.

## Files and folders

| Path | Purpose |
| --- | --- |
| `PALAECO.R` | Data checks, profiles, CA, Ward clustering and sensitivity checks. |
| `RAW_DATA/PALAECO.xlsx` | Included input workbook for the comparative analysis. |
| `OUT/` | Included study outputs: figures, tables, model objects and software information. |

Paths are relative to `RANDERO`; no personal computer path is required. `OUT` is a sibling of `RAW_DATA`.

## Setup and execution

Install R and the following packages once:

```r
install.packages(c("dplyr", "tidyr", "readxl", "ggplot2",
                   "FactoMineR", "ggrepel", "cluster"))
```

1. Download or clone the repository.
2. Keep the supplied workbook at `RANDERO/RAW_DATA/PALAECO.xlsx`. If using another workbook, update `file_path` in section **01.01**.
3. In RStudio, create a project from the existing `RANDERO` directory. Open `PALAECO.R`. The working directory must be `RANDERO`, rather than the parent repository folder.
4. Review the settings in section **01.01**, then execute the numbered sections in sequence in the same R session.

To run the complete workflow from a terminal, with `RANDERO` as the current directory:

```sh
Rscript PALAECO.R
```

Figures are displayed during interactive execution and saved as **PNG at 300 dpi**. Tables are saved as CSV, and the selected analysis is saved as RDS. No PDF figures are generated. Files with the same output names are overwritten when rerunning; other existing outputs are retained.

## Input workbook

The first worksheet is read by default (`sheet_name <- 1`). Each row must describe one assemblage, such as a site or a defined site phase. Include the following column names exactly:

| Column | Contents |
| --- | --- |
| `Site` | Site or assemblage name. |
| `Code` | Short identifier used in figures. |
| `BU` | Butchery and primary animal processing. |
| `HA` | Working hard animal materials, including bone and antler. |
| `HCB` | Cutting or perforating dry hide/leather. |
| `HP` | Harvesting wild or indeterminate non-woody plants. |
| `SK` | Cereal harvesting/processing. |
| `HS` | Scraping dry hides. |
| `HUN` | Hunting/projectile-related activity. |
| `MIN` | Working mineral materials. |
| `PWC` | Scraping plant materials, including wood and non-woody plants. |
| `TOT` | Sum of the nine functional activity counts. |

The counting unit is the **active zone**, rather than the artefact. Activity columns must contain numeric, finite, non-negative counts. `Site` and `Code` must be present, and their combination must identify a unique row. The script checks that the activity counts sum to `TOT` for eligible assemblages.

With the supplied setting `na_as_zero <- TRUE`, missing activity values are reported and replaced with zero. Keep this setting only if a blank cell means a recorded absence. If blanks mean unknown information, use `FALSE` and resolve them before proceeding.

The input workbook and study outputs are included in this repository. The first worksheet contains 29 assemblages; 22 meet the default inclusion threshold of at least 30 active zones. Cova del Randero (`RA`) contains 97 active zones. Re-running the workflow regenerates the outputs from the supplied data.

## Analytical steps

1. **Data checks and activity profiles.** Inspect identifiers, counts, missing values, totals and exclusions. Retain assemblages with at least 30 active zones. Divide each activity count by its assemblage total and inspect the stacked profiles.
2. **Correspondence analysis.** Fit CA to the nine-category profiles, giving each assemblage equal row mass. Inspect inertia, activity contributions, representation quality (`cos2`) and the first factor plane. Categories absent from all included assemblages are removed and reported.
3. **Profile comparisons.** Inspect an activity heatmap and the nearest profiles to Cova del Randero. Complete distances use all informative CA dimensions, recovering the chi-square distances between the profiles.
4. **Ward classification.** Calculate Euclidean distances between principal coordinates on the first three informative CA axes and use `ward.D2`. Compare candidate partitions from two to six groups, where sample size permits, using mean silhouette. The selected exploratory partition is **four groups**. Inspect individual silhouettes, group profiles, the dendrogram and the CA map coloured by group. Compare the selected partition with a Ward partition using all informative CA dimensions.
5. **Sample-size sensitivity.** Repeat the analysis with a minimum of 50 active zones. Compare complete distances and pairwise group assignments among assemblages shared by both samples. Save the selected model, settings and `sessionInfo()`.

The default focus-site expression is `Randero`. It must match exactly one included row in `Site` for the nearest-profile comparison. A more specific expression is required if several rows match.

The three-axis and four-group settings reproduce the selected exploratory workflow. Review the diagnostics if the data or settings change; the script does not automatically choose a new partition. CA and Ward are successive parts of one workflow: Ward describes groups in the retained CA space. A two-axis display may hide differences used by the three-axis classification.

**HP and SK remain separate throughout.** HP is not equated with agriculture, and no broad macroeconomic sectors are constructed. Group membership describes functional similarity within the comparison sample; archaeological interpretations require the site context and the underlying use-wear evidence. Equal row mass gives assemblages equal weight, but does not make their sampling precision identical.

## Methodological references

Mazzucco, N. and Gibaja, J.F. (2018) 'A palaeoeconomic perspective on the Early Neolithic lithic assemblages of the N–NE of the Iberian Peninsula', *Quaternary International*, 472, pp. 236–245. https://doi.org/10.1016/j.quaint.2016.05.012

Gibaja, J.F., Sierra, A., Antolín, F., Jiménez-Manchón, S., Remolins, G. and Mazzucco, N. (2026) 'Actividades económicas durante inicios del Neolítico en el oeste del Mediterráneo (5600–4500 cal. BC aprox.). Una mirada desde los estudios traceológicos y el consumo de recursos animales y vegetales', *Revista Atlántica-Mediterránea de Prehistoria y Arqueología Social*, 28, pp. 227–244. https://doi.org/10.25267/rev_atl-mediterr_prehist_arqueol_soc.2026.v28.15

Software documentation: [FactoMineR CA](https://search.r-project.org/CRAN/refmans/FactoMineR/html/CA.html), [R hierarchical clustering](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/hclust.html) and [cluster silhouette](https://stat.ethz.ch/R-manual/R-devel/library/cluster/html/silhouette.html).
