# ============================================================
# PALAECO - NINE ACTIVITY CATEGORIES, ONE STEP AT A TIME
# ============================================================
# Execute one numbered internal section at a time in the same RStudio session.
# Review the printed tables and displayed figure before proceeding.
# All comments explain the purpose and interpretation of the current step.
# Run from the study folder containing this script (see README.md).
#
# SELECTED ANALYSIS
# 01. Inspect raw counts, missing values, totals, inclusion and row profiles.
# 02. Fit the primary CA on nine separate activities; inspect its diagnostics.
# 03. Read the heatmap and complete profile neighbours.
# 04. Inspect Ward groups on CA scores and their stability across dimensions.
# 05. Summarize one sample-size threshold check and save the selected analysis.
#
# HP and SK remain distinct functional categories throughout the analysis.
# No broad economic sectors are constructed or analysed.
# Four Ward groups are the selected exploratory partition for this study.
# Inspect silhouettes and the full-axis comparison before interpretation.
#
# Figures: PNG only, at 300 dpi, in OUT. Tables: CSV. Models: RDS.
# Earlier output files already in OUT are not removed by this script.
# Changing data or inclusion settings requires rerunning preparation and models.
# Changing plot styling only requires rerunning that plotting section.
# ============================================================


# 01. DATA, QUALITY CHECKS AND PROFILES ----
# Prepare one comparable activity profile for each assemblage.
# Keep raw counts and proportions as separate objects so that every transformation
# can be inspected. Complete these checks before interpreting an ordination.


# 01.01 Set the input, threshold and output folder ----
# Choose the Excel file and worksheet, then set the minimum assemblage total.
# min_tot controls inclusion, while focus_site identifies the assemblage to examine.
# Run from this study folder, which contains PALAECO.R and RAW_DATA.
# OUT is created beside RAW_DATA. All figures are PNG at 300 dpi.
# If the data or inclusion threshold changes, rerun data preparation and later models.

file_path <- file.path("RAW_DATA", "PALAECO.xlsx")
sheet_name <- 1
min_tot <- 30
na_as_zero <- TRUE  # TRUE only when a blank activity cell means absence.
focus_site <- "Randero"
seed <- 123
eco_vars <- c("BU", "HA", "HCB", "HP", "SK", "HS", "HUN", "MIN", "PWC")
out_dir <- file.path(dirname(dirname(file_path)), "OUT")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(out_dir)) stop("Cannot create the OUT folder.")
print(out_dir)


# 01.02 Load packages and set the random seed ----
# These packages handle data preparation, Excel import and plotting.
# The commented installation command is needed only if a package is missing.
# The seed makes stochastic operations and label placement easier to reproduce;
# it does not change the deterministic CA solution.

# install.packages(c("dplyr", "tidyr", "readxl", "ggplot2", "FactoMineR",
#                    "ggrepel", "cluster"))
required_packages <- c("dplyr", "tidyr", "readxl", "ggplot2",
                       "FactoMineR", "ggrepel", "cluster")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                               logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  stop("Install the missing packages before continuing: ",
       paste(missing_packages, collapse = ", "))
}
library(dplyr)
library(tidyr)
library(readxl)
library(ggplot2)
set.seed(seed)


# 01.03 Import and inspect the worksheet ----
# Read the selected worksheet without changing the original Excel file.
# make.names creates R-compatible column names. Required activity columns are then
# checked explicitly. Inspect the printed dimensions, names and first rows to confirm
# that the intended sheet and variables were imported.

if (!file.exists(file_path)) stop("Excel file not found. Run from the folder containing PALAECO.R and place PALAECO.xlsx in RAW_DATA.")
lithic <- read_excel(file_path, sheet = sheet_name)
names(lithic) <- make.names(names(lithic), unique = TRUE)
print(dim(lithic))
print(names(lithic))
print(head(lithic))
required <- c("Site", "Code", eco_vars, "TOT")
missing_columns <- setdiff(required, names(lithic))
if (length(missing_columns)) stop("Missing columns: ", paste(missing_columns, collapse = ", "))


# 01.04 Check assemblage identifiers ----
# Each row must represent one assemblage, such as a site or a defined site phase.
# Site and Code are combined into Assemblage, the key used to join labels to results.
# Entirely empty rows are removed; incomplete or duplicated identifiers stop the analysis.
# An empty diagnostic table here means that this particular check found no problems.

eco_all <- lithic %>%
  mutate(Excel_row = row_number() + 1L) %>%
  select(Excel_row, all_of(required)) %>%
  filter(if_any(all_of(required), ~ !is.na(.x))) %>%
  mutate(Site = trimws(as.character(Site)), Code = trimws(as.character(Code)))
if (!nrow(eco_all)) stop("No assemblages found in the selected worksheet.")
invalid_ids <- eco_all %>% filter(is.na(Site) | Site == "" | is.na(Code) | Code == "")
print(invalid_ids)
if (nrow(invalid_ids)) stop("Correct missing Site or Code values before continuing.")
eco_all$Assemblage <- paste(eco_all$Site, eco_all$Code, sep = "_")
duplicate_ids <- eco_all %>%
  filter(duplicated(Assemblage) | duplicated(Assemblage, fromLast = TRUE))
print(duplicate_ids)
if (nrow(duplicate_ids)) stop("Site + Code must identify a unique row.")


# 01.05 Check numeric values and handle missing activities ----
# Counts must be numeric, finite and non-negative. Text is not converted into zero.
# N_missing_activities records the number of missing activity values in each row.
# With na_as_zero = TRUE, blanks are treated as recorded absences, following the original
# script. If blanks mean unknown information, use FALSE and resolve them before proceeding.

for (v in c(eco_vars, "TOT")) {
  if (all(is.na(eco_all[[v]]))) eco_all[[v]] <- as.numeric(eco_all[[v]])
  if (!is.numeric(eco_all[[v]])) stop("Non-numeric column: ", v)
  bad <- is.nan(eco_all[[v]]) |
    (!is.na(eco_all[[v]]) & (!is.finite(eco_all[[v]]) | eco_all[[v]] < 0))
  if (any(bad)) stop("Negative/non-finite values in ", v, "; Excel rows: ",
                    paste(eco_all$Excel_row[bad], collapse = ", "))
}
eco_all$N_missing_activities <- rowSums(is.na(as.matrix(eco_all[, eco_vars])))
missing_activities <- eco_all %>% filter(N_missing_activities > 0)
print(missing_activities)
write.csv(missing_activities, file.path(out_dir, "01_QC_missing_activities.csv"), row.names = FALSE)
if (nrow(missing_activities) > 0 && !na_as_zero) {
  stop("Missing activity values: correct the data; NA has not been replaced with zero.")
}
if (nrow(missing_activities) > 0 && na_as_zero) {
  warning("Missing activity values replaced with zero: review the printed table.")
  eco_all <- eco_all %>% mutate(across(all_of(eco_vars), ~ replace_na(.x, 0)))
}


# 01.06 Check totals and decide which assemblages are included ----
# Activity_total is the sum of the nine selected activity counts.
# For eligible rows it must match TOT, so that the nine-activity profile sums to one.
# Rows with missing/non-positive totals or TOT below min_tot are reported as excluded.
# Inspect Status before continuing: the threshold limits small samples, but does not
# make retained assemblages equally precise or representative.

eco_all$Activity_total <- rowSums(as.matrix(eco_all[, eco_vars]))
eco_all$Total_difference <- eco_all$Activity_total - eco_all$TOT
eco_all$Tot_matches <- !is.na(eco_all$TOT) &
  abs(eco_all$Total_difference) <= 1e-8 * pmax(1, abs(eco_all$TOT))
eco_all$Status <- case_when(
  is.na(eco_all$TOT) ~ "Excluded: missing TOT",
  eco_all$TOT <= 0 ~ "Excluded: TOT <= 0",
  eco_all$TOT < min_tot ~ "Excluded: below threshold",
  !eco_all$Tot_matches ~ "Check: activity sum differs from TOT",
  TRUE ~ "Included"
)
print(eco_all %>% select(Site, Code, TOT, Activity_total, Status), n = Inf)
write.csv(eco_all, file.path(out_dir, "01_QC_assemblages.csv"), row.names = FALSE)
if (any(eco_all$Status == "Check: activity sum differs from TOT")) {
  stop("Activity counts do not sum to TOT: check the rows before continuing.")
}
eco <- eco_all %>% filter(Status == "Included")
eco_eliminados <- eco_all %>% filter(Status != "Included")
eco$Label <- ifelse(duplicated(eco$Code) | duplicated(eco$Code, fromLast = TRUE),
                    paste0(eco$Code, " (", eco$Site, ")"), eco$Code)
print(eco_eliminados %>% select(Site, Code, TOT, Status), n = Inf)
cat("Included assemblages:", nrow(eco), "; excluded:", nrow(eco_eliminados), "\n")
if (nrow(eco) < 3) stop("At least three assemblages are required for a two-axis CA map.")
write.csv(eco, file.path(out_dir, "01_included_assemblages.csv"), row.names = FALSE)
write.csv(eco_eliminados, file.path(out_dir, "01_excluded_assemblages.csv"), row.names = FALSE)


# 01.07 Check the focus assemblage ----
# Search Site for focus_site without requiring an exact spelling match or letter case.
# The table shows whether the chosen assemblage was imported and retained.
# This step checks inclusion only; it does not change the site's weight in the CA.
# For later nearest-neighbour comparisons, the search must select one included row.

focus_check <- eco_all %>% filter(grepl(focus_site, Site, ignore.case = TRUE))
print(focus_check %>% select(Site, Code, TOT, Activity_total, Status), n = Inf)
write.csv(focus_check, file.path(out_dir, "01_QC_focus_site.csv"), row.names = FALSE)
if (!nrow(focus_check)) warning("The focus site was not found in the worksheet.")


# 01.08 Convert activity counts into row profiles ----
# Divide each activity count by its assemblage TOT: p_ij = count_ij / TOT_i.
# The resulting nine proportions must sum to one for every included assemblage.
# eco retains the counts, while eco_prop stores the proportions used in the main CA.
# These are shares of recorded activities, not direct estimates of total economic output.

eco_prop <- eco %>% mutate(across(all_of(eco_vars), ~ .x / TOT))
profile_sums <- data.frame(Assemblage = eco_prop$Assemblage,
                           Sum = rowSums(as.matrix(eco_prop[, eco_vars])))
print(profile_sums)
stopifnot(all(abs(profile_sums$Sum - 1) < 1e-7))
print(eco_prop %>% select(Site, Code, all_of(eco_vars)), n = Inf)
write.csv(eco_prop %>% select(Assemblage, Site, Code, TOT, all_of(eco_vars)),
          file.path(out_dir, "01_profiles_fine.csv"), row.names = FALSE)


# 01.09 Inspect the stacked activity profiles ----
# Each bar shows the relative composition of one assemblage, with the same full width.
# Assemblages are ordered by HP share to make that activity gradient visible; SK remains separate.
# Compare dominant and minor categories, then return to the counts when sample size matters.
# The chart is displayed during interactive use and saved explicitly as a PNG.

site_order <- eco_prop %>% arrange(HP, Site, Code) %>% pull(Assemblage)
eco_long <- eco_prop %>% select(Assemblage, all_of(eco_vars)) %>%
  pivot_longer(all_of(eco_vars), names_to = "Activity", values_to = "Proportion")
eco_long$Assemblage <- factor(eco_long$Assemblage, levels = site_order)
eco_long$Activity <- factor(eco_long$Activity, levels = eco_vars)
p_eco <- ggplot(eco_long, aes(Assemblage, Proportion, fill = Activity)) +
  geom_col(width = 0.8) + coord_flip() +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  labs(title = "Functional composition of the assemblages", x = NULL,
       subtitle = "Ordered by HP share", y = "Proportion of activities") +
  theme_minimal(base_size = 12)
if (interactive()) print(p_eco)
ggsave(file.path(out_dir, "01_economic_structure.png"), plot = p_eco,
       width = 10, height = max(8, nrow(eco) * 0.25), units = "in", dpi = 300, bg = "white")


# 02. CORRESPONDENCE ANALYSIS OF THE NINE ACTIVITIES ----
# Examine the relationships among the nine functional activity categories.
# Evaluate overall inertia, category contributions and site representation separately.
# Only then interpret the two-dimensional factor map.


# 02.01 Prepare the activity matrix ----
# Rows are assemblages and columns are activity proportions.
# Categories absent from every included assemblage are printed and removed because
# a zero column has no positive mass for CA. A zero within an otherwise active column
# remains an observed absence; no pseudocount is added.

stopifnot(exists("eco_prop"), exists("out_dir"))
library(FactoMineR)
library(ggrepel)
x_fine <- as.matrix(eco_prop[, eco_vars])
rownames(x_fine) <- eco_prop$Assemblage
fine_zero_categories <- colnames(x_fine)[colSums(x_fine) == 0]
print(fine_zero_categories)
x_fine <- x_fine[, colSums(x_fine) > 0, drop = FALSE]
print(round(x_fine, 3))
if (ncol(x_fine) < 3) stop("Fewer than three active categories: a two-axis CA map cannot be drawn.")


# 02.02 Check the number of informative CA dimensions ----
# Build the standardized residual matrix of the profile table and examine its singular values.
# This checks its effective rank and excludes dimensions containing only numerical noise.
# All positive dimensions are retained for later complete-distance calculations.
# At least two are required for the biplots used in this script.

fine_p <- x_fine / sum(x_fine)
fine_expected <- outer(rowSums(fine_p), colSums(fine_p))
fine_residuals <- (fine_p - fine_expected) / sqrt(fine_expected)
fine_singular_values <- svd(fine_residuals, nu = 0, nv = 0)$d
n_fine_axes <- sum(fine_singular_values > max(1e-10, max(fine_singular_values) * 1e-8))
print(n_fine_axes)
if (n_fine_axes < 2) stop("The profiles do not define two axes with positive inertia.")


# 02.03 Fit the equal-mass profile CA and inspect inertia ----
# Because each input row sums to one, every assemblage has the same CA row mass.
# The model compares relative activity structure without giving larger assemblages
# more weight; sampling precision can still differ between assemblages.
# Each inertia percentage describes an axis's share of the whole table's CA inertia.
# Do not treat the chi-square p-value of fractional profiles as a count-based test.

ca_fine <- CA(as.data.frame(x_fine), ncp = n_fine_axes, graph = FALSE)
fine_eigenvalues <- data.frame(Dimension = seq_len(nrow(ca_fine$eig)),
  Eigenvalue = ca_fine$eig[, 1], Inertia_percent = ca_fine$eig[, 2],
  Cumulative_percent = ca_fine$eig[, 3], row.names = NULL)
print(fine_eigenvalues)
write.csv(fine_eigenvalues, file.path(out_dir, "02_CA_fine_eigenvalues.csv"), row.names = FALSE)


# 02.04 Read the scree plot ----
# Bars show the percentage of total CA inertia associated with each dimension.
# Use the cumulative percentages in fine_eigenvalues to assess what two or three axes retain.
# A readable first plane may still omit substantial structure; retain this limitation
# when comparing sites or choosing dimensions for optional clustering.

p_fine_scree <- ggplot(fine_eigenvalues, aes(factor(Dimension), Inertia_percent)) +
  geom_col(fill = "grey45", width = 0.7) +
  geom_text(aes(label = sprintf("%.1f%%", Inertia_percent)), vjust = -0.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Activity CA: inertia", x = "Axis", y = "Inertia (%)") +
  theme_minimal(base_size = 12)
if (interactive()) print(p_fine_scree)
ggsave(file.path(out_dir, "02_CA_fine_scree.png"), plot = p_fine_scree,
       width = 8, height = 5, units = "in", dpi = 300, bg = "white")


# 02.05 Identify the categories that construct each axis ----
# Contributions describe how strongly each activity participates in constructing an axis.
# Column contributions sum to 100% within each axis, separately from site contributions.
# Inspect the largest values for Dim1 and Dim2 to give those axes a functional interpretation.
# Contribution is different from both the raw activity frequency and its cos2.

fine_col_contrib <- data.frame(Activity = rownames(ca_fine$col$contrib),
                                ca_fine$col$contrib, row.names = NULL)
names(fine_col_contrib)[-1] <- paste0("Dim", seq_len(n_fine_axes))
print(fine_col_contrib %>% arrange(desc(Dim1)))
print(fine_col_contrib %>% arrange(desc(Dim2)))
write.csv(fine_col_contrib, file.path(out_dir, "02_CA_fine_categories_contrib.csv"), row.names = FALSE)


# 02.05b Plot category contributions ----
# The dashed line is the equal-share reference: 100 divided by the number of active categories.
# Bars above it contribute more than that reference to the displayed axis.
# This is a descriptive aid, not a significance threshold or a test of specialization.

fine_contrib_long <- fine_col_contrib %>% select(Activity, Dim1, Dim2) %>%
  pivot_longer(c(Dim1, Dim2), names_to = "Axis", values_to = "Contribution")
p_fine_contrib <- ggplot(fine_contrib_long, aes(Activity, Contribution)) +
  geom_col(fill = "#C62828") + facet_wrap(~ Axis) +
  geom_hline(yintercept = 100 / nrow(fine_col_contrib), linetype = "dashed") +
  labs(title = "Activity contributions", y = "Contribution (%)", x = NULL,
       subtitle = "Dashed line: mean contribution per category") + theme_minimal()
if (interactive()) print(p_fine_contrib)
ggsave(file.path(out_dir, "02_CA_fine_contributions.png"), plot = p_fine_contrib,
       width = 10, height = 5, units = "in", dpi = 300, bg = "white")


# 02.06 Assess how well each site is represented on the first plane ----
# For a site, cos2 measures the fraction of its squared distance from the CA origin
# represented by an axis. Cos2_Dim12 adds that fraction across the two plotted axes.
# A value near one indicates a well-represented position; a low value calls for later axes.
# Cos2 is representation quality, not a confidence level, sample reliability or significance.

fine_site_cos2 <- data.frame(Assemblage = rownames(ca_fine$row$cos2),
                             ca_fine$row$cos2, row.names = NULL)
names(fine_site_cos2)[-1] <- paste0("Dim", seq_len(n_fine_axes))
fine_quality <- fine_site_cos2 %>% mutate(Cos2_Dim12 = Dim1 + Dim2) %>%
  left_join(eco %>% select(Assemblage, Site, Code, Label), by = "Assemblage")
print(fine_quality %>% select(Code, Site, Cos2_Dim12) %>% arrange(Cos2_Dim12))
print(fine_quality %>% filter(grepl(focus_site, Site, ignore.case = TRUE)))
write.csv(fine_quality, file.path(out_dir, "02_CA_fine_sites_cos2.csv"), row.names = FALSE)


# 02.07 Extract coordinates and attach labels by assemblage ID ----
# Principal coordinates locate each site and category on every retained axis.
# Labels are joined by Assemblage rather than attached by row position, preventing
# site-code mismatches after filtering or reordering. Inspect the coordinates or exported
# tables when a graphical relationship needs checking beyond the first two axes.

fine_site_coord <- data.frame(Assemblage = rownames(ca_fine$row$coord),
                               ca_fine$row$coord, row.names = NULL)
names(fine_site_coord)[-1] <- paste0("Dim", seq_len(n_fine_axes))
fine_site_coord <- fine_site_coord %>%
  left_join(eco %>% select(Assemblage, Site, Code, Label), by = "Assemblage")
fine_col_coord <- data.frame(Activity = rownames(ca_fine$col$coord),
                              ca_fine$col$coord, row.names = NULL)
names(fine_col_coord)[-1] <- paste0("Dim", seq_len(n_fine_axes))
print(fine_site_coord %>% select(Code, Dim1, Dim2))
print(fine_col_coord)
write.csv(fine_site_coord, file.path(out_dir, "02_CA_fine_sites_coord.csv"), row.names = FALSE)
write.csv(fine_col_coord, file.path(out_dir, "02_CA_fine_categories_coord.csv"), row.names = FALSE)


# 02.08 Inspect the fine-activity factor map ----
# This symmetric map uses principal coordinates for both sites and activity categories.
# Distances between sites approximate their full chi-square distances on the displayed plane;
# the site-category distance is not interpreted as an ordinary site-site distance.
# Use category coordinates and contributions to read the axes, and site cos2 to judge the map.
# Label displacement improves readability without moving the underlying points.

fine_labels <- bind_rows(
  fine_site_coord %>% transmute(Dim1, Dim2, Label, Type = "Site", Face = "plain"),
  fine_col_coord %>% transmute(Dim1, Dim2, Label = Activity, Type = "Activity", Face = "bold")
)
ca_biplot <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey75", linetype = "dashed") +
  geom_vline(xintercept = 0, colour = "grey75", linetype = "dashed") +
  geom_point(data = fine_site_coord, aes(Dim1, Dim2), colour = "grey55", size = 2) +
  geom_point(data = fine_col_coord, aes(Dim1, Dim2), colour = "#C62828", shape = 17, size = 3.5) +
  geom_text_repel(data = fine_labels, aes(Dim1, Dim2, label = Label, colour = Type, fontface = Face),
                  size = 3.8, max.overlaps = Inf, seed = seed, max.time = 2,
                  box.padding = 0.5, point.padding = 0.4, show.legend = FALSE) +
  scale_colour_manual(values = c(Site = "grey20", Activity = "#C62828")) +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.2)) + coord_equal(clip = "off") +
  labs(title = "Fine-grained CA", x = sprintf("Dim 1 (%.1f%%)", ca_fine$eig[1, 2]),
       y = sprintf("Dim 2 (%.1f%%)", ca_fine$eig[2, 2])) +
  theme_minimal(base_size = 12) + theme(plot.title = element_text(hjust = 0.5))
if (interactive()) print(ca_biplot)
ggsave(file.path(out_dir, "02_CA_fine_biplot.png"), plot = ca_biplot,
       width = 10, height = 8, units = "in", dpi = 300, bg = "white")


# 02.09 Export site contributions and category representation ----
# Site contributions reveal which assemblages construct each axis, while category cos2
# indicates how well each activity is represented by those axes. They answer different questions.
# The exports preserve all informative axes and record globally absent categories.
# Review these diagnostics before proceeding to targeted profile comparisons.

fine_site_contrib <- data.frame(Assemblage = rownames(ca_fine$row$contrib),
                                 ca_fine$row$contrib, row.names = NULL)
names(fine_site_contrib)[-1] <- paste0("Dim", seq_len(n_fine_axes))
fine_site_contrib <- fine_site_contrib %>%
  left_join(eco %>% select(Assemblage, Site, Code), by = "Assemblage")
fine_col_cos2 <- data.frame(Activity = rownames(ca_fine$col$cos2), ca_fine$col$cos2, row.names = NULL)
names(fine_col_cos2)[-1] <- paste0("Dim", seq_len(n_fine_axes))
write.csv(fine_site_contrib, file.path(out_dir, "02_CA_fine_sites_contrib.csv"), row.names = FALSE)
write.csv(fine_col_cos2, file.path(out_dir, "02_CA_fine_categories_cos2.csv"), row.names = FALSE)
write.csv(data.frame(Activity = fine_zero_categories),
          file.path(out_dir, "02_zero_categories_removed.csv"), row.names = FALSE)


# 03. TARGETED PROFILE COMPARISONS ----
# Keep the follow-ups that directly help interpret the nine activity categories.
# No activity is assigned to a broader economic sector in these comparisons.
# Inspect the heatmap and complete profile distances separately.

# 03.01 Prepare the activity heatmap ----
# Each cell is the proportion of one activity in one assemblage.
# Order rows by Dim1 to make the principal profile gradient visible, without
# treating that display order as an economic classification or chronology.

heatmap_order <- fine_site_coord %>% arrange(Dim1) %>% pull(Assemblage)
heatmap_fine <- eco_prop %>% select(Assemblage, all_of(eco_vars)) %>%
  pivot_longer(all_of(eco_vars), names_to = "Activity", values_to = "Proportion")
heatmap_fine$Assemblage <- factor(heatmap_fine$Assemblage, levels = heatmap_order)
heatmap_fine$Activity <- factor(heatmap_fine$Activity, levels = eco_vars)
print(head(heatmap_fine, 18))

# 03.02 Inspect the heatmap ----
# Read across a row to compare activities and down a column to compare assemblages.
# The colour scale shows proportions, not counts or deviations from the sample mean.
# This figure helps explain which combinations underlie the CA and Ward groups.

p_heatmap_fine <- ggplot(heatmap_fine, aes(Activity, Assemblage, fill = Proportion)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_gradient(low = "#F7FBFF", high = "#08519C", name = "Proportion") +
  scale_y_discrete(labels = setNames(eco$Label, eco$Assemblage)) +
  labs(title = "Nine-activity profiles", subtitle = "Assemblages ordered by CA Dim1",
       x = NULL, y = NULL) + theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank())
if (interactive()) print(p_heatmap_fine)
ggsave(file.path(out_dir, "03_activity_heatmap.png"), plot = p_heatmap_fine,
       width = 10, height = max(7, nrow(eco) * 0.27), dpi = 300, bg = "white")

# 03.03 Calculate complete distances between assemblages ----
# Use every positive CA axis. These Euclidean distances between row principal
# coordinates recover chi-square distances between the original activity profiles.
# This preserves differences omitted by a two-dimensional plot and lets you check
# profile similarity separately from any hard cluster assignment.

distance_fine <- as.matrix(dist(ca_fine$row$coord[, seq_len(n_fine_axes), drop = FALSE]))
write.csv(distance_fine, file.path(out_dir, "03_complete_profile_distances.csv"))
print(round(distance_fine[seq_len(min(5, nrow(distance_fine))),
                          seq_len(min(5, ncol(distance_fine)))], 3))

# 03.04 Identify the nearest profiles to the focus assemblage ----
# The name must select one included assemblage. A nearest profile describes
# similarity within this sample, not membership in a proven archaeological type.
# Multiple matching phases require a more specific focus_site expression.

focus_matches <- eco$Assemblage[grepl(focus_site, eco$Site, ignore.case = TRUE)]
print(focus_matches)
if (length(focus_matches) != 1L) {
  stop("focus_site must identify exactly one included assemblage; refine it before section 03.04.")
}
focus_id <- focus_matches[[1]]
nearest_fine <- data.frame(Assemblage = rownames(distance_fine),
                           Distance = as.numeric(distance_fine[focus_id, ])) %>%
  filter(Assemblage != focus_id) %>%
  left_join(select(eco, Assemblage, Site, Code, TOT), by = "Assemblage") %>% arrange(Distance)
print(head(nearest_fine, 10))
write.csv(nearest_fine, file.path(out_dir, "03_focus_nearest_profiles.csv"), row.names = FALSE)


# 04. WARD CLUSTERING OF THE ACTIVITY PROFILES ----
# Use this section after inspecting the fine CA. It groups assemblages in the
# chosen CA-score space; it does not assign archaeological site types automatically.
# Review the silhouette, memberships and dimension check before interpreting groups.

# 04.01 Check inputs and choose the CA dimensions ----
# Three axes retain the broad structure explored previously. This is an editable
# analytical choice, not a significance threshold; omitted axes no longer affect distances.
# Print the retained inertia and keep assemblage IDs aligned with the prepared data.
if (!requireNamespace("cluster", quietly = TRUE)) stop("Install the cluster package first.")
if (nrow(eco) < 3L) stop("At least three assemblages are required for silhouette comparisons.")
cluster_ids <- eco$Assemblage
if (anyDuplicated(cluster_ids) || !setequal(cluster_ids, rownames(ca_fine$row$coord))) {
  stop("Assemblage IDs do not match the fine CA rows.")
}
if (anyDuplicated(fine_site_coord$Assemblage) ||
    !setequal(cluster_ids, fine_site_coord$Assemblage)) {
  stop("Site coordinate labels do not match the included assemblages.")
}
cluster_n_axes <- min(3, n_fine_axes)
if (length(cluster_n_axes) != 1L || !is.finite(cluster_n_axes) ||
    cluster_n_axes < 1 || cluster_n_axes != as.integer(cluster_n_axes)) {
  stop("cluster_n_axes must be a positive integer.")
}
cluster_axes_used <- min(cluster_n_axes, n_fine_axes)
cluster_scores <- ca_fine$row$coord[cluster_ids, seq_len(cluster_axes_used), drop = FALSE]
cluster_inertia <- sum(fine_eigenvalues$Inertia_percent[seq_len(cluster_axes_used)])
print(data.frame(Axes_used = cluster_axes_used, Available_axes = n_fine_axes,
                 Retained_inertia_percent = cluster_inertia))

# 04.02 Calculate distances and the Ward tree once ----
# Euclidean distances use the selected principal coordinates. Ward.D2 seeks mergers
# with small increases in within-cluster variation. The branches describe similarities
# in this score space, not a chronological sequence or a territorial network.
cluster_distance <- stats::dist(cluster_scores)
cluster_tree <- stats::hclust(cluster_distance, method = "ward.D2")
print(cluster_tree)

# 04.03 Inspect candidate cluster numbers ----
# Silhouette measures cohesion relative to the nearest other group: values near one
# indicate separation, near zero indicate boundary cases, and negative values suggest
# a poor assignment. This local lapply evaluates one diagnostic, not a batch of analyses.
cluster_k_values <- seq.int(2, min(6, nrow(cluster_scores) - 1L))
cluster_silhouette <- dplyr::bind_rows(lapply(cluster_k_values, function(k) {
  groups <- stats::cutree(cluster_tree, k = k)
  sil <- cluster::silhouette(groups, cluster_distance)
  data.frame(k = k, Mean_silhouette = mean(sil[, 3]))
}))
print(cluster_silhouette)
write.csv(cluster_silhouette, file.path(out_dir, "04_03_cluster_silhouette.csv"), row.names = FALSE)

# 04.03b Inspect the silhouette curve ----
# Review the relative separation of candidate partitions before choosing k.
p_cluster_silhouette <- ggplot(cluster_silhouette, aes(k, Mean_silhouette)) +
  geom_line(colour = "grey40") + geom_point(size = 3) +
  scale_x_continuous(breaks = cluster_k_values) +
  labs(title = "Ward clustering: candidate partitions", x = "Number of clusters",
       y = "Mean silhouette") + theme_minimal(base_size = 12)
if (interactive()) print(p_cluster_silhouette)
ggsave(file.path(out_dir, "04_03_cluster_silhouette.png"), plot = p_cluster_silhouette,
       width = 7, height = 5, dpi = 300, bg = "white")

# 04.04 Select k and inspect each assemblage's silhouette ----
# Four groups were selected for this study from the candidate silhouette comparison.
# This is an editable exploratory choice, not a rule for every new dataset.
# A high mean can coexist with poorly assigned sites: inspect the individual values.
k_selected <- min(4, nrow(eco) - 1L)
if (length(k_selected) != 1L || !is.finite(k_selected) ||
    !(k_selected %in% cluster_k_values)) stop("Choose a k evaluated in the silhouette table.")
reference_groups <- stats::cutree(cluster_tree, k = k_selected)
selected_silhouette <- cluster::silhouette(reference_groups, cluster_distance)
selected_silhouette_table <- data.frame(Assemblage = names(reference_groups),
  Individual_silhouette = as.numeric(selected_silhouette[, 3]))
cluster_assignments <- eco %>% select(Assemblage, Site, Code, Label, TOT) %>%
  mutate(Cluster = factor(reference_groups[Assemblage])) %>%
  left_join(selected_silhouette_table, by = "Assemblage")
stopifnot(!anyNA(cluster_assignments$Cluster), !anyNA(cluster_assignments$Individual_silhouette))
print(cluster_assignments %>% arrange(Individual_silhouette), n = Inf)
print(dplyr::filter(cluster_silhouette, k == k_selected))
write.csv(cluster_assignments, file.path(out_dir, "04_04_cluster_assignments.csv"), row.names = FALSE)

# Use the same cluster colours in both the CA map and dendrogram rectangles.
cluster_colours <- setNames(
  c("#E76F51", "#6A994E", "#00A6A6", "#9B5DE5", "#D4A017", "#577590")[seq_len(k_selected)],
  levels(cluster_assignments$Cluster)
)

# 04.05 Describe the selected groups using the original nine activities ----
# Average within-assemblage proportions, giving each site equal weight. Report percentages
# and group sizes; pooling counts would instead give larger samples more influence.
# These profiles help describe groups without assigning labels such as agricultural or pastoral.
cluster_profile_means <- eco_prop %>% select(Assemblage, all_of(eco_vars)) %>%
  left_join(select(cluster_assignments, Assemblage, Cluster), by = "Assemblage") %>%
  group_by(Cluster) %>%
  summarise(N_assemblages = n(), across(all_of(eco_vars), ~ 100 * mean(.x)), .groups = "drop")
print(cluster_profile_means, n = Inf, width = Inf)
write.csv(cluster_profile_means, file.path(out_dir, "04_05_cluster_mean_profiles_percent.csv"),
          row.names = FALSE)

# 04.06 Inspect the dendrogram ----
# Rectangles show the selected cut. The CA map displays two axes even if clustering uses
# more; overlap on the plot can hide differences on later axes. Consider site cos2 and
# individual silhouettes together. Both figures are saved only as PNG files.
cluster_labels <- eco$Label[match(cluster_tree$labels, eco$Assemblage)]
cluster_left_to_right <- unique(reference_groups[cluster_tree$labels[cluster_tree$order]])
cluster_box_colours <- unname(cluster_colours[as.character(cluster_left_to_right)])
if (interactive()) {
  plot(cluster_tree, labels = cluster_labels, main = "Ward clustering of CA scores", xlab = "", sub = "", cex = 0.8)
  stats::rect.hclust(cluster_tree, k = k_selected, border = cluster_box_colours)
}
grDevices::png(file.path(out_dir, "04_06_cluster_dendrogram.png"), width = 3600, height = 2400, res = 300)
plot(cluster_tree, labels = cluster_labels, main = "Ward clustering of CA scores", xlab = "", sub = "", cex = 0.8)
stats::rect.hclust(cluster_tree, k = k_selected, border = cluster_box_colours)
grDevices::dev.off()

# 04.06b Display the selected groups on the first CA plane ----
# Colours show group membership, while point coordinates remain those of the CA.
# Group separation on later clustering axes may be hidden in this projection.
cluster_plot_data <- fine_site_coord %>%
  left_join(select(cluster_assignments, Assemblage, Cluster), by = "Assemblage")
p_cluster <- ggplot(cluster_plot_data, aes(Dim1, Dim2, colour = Cluster)) +
  geom_point(size = 2.5) +
  ggrepel::geom_text_repel(aes(label = Label), seed = seed, max.overlaps = Inf) +
  scale_colour_manual(values = cluster_colours) +
  coord_equal() + theme_minimal(base_size = 12) +
  labs(title = "Exploratory groups on the fine CA",
       subtitle = sprintf("k = %d; %d clustering axes; %.1f%% retained inertia",
                          k_selected, cluster_axes_used, cluster_inertia),
       x = sprintf("Dim1 (%.1f%%)", fine_eigenvalues$Inertia_percent[1]),
       y = sprintf("Dim2 (%.1f%%)", fine_eigenvalues$Inertia_percent[2]))
if (interactive()) print(p_cluster)
ggsave(file.path(out_dir, "04_06_cluster_CA.png"), plot = p_cluster,
       width = 10, height = 8, dpi = 300, bg = "white")

# 04.07 Refit the same k using all informative CA dimensions ----
# Keep the selected partition above unchanged. The full-axis model tests the effect of
# omitting later dimensions, not the effect of changing k. If every axis was already used,
# this check repeats the same geometry. Silhouettes refer to their respective metrics.
cluster_full_scores <- ca_fine$row$coord[cluster_ids, seq_len(n_fine_axes), drop = FALSE]
cluster_full_distance <- stats::dist(cluster_full_scores)
cluster_full_tree <- stats::hclust(cluster_full_distance, method = "ward.D2")
cluster_full_groups <- stats::cutree(cluster_full_tree, k = k_selected)
cluster_full_silhouette <- cluster::silhouette(cluster_full_groups, cluster_full_distance)
print(data.frame(k = k_selected, Reference_axes = cluster_axes_used, Full_axes = n_fine_axes,
                 Mean_silhouette_reference = mean(selected_silhouette[, 3]),
                 Mean_silhouette_full = mean(cluster_full_silhouette[, 3])))

# 04.08 Compare memberships without relying on arbitrary cluster numbers ----
# For each site pair, ask whether both models place them in the same group.
# A site's agreement is TRUE only if all its same-group/different-group relationships
# are unchanged. This works even if the algorithm renumbers identical groups.
# Compare this stability table with the silhouettes; neither establishes archaeological types.
reference_coassignment <- outer(reference_groups[cluster_ids], reference_groups[cluster_ids], "==")
full_coassignment <- outer(cluster_full_groups[cluster_ids], cluster_full_groups[cluster_ids], "==")
dimension_coassignment_match <- reference_coassignment == full_coassignment
dimension_site_comparison <- eco %>% select(Assemblage, Site, Code, Label, TOT)
dimension_site_comparison$Reference_cluster <- as.integer(reference_groups[cluster_ids])
dimension_site_comparison$Full_axes_cluster <- as.integer(cluster_full_groups[cluster_ids])
dimension_site_comparison$Identical_membership_relations <- rowSums(!dimension_coassignment_match) == 0
dimension_site_comparison$Changed_pair_relations <- rowSums(!dimension_coassignment_match)
dimension_site_comparison$Agreement_fraction <- (rowSums(dimension_coassignment_match) - 1) / (nrow(eco) - 1)
dimension_summary <- data.frame(k = k_selected, N_assemblages = nrow(eco),
  Reference_axes = cluster_axes_used, Full_axes = n_fine_axes,
  Mean_silhouette_reference = mean(selected_silhouette[, 3]),
  Mean_silhouette_full = mean(cluster_full_silhouette[, 3]),
  Pairwise_coassignment_agreement = mean(dimension_coassignment_match[lower.tri(dimension_coassignment_match)]),
  All_sites_identical = all(dimension_site_comparison$Identical_membership_relations))
print(dimension_site_comparison, n = Inf)
print(dimension_summary)
write.csv(dimension_site_comparison, file.path(out_dir, "04_08_dimension_site_agreement.csv"), row.names = FALSE)
write.csv(dimension_summary, file.path(out_dir, "04_08_dimension_summary.csv"), row.names = FALSE)


# 05. ONE COMPACT SAMPLE-SIZE SENSITIVITY CHECK ----
# This check is retained because a similar distance geometry can still produce
# different cluster boundaries after small assemblages are excluded.
# Only summary tables are exported; no additional ordination or scatterplot is produced.

# 05.01 Choose one alternative threshold and inspect the sample ----
# Try one threshold at a time; 50 is the initial alternative to min_tot = 30.
# Selection starts from eco_all, so lowering the value can also recover small samples.
# Newly eligible rows must pass the same total check as the main sample.

alternative_min_tot <- 50
if (length(alternative_min_tot) != 1L || !is.finite(alternative_min_tot) ||
    alternative_min_tot < 1 || alternative_min_tot != as.integer(alternative_min_tot)) {
  stop("alternative_min_tot must be a positive integer.")
}
alternative_prefix <- paste0("05_TOT_", alternative_min_tot, "_")
alternative_eco <- eco_all %>% filter(!is.na(TOT), TOT > 0, TOT >= alternative_min_tot)
print(select(alternative_eco, Assemblage, TOT, Tot_matches), n = Inf)
if (any(!alternative_eco$Tot_matches | is.na(alternative_eco$Tot_matches))) {
  stop("The alternative sample contains inconsistent activity totals; correct them first.")
}
if (nrow(alternative_eco) < 3) stop("The alternative sample has fewer than three assemblages.")

# 05.02 Refit the fine CA for this single alternative sample ----
# Rebuild the profiles and recalculate active columns and rank.
# All positive axes are saved so that complete distances remain available.
# The main ca_fine object and its selected classification are left unchanged.

x_alternative <- as.matrix(alternative_eco[, eco_vars]) / alternative_eco$TOT
rownames(x_alternative) <- alternative_eco$Assemblage
x_alternative <- x_alternative[, colSums(x_alternative) > 0, drop = FALSE]
if (ncol(x_alternative) < 3) stop("Fewer than three activities remain in the alternative sample.")
alternative_p <- x_alternative / sum(x_alternative)
alternative_expected <- outer(rowSums(alternative_p), colSums(alternative_p))
alternative_singular <- svd((alternative_p - alternative_expected) / sqrt(alternative_expected),
                             nu = 0, nv = 0)$d
alternative_rank <- sum(alternative_singular > max(1e-10, max(alternative_singular) * 1e-8))
if (alternative_rank < 2) stop("The alternative profiles do not define two informative axes.")
ca_alternative <- CA(as.data.frame(x_alternative), ncp = alternative_rank, graph = FALSE)
distance_alternative <- as.matrix(dist(ca_alternative$row$coord))

# 05.03 Compare complete distances and selected groups on common sites ----
# Match the same assemblages before comparing either geometry or classification.
# Distance Spearman describes relative similarities. Co-membership agreement asks
# whether the same site pairs are grouped together, regardless of group numbers.
# These are different diagnostics: stable distances do not guarantee stable classes.

common_threshold_ids <- intersect(rownames(distance_fine), rownames(distance_alternative))
if (length(common_threshold_ids) < 3) stop("Fewer than three assemblages are shared by both samples.")
base_common <- distance_fine[common_threshold_ids, common_threshold_ids, drop = FALSE]
alternative_common <- distance_alternative[common_threshold_ids, common_threshold_ids, drop = FALSE]
threshold_rho <- cor(base_common[lower.tri(base_common)],
                      alternative_common[lower.tri(alternative_common)], method = "spearman")

# 05.03b Check group boundaries under the alternative threshold ----
# The selected k remains fixed. Refit Ward using the same requested number of axes
# so that this comparison tests sample selection rather than a different grouping rule.
# Use the same requested number of score axes and the same k in both trees.
alternative_cluster_axes <- min(cluster_n_axes, alternative_rank)
if (k_selected >= nrow(alternative_eco)) stop("Too few alternative assemblages for the selected k.")
alternative_tree <- hclust(dist(ca_alternative$row$coord[, seq_len(alternative_cluster_axes), drop = FALSE]),
                           method = "ward.D2")
alternative_groups <- cutree(alternative_tree, k = k_selected)
base_pairs <- outer(reference_groups[common_threshold_ids], reference_groups[common_threshold_ids], "==")
alternative_pairs <- outer(alternative_groups[common_threshold_ids], alternative_groups[common_threshold_ids], "==")
threshold_group_agreement <- mean((base_pairs == alternative_pairs)[lower.tri(base_pairs)])
threshold_summary <- data.frame(Base_TOT = min_tot, Alternative_TOT = alternative_min_tot,
  N_base = nrow(eco), N_alternative = nrow(alternative_eco), N_common = length(common_threshold_ids),
  Base_axes = cluster_axes_used, Alternative_axes = alternative_cluster_axes, k = k_selected,
  Complete_distance_Spearman = threshold_rho, Pairwise_group_agreement = threshold_group_agreement)
print(threshold_summary)
write.csv(threshold_summary, file.path(out_dir, paste0(alternative_prefix, "summary.csv")), row.names = FALSE)

# 05.03c Inspect which assemblages are present in each sample ----
# Missing values in the group columns mean that an assemblage was excluded from
# that sample, not that it was assigned to an additional group.
# Group numbers belong to their own trees. Compare co-memberships, not number equality.
threshold_membership <- eco_all %>% select(Assemblage, Site, Code, TOT) %>%
  mutate(Included_base = Assemblage %in% names(reference_groups),
         Included_alternative = Assemblage %in% names(alternative_groups),
         Base_group = unname(reference_groups[Assemblage]),
         Alternative_group = unname(alternative_groups[Assemblage]))
print(threshold_membership, n = Inf)
write.csv(threshold_membership, file.path(out_dir, paste0(alternative_prefix, "membership.csv")), row.names = FALSE)

# 05.04 Save the selected analysis and its settings ----
# Keep the raw counts, profiles, CA and Ward diagnostics together for reproducibility.
# sessionInfo records software versions; the notes identify this reduced analysis.
# Old outputs from earlier versions are not deleted from OUT. Use the current
# filenames and checkpoint to distinguish the results generated by this version.

saveRDS(list(eco_all = eco_all, eco = eco, eco_prop = eco_prop,
             x_fine = x_fine, ca_fine = ca_fine,
             clustering = list(axes = cluster_axes_used, k = k_selected, tree = cluster_tree,
                               assignments = cluster_assignments, profiles = cluster_profile_means,
                               dimension_summary = dimension_summary),
             threshold_check = threshold_summary,
             parameters = list(file_path = file_path, sheet = sheet_name, min_tot = min_tot,
                                na_as_zero = na_as_zero, seed = seed, focus_site = focus_site)),
        file.path(out_dir, "PALAECO_selected_analysis.rds"))
capture.output(sessionInfo(), file = file.path(out_dir, "PALAECO_sessionInfo.txt"))
writeLines(c(
  "Main result: correspondence analysis of nine separate functional activities.",
  "Follow-ups: activity heatmap and complete profile distances.",
  paste0("Ward clustering: k = ", k_selected, "; ", cluster_axes_used, " CA axes; inspect silhouettes and dimension stability."),
  "One alternative sample-size threshold is summarized in tables.",
  "HP and SK are kept as separate functional categories; no macroeconomic sectors are constructed.",
  "Figures are PNG only. Previous outputs already present in OUT are not removed.",
  paste0("Completed: ", Sys.time())
), file.path(out_dir, "PALAECO_analysis_notes.txt"))


# METHOD REFERENCES
# Mazzucco & Gibaja (2018): https://doi.org/10.1016/j.quaint.2016.05.012
# Gibaja et al. (2026): https://doi.org/10.25267/rev_atl-mediterr_prehist_arqueol_soc.2026.v28.15
# FactoMineR CA: https://search.r-project.org/CRAN/refmans/FactoMineR/html/CA.html
# CA map scaling: https://search.r-project.org/CRAN/refmans/factoextra/html/fviz_ca.html
# Ward clustering: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/hclust.html
# Silhouette: https://stat.ethz.ch/R-manual/R-devel/library/cluster/html/silhouette.html
