# Supplementary Material for "Safety analysis of Off-Label Intravitreal Bevacizumab
# in the FDA Adverse Event Reporting System (FAERS) Database"

# Homero Contreras-Salinas, Janet Cristina Vázquez-Beltrán,
# Gisela García Sánchez, Sebastian Quirarte-Justo,
# Sarahí del Carmen Gómez Macías, Lourdes Yolotzin Rodríguez-Herrera

# Laboratorios Sophia S.A. de C.V., Zapopan, Mexico.

# R code written by Homero Contreras-Salinas and Sebastian Quirarte-Justo
# Last Updated: October 2025

# ---- Data Source & Packages ----

# FDA Adverse Event Reporting System (FAERS) quarterly data extract files were
# downloaded from: https://fis.fda.gov/extensions/FPD-QDE-FAERS/FPD-QDE-FAERS.html.

# 10+ years of FAERS data (from Q12015 to Q22025) distributed across 321 files:
#    42 DEMO files
#    42 DRUG files
#    42 INDI files
#    42 OUTC files
#    42 REAC files
#    42 RPSR files
#    42 THER files
#    27 DELETE files

# Loading Packages and Data

if (!require('data.table')) install.packages('data.table')
if (!require('ggplot2')) install.packages('ggplot2')
if (!require('openxlsx')) install.packages('openxlsx')
if (!require('dplyr')) install.packages('dplyr')
library(data.table) # Fast aggregation of large data
library(ggplot2) # Data visualization
library(openxlsx) # Open and create excel (.xlsx) files
library(dplyr) # Data wrangling tools

# ---- Loading and Merging Data ---- 

# Read text (ASCII) file names from current directory (Q12015 - Q22025)
DEMO_files <- list.files(pattern = "^DEMO.*.txt")
DRUG_files <- list.files(pattern = "^DRUG.*.txt")
INDI_files <- list.files(pattern = "^INDI.*.txt")
OUTC_files <- list.files(pattern = "^OUTC.*.txt")
REAC_files <- list.files(pattern = "^REAC.*.txt")
RPSR_files <- list.files(pattern = "^RPSR.*.txt")
THER_files <- list.files(pattern = "^THER.*.txt")
# Note: 'DELETE' files had different naming conventions for 2019 and 2020
# Note: No 'DELETE' files before Q12019
DELETE_files <- c(list.files(pattern = "^DELETE.*.txt"),
                  list.files(pattern = "^ADR(19|20)Q(1|2|3|4)DeletedCases"),
                  list.files(pattern = "^(20|21)Q(1|2|3|4)DeletedCases"),
                  list.files(pattern = "^AllDeletedCases"))

# Load data from files as lists of data.table objects
DEMO_list <- lapply(DEMO_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
DRUG_list <- lapply(DRUG_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
INDI_list <- lapply(INDI_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
OUTC_list <- lapply(OUTC_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
REAC_list <- lapply(REAC_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
RPSR_list <- lapply(RPSR_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
THER_list <- lapply(THER_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"))})
DELETE_list <- lapply(DELETE_files, function(file) {fread(file, sep = "$", na.strings = c("", ".", "-"), col.names = "caseid")})

# Merge datasets
DEMO <- rbindlist(DEMO_list)
DRUG <- rbindlist(DRUG_list)
INDI <- rbindlist(INDI_list)
OUTC <- rbindlist(OUTC_list)
REAC <- rbindlist(REAC_list)
RPSR <- rbindlist(RPSR_list)
THER <- rbindlist(THER_list)
DELETE <- rbindlist(DELETE_list)

# Keep only merged datasets
rm(list = setdiff(ls(), c('DEMO', 'DRUG', 'INDI', 'OUTC', 'REAC', 'RPSR', 'THER', 'DELETE')))

# Determine size of data.tables loaded into memory
format(object.size(DEMO), units = "MB")
format(object.size(DRUG), units = "MB")
format(object.size(INDI), units = "MB")
format(object.size(OUTC), units = "MB")
format(object.size(REAC), units = "MB")
format(object.size(RPSR), units = "MB")
format(object.size(THER), units = "MB")
format(object.size(DELETE), units = "MB")

# Data.table size before de-duplication
# | DEMO   | 16,938,583 obs. of 25 variables | 4110.2 MB  | 
# | DRUG   | 70,932,957 obs. of 20 variables | 10495.4 MB |
# | INDI   | 47,195,557 obs. of 4 variables  | 1081.5 MB  | 
# | OUTC   | 12,478,531 obs. of 3 variables  | 238 MB     |
# | REAC   | 54,723,423 obs. of 4 variables  | 1463.3 MB  |
# | RPSR   | 610,526 obs. of 3 variables     | 9.3 MB     |
# | THER   | 25,120,934 obs. of 7 variables  | 958.7 MB   |
# | DELETE | 217,236 obs. of 1 variable      | 0.8 MB     | 

# ---- De-duplication ----

# The de-duplication process implemented is based on that mentioned by Banda, 
# J. et al. (2016), which filters the DEMO dataset by 'caseid' (unique case 
# identifier for each adverse event report), 'fda_dt' (date the report was received
# by FDA), and 'primaryid' (unique record identifier for each individual report 
# submission).

# Convert fda_dt to date format
DEMO[, fda_dt := as.IDate(as.character(fda_dt), format = "%Y%m%d")]

# Sort the DEMO dataset by *caseid*, *fda_dt*, then *primaryid*.
setorder(DEMO, caseid, -fda_dt, -primaryid)

# For reports with the same *caseid¨*: keep case with the most recent *fda_dt* 
# and if both *caseid¨* and *fda_dt* are identical: select the case with the 
# higher *primaryid*.
DEMO_clean <- DEMO[, .SD[1], by = caseid]

# Remove cases based on the 'DELETE' dataset.
DEMO_clean <- DEMO_clean[!caseid %in% DELETE$caseid]

# Filter other datasets using valid primaryids from DEMO dataset
valid_ids <- DEMO_clean$primaryid
DRUG_clean <- DRUG[primaryid %in% valid_ids]
INDI_clean <- INDI[primaryid %in% valid_ids]
OUTC_clean <- OUTC[primaryid %in% valid_ids]
REAC_clean <- REAC[primaryid %in% valid_ids]
RPSR_clean <- RPSR[primaryid %in% valid_ids]
THER_clean <- THER[primaryid %in% valid_ids]

# Create de-duplication summary table
datasets <- c("DEMO", "DRUG", "INDI", "OUTC", "REAC", "RPSR", "THER")
original <- c(nrow(DEMO), nrow(DRUG), nrow(INDI), nrow(OUTC), nrow(REAC), nrow(RPSR), nrow(THER))
clean <- c(nrow(DEMO_clean), nrow(DRUG_clean), nrow(INDI_clean), nrow(OUTC_clean), nrow(REAC_clean), nrow(RPSR_clean), nrow(THER_clean))

dedup_summary <- data.frame(
  Dataset = datasets,
  `Original_Rows` = format(original, big.mark = ","),
  `Clean_Rows` = format(clean, big.mark = ","),
  `Removed` = format(original - clean, big.mark = ","),
  `Removed_Pct` = paste0(round((original - clean) / original * 100, 1), "%"),
  `Retained_Pct` = paste0(round(clean / original * 100, 1), "%"),
  stringsAsFactors = FALSE
)

# Add total row
total_row <- data.frame(
  Dataset = "TOTAL",
  `Original_Rows` = format(sum(original), big.mark = ","),
  `Clean_Rows` = format(sum(clean), big.mark = ","),
  `Removed` = format(sum(original) - sum(clean), big.mark = ","),
  `Removed_Pct` = paste0(round((sum(original) - sum(clean)) / sum(original) * 100, 1), "%"),
  `Retained_Pct` = paste0(round(sum(clean) / sum(original) * 100, 1), "%"),
  stringsAsFactors = FALSE
)

# Combine and print
dedup_summary <- rbind(dedup_summary, total_row)
print(dedup_summary)

datasets_only <- dedup_summary[dedup_summary$Dataset != "TOTAL", ]
removed_pct <- as.numeric(gsub("%", "", datasets_only$Removed_Pct))
retained_pct <- 100 - removed_pct

plot_data <- data.frame(
  Dataset = rep(datasets_only$Dataset, 2),
  Percentage = c(retained_pct, removed_pct),
  Type = rep(c("Retained", "Removed"), each = nrow(datasets_only))
)

# Create plot
ggplot(plot_data, aes(x = Dataset, y = Percentage, fill = Type)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("Retained" = "#7fcdbb", "Removed" = "gray95")) +
  labs(title = "FAERS De-duplication by Dataset",
       subtitle = "207.4M total records  |  78.0% overall non-duplicates",
       x = "Dataset", y = "Percentage (%)", fill = "") +
  theme_minimal() +
  theme(legend.position = "right",
        axis.title.x = element_text(margin = margin(t = 15)),
        axis.title.y = element_text(margin = margin(r = 10))) +
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), 
            position = position_stack(vjust = 0.5), 
            color = "black", size = 4)

# Keep only clean_datasets and summary table 
rm(list = setdiff(ls(), c('DEMO_clean', 
                          'DRUG_clean', 
                          'INDI_clean', 
                          'OUTC_clean', 
                          'REAC_clean', 
                          'RPSR_clean', 
                          'THER_clean', 
                          'dedup_summary')))

# Filter out reports from literary references
DEMO_clean <- DEMO_clean[is.na(lit_ref) | lit_ref %in% c("", " ", ".", "-", "NA", "N/A", "null", "NULL")] # 13,532,588
non_lit_ids <- DEMO_clean$primaryid
DRUG_clean <- DRUG_clean[primaryid %in% non_lit_ids] # 50,489,712
INDI_clean <- INDI_clean[primaryid %in% non_lit_ids] # 34,211,025
OUTC_clean <- OUTC_clean[primaryid %in% non_lit_ids] # 9,015,776
REAC_clean <- REAC_clean[primaryid %in% non_lit_ids] # 39,352,863
RPSR_clean <- RPSR_clean[primaryid %in% non_lit_ids] # 609,065
THER_clean <- THER_clean[primaryid %in% non_lit_ids] # 18,407,476

# Total rows after filtering out literary reference reports: 165,618,505 (72.6% of original data)

# ---- Pharmacovigilance Analysis: Bevacizumab vs Ranibizumab ----

# Filter by treatment of interest (Better to use 'prod_ai' than 'drug_name')

# Convert to lowercase so that filter is not case-sensitive
DRUG_clean[, prod_ai := tolower(prod_ai)]

# Filter for treatment of interest as the Primary Suspect (PS)
DRUG_beva <- DRUG_clean[prod_ai == "bevacizumab" & role_cod == "PS"]
DRUG_rani <- DRUG_clean[prod_ai == "ranibizumab" & role_cod == "PS"]

# Extract primary ids
beva_ids <- DRUG_beva$primaryid
rani_ids <- DRUG_rani$primaryid

# Filter INDI dataset by primary ids of treatments of interest
INDI_beva <- INDI_clean[primaryid %in% beva_ids]
INDI_rani <- INDI_clean[primaryid %in% rani_ids]

# Filter ophthalmic conditions
ophthalmic_conditions <- c("Age-related macular degeneration", 
                           "Diabetic retinal oedema", 
                           "Choroidal neovascularisation",
                           "Neovascular age-related macular degeneration", 
                           "Retinal neovascularisation")

OPTH_beva <- INDI_beva[indi_pt %in% ophthalmic_conditions]
OPTH_beva_id <- OPTH_beva$primaryid

# Filter all datasets for ophthalmic bevacizumab cases
REAC_OPTH_beva<- REAC_clean[primaryid %in% OPTH_beva_id]
DEMO_OPTH_beva <- DEMO_clean[primaryid %in% OPTH_beva_id]
DRUG_OPTH_beva <- DRUG_clean[primaryid %in% OPTH_beva_id]
INDI_OPTH_beva <- INDI_clean[primaryid %in% OPTH_beva_id]
OUTC_OPTH_beva <- OUTC_clean[primaryid %in% OPTH_beva_id]
RPSR_OPTH_beva <- RPSR_clean[primaryid %in% OPTH_beva_id]
THER_OPTH_beva <- THER_clean[primaryid %in% OPTH_beva_id]

# Filter all datasets for ranibizumab
REAC_rani <- REAC_clean[primaryid %in% rani_ids]
DEMO_rani <- DEMO_clean[primaryid %in% rani_ids]
DRUG_rani <- DRUG_clean[primaryid %in% rani_ids]
INDI_rani <- INDI_clean[primaryid %in% rani_ids]
OUTC_rani <- OUTC_clean[primaryid %in% rani_ids]
RPSR_rani <- RPSR_clean[primaryid %in% rani_ids]
THER_rani <- THER_clean[primaryid %in% rani_ids]

# Count reactions
REAC_total <- REAC_OPTH_beva[, .(Frequency_reac = .N), by = pt][order(-Frequency_reac)]
OUTC_total <- OUTC_OPTH_beva[, .(frequency = .N), by = outc_cod][order(-frequency)]
sex_total <- DEMO_OPTH_beva[, .(frequency = .N), by = sex][order(-frequency)]
reporter_total <- DEMO_OPTH_beva[, .(frequency = .N), by = occp_cod][order(-frequency)]
country_total <- DEMO_OPTH_beva[, .(frequency = .N), by = reporter_country][order(-frequency)]
concomitant_total <- DRUG_OPTH_beva[, .(frequency = .N), by = prod_ai][order(-frequency)]
REAC_total_rani <- REAC_rani[, .(Frequency_reac = .N), by = pt][order(-Frequency_reac)]

# Filter for secondary suspect drugs
meds_ss_beva <- DRUG_OPTH_beva[tolower(role_cod) == "ss"]
meds_ss_total <- meds_ss_beva[, .(FrequencySS = .N), by = prod_ai][order(-FrequencySS)]

# Create list of events to search
search_terms <- unique(REAC_total$pt)

# Same adverse events but from other treatments
frequency_others <- REAC_clean[pt %in% search_terms, .(Freq = .N), by = pt][order(-Freq)]

# Join tables
contingency_table <- merge(frequency_others, REAC_total, by = "pt", all = TRUE)

# Join ranibizumab and bevacizumab data
contingency_table1 <- merge(REAC_total_rani, REAC_total, by = "pt", all = TRUE, 
                            suffixes = c(".x", ".y"))

# beva vs other
contingency_table <- contingency_table[Frequency_reac > 3]

# beva vs rani
contingency_table1 <- contingency_table1[Frequency_reac.x > 3 & Frequency_reac.y > 3]

# Calculate totals for beva vs others analysis
contingency_table[, absolute := nrow(REAC_clean)]
contingency_table[, marginal_beva := sum(REAC_total$Frequency_reac)]
contingency_table[, marginal_others := absolute - marginal_beva]
contingency_table[, C := marginal_beva - Frequency_reac]
contingency_table[, D := marginal_others - Freq]

# Select columns for beva vs others analysis
analysis_data_beva_others <- contingency_table[, .(pt, Frequency_reac, Freq, C, D)]
analysis_data_beva_others <- analysis_data_beva_others[Frequency_reac > 3]

# For beva vs rani analysis
contingency_table1[, marginal_beva_beva := sum(REAC_total$Frequency_reac)]
contingency_table1[, marginal_beva_rani := sum(REAC_total_rani$Frequency_reac)]
contingency_table1[, C := marginal_beva_beva - Frequency_reac.y]
contingency_table1[, D := marginal_beva_rani - Frequency_reac.x]

# Select columns for beva vs rani analysis
analysis_data_beva_rani <- contingency_table1[, .(pt, Frequency_reac.y, Frequency_reac.x, C, D)]

# Function to perform analysis
perform_analysis <- function(analysis_data) {
  
  # Create results dataframe
  results <- data.frame(variable = character(),
                        chi_squared = numeric(),
                        df = numeric(),
                        p_value = numeric(),
                        OR = numeric(),
                        OR_Lower = numeric(),
                        OR_Upper = numeric(),
                        RR = numeric(),
                        RR_Lower = numeric(),
                        RR_Upper = numeric(),
                        IC_BCPNN = numeric(),
                        IC_SD = numeric(),
                        IC_Lower = numeric(),
                        IC_Upper = numeric(),
                        BCPNN_Signal = logical(),
                        EBGM = numeric(),
                        EBGM_Lower = numeric(),
                        EBGM_Upper = numeric(),
                        stringsAsFactors = FALSE)
  
  # Iterate by row
  for (i in 1:nrow(analysis_data)) {
    var_name <- analysis_data[i, 1]
    a <- as.numeric(analysis_data[i, 2])  # Exposed cases
    b <- as.numeric(analysis_data[i, 3])  # Exposed controls
    c <- as.numeric(analysis_data[i, 4])  # Non-exposed cases
    d <- as.numeric(analysis_data[i, 5])  # Non-exposed controls
    N <- a + b + c + d
    
    # 2x2 table
    table_2x2 <- matrix(c(a, c, b, d), nrow = 2, byrow = TRUE)
    rownames(table_2x2) <- c("Cases", "Controls")
    colnames(table_2x2) <- c("Exposed", "Not_Exposed")
    
    # Chi-square test
    test <- chisq.test(table_2x2, correct = FALSE)
    
    # OR and CI
    if (a > 0 & b > 0 & c > 0 & d > 0) {
      OR <- (a * d) / (b * c)
      log_or <- log(OR)
      se_log_or <- sqrt(1/a + 1/b + 1/c + 1/d)
      OR_L <- exp(log_or - 1.96 * se_log_or)
      OR_U <- exp(log_or + 1.96 * se_log_or)
    } else {
      OR <- NA; OR_L <- NA; OR_U <- NA
    }
    
    # Relative risk and CI
    if ((a + b) > 0 & (c + d) > 0 & a > 0 & c > 0) {
      R1 <- a / (a + b)
      R0 <- c / (c + d)
      RR <- R1 / R0
      log_rr <- log(RR)
      se_log_rr <- sqrt((1/a) - (1/(a + b)) + (1/c) - (1/(c + d)))
      RR_L <- exp(log_rr - 1.96 * se_log_rr)
      RR_U <- exp(log_rr + 1.96 * se_log_rr)
    } else {
      RR <- NA; RR_L <- NA; RR_U <- NA
    }
    
    # BCPNN IC and SD
    if (a > 0 & N > 0) {
      p_ab <- a / N
      p_a <- (a + c) / N
      p_b <- (a + b) / N
      IC <- log2(p_ab / (p_a * p_b))
      IC_sd <- sqrt(1/a + 1/(a + b) + 1/(a + c) + 1/N)
      IC_L <- IC - 1.96 * IC_sd
      IC_U <- IC + 1.96 * IC_sd
      Signal <- IC_L > 0  # Signal only if lower limit is greater than 0
    } else {
      IC <- NA; IC_sd <- NA; IC_L <- NA; IC_U <- NA; Signal <- NA
    }
    
    # EBGM calculation
    if (a > 0 & b > 0 & c > 0 & N > 0) {
      FO <- a / (a + b)  # Observed frequency
      FE <- (a + c) / N  # Expected frequency
      EBGM <- FO / FE    # EBGM
      
      # Bayesian adjustment
      lambda <- 1  # Regularization parameter
      EBGM_adjusted <- EBGM / (1 + lambda)
      
      # EBGM confidence interval (log scale)
      EBGM_log <- log(EBGM_adjusted)
      EBGM_sd <- sqrt(1/a + 1/b + 1/c + 1/d)
      EBGM_Lower <- exp(EBGM_log - 1.96 * EBGM_sd)
      EBGM_Upper <- exp(EBGM_log + 1.96 * EBGM_sd)
    } else {
      EBGM <- NA; EBGM_Lower <- NA; EBGM_Upper <- NA
    }
    
    # Save results
    results[i, ] <- list(Variable = var_name,
                         Chi_Squared = test$statistic,
                         df = test$parameter,
                         p_value = test$p.value,
                         OR = OR,
                         OR_Lower = OR_L,
                         OR_Upper = OR_U,
                         RR = RR,
                         RR_Lower = RR_L,
                         RR_Upper = RR_U,
                         IC_BCPNN = IC,
                         IC_SD = IC_sd,
                         IC_Lower = IC_L,
                         IC_Upper = IC_U,
                         BCPNN_Signal = Signal,
                         EBGM = EBGM_adjusted,
                         EBGM_Lower = EBGM_Lower,
                         EBGM_Upper = EBGM_Upper)
  }
  
  # p-value correction for repeated statistical tests
  results$p_value_corr <- p.adjust(results$p_value, method = "fdr")
 
  return(results)
}

# Bevacizumab vs Others
results_beva_others <- perform_analysis(analysis_data_beva_others)

# Bevacizumab vs Ranibizumab  
results_beva_rani <- perform_analysis(analysis_data_beva_rani)

# View results
View(results_beva_others)
View(results_beva_rani)

# Write excel files of results
write.xlsx(results_beva_others, file = "Results_BEVA_OTHERS.xlsx")
write.xlsx(results_beva_rani, file = "Results_BEVA_RANI.xlsx")
