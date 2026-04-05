# CLEANED Model Run Script

# -- Configuration --
json_input_path <- "dev_study_objects_Study_1.json"
output_dir <- "output"
output_json_path <- file.path(output_dir, "cleaned_output.json")

# Set to a CSV path with columns (user_name, canonical_name) to map custom
# livestock names to canonical ones. NULL = no mapping.
livestock_mapping_path <- NULL

# -- Load packages (plyr before tidyverse to avoid rename() conflict) --
library(jsonlite)
library(data.table)
library(plyr)
library(tidyverse)
library(openxlsx)

# -- Source package functions --
pkg_r_dir <- "Package/R"
r_files <- list.files(pkg_r_dir, pattern = "\\.R$", full.names = TRUE)
r_files <- r_files[!grepl("data\\.R$|\\.Rhistory$", r_files)]
for (f in r_files) source(f)

# Patch: n_balance uses all_of(out5) but out5 is numeric, not a column name
n_balance_src <- readLines(file.path(pkg_r_dir, "nitrogen_balance.R"))
n_balance_src <- gsub("all_of\\(out5\\)", "out5", n_balance_src)
eval(parse(text = n_balance_src))

# -- Load package data --
load("Package/data/ghg_para.rda")
load("Package/data/stock_change_para.rda")
energy_parameters <- fromJSON("Package/data/energy_parameters.json")

# -- GHG compatibility layer --
# Reshapes .rda parameter tables to match the names/columns ghg_emission.R expects

ghg_ipcc_data <- ghg_para

ghg_ipcc_data[["Table 10.12"]] <- data.frame(
  category = c("Dairy_high", "Dairy_mid", "Dairy_low",
               "Non_dairy_low_de", "Non_dairy_mid_de", "Non_dairy_high_de", "Non_dairy_very_high_de"),
  Ym = c(6.5, 6.5, 6.5, 6.5, 6.5, 6.5, 6.5)
)

ghg_ipcc_data[["Table 10.13"]] <- data.frame(
  category = c("Sheep", "Goats"),
  Ym = c(6.5, 5.0)
)

# Table_m: map old livestock names to canonical format
lp <- ghg_para[["livestock_parameters"]]
name_map <- c(
  "Cows (local)" = "Cattle - Cows (local)",
  "Cows (improved)" = "Cattle - Cows (improved)",
  "Cows (high productive)" = "Cattle - Cows (high productive)",
  "Adult cattle - male" = "Cattle - Adult male",
  "Steers/heifers" = "Cattle - Steers/heifers",
  "Steers/heifers (improved)" = "Cattle - Steers/heifers (improved)",
  "Calves" = "Cattle - Calves",
  "Calves (improved)" = "Cattle - Calves (improved)",
  "Buffalo (dairy)" = "Buffalo - Cows",
  "Buffalo steers/heifers" = "Buffalo - Steers/heifers",
  "Buffalo calves" = "Buffalo - Calves",
  "Sheep/Goats - Ewes/Does" = "Sheep - Ewes",
  "Sheep/Goats - Breeding Rams/Bucks" = "Sheep - Breeding Rams",
  "Sheep/Goats - Fattening Rams/Bucks" = "Sheep - Fattening Rams",
  "Sheep/Goats - Lambs/Kids" = "Sheep - Lambs",
  "Pigs - lactating/pregnant sows" = "Pigs - lactating/pregnant sows",
  "Pigs - dry sows/boars" = "Pigs - dry sows/boars",
  "Pigs - growers" = "Pigs - growers"
)
table_m <- data.frame(
  livestock_category_name = name_map[lp$livestock_category_name],
  Urinary_energy_frac = lp$Urinary_energy_frac,
  ash_content = lp$ash_content, stringsAsFactors = FALSE
)
goat_rows <- data.frame(
  livestock_category_name = c("Goats - Does", "Goats - Breeding Bucks", "Goats - Fattening Bucks", "Goats - Kids"),
  Urinary_energy_frac = rep(0.04, 4), ash_content = rep(0.08, 4), stringsAsFactors = FALSE
)
buffalo_male <- data.frame(
  livestock_category_name = "Buffalo - Adult male",
  Urinary_energy_frac = 0.04, ash_content = 0.08, stringsAsFactors = FALSE
)
ghg_ipcc_data[["Table_m"]] <- rbind(table_m, goat_rows, buffalo_male)

# Table 10.16: add "Dairy cattle" alias since code generates that from livetype_desc
table_10A_9 <- ghg_para[["table_10A_9"]]
base_t1016 <- data.frame(
  Region = rep(table_10A_9$Continent, each = 2),
  Category_of_animal = rep(table_10A_9$anaimal_category, each = 2),
  Productivity_systems = rep(c("High  productivity systems", "Low  productivity systems"), nrow(table_10A_9)),
  Bo = rep(table_10A_9$Bo, each = 2), stringsAsFactors = FALSE
)
dairy_rows <- base_t1016[base_t1016$Category_of_animal == "Dairy cows",]
dairy_rows$Category_of_animal <- "Dairy cattle"
ghg_ipcc_data[["Table 10.16"]] <- rbind(base_t1016, dairy_rows)

# Generate case variants for MMS names (JSON may differ in casing from params)
mms_case_variants <- function(systems) {
  unique(c(systems, tools::toTitleCase(systems),
           paste0(toupper(substr(systems, 1, 1)), substr(systems, 2, nchar(systems)))))
}

# Table 10.17: code uses [,c(1,5)] so pad to 5+ columns, replicate across climate zones
t1017 <- ghg_para[["table_10.17"]]
climate_zones <- c("Boreal and Temperate", "Warm Temperate Dry", "Warm Temperate Moist",
                   "Cool Temperate Dry", "Cool Temperate Moist",
                   "Tropical Dry", "Tropical Moist", "Tropical Wet", "Tropical Montane")
all_mms_names <- mms_case_variants(t1017$system)
mms_mcf <- setNames(t1017$mcf_by_average_annual_temperature, t1017$system)
all_mms_mcf <- sapply(all_mms_names, function(nm) {
  orig <- t1017$system[tolower(t1017$system) == tolower(nm)]
  if (length(orig) > 0) mms_mcf[orig[1]] else NA
})
ghg_ipcc_data[["Table 10.17"]] <- do.call(rbind, lapply(climate_zones, function(cz) {
  data.frame(Manure_management_systems = all_mms_names,
             mcf_col2 = all_mms_mcf, mcf_col3 = all_mms_mcf,
             mcf_col4 = all_mms_mcf, MCFs = all_mms_mcf,
             climate = cz, stringsAsFactors = FALSE, row.names = NULL)
}))

# Table 10.21: code uses [,c(1,4)] so pad to 4 columns
t1021_sys <- ghg_para[["table_10.21"]]$system
t1021_ef <- ghg_para[["table_10.21"]]$direct_nitrous_oxide_factor
all_sys_21 <- mms_case_variants(t1021_sys)
all_ef_21 <- sapply(all_sys_21, function(nm) {
  idx <- which(tolower(t1021_sys) == tolower(nm))
  if (length(idx) > 0) t1021_ef[idx[1]] else NA
})
ghg_ipcc_data[["Table 10.21"]] <- data.frame(
  system = all_sys_21, col2 = NA, col3 = NA,
  direct_nitrous_oxide_factor = all_ef_21,
  stringsAsFactors = FALSE, row.names = NULL
)

# Table 10.22: code uses [,1:6] so pad to 6 columns
t1022 <- ghg_para[["table_10.22"]]
base_1022 <- data.frame(
  livestock_category = ifelse(t1022$anaimal_category == "Dairy cows", "Dairy Cow",
                       ifelse(t1022$anaimal_category == "Other cattle", "Other Cattle",
                       ifelse(t1022$anaimal_category == "Swine", "Swine", "Other animals"))),
  system = t1022$system, FracGas_MS = t1022$fraction_n_loss_mms,
  Frac_leach_MS = 0, FracGas_MS_range = t1022$range, col6 = NA,
  stringsAsFactors = FALSE
)
all_sys_22 <- mms_case_variants(base_1022$system)
new_sys <- all_sys_22[!all_sys_22 %in% base_1022$system]
for (ns in new_sys) {
  orig <- base_1022$system[tolower(base_1022$system) == tolower(ns)]
  if (length(orig) > 0) {
    extra <- base_1022[base_1022$system == orig[1],]
    extra$system <- ns
    base_1022 <- rbind(base_1022, extra)
  }
}
ghg_ipcc_data[["Table 10.22"]] <- base_1022

# Fill missing MMS/category combinations
all_systems <- unique(c(t1017$system, t1022$system))
all_categories <- c("Dairy Cow", "Other Cattle", "Swine", "Other animals")
existing <- paste(ghg_ipcc_data[["Table 10.22"]]$livestock_category,
                  ghg_ipcc_data[["Table 10.22"]]$system)
missing_rows <- list()
for (cat in all_categories) {
  for (sys in all_systems) {
    if (!(paste(cat, sys) %in% existing)) {
      missing_rows[[length(missing_rows) + 1]] <- data.frame(
        livestock_category = cat, system = sys,
        FracGas_MS = 0.20, Frac_leach_MS = 0,
        FracGas_MS_range = NA, col6 = NA, stringsAsFactors = FALSE)
    }
  }
}
if (length(missing_rows) > 0) {
  ghg_ipcc_data[["Table 10.22"]] <- rbind(ghg_ipcc_data[["Table 10.22"]],
                                           do.call(rbind, missing_rows))
}

ghg_ipcc_data[["table_2.5"]] <- ghg_para[["table_2.5"]]
ghg_ipcc_data[["table_11.1_&_table_11.3"]] <- ghg_para[["table_11.1_&_table_11.3"]]
ghg_ipcc_data[["table_5.11"]] <- ghg_para[["table_5.11"]]
ghg_ipcc_data[["table_5.12"]] <- ghg_para[["table_5.12"]]
ghg_ipcc_data[["table_5.13"]] <- ghg_para[["table_5.13"]]
ghg_ipcc_data[["table_5.14"]] <- ghg_para[["table_5.14"]]

ft <- ghg_para[["fertilizer_table"]]
for (mf in c("Ammonia", "Ammonium nitrate", "Ammonium sulfate", "N solutions", "Anhydrous ammonia")) {
  if (!(mf %in% ft$fertilizer_type)) {
    new_row <- ft[1, ]; new_row[] <- NA
    new_row$fertilizer_type <- mf
    new_row$emissions_factor_kg_CO2_eq_per_kg_fertilizer <- 1.0
    ft <- rbind(ft, new_row)
  }
}
ghg_ipcc_data[["fertilizer_table"]] <- ft

# -- Livestock name mapping --
canonical_livestock <- read.csv("livestock_categories.csv", stringsAsFactors = FALSE)

map_livestock_names <- function(para, mapping_path = NULL) {
  lv <- para[["livestock"]]
  valid <- canonical_livestock$livetype_desc
  unrecognised <- lv$livetype_desc[!lv$livetype_desc %in% valid]

  if (length(unrecognised) == 0) return(para)

  if (is.null(mapping_path)) {
    cat("\nUnrecognised livestock names in JSON:\n")
    for (u in unrecognised) cat("  -", u, "\n")
    cat("\nAvailable canonical categories:\n")
    for (v in valid) cat("  -", v, "\n")
    cat("\nTo fix: create a CSV with columns 'user_name' and 'canonical_name',\n")
    cat("mapping each unrecognised name to one of the canonical categories above.\n")
    cat("Then set livestock_mapping_path in the Configuration section.\n")
    cat("See livestock_mapping_example.csv for format.\n")
    stop("Unrecognised livestock names. Provide a mapping file.")
  }

  mapping <- read.csv(mapping_path, stringsAsFactors = FALSE)
  lookup <- setNames(mapping$canonical_name, mapping$user_name)

  bad_targets <- lookup[!lookup %in% valid]
  if (length(bad_targets) > 0) {
    cat("\nInvalid canonical names in mapping file:\n")
    for (b in bad_targets) cat("  -", b, "\n")
    stop("Mapping file contains invalid canonical names.")
  }

  unmapped <- unrecognised[!unrecognised %in% names(lookup)]
  if (length(unmapped) > 0) {
    cat("\nNo mapping provided for:\n")
    for (u in unmapped) cat("  -", u, "\n")
    stop("Some livestock names have no mapping.")
  }

  original_names <- lv$livetype_desc
  lv$livetype_desc <- ifelse(lv$livetype_desc %in% names(lookup),
                             lookup[lv$livetype_desc], lv$livetype_desc)
  para[["livestock"]] <- lv

  changed <- original_names != lv$livetype_desc
  if (any(changed)) {
    cat("Livestock names mapped:\n")
    for (i in which(changed)) cat(sprintf("  %s -> %s\n", original_names[i], lv$livetype_desc[i]))
  }
  return(para)
}

# -- Read and prepare JSON input --
para <- fromJSON(json_input_path, simplifyDataFrame = TRUE)

if (is.null(para[["climate"]])) para[["climate"]] <- para[["climate_zone_2"]]
if (is.null(para[["manure_produced"]])) para[["manure_produced"]] <- 0

para[["livestock"]] <- as.data.frame(para[["livestock"]])
para[["feed_items"]] <- as.data.frame(para[["feed_items"]])
para[["seasons"]] <- as.data.frame(para[["seasons"]])

# stock_change_para has "none" (lowercase) but JSON may have "None"
if (!is.null(para[["grassland_implevel"]]) && para[["grassland_implevel"]] == "None") {
  para[["grassland_implevel"]] <- "none"
}

para <- map_livestock_names(para, livestock_mapping_path)

cat(sprintf("Farm: %s | Region: %s | Livestock: %d | Feeds: %d | Seasons: %d\n\n",
            para[["farm_name"]], para[["region"]], nrow(para[["livestock"]]),
            nrow(para[["feed_items"]]), nrow(para[["seasons"]])))

# -- Run pipeline --
cat("Step 1/11: Feed quality\n")
feed_basket_quality <- feed_quality(para)

cat("Step 2/11: Energy requirement\n")
energy_required <- energy_requirement(para, feed_basket_quality, energy_parameters)

cat("Step 3/11: Land requirement\n")
land_required <- land_requirement(feed_basket_quality, energy_required, para)

cat("Step 4/11: Soil health\n")
soil_erosion <- soil_health(para, land_required)
# soil_health outputs "feed_item" but n_balance expects "feed_type"
if ("feed_item" %in% names(soil_erosion) && !"feed_type" %in% names(soil_erosion)) {
  soil_erosion$feed_type <- soil_erosion$feed_item
}

cat("Step 5/11: Water requirement\n")
water_required <- water_requirement(para, land_required)

cat("Step 6/11: Nitrogen balance\n")
nitrogen_balance <- n_balance(para, land_required, soil_erosion)

cat("Step 7/11: Land productivity\n")
livestock_productivity <- land_productivity(para, energy_required)

cat("Step 8/11: Biomass calculation\n")
biomass <- biomass_calculation(para, land_required)

cat("Step 9/11: Soil organic carbon\n")
soil_carbon <- soil_organic_carbon(para, stock_change_para, land_required, biomass)

cat("Step 10/11: GHG emissions\n")
ghg_emissions <- ghg_emission(para, energy_required, ghg_ipcc_data, land_required, nitrogen_balance)

cat("Step 11/11: Combining outputs\n")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Primary workbook needs 7 sheets so combineOutputs can reorder to 21 total
primary_excel_path <- file.path(output_dir, "cleaned_primary.xlsx")
wb <- createWorkbook()
addWorksheet(wb, "Input")
writeData(wb, "Input", data.frame(farm_name = para[["farm_name"]], region = para[["region"]],
                                   climate = para[["climate"]], annual_prec = para[["annual_prec"]]))
addWorksheet(wb, "Livestock")
writeData(wb, "Livestock", para[["livestock"]])
addWorksheet(wb, "Feed Items")
writeData(wb, "Feed Items", para[["feed_items"]])
addWorksheet(wb, "Feed Basket")
fb <- para[["feed_basket"]]
fb_rows <- list()
for (i in 1:nrow(fb)) {
  feeds_i <- fb$feeds[[i]]
  for (j in 1:nrow(feeds_i)) {
    lv <- feeds_i$livestock[[j]]
    for (k in 1:nrow(lv)) {
      fb_rows[[length(fb_rows) + 1]] <- data.frame(
        season = fb$season_name[i], feed_item_code = feeds_i$feed_item_code[j],
        crop_code = feeds_i$crop_code[j], livetype_code = lv$livetype_code[k],
        allocation = lv$allocation[k], stringsAsFactors = FALSE)
    }
  }
}
writeData(wb, "Feed Basket", do.call(rbind, fb_rows))
addWorksheet(wb, "Seasons")
writeData(wb, "Seasons", para[["seasons"]])
addWorksheet(wb, "Fertilizer")
if (length(para[["fertilizer"]]) > 0) writeData(wb, "Fertilizer", as.data.frame(para[["fertilizer"]]))
addWorksheet(wb, "Parameters")
writeData(wb, "Parameters", data.frame(
  soil_c = para[["soil_c"]], soil_n = para[["soil_n"]], soil_clay = para[["soil_clay"]],
  soil_bulk = para[["soil_bulk"]], soil_depth = para[["soil_depth"]], et = para[["et"]],
  soil_k_value = para[["soil_k_value"]], rain_length = para[["rain_length"]]))
saveWorkbook(wb, primary_excel_path, overwrite = TRUE)

combined <- combineOutputs(
  para = para, feed_basket_quality = feed_basket_quality,
  energy_required = energy_required, land_required = land_required,
  soil_erosion = soil_erosion, water_required = water_required,
  nitrogen_balance = nitrogen_balance, livestock_productivity = livestock_productivity,
  biomass = biomass, soil_carbon = soil_carbon,
  ghg_emission = ghg_emissions, filePath = output_json_path,
  primary_excel = primary_excel_path
)

# Patch: combineOutputs has erosion columns misaligned with source labels
# Order in code: total, rough_of, conc_of, conc_ip, farm
# Should be:     total, farm, rough_of, conc_of, conc_ip
se <- soil_erosion %>%
  mutate(rough_of_soil_loss = ifelse(stringr::str_detect(feed_item, "OFR"), as.numeric(soil_loss_plot), 0),
         conc_of_soil_loss = ifelse(stringr::str_detect(feed_item, "OFC"), as.numeric(soil_loss_plot), 0),
         conc_ip_soil_loss = ifelse(stringr::str_detect(feed_item, "IP"), as.numeric(soil_loss_plot), 0),
         farm_soil_loss = as.numeric(soil_loss_plot) - rough_of_soil_loss - conc_of_soil_loss - conc_ip_soil_loss)
json_out <- fromJSON(combined$json_output, simplifyDataFrame = TRUE)
osi <- json_out$soil_impacts$overal_soil_impact
osi$erosion_t_soil_year <- c(
  sum(as.numeric(se$soil_loss_plot), na.rm = TRUE),
  sum(se$farm_soil_loss, na.rm = TRUE),
  sum(se$rough_of_soil_loss, na.rm = TRUE),
  sum(se$conc_of_soil_loss, na.rm = TRUE),
  sum(se$conc_ip_soil_loss, na.rm = TRUE)
)
areas <- c(sum(nitrogen_balance$area_total, na.rm = TRUE),
           sum(nitrogen_balance$farm_area, na.rm = TRUE),
           sum(nitrogen_balance$rough_of_area, na.rm = TRUE),
           sum(nitrogen_balance$conc_of_area, na.rm = TRUE),
           sum(nitrogen_balance$conc_ip_area, na.rm = TRUE))
osi$erosion_t_soil_ha <- ifelse(areas > 0, osi$erosion_t_soil_year / areas, NA)
json_out$soil_impacts$overal_soil_impact <- osi
combined$json_output <- toJSON(json_out, pretty = TRUE)

write(combined$json_output, output_json_path)

# Also fix the erosion columns in the Excel output
excel_path <- file.path(output_dir, "cleaned_output.xlsx")
wb_fix <- loadWorkbook(excel_path)
writeData(wb_fix, sheet = "Overall Soil Impact", x = osi)
saveWorkbook(wb_fix, excel_path, overwrite = TRUE)

cat(sprintf("\nDone. Output saved to:\n  %s\n  %s\n",
            output_json_path, file.path(output_dir, "cleaned_output.xlsx")))
