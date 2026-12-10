# =========================================================
# GAMS / GDX settings
# GAMS_DIR is supplied from the shell script.
# =========================================================

gams_dir <- Sys.getenv("GAMS_DIR", unset = "")

if (!nzchar(gams_dir)) {
stop(
"GAMS_DIR is not set.\n",
"Please set GAMS_DIR in the shell script before running Rscript.\n",
"Example:\n",
"  export GAMS_DIR=\"$HOME/gams39.3_linux_x64_64_sfx\""
)
}

gams_dir <- normalizePath(
path.expand(gams_dir),
winslash = "/",
mustWork = TRUE
)

Sys.setenv(
PATH = paste(gams_dir, Sys.getenv("PATH"), sep = .Platform$path.sep)
)

if (.Platform$OS.type != "windows") {
Sys.setenv(
LD_LIBRARY_PATH = paste(
gams_dir,
Sys.getenv("LD_LIBRARY_PATH"),
sep = .Platform$path.sep
)
)
}

gdxrrw::igdx(gams_dir)
Sys.which("gams")
library(dplyr)
library(tidyr)
library(ggplot2)
library(gdxrrw)
library(ncdf4)
library(readr)
library(Amelia)
library(stringr)
library(purrr)
library(terra)

if (!exists("nflow_impute_body_weight", mode = "function")) {
  source("manure_future_helpers.R", local = environment())
}
if (!exists("nflow_resolve_input_file", mode = "function")) {
  source("input_data_config.R", local = environment())
}

nflow_assert_unique_keys <- function(data, keys, label) {
  missing_keys <- setdiff(keys, names(data))
  if (length(missing_keys) > 0) {
    stop(label, " is missing join key(s): ", paste(missing_keys, collapse = ", "))
  }
  duplicate_rows <- duplicated(data[keys]) | duplicated(data[keys], fromLast = TRUE)
  if (any(duplicate_rows)) {
    duplicate_key_count <- nrow(unique(data[duplicate_rows, keys, drop = FALSE]))
    example_keys <- utils::head(unique(data[duplicate_rows, keys, drop = FALSE]), 3)
    example_text <- paste(
      apply(example_keys, 1, function(x) paste(x, collapse = "/")),
      collapse = ", "
    )
    stop(
      label, " has ", sum(duplicate_rows), " rows in ", duplicate_key_count,
      " duplicated ", paste(keys, collapse = "+"),
      " key(s) (examples: ", example_text,
      "); refusing a memory-intensive many-to-many join"
    )
  }
  invisible(data)
}

nflow_replace_numeric_na <- function(data) {
  data %>% mutate(across(where(is.numeric), ~ replace_na(.x, 0)))
}

read_plum_landuse <- function(gdx_file) {
  candidate_symbols <- c("VY_load", "VYL")
  load_errors <- character()

  for (symbol_name in candidate_symbols) {
    landuse_data <- tryCatch(
      rgdx.param(gdx_file, symbol_name),
      error = function(e) {
        load_errors <<- c(
          load_errors,
          sprintf("%s: %s", symbol_name, conditionMessage(e))
        )
        NULL
      }
    )

    if (is.null(landuse_data)) {
      next
    }

    if (nrow(landuse_data) == 0) {
      load_errors <- c(load_errors, sprintf("%s: no records", symbol_name))
      next
    }

    required_columns <- c("i1", "i2", "i3", "i4", "value")
    missing_columns <- setdiff(required_columns, names(landuse_data))
    if (length(missing_columns) > 0) {
      stop(
        sprintf(
          "AIM-PLUM symbol '%s' in %s has an unexpected structure. Missing columns: %s",
          symbol_name,
          gdx_file,
          paste(missing_columns, collapse = ", ")
        )
      )
    }

    message(sprintf("Loaded AIM-PLUM land-use symbol '%s' from %s", symbol_name, gdx_file))
    return(landuse_data)
  }

  stop(
    sprintf(
      "Neither 'VY_load' nor 'VYL' could be loaded from %s.\n%s",
      gdx_file,
      paste(load_errors, collapse = "\n")
    )
  )
}

if (!exists("SCENARIOset")) SCENARIOset <- "SSP2_BaU_NoCC"
if (!exists("YEAR")) YEAR <- "2010"
YEAR <- as.character(YEAR)
nflow_input_set <- nflow_get_input_set()
nflow_scenario_spec <- nflow_scenario_input_spec(SCENARIOset)
SCENARIOset2 <- if (
  exists("NFLOW_DEPOSITION_PREFIX", inherits = FALSE) &&
    nzchar(as.character(NFLOW_DEPOSITION_PREFIX)[1])
) {
  as.character(NFLOW_DEPOSITION_PREFIX)[1]
} else {
  nflow_scenario_spec$deposition_prefix
}

#Fertilizer input
    fert_crop_pasture_ratio <- read_csv("../data/FUBC_1_to_9_data.csv") %>% #input data
    dplyr::select("ISO3_code","Year","Crop", "Crop_area_k_ha","N_k_t")

    region_iso_17 <- readLines("../data/region_iso_17.map")
    df_region_iso_17 <- do.call(rbind, strsplit(region_iso_17, "\\s+")) %>%
        as.data.frame(stringsAsFactors = FALSE) %>%
        setNames(c("ISO3_code", "RegionCode"))

    fert_crop_pasture_ratio2 <-fert_crop_pasture_ratio %>%
    left_join(df_region_iso_17, by = c("ISO3_code" = "ISO3_code"))

    fert_crop_pasture_ratio3 <- fert_crop_pasture_ratio2 %>%
      group_by(RegionCode, Crop, Year) %>%
      summarise(N_k_t = sum(N_k_t), Crop_area = sum(Crop_area_k_ha)
      )

    fert_crop_pasture_ratio4_grass <- fert_crop_pasture_ratio3 %>%
      mutate(CropType = ifelse(Crop == "Grassland", "Grassland", "Other")) %>%
      group_by(RegionCode, CropType, Year) %>%
      summarise(Total_N_k_t = sum(N_k_t), Total_area = sum(Crop_area)) %>%
      filter(CropType == "Grassland") %>%
      pivot_wider(names_from = CropType, values_from = c(Total_N_k_t)) %>%
      rename(Total_area_grass = Total_area)

    fert_crop_pasture_ratio4_other <- fert_crop_pasture_ratio3 %>%
      mutate(CropType = ifelse(Crop == "Grassland", "Grassland", "Other")) %>%
      group_by(RegionCode, CropType, Year) %>%
      summarise(Total_N_k_t = sum(N_k_t), Total_area = sum(Crop_area)) %>%
      filter(CropType == "Other") %>%
      pivot_wider(names_from = CropType, values_from = c(Total_N_k_t)) %>%
      rename(Total_area_other = Total_area)

    fert_crop_pasture_ratio4 <- fert_crop_pasture_ratio4_grass %>%
      left_join(fert_crop_pasture_ratio4_other, by = c("RegionCode", "Year"))

    fert_crop_pasture_ratio4$Year <- as.numeric(sub("/.*", "",fert_crop_pasture_ratio4$Year))
    fert_crop_pasture_ratio4 <- as.data.frame(fert_crop_pasture_ratio4) #N_k_t

    max_value <- max(fert_crop_pasture_ratio4$Total_area_grass, 
                    fert_crop_pasture_ratio4$Total_area_other, 
                    na.rm = TRUE)

    fert_crop_pasture_ratio4.5 <- fert_crop_pasture_ratio4 %>%
      mutate(
        Total_area_grass = Total_area_grass / max_value,
        Grassland = Grassland / max_value,
        Total_area_other = Total_area_other / max_value,
        Other = Other / max_value
      )

    fert_crop_pasture_ratio5 <- amelia(x = fert_crop_pasture_ratio4.5, m = 1000, cs = "RegionCode", ts = "Year", p2s = 0) #Grassland and Other mean the amount of fertilizer use (N_k_t)

    imputed_dfs <- lapply(1:1000, function(i) {
      imputed_data <- fert_crop_pasture_ratio5$imputations[[i]]
      imputed_data[imputed_data < 0] <- 0
      return(imputed_data)
    })

    numeric_columns <- sapply(imputed_dfs[[1]], is.numeric)
    sum_imputed_df_numeric <- Reduce(`+`, lapply(imputed_dfs, function(df) df[, numeric_columns]))
    mean_imputed_df_numeric <- sum_imputed_df_numeric / 1000
    non_numeric_columns <- imputed_dfs[[1]][, !numeric_columns]
    mean_imputed_df <- cbind(non_numeric_columns, mean_imputed_df_numeric)

    fert_crop_pasture_ratio6 <- mean_imputed_df %>%
      group_by(non_numeric_columns) %>%
      slice_max(Year, with_ties = FALSE) %>%
      ungroup()

    fert_crop_pasture_ratio6.5 <- fert_crop_pasture_ratio6 %>%
      mutate(
        Total_area_grass = Total_area_grass * max_value,
        Grassland = Grassland * max_value,
        Total_area_other = Total_area_other * max_value,
        Other = Other * max_value
      )

    fert_crop_pasture_ratio7 <- fert_crop_pasture_ratio6.5[,c(1, 2, 4, 6)] %>%
      mutate(Grassland_rate = Grassland/(Grassland + Other)) %>%
      mutate(Other_rate = Other/(Grassland + Other)) %>%
      rename(RegionCode = non_numeric_columns)
    fert_crop_pasture_ratio7 <- fert_crop_pasture_ratio7[,c(1,5,6)]

    #Fertilizer amount data used as the result of AIM/Hub
    Global_17 <- nflow_resolve_aimhub_file(
      "../data",
      SCENARIOset,
      input_set = nflow_input_set
    )
    nflow_report_input_file("AIM-Hub", Global_17, nflow_input_set)
    Global_17_data <- gdxrrw::rgdx(Global_17)
    IAMC_Template <- rgdx.param(Global_17, 'IAMC_Template')

    IAMC_Template_CRP <- filter(IAMC_Template, VEMF == "Agr_Pro_NonEneCro") #million t/yr

    base_values <- IAMC_Template_CRP %>%
      filter(YEMF == "2010") %>%
      select(SCENARIO, REMF, VEMF, IAMC_Template) %>%
      rename(BaseValue = IAMC_Template)

    Rate_df <- IAMC_Template_CRP %>%
      left_join(base_values, by = c("SCENARIO", "REMF", "VEMF")) %>%
      mutate(Ratio = IAMC_Template/BaseValue) %>%
      select(SCENARIO, REMF, VEMF, YEMF, Ratio)

    IAMC_Template_FERT_Past <- filter(IAMC_Template, VEMF == "Fer_Use_Nit", YEMF == "2005" | YEMF == "2010") 

    IAMC_Template_FERT_Past2 <- IAMC_Template_FERT_Past[,-3] %>%
      rename(Fert_Use = IAMC_Template) #TgN/yr

    IAMC_Template_FERT_Past2$YEMF <- as.numeric(as.character(IAMC_Template_FERT_Past2$YEMF))

    IAMC_Template_FERT_2010 <- filter(IAMC_Template, VEMF == "Fer_Use_Nit", YEMF == "2010") #TgN/yr

    df_sorted <- Rate_df[order(Rate_df$SCENARIO, Rate_df$REMF), ]

    df_sorted2 <- df_sorted[,-3]

    IAMC_Template_FERT_2010_2 <- IAMC_Template_FERT_2010[rep(1:nrow(IAMC_Template_FERT_2010), each = 20), ]

    IAMC_Template_FERT_2010_3 <- IAMC_Template_FERT_2010_2[,-4]

    tmp1 <- df_sorted2$Ratio
    tmp2 <- IAMC_Template_FERT_2010_3$IAMC_Template
    tmp3 <- tmp1*tmp2

    df_sorted2$Ratio <- tmp3 

    df_sorted2 <- df_sorted2 %>%
      rename(Fert_Use = Ratio)

    df_sorted2$YEMF <- as.numeric(as.character(df_sorted2$YEMF))

    Fert_Use_Region <- df_sorted2 %>%
      filter(YEMF >2010) %>%
      bind_rows(IAMC_Template_FERT_Past2) %>%
      arrange(YEMF) %>%
      arrange(SCENARIO, REMF) %>%
      rename(RegionCode = REMF)

    #Land cover ratio(LC/ΣlonlatLC) from AIM/PLUM
    AIMPLUM_BaU <- nflow_resolve_plum_file(
      "../data",
      SCENARIOset,
      input_set = nflow_input_set
    )
    nflow_report_input_file("AIM-PLUM", AIMPLUM_BaU, nflow_input_set)
    VY_load <- read_plum_landuse(AIMPLUM_BaU) %>%
      rename(G = i4)

    data_prep <- "../data/data_prep.gdx"
    data_prep_data <- gdxrrw::rgdx(data_prep)
    GA <- rgdx.param(data_prep, 'GA') #kha
    MAP_GIJ <- rgdx.set(data_prep, 'MAP_GIJ') %>%
      rename(lat = I) %>%
      rename(lon = J)

    VY_load2 <- VY_load %>%
      left_join(GA, by = "G") %>%
      mutate(LUAREA = value*GA*1000) #ha

    LUAREA_Region <- VY_load2 %>%
      group_by(i1, i2, i3) %>%
      summarise(sum_LUAREA = sum(LUAREA))

    VY_load2 <- VY_load2 %>%
      left_join(LUAREA_Region, by = c("i1", "i2", "i3")) %>%
      mutate(LURATIO = LUAREA/sum_LUAREA) %>%
      left_join(MAP_GIJ, by = c("G"))

    VY_load2$lat <- as.numeric(as.character(VY_load2$lat))
    VY_load2$lon <- as.numeric(as.character(VY_load2$lon))
    VY_load2$i2 <- as.numeric(as.character(VY_load2$i2))

    #yieldgrid
    FAO_yield <- read_csv("../data/FAOSTAT_data_en_10-10-2024.csv") %>% #t
      select("Area Code (M49)","Element","Item", "Value") %>%
      mutate(`Area Code (M49)` = str_pad(`Area Code (M49)`, width = 3, pad = "0"))

    Areacode_3cha <- read.csv("../data/UNSD_Methodology.csv", stringsAsFactors = FALSE)
    # The file may contain a UTF-8 BOM, which changes the first column name on
    # some R/platform combinations. Its first column is always Country_data.
    a_column <- Areacode_3cha[[1]]
    split_data <- str_split(a_column, ";")
    extracted_data <- lapply(split_data, function(x) {
      three_letters <- x[length(x) - 3]
      number <- x[length(x) - 5]
      return(c(number, three_letters))
    })

    Areacode_ISO <- do.call(rbind, extracted_data) %>%
      as.data.frame()

    colnames(Areacode_ISO) <- c("Area Code (M49)", "ISO3_code")

    Areacode_17 <- Areacode_ISO %>%
      left_join(df_region_iso_17, by = c("ISO3_code"))

    Areacode_17 <- Areacode_17[,c(1,3)] %>%
      add_row(`Area Code (M49)` = as.character(c(158, 159, 344, 570, 729, 876, 833, 832, 831, 772, 744, 732, 729, 666, 663, 660, 654, 652, 638, 612
      , 581, 574, 570, 534, 531, 500, 474, 336, 334, 312, 260, 254, 248, 239, 238, 184, 175, 166, 162, 086, 074, 010)), 
      RegionCode = c("CHN", "CHN", "CHN", "XSE", "XNF", "XSE", "XR25", "XR25", "XR25", "XSE", "XR25", "XNF", "XNF", "USA", "XLM", "XLM", "XAF", "XLM", "XAF", "XSE"
      , "XSE", "XSE", "XSE", "XLM", "XLM", "XLM", "XLM", "XR25", "XOC", "XLM", "XAF", "XLM", "XR25", "XLM", "XLM", "XSE", "XAF", "XOC", "XOC", "XAF", "XLM", "XLM")) %>%
      filter(!is.na(RegionCode))

    FAO_yield <- FAO_yield %>%
      mutate(`Area Code (M49)` = as.character(`Area Code (M49)`))

    FAO_yield <- FAO_yield %>%
      left_join(Areacode_17, by = c("Area Code (M49)"))

    FAO_yield <- filter(FAO_yield, Item %in% c("Barley", "Maize (corn)", "Millet", "Potatoes", "Rice", "Sugar beet",
                                              "Sugar cane", "Wheat", "Beans, dry", "Groundnuts, excluding shelled",
                                              "Sorghum", "Cassava, fresh", "Sweet potatoes", "Green corn (maize)" )) %>%
    mutate(value = ifelse(Item == "Beans, dry", Value * 1, Value))

    FAO_yield2 <- FAO_yield %>%
      mutate(Item = recode(Item, "Barley"="GRO", 
                          "Maize (corn)"="GRO", "Millet"="GRO", "Potatoes"="OTH_A", "Rice"="PDR", "Sugar beet"="C_B",
                          "Sugar cane"="C_B", "Wheat"="WHT", "Beans, dry"="OSD", "Groundnuts, excluding shelled"="OSD",
                          "Sorghum"="GRO", "Cassava, fresh"="OTH_A", "Sweet potatoes"="OTH_A", "Green corn (maize)"="GRO",)) %>%
      filter(Item %in% c("PDR", "WHT", "GRO", "OSD", "C_B", "OTH_A")) %>%
      filter(!is.na(RegionCode)) %>%
      filter(Element == "Production") %>%
      group_by(RegionCode,Item) %>%
      summarise(Value = sum(Value)) %>%
      ungroup()

    items <- c("PDR", "C_B", "GRO", "OSD", "OTH_A", "WHT")
    years <- c(2005, 2010, 2020, 2030, 2040, 2050, 2060, 2070, 2080, 2090, 2100)

    yield_data <- lapply(items, function(item) {
      FAO_yield2 %>% filter(Item == item)
    })

    names(yield_data) <- paste0(items, "_Yield")

    yieldgrid_list <- list()
    yieldgrid_save_list <- list()

    for (year in years) {
    process_item <- function(item) {
      VY_IR <- VY_load2[, c(1, 2, 3, 4, 7, 8)] %>%
        filter(i3 == paste0(item, "IR")) %>%
        rename(!!paste0("sum_", item, "IR") := sum_LUAREA,
              !!paste0("LUAREA_", item, "IR") := LUAREA)

      VY_RF <- VY_load2[, c(1, 2, 3, 4, 7, 8)] %>%
        filter(i3 == paste0(item, "RF")) %>%
        rename(!!paste0("sum_", item, "RF") := sum_LUAREA,
              !!paste0("LUAREA_", item, "RF") := LUAREA)

      VY <- VY_IR %>%
        full_join(VY_RF, by = c("i1", "i2", "G")) %>%
        mutate(!!paste0("sum_", item, "RF") := replace_na(!!sym(paste0("sum_", item, "RF")), 0),
              !!paste0("LUAREA_", item, "RF") := replace_na(!!sym(paste0("LUAREA_", item, "RF")), 0)) %>%
        mutate(!!paste0("IR_Ratio_", item) := !!sym(paste0("LUAREA_", item, "IR")) / (!!sym(paste0("sum_", item, "IR")) + !!sym(paste0("sum_", item, "RF"))),
              !!paste0("ALL_Ratio_", item) := (!!sym(paste0("LUAREA_", item, "IR")) + !!sym(paste0("LUAREA_", item, "RF"))) / (!!sym(paste0("sum_", item, "IR")) + !!sym(paste0("sum_", item, "RF")))) %>%
        filter(i2 == as.character(year)) %>%
        select(i1, G, !!sym(paste0("IR_Ratio_", item)), !!sym(paste0("ALL_Ratio_", item))) %>%
        rename(RegionCode = i1)

      item_yield <- yield_data[[paste0(item, "_Yield")]]
      YG <- VY %>%
        full_join(item_yield, by = "RegionCode") %>%
        mutate(!!paste0("IR_Yield_", item) := !!sym(paste0("IR_Ratio_", item)) * Value,
              !!paste0("ALL_Yield_", item) := !!sym(paste0("ALL_Ratio_", item)) * Value)
      
      return(YG)
    }

    yield_data2 <- lapply(items, process_item)

    names(yield_data2) <- paste0("YG_", items)
    invisible(lapply(items, function(item) {
      assign(paste0("YG_", item), yield_data2[[paste0("YG_", item)]], envir = .GlobalEnv)
    }))

    yield_data_list <- list(YG_PDR, YG_C_B, YG_GRO, YG_OSD, YG_OTH_A, YG_WHT)
    yieldgrid <- reduce(yield_data_list, full_join, by = c("RegionCode", "G"))
    yieldgrid_save <- yieldgrid[,c(1,2,7,8,13,14,19,20,25,26,31,32,37,38)] 
    yieldgrid <- yieldgrid_save %>%
      mutate(across(everything(), ~ replace_na(., 0))) %>%
      mutate(IR_Yield = IR_Yield_PDR+IR_Yield_C_B+IR_Yield_GRO+IR_Yield_OSD+IR_Yield_OTH_A+IR_Yield_WHT) %>%
      mutate(ALL_Yield = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT)
    yieldgrid <- yieldgrid[,c(1,2,15,16)]

    yieldgrid <- yieldgrid %>%
      group_by(RegionCode) %>%
      mutate(
        IR_Yield_Ratio = IR_Yield / sum(IR_Yield, na.rm = TRUE),
        ALL_Yield_Ratio = ALL_Yield / sum(ALL_Yield, na.rm = TRUE)
      ) %>%
      ungroup()

    yieldgrid_list[[as.character(year)]] <- yieldgrid
    yieldgrid_save_list[[as.character(year)]] <- yieldgrid_save
    }

    yieldgrid_combined <- bind_rows(lapply(names(yieldgrid_list), function(year) {
      yieldgrid_list[[year]] %>%
        mutate(Year = as.numeric(year)) 
    }))

    yieldgrid_combined2 <- yieldgrid_combined[,c(1,2,5,6,7)] %>%
      rename(YEMF = Year)

    yieldgrid_save_combined <- bind_rows(lapply(names(yieldgrid_save_list), function(year) {
      yieldgrid_save_list[[year]] %>%
        mutate(Year = as.numeric(year)) 
    })) %>%
      mutate(across(everything(), ~ replace_na(.x, 0)))

    #agrsys
    IFA_fertuse <- read_csv("../data/IFADATA_Plant_Nutrition_query.csv") #All data are in 000 metric tonnes of nutrients

    split_data2 <- str_split(a_column, ";")
    extracted_data2 <- lapply(split_data, function(x) {
      three_letters <- x[length(x) - 5]
      number <- x[length(x) - 6]
      return(c(number, three_letters))
    })
    Countryname_Areacode <- do.call(rbind, extracted_data2) %>%
      as.data.frame()
    colnames(Countryname_Areacode) <- c("Country", "Area Code (M49)")

    Countryname_17 <- Countryname_Areacode %>%
      left_join(Areacode_17, by = "Area Code (M49)")
    Countryname_17 <- Countryname_17 %>%
      add_row(Country = "USA", `Area Code (M49)` = "840", RegionCode = "USA") %>%
      add_row(Country = "Turkey", `Area Code (M49)` = "792", RegionCode = "TUR") %>%
      add_row(Country = "UK", `Area Code (M49)` = "826", RegionCode = "XE25")

    IFA_fertuse2 <- IFA_fertuse %>%
      left_join(Countryname_17, by = "Country")

    IFA_fertuse3 <- IFA_fertuse2 %>%
      mutate(Product = recode(Product,"Ammonium nitrate (N)"="chemical",
                          "Ammonia (N)"="chemical",
                          "Ammonium Phosphate (N)"="chemical",
                          "Ammonium Sulphate (N)"="chemical",
                          "Calcium Ammonium Nitrate (N)"="mineral",
                          "Potassium Nitrate"="mineral",
                          "Urea (N)"="chemical",
                          "Urea Ammonium Nitrate (N)"="chemical",
                          "NK (N)"="mineral",
                          "NP (N)"="chemical",
                          "NPK (N)"="chemical",
                          "Other (N)"="chemical",
                        ))
    IFA_fertuse4 <- IFA_fertuse3 %>%
      filter(!is.na(RegionCode)) %>%
      filter(Product %in% c("chemical","mineral")) %>%
      group_by(RegionCode,Product) %>%
      summarise(Total = sum(Consumption)) %>%
      ungroup()

    IFA_fertuse5 <- IFA_fertuse4 %>%
      pivot_wider(names_from = Product, values_from = Total, values_fill = list(Total = 0))

    IFA_fertuse5 <- IFA_fertuse5 %>%
      mutate(
        chemical_ratio = chemical / (chemical + mineral),
        mineral_ratio = mineral / (chemical + mineral)
      )
    IFA_fertuse5 <- IFA_fertuse5[,c(1,4,5)]

    #INfer to cropland
    Fert_Use_Region_Crop_Pas <- Fert_Use_Region %>%
      left_join(fert_crop_pasture_ratio7, by = "RegionCode") %>%
      mutate(Fert_Use_Crop = Fert_Use*Other_rate, Fert_Use_Pas = Fert_Use*Grassland_rate)

    Fert_Use_Region2 <- Fert_Use_Region_Crop_Pas %>%
      left_join(IFA_fertuse5, by = "RegionCode") %>%
      mutate(Chemical_Fert_Use = Fert_Use_Crop*chemical_ratio, Mineral_Fert_Use = Fert_Use_Crop*mineral_ratio)
    Fert_Use_Region2 <- Fert_Use_Region2[,c(1,2,3,11,12)]

    yieldgrid3 <- yieldgrid_combined2 %>%
      left_join(Fert_Use_Region2, by = c("RegionCode", "YEMF")) %>%
      mutate(Chemical_Grid = ALL_Yield_Ratio*Chemical_Fert_Use, Mineral_Grid = IR_Yield_Ratio*Mineral_Fert_Use) %>%
      mutate(Fert_Use_Grid = Chemical_Grid+Mineral_Grid)
    yieldgrid3 <- yieldgrid3[,c(1,2,5,6,11)]

    INfercrop <- yieldgrid3 %>%
      group_by(SCENARIO, YEMF) %>%
      summarise(
        INfercrop = sum(ifelse(is.na(Fert_Use_Grid), 0, Fert_Use_Grid))
      ) %>%
      ungroup()

    #INfer to pasture
    Fert_Use_Region_Pas <- Fert_Use_Region_Crop_Pas[,c(1,2,3,8)]

    VY_load_pas <- VY_load2 %>%
      filter(i3 == "PAS") %>%
      rename(RegionCode = i1, YEMF = i2)
    VY_load_pas <- VY_load_pas[,c(1,2,3,4,9)] %>%
      left_join(Fert_Use_Region_Pas, by = c("RegionCode", "YEMF")) %>%
      mutate(Fert_Use_Grid = Fert_Use_Pas*LURATIO)

    VY_load_pas2 <- VY_load_pas[,c(1,2,3,4,6,8)]

    INferpas <- VY_load_pas2 %>%
      group_by(SCENARIO, YEMF) %>%
      summarise(INferpas = sum(Fert_Use_Grid, na.rm = TRUE)) %>%
      ungroup()

    INfer <- INfercrop %>%
      left_join(INferpas, by = c("SCENARIO", "YEMF")) %>%
      group_by(SCENARIO, YEMF) %>%
      summarise(INfer = INfercrop+INferpas)

    INfercroptotal <- INfercrop
    INferpastotal <- INferpas

    # The latest AIM-PLUM output can contain additive contributions from more
    # than one AIM region in a border grid. Aggregate those regional rows before
    # joining cropland and pasture to avoid a many-to-many Cartesian product.
    INfercropdis <- yieldgrid3 %>%
      group_by(G, YEMF, SCENARIO) %>%
      summarise(Fert_Use_Grid = sum(Fert_Use_Grid, na.rm = TRUE), .groups = "drop")
    INferpasdis <- VY_load_pas2 %>%
      group_by(G, YEMF, SCENARIO) %>%
      summarise(Fert_Use_Grid = sum(Fert_Use_Grid, na.rm = TRUE), .groups = "drop")
    nflow_assert_unique_keys(
      INfercropdis,
      c("SCENARIO", "YEMF", "G"),
      "Cropland fertilizer grid input"
    )
    nflow_assert_unique_keys(
      INferpasdis,
      c("SCENARIO", "YEMF", "G"),
      "Pasture fertilizer grid input"
    )
    INferdis <- INfercropdis %>%
      rename(Fert_Use_Crop_Grid = Fert_Use_Grid) %>%
      full_join(
        INferpasdis %>% rename(Fert_Use_Pas_Grid = Fert_Use_Grid),
        by = c("G", "YEMF", "SCENARIO")
      ) %>%
      mutate(
        Fert_Use_Crop_Grid = replace_na(Fert_Use_Crop_Grid, 0),
        Fert_Use_Pas_Grid = replace_na(Fert_Use_Pas_Grid, 0),
        Fert_Use_Grid = Fert_Use_Crop_Grid + Fert_Use_Pas_Grid
      ) %>%
      select(G, YEMF, SCENARIO, Fert_Use_Grid)

#INman
    livestock_file <- nflow_resolve_livestock_file("../data", SCENARIOset)
    nflow_report_input_file(
      "AIM-PLUM livestock",
      livestock_file,
      nflow_input_set
    )
    body_weight_file <- nflow_resolve_body_weight_file("../data", SCENARIOset)
    nflow_report_input_file(
      "Livestock body weight",
      body_weight_file,
      nflow_input_set
    )

    livdis_nc <- nc_open(livestock_file)
    lon <- ncvar_get(livdis_nc, "lon")
    lat <- ncvar_get(livdis_nc, "lat")
    time <- ncvar_get(livdis_nc, "time")
    slnum <- ncvar_get(livdis_nc, "slnum")

    # Both managed manure and direct excretion use the requested year's
    # livestock density. The 2010 slice is retained only for body-weight
    # imputation in future livestock cells without a valid 2010 grid value.
    livestock_base_time <- 2010L
    livestock_change_time <- as.integer(YEAR)
    livestock_dim_names <- vapply(
      livdis_nc$var$Livestock_number$dim,
      function(x) x$name,
      character(1)
    )
    expected_livestock_dims <- c("lon", "lat", "slnum", "time")
    if (!identical(livestock_dim_names, expected_livestock_dims)) {
      stop(
        "Unexpected Livestock_number dimension order in ", livestock_file,
        ": ", paste(livestock_dim_names, collapse = ", ")
      )
    }
    read_livestock_slice <- function(requested_year) {
      time_index <- match(as.numeric(requested_year), as.numeric(time))
      if (is.na(time_index)) {
        stop(
          "Livestock NetCDF has no ", requested_year,
          " time slice: ", livestock_file
        )
      }
      ncvar_get(
        livdis_nc,
        "Livestock_number",
        start = c(1, 1, 1, time_index),
        count = c(-1, -1, -1, 1),
        collapse_degen = FALSE
      )
    }
    livestock_base_data <- read_livestock_slice(livestock_base_time)
    livestock_target_data <- read_livestock_slice(livestock_change_time)
    nc_close(livdis_nc)
    nflow_livestock_base_time <- livestock_base_time
    nflow_livestock_change_time <- livestock_change_time
    message(
      "Using future livestock density for managed manure and direct excretion: ",
      SCENARIOset, " / ", livestock_change_time,
      "; 2010 body-weight map: ", basename(body_weight_file)
    )

    grid <- expand.grid(
      lon = lon,
      lat = lat,
      slnum = slnum,
      KEEP.OUT.ATTRS = FALSE,
      stringsAsFactors = FALSE
    )
    make_livestock_heads <- function(values) {
      grid %>%
        transmute(
          I = as.integer(round((89.75 - lat) / 0.5 + 1)),
          J = as.integer(round((lon + 179.75) / 0.5 + 1)),
          slnum = as.integer(slnum),
          Livestock_number = as.numeric(as.vector(values))
        ) %>%
        filter(is.finite(Livestock_number) & Livestock_number > 0)
    }
    livestock_target_heads_grid <- make_livestock_heads(livestock_target_data)
    livestock_base_heads_grid <- make_livestock_heads(livestock_base_data)

    body_weight_values <- nflow_read_body_weight_table(
      body_weight_file,
      n_species = length(slnum),
      n_latitude = length(lat),
      n_longitude = length(lon)
    )
    BW_long <- data.frame(
      I = rep(rep(seq_along(lat), each = length(lon)), times = length(slnum)),
      J = rep(seq_along(lon), times = length(lat) * length(slnum)),
      slnum = rep(seq_along(slnum), each = length(lat) * length(lon)),
      BodyWeight = body_weight_values
    )

    MAP_RIJ <- rgdx.set(data_prep, 'MAP_RIJ')
    MAP_RIJ$I <- as.integer(as.character(MAP_RIJ$I))
    MAP_RIJ$J <- as.integer(as.character(MAP_RIJ$J))
    livestock_bw <- nflow_impute_body_weight(
      target_heads = livestock_target_heads_grid,
      reference_heads = livestock_base_heads_grid,
      body_weight = BW_long,
      region_map = MAP_RIJ,
      year = livestock_change_time
    )
    nflow_livestock_diagnostics <- livestock_bw$diagnostics %>%
      mutate(scenario = SCENARIOset)
    final_df <- livestock_bw$data %>%
      select(I, J, slnum, Livestock_number, BodyWeight, Weight, R)
    rm(
      livestock_bw, livestock_target_heads_grid, livestock_base_heads_grid,
      livestock_target_data, livestock_base_data, body_weight_values, BW_long
    )

    final_df2 <- final_df %>%
      group_by(R, slnum) %>%
      summarise(ManureStable = sum(Weight)*365/1000, .groups = "drop") %>% #1000kg/yr
      mutate(ManureStable = case_when(
        slnum == 1 & R %in% c("USA", "CAN")~ ManureStable * (0.15*0.23+0.27*0.6+0.263*0.6+0.108*0.7+0.184*0.78)*(50/80)*0.44, #kgN
        slnum == 1 & R %in% c("XE25")~ ManureStable * (0.357*0.6+0.368*0.6+0.2*0.7+0.07*0.78)*(50/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XER")~ ManureStable * (0.175*0.6+0.6*0.6+0.18*0.7+0.025*0.78)*(50/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XSE", "XOC")~ ManureStable * (0.16*0.23+0.01*0.6+0.76*0.7+0.08*0.78)*((50/80+40/60)/2)*(0.44+0.47)/2,
        slnum == 1 & R %in% c("BRA", "XLM")~ ManureStable * (0.01*0.6+0.01*0.6+0.36*0.7+0.62*0.78)*(40/60)*0.48,
        slnum == 1 & R %in% c("XAF", "XNF")~ ManureStable * (0.01*0.6+0.83*0.7+0.05*0.78)*((50/80+40/60)/2)*0.6,
        slnum == 1 & R %in% c("XME")~ ManureStable * (0.01*0.6+0.02*0.6+0.8*0.7+0.02*0.78)*(40/60)*0.7,
        slnum == 1 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (0.04*0.23+0.38*0.6+0.2*0.7+0.29*0.78+0.02*0.23)*((50/80+40/60)/2)*0.47,
        slnum == 1 & R %in% c("IND")~ ManureStable * (0.01*0.6+0.27*0.7+0.19*0.78+0.01+0.23)*(40/60)*0.47,
        slnum == 2 & R %in% c("USA", "CAN")~ ManureStable * (0.002*0.6+0.184*0.6+0.815*0.6)*(15/45)*0.31,
        slnum == 2 & R %in% c("XE25")~ ManureStable * (0.252*0.6+0.39*0.5+0.32*0.6+0.018*0.6)*(15/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XER")~ ManureStable * (0.225*0.6+0.44*0.5+0.2*0.6)*(15/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XSE", "XOC")~ ManureStable * (0.09*0.6+0.91*0.6)*((15/45+10/40)/2)*(0.50+0.34)/2,
        slnum == 2 & R %in% c("BRA", "XLM")~ ManureStable * (0.99*0.6)*(10/40)*0.36,
        slnum == 2 & R %in% c("XAF", "XNF")~ ManureStable * (0.01*0.6+0.95*0.6+0.01*0.6)*((15/45+10/40)/2)*0.63,
        slnum == 2 & R %in% c("XME")~ ManureStable * (0.01*0.6+0.79*0.6+0.02*0.6)*(10/40)*0.79,
        slnum == 2 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (0.46*0.6+0.5*0.6+0.02*0.6)*((15/45+10/40)/2)*0.34,
        slnum == 2 & R %in% c("IND")~ ManureStable * (0.01*0.6+0.04*0.6+0.22*0.6+0.2*0.6+0.01*0.6)*(10/40)*0.34,
        slnum == 3 & R %in% c("USA", "CAN")~ ManureStable * (0.328*0.22+0.185*0.52+0.042*0.5+0.04*0.5+0.406*0.75)*(15/45)*0.32,
        slnum == 3 & R %in% c("XE25")~ ManureStable * (0.087*0.22+0.137*0.5+0.028*0.75+0.698*0.75+0.02*0.78)*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("XER")~ ManureStable * (0.03*0.22+0.42*0.5+0.247*0.75+0.247*0.75)*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("XSE", "XOC")~ ManureStable * (0.54*0.22+0.03*0.5+0.15*0.5)*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("BRA", "XLM")~ ManureStable * (0.08*0.52+0.1*0.5+0.41*0.5+0.02*0.78)*(15/45)*0.32,
        slnum == 3 & R %in% c("XAF", "XNF")~ ManureStable * (0.06*0.52+0.06*0.5+0.87*0.5+0.01*0.75)*(15/45)*0.32,
        slnum == 3 & R %in% c("XME")~ ManureStable * (0.14*0.52+0.69*0.5+0.17*0.75)*(15/45)*0.32,
        slnum == 3 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (0.4*0.52+0.54*0.5)*(15/45)*0.32,
        slnum == 3 & R %in% c("IND")~ ManureStable * (0.09*0.22+0.22*0.52+0.16*0.5+0.3*0.5+0.03*0.75+0.09*0.78)*(15/45)*0.32,
        slnum == 4 & R %in% c("USA", "CAN")~ ManureStable * 0.72*(1/10)*0.42,
        slnum == 4 & R %in% c("XE25", "XER")~ ManureStable * 0.72*(1/10)*(0.85+0.90)/2,
        slnum == 4 & R %in% c("XOC")~ ManureStable * 0.72*(1/10)*1.13,
        slnum == 4 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * 0.72*(1/10)*1.17,
        slnum == 5 & R %in% c("USA", "CAN")~ ManureStable * 0.72*(1/9)*0.45,
        slnum == 5 & R %in% c("XE25", "XER")~ ManureStable * 0.72*(1/9)*(1.28+1.28)/2,
        slnum == 5 & R %in% c("XOC")~ ManureStable * 0.72*(1/9)*1.42,
        slnum == 5 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * 0.72*(1/9)*1.37,
        slnum == 6 & R %in% c("USA", "CAN")~ ManureStable * 0.64 *0.4,
        slnum == 6 & R %in% c("XE25", "XER")~ ManureStable * 0.64*(0.5+0.54)/2,
        slnum == 6 & R %in% c("XOC")~ ManureStable * 0.64*0.52,
        slnum == 6 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME")~ ManureStable * 0.64*1.47,
        slnum == 6 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * 0.64*0.4,
        slnum == 7 & R %in% c("USA", "CAN")~ ManureStable * 0.64*0.83,
        slnum == 7 & R %in% c("XE25", "XER")~ ManureStable * 0.64*(0.83+0.82),
        slnum == 7 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE", "XOC")~ ManureStable * 0.64*0.82,
        slnum == 8 & R %in% c("USA", "CAN")~ ManureStable * 0.64*0.83,
        slnum == 8 & R %in% c("XE25", "XER")~ ManureStable * 0.64*(0.83+0.82),
        slnum == 8 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE", "XOC")~ ManureStable * 0.64*0.82,
        TRUE ~ NA_real_ 
      )) %>%
      group_by(R) %>%
      summarise(ManureStable = sum(ManureStable)*0.4/1000) %>% #t
      rename(RegionCode = R)

    INmandep_species <- final_df %>%
      group_by(R, slnum) %>%
      summarise(
        RawManureMass = sum(Weight)*365/1000,
        .groups = "drop"
      ) %>% #1000kg
      mutate(ManureStable = RawManureMass) %>%
      mutate(ManureStable = case_when(
        slnum == 1 & R %in% c("USA", "CAN")~ ManureStable * 0.92*(30/80)*0.44,
        slnum == 1 & R %in% c("XE25", "XER")~ ManureStable * 0.92*(30/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XOC")~ ManureStable * 0.92*(30/80)*0.44,
        slnum == 1 & R %in% c("BRA", "XLM")~ ManureStable * 0.85*(20/60)*0.48,
        slnum == 1 & R %in% c("XAF", "XNF")~ ManureStable * 0.85*(20/60)*0.6,
        slnum == 1 & R %in% c("XME")~ ManureStable * 0.85*(20/60)*0.6*0.7,
        slnum == 1 & R %in% c("TUR","JPN")~ ManureStable * 0.92*(30/80)*0.47,
        slnum == 1 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * 0.85*(20/60)*0.47,
        slnum == 2 & R %in% c("USA", "CAN")~ ManureStable * 0.92*(30/45)*0.31,
        slnum == 2 & R %in% c("XE25", "XER")~ ManureStable * 0.92*(30/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XOC")~ ManureStable * 0.92*(30/45)*0.5,
        slnum == 2 & R %in% c("BRA", "XLM")~ ManureStable * 0.85*(30/40)*0.36,
        slnum == 2 & R %in% c("XAF", "XNF")~ ManureStable * 0.85*(30/40)*0.63,
        slnum == 2 & R %in% c("XME")~ ManureStable * 0.85*(30/40)*0.79,
        slnum == 2 & R %in% c("TUR","JPN")~ ManureStable * 0.92*(30/45)*0.34,
        slnum == 2 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * 0.85*(30/40)*0.34,
        slnum == 3 ~ ManureStable * 0.85*(30/45)*0.32,
        slnum == 4 & R %in% c("USA", "CAN")~ ManureStable * 0.96*(9/10)*0.42,
        slnum == 4 & R %in% c("XE25", "XER")~ ManureStable * 0.96*(9/10)*(0.85+0.9)/2,
        slnum == 4 & R %in% c("XOC")~ ManureStable * 0.96*(9/10)*1.13,
        slnum == 4 & R %in% c("BRA", "XLM")~ ManureStable * 0.92*(9/10)*1.17,
        slnum == 4 & R %in% c("XAF", "XNF")~ ManureStable * 0.92*(9/10)*1.17,
        slnum == 4 & R %in% c("XME")~ ManureStable* 0.92*(9/10)*1.17,
        slnum == 4 & R %in% c("TUR","JPN")~ ManureStable * 0.96*(9/10)*1.17,
        slnum == 4 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * 0.92*(9/10)*1.17,
        slnum == 5 & R %in% c("USA", "CAN")~ ManureStable * 0.96*(8/9)*0.45,
        slnum == 5 & R %in% c("XE25", "XER")~ ManureStable * 0.96*(8/9)*1.28,
        slnum == 5 & R %in% c("XOC")~ ManureStable * 0.96*(8/9)*1.42,
        slnum == 5 & R %in% c("BRA", "XLM")~ ManureStable * 0.92*(8/9)*1.37,
        slnum == 5 & R %in% c("XAF", "XNF")~ ManureStable * 0.92*(8/9)*1.37,
        slnum == 5 & R %in% c("XME")~ ManureStable* 0.92*(8/9)*1.37,
        slnum == 5 & R %in% c("TUR","JPN")~ ManureStable * 0.96*(8/9)*1.37,
        slnum == 5 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * 0.92*(8/9)*1.37,
        slnum == 6 ~ ManureStable * 0.64*0,
        slnum == 7 ~ ManureStable * 0.64*0,
        slnum == 8 ~ ManureStable * 0.64*0,
        TRUE ~ NA_real_ 
      ))
    if (any(!is.finite(INmandep_species$ManureStable) |
            INmandep_species$ManureStable < 0)) {
      stop("Direct-excretion coefficients produced invalid regional/species values.")
    }

    INmandep <- INmandep_species %>%
      group_by(R) %>%
      summarise(
        ManureDirectPas = sum(ManureStable)*0.4/1000,
        .groups = "drop"
      ) %>% #t N
      rename(RegionCode = R) %>%
      mutate(
        SCENARIO = SCENARIOset,
        YEMF = livestock_change_time
      )

    # Keep the target-year livestock pattern for direct excretion. Sources in
    # cells without target-year pasture are redistributed within their region.
    livestock_grid_map <- MAP_GIJ %>%
      transmute(
        G = as.character(G),
        I = as.integer(as.character(lat)),
        J = as.integer(as.character(lon))
      ) %>%
      distinct(I, J, .keep_all = TRUE)
    if (anyDuplicated(livestock_grid_map[, c("I", "J")])) {
      stop("MAP_GIJ must contain at most one N-flow grid for each I/J cell.")
    }
    direct_excretion_source <- final_df %>%
      left_join(
        INmandep_species %>%
          select(R, slnum, RawManureMass, ManureStable),
        by = c("R", "slnum")
      ) %>%
      mutate(
        source_share = if_else(
          is.finite(RawManureMass) & RawManureMass > 0,
          (Weight*365/1000)/RawManureMass,
          0
        ),
        ManureDirectSource = source_share*ManureStable*0.4/1000
      ) %>%
      left_join(livestock_grid_map, by = c("I", "J")) %>%
      filter(!is.na(G)) %>%
      group_by(RegionCode = R, G) %>%
      summarise(
        ManureDirectSource = sum(ManureDirectSource, na.rm = TRUE),
        .groups = "drop"
      )

    # livdis already contains the future livestock trajectory. Applying the
    # AIM-Hub Agr_Pro_Liv/2015 ratio here would double-count that change.
    Manure_Stable <- final_df2 %>%
      transmute(
        RegionCode,
        SCENARIO = SCENARIOset,
        YEMF = livestock_change_time,
        ManureStable_Y = ManureStable
      )

    Manure_4 <- Manure_Stable %>%
      mutate(ManureStable_Y = ManureStable_Y*0.4) 

    Manure_6_A <- Manure_4 %>%
      filter(RegionCode %in% c("USA", "XE25", "XER", "TUR", "XOC", "JPN", "CAN", "XAF")) %>%
      mutate(
        ManureCrop = ManureStable_Y*0.66,
        ManureManagedPas = ManureStable_Y*0.34
      )

    Manure_6_B <- Manure_4 %>%
      filter(RegionCode %in% c("CHN", "IND", "XSE", "XSA", "BRA", "XLM", "CIS", "XME", "XNF")) %>%
      mutate(
        ManureCrop = ManureStable_Y*0.9,
        ManureManagedPas = ManureStable_Y*0.1
      )

    Manure_6 <- bind_rows(Manure_6_A, Manure_6_B) %>%
      select(
        RegionCode, SCENARIO, YEMF,
        ManureCrop, ManureManagedPas
      ) %>%
      mutate(YEMF = as.numeric(as.character(YEMF))) %>%
      left_join(
        INmandep,
        by = c("RegionCode", "SCENARIO", "YEMF")
      ) %>%
      mutate(
        ManureDirectPas = replace_na(ManureDirectPas, 0),
        ManurePas = ManureManagedPas + ManureDirectPas
      ) %>%
      select(
        RegionCode, SCENARIO, YEMF, ManureCrop,
        ManureManagedPas, ManureDirectPas, ManurePas
      ) %>%
      filter(as.character(SCENARIO) == SCENARIOset)
    if (anyDuplicated(Manure_6[, c("RegionCode", "YEMF")])) {
      stop("Scenario-specific regional manure input is not unique by region/year.")
    }

    VY_load_Crop <- VY_load2 %>%
      filter(
        i3 %in% c("PDRIR", "WHTIR", "GROIR", "OSDIR", "C_BIR", "PDRRF", "WHTRF", "GRORF", "OSDRF", "C_BRF", "OTH_A"),
        as.integer(i2) == as.integer(YEAR)
      )
    VY_load_Crop <- VY_load_Crop[, c(1,2,3,4,7)] %>%
      group_by(i1, i2, G) %>%
      summarise(LUAREA = sum(LUAREA, na.rm = TRUE), .groups = "drop") %>%
      ungroup()

    Sum_Cropland <- VY_load_Crop %>%
      group_by(i1, i2) %>%
      summarise(sum_LUAREA = sum(LUAREA, na.rm = TRUE), .groups = "drop")

    VY_load_Crop2 <- VY_load_Crop %>%
      left_join(Sum_Cropland, by = c("i1", "i2")) %>%
      mutate(
        LURATIO = if_else(
          is.finite(LUAREA) & is.finite(sum_LUAREA) & sum_LUAREA > 0,
          LUAREA/sum_LUAREA,
          0
        )
      )
    VY_load_Crop2 <- VY_load_Crop2[, c(1,2,3,6)] %>%
      rename(RegionCode = i1, YEMF = i2)

    VY_load_PAS <- VY_load2 %>%
      filter(i3 == "PAS", as.integer(i2) == as.integer(YEAR))
    VY_load_PAS <- VY_load_PAS[, c(1,2,4,7)] %>%
      group_by(i1, i2, G) %>%
      summarise(LUAREA = sum(LUAREA, na.rm = TRUE), .groups = "drop")

    Sum_Pasture <- VY_load_PAS %>%
      group_by(i1, i2) %>%
      summarise(sum_LUAREA = sum(LUAREA, na.rm = TRUE), .groups = "drop")

    VY_load_PAS2 <- VY_load_PAS %>%
      left_join(Sum_Pasture, by = c("i1", "i2")) %>%
      mutate(
        LURATIO = if_else(
          is.finite(LUAREA) & is.finite(sum_LUAREA) & sum_LUAREA > 0,
          LUAREA/sum_LUAREA,
          0
        )
      )
    VY_load_PAS2 <- VY_load_PAS2[, c(1,2,3,6)] %>%
      rename(RegionCode = i1, YEMF = i2) %>%
      mutate(
        RegionCode = as.character(RegionCode),
        YEMF = as.integer(as.character(YEMF)),
        G = as.character(G)
      )

    Manure_7_Crop <- VY_load_Crop2 %>%
      mutate(
        RegionCode = as.character(RegionCode),
        YEMF = as.integer(as.character(YEMF)),
        G = as.character(G)
      ) %>%
      left_join(
        Manure_6 %>% select(RegionCode, SCENARIO, YEMF, ManureCrop),
        by = c("RegionCode", "YEMF")
      ) %>%
      mutate(ManureCropGrid = ManureCrop*LURATIO/1000000) %>% #TgN/yr
      select(RegionCode, YEMF, G, SCENARIO, ManureCropGrid)

    direct_excretion_allocation <- nflow_allocate_direct_excretion(
      source = direct_excretion_source %>%
        transmute(RegionCode, G, tN = ManureDirectSource),
      regional_total = INmandep %>%
        transmute(RegionCode, YEMF, SCENARIO, tN = ManureDirectPas),
      pasture_allocation = VY_load_PAS2
    )
    Manure_7_Pas <- VY_load_PAS2 %>%
      left_join(
        Manure_6 %>%
          select(RegionCode, SCENARIO, YEMF, ManureManagedPas),
        by = c("RegionCode", "YEMF")
      ) %>%
      left_join(
        direct_excretion_allocation %>%
          select(
            RegionCode, YEMF, SCENARIO, G,
            ManureDirectSourceGrid = source_tN,
            ManureDirectRedistributedGrid = redistributed_tN,
            ManureDirectPasGrid_tN = tN
          ),
        by = c("RegionCode", "YEMF", "SCENARIO", "G")
      ) %>%
      mutate(
        ManureDirectSourceGrid = replace_na(ManureDirectSourceGrid, 0),
        ManureDirectRedistributedGrid =
          replace_na(ManureDirectRedistributedGrid, 0),
        ManureDirectPasGrid_tN = replace_na(ManureDirectPasGrid_tN, 0),
        ManureManagedPasGrid = ManureManagedPas*LURATIO/1000000,
        ManureDirectPasGrid = ManureDirectPasGrid_tN/1000000,
        ManurePasGrid = ManureManagedPasGrid + ManureDirectPasGrid
      ) %>%
      select(
        RegionCode, YEMF, G, SCENARIO,
        ManureManagedPasGrid, ManureDirectPasGrid,
        ManureDirectSourceGrid, ManureDirectRedistributedGrid,
        ManurePasGrid
      )

    nflow_manure_allocation_diagnostics <- Manure_6 %>%
      select(
        RegionCode, YEMF, SCENARIO,
        expected_managed_crop_tN = ManureCrop,
        expected_managed_pasture_tN = ManureManagedPas,
        expected_direct_pasture_tN = ManureDirectPas
      ) %>%
      left_join(
        Manure_7_Crop %>%
          group_by(RegionCode, YEMF, SCENARIO) %>%
          summarise(
            allocated_managed_crop_tN = sum(ManureCropGrid)*1000000,
            .groups = "drop"
          ),
        by = c("RegionCode", "YEMF", "SCENARIO")
      ) %>%
      left_join(
        Manure_7_Pas %>%
          group_by(RegionCode, YEMF, SCENARIO) %>%
          summarise(
            allocated_managed_pasture_tN =
              sum(ManureManagedPasGrid, na.rm = TRUE)*1000000,
            allocated_direct_pasture_tN =
              sum(ManureDirectPasGrid, na.rm = TRUE)*1000000,
            retained_direct_source_tN =
              sum(ManureDirectSourceGrid, na.rm = TRUE),
            redistributed_direct_tN =
              sum(ManureDirectRedistributedGrid, na.rm = TRUE),
            .groups = "drop"
          ),
        by = c("RegionCode", "YEMF", "SCENARIO")
      ) %>%
      mutate(
        managed_crop_residual_tN =
          allocated_managed_crop_tN - expected_managed_crop_tN,
        managed_pasture_residual_tN =
          allocated_managed_pasture_tN - expected_managed_pasture_tN,
        direct_pasture_residual_tN =
          allocated_direct_pasture_tN - expected_direct_pasture_tN
      )
    manure_balance_columns <- c(
      "managed_crop_residual_tN",
      "managed_pasture_residual_tN",
      "direct_pasture_residual_tN"
    )
    manure_balance_scale <- pmax(
      1,
      nflow_manure_allocation_diagnostics$expected_managed_crop_tN,
      nflow_manure_allocation_diagnostics$expected_managed_pasture_tN,
      nflow_manure_allocation_diagnostics$expected_direct_pasture_tN
    )
    invalid_manure_balance <- !complete.cases(
      nflow_manure_allocation_diagnostics[, manure_balance_columns]
    ) | apply(
      abs(nflow_manure_allocation_diagnostics[, manure_balance_columns]) >
        1e-9*manure_balance_scale,
      1,
      any
    )
    if (any(invalid_manure_balance)) {
      stop("Regional manure allocation failed its mass-balance check.")
    }

    Manure_7 <- Manure_7_Crop %>%
      full_join(Manure_7_Pas, by = c("RegionCode", "YEMF", "G", "SCENARIO")) %>%
      mutate(ManureCropGrid = ifelse(is.na(ManureCropGrid), 0, ManureCropGrid)) %>%
      mutate(ManurePasGrid = ifelse(is.na(ManurePasGrid), 0, ManurePasGrid)) %>%
      mutate(ManureGrid = ManureCropGrid + ManurePasGrid)
    Manure_7 <- Manure_7 %>%
      select(RegionCode, YEMF, G, SCENARIO, ManureGrid)

    INman <- Manure_7 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(INman = sum(ManureGrid), .groups = "drop")

    INmancrop <- Manure_7_Crop %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(INman = sum(ManureCropGrid), .groups = "drop")

    INmanpas <- Manure_7_Pas %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(INman = sum(ManurePasGrid), .groups = "drop")

    # Aggregate border-grid contributions before downstream joins.
    INmandis <- Manure_7 %>%
      group_by(YEMF, G, SCENARIO) %>%
      summarise(ManureGrid = sum(ManureGrid, na.rm = TRUE), .groups = "drop")
    INmancropdis <- Manure_7_Crop %>%
      group_by(YEMF, G, SCENARIO) %>%
      summarise(ManureCropGrid = sum(ManureCropGrid, na.rm = TRUE), .groups = "drop")
    INmanpasdis <- Manure_7_Pas %>%
      group_by(YEMF, G, SCENARIO) %>%
      summarise(ManurePasGrid = sum(ManurePasGrid, na.rm = TRUE), .groups = "drop")
    INmanmanagedpasdis <- Manure_7_Pas %>%
      group_by(YEMF, G, SCENARIO) %>%
      summarise(
        ManureManagedPasGrid = sum(ManureManagedPasGrid, na.rm = TRUE),
        .groups = "drop"
      )
    INmandirectpasdis <- Manure_7_Pas %>%
      group_by(YEMF, G, SCENARIO) %>%
      summarise(
        ManureDirectPasGrid = sum(ManureDirectPasGrid, na.rm = TRUE),
        .groups = "drop"
      )

#N deposition
    dry_deposition_file <- nflow_resolve_deposition_file(
      "../data", SCENARIOset, YEAR, "dry",
      deposition_prefix = SCENARIOset2
    )
    wet_deposition_file <- nflow_resolve_deposition_file(
      "../data", SCENARIOset, YEAR, "wet",
      deposition_prefix = SCENARIOset2
    )
    nflow_report_input_file(
      "GEOS-Chem dry deposition",
      dry_deposition_file,
      nflow_input_set
    )
    nflow_report_input_file(
      "GEOS-Chem wet deposition",
      wet_deposition_file,
      nflow_input_set
    )
    nc <- nc_open(dry_deposition_file) #mg/m2/year
    nc2 <- nc_open(wet_deposition_file) #mg/year/4x5grid
    ncdims <- names(nc$dim) #get netcdf dimensions
    timevar <- ncdims[which(ncdims %in% c("time", "Time", "datetime", "Datetime", "date", "Date"))[1]] #find time variable
    variablelist <- names(nc$var)
    vart <- ncvar_get(nc,timevar)
    ncdims2 <- names(nc2$dim) #get netcdf dimensions
    timevar2 <- ncdims2[which(ncdims2 %in% c("time", "Time", "datetime", "Datetime", "date", "Date"))[1]] #find time variable
    variablelist2 <- names(nc2$var)
    vart2 <- ncvar_get(nc2,timevar)
    lat <- 1:360
    lon <- 1:720
    outdf <- data.frame()
    varx <- as.list(variablelist)
    names(varx) <- as.vector(variablelist)
    varx2 <- as.list(variablelist2)
    names(varx2) <- as.vector(variablelist2)
        

      for (x in variablelist) {
        var_data <- ncvar_get(nc, x)
        }
        varx21 <- t(var_data[, , 1])
        varx22 <- t(var_data[, , 2])
        varx23 <- t(var_data[, , 3])
        varx24 <- t(var_data[, , 4])
        varx25 <- t(var_data[, , 5])
        varx26 <- t(var_data[, , 6])
        varx27 <- t(var_data[, , 7])
        varx28 <- t(var_data[, , 8])
        varx29 <- t(var_data[, , 9])
        varx210 <- t(var_data[, , 10])
        varx211 <- t(var_data[, , 11])
        varx212 <- t(var_data[, , 12])

        for (x in variablelist2) {
        var_data2 <- ncvar_get(nc2, x)
        }
        varx21b <- t(var_data2[, , 1])
        varx22b <- t(var_data2[, , 2])
        varx23b <- t(var_data2[, , 3])
        varx24b <- t(var_data2[, , 4])
        varx25b <- t(var_data2[, , 5])
        varx26b <- t(var_data2[, , 6])
        varx27b <- t(var_data2[, , 7])
        varx28b <- t(var_data2[, , 8])
        varx29b <- t(var_data2[, , 9])
        varx210b <- t(var_data2[, , 10])
        varx211b <- t(var_data2[, , 11])
        varx212b <- t(var_data2[, , 12])

    var_list <- list(varx21, varx22, varx23, varx24, varx25, varx26, varx27, varx28, varx29, varx210, varx211, varx212)
    var_list2 <- list(varx21b, varx22b, varx23b, varx24b, varx25b, varx26b, varx27b, varx28b, varx29b, varx210b, varx211b, varx212b)
    outdf1 <- do.call(rbind, lapply(1:12, function(i) {
      data.frame(
        sector = rep(x, nrow(var_list[[i]]) * ncol(var_list[[i]])),
        lat = rep(lat, each = ncol(var_list[[i]])),
        lon = rep(lon, times = nrow(var_list[[i]])),
        month = i,
        Value = as.vector(t(var_list[[i]]))
      )
    }))

    outdf2 <- do.call(rbind, lapply(1:12, function(i) {
      data.frame(
        sector = rep(x, nrow(var_list2[[i]]) * ncol(var_list2[[i]])),
        lat = rep(lat, each = ncol(var_list2[[i]])),
        lon = rep(lon, times = nrow(var_list2[[i]])),
        month = i,
        Value = as.vector(t(var_list2[[i]]))
      )
    })) 

    gridarea <- rgdx.param(data_prep,"GAIJ")
    colnames(gridarea)<-c("lat","lon","area")
    gridarea2 <- gridarea %>%
        mutate(across(c("lat", "lon"), as.numeric))

    merged_data1a <- left_join(outdf1, gridarea2, by=c("lat", "lon"))
    merged_data1b <- left_join(outdf2, gridarea2, by=c("lat", "lon"))
    merged_data2a <- merged_data1a %>%
      group_by(sector, lat, lon, area) %>%
      summarise(Value = sum(Value)/12) %>%
      mutate(N_deposition1 = Value*area/100000000) %>% #Tg/year
      mutate(i2 = as.integer(YEAR)) #Substitute variable

    merged_data2b <- merged_data1b %>%
      group_by(sector, lat, lon, area) %>%
      summarise(Value = sum(Value)/12) %>%
      mutate(N_deposition2 = Value/80000000000000000) %>% #Tg/year
      mutate(i2 = as.integer(YEAR)) #Substitute variable

    merged_data2 <- merged_data2a %>%
      left_join(merged_data2b, c("sector", "lat", "lon", "area", "i2")) %>%
      mutate(N_deposition = N_deposition1+N_deposition2)

    merged_data3 <- merged_data2[, c("lat", "lon", "N_deposition","i2")] 

    VY_load3 <- VY_load2 %>%
      left_join(merged_data3, c("lat","lon","i2"))

    VY_load4 <- VY_load3[,c("i1","i2","i3","GA","LUAREA","lat","lon","N_deposition")]

    LUGRIDCROP <- VY_load4 %>%
      filter(i3 %in% c("PDRIR", "WHTIR", "GROIR", "OSDIR", "C_BIR", "PDRRF", "WHTRF", "GRORF", "OSDRF", "C_BRF", "OTH_A")) %>%
      filter(i2 == YEAR) %>% #Year
      group_by(i1, i2, lat, lon, N_deposition, GA) %>%
      summarise(sum_LUAREA = sum(LUAREA)) %>%
      mutate(N_deposition_Crop = N_deposition*sum_LUAREA/(GA*1000)) %>%  #Tg/year
      filter(!is.na(N_deposition))

    LUGRIDPAS <- VY_load4 %>%
      filter(i3 %in% c("PAS")) %>%
      filter(i2 == YEAR) %>% #Year
      group_by(i1, i2, lat, lon, N_deposition, GA) %>%
      summarise(sum_LUAREA = sum(LUAREA)) %>%
      mutate(N_deposition_Pas = N_deposition*sum_LUAREA/(GA*1000)) %>% #TgN/year
      filter(!is.na(N_deposition))

    LUGRIDTOTAL <- LUGRIDCROP %>%
    left_join(LUGRIDPAS, by = c("i1","i2","lat","lon"))
    LUGRIDTOTAL <- LUGRIDTOTAL[,c(1,2,3,4,8,12)]

    INdep <- LUGRIDTOTAL %>%
      group_by(i2) %>%
      mutate(
        INdepcrop = sum(N_deposition_Crop, na.rm = TRUE), INdeppas = sum(N_deposition_Pas, na.rm = TRUE)
      ) %>%
      ungroup() %>%
      mutate(INdep = INdepcrop+INdeppas)

    MAP_GIJ <- MAP_GIJ %>%
      mutate(
        lat = as.numeric(as.character(lat)),
        lon = as.numeric(as.character(lon))
      ) %>%
      mutate(lat = round(lat, 1), lon = round(lon, 1))


#INdepdis <- INdep[, c(2,3,4,5,6)] %>% 
 # left_join(MAP_GIJ, by = c("lat", "lon")) %>% 
  #rename(YEMF = i2) %>% 
  #mutate(N_deposition_grid = N_deposition_Crop+N_deposition_Pas) 
#INdepdis <- INdepdis[, c(1,6,7)] %>% 
 # mutate(N_deposition_grid = ifelse(is.na(N_deposition_grid), 0, N_deposition_grid))



      INdepdis <- INdep[, c(2,3,4,5,6)] %>% 
        left_join(MAP_GIJ, by = c("lat", "lon")) %>% 
        rename(YEMF = i2) %>% 
        mutate(
          N_deposition_Crop = ifelse(is.na(N_deposition_Crop), 0, N_deposition_Crop),
          N_deposition_Pas  = ifelse(is.na(N_deposition_Pas), 0, N_deposition_Pas),
          N_deposition_grid = N_deposition_Crop + N_deposition_Pas
        ) %>%
        group_by(YEMF, G) %>%
        summarise(
          N_deposition_grid = sum(N_deposition_grid, na.rm = TRUE),
          .groups = "drop"
        )

    INdepcropdis <- INdep[, c(2,3,4,5)] %>%
      left_join(MAP_GIJ, by = c("lat", "lon")) %>%
      rename(YEMF = i2) %>%
      group_by(YEMF, G) %>%
      summarise(
        N_deposition_Crop = sum(N_deposition_Crop, na.rm = TRUE),
        .groups = "drop"
      )

    INdeppasdis <- INdep[, c(2,3,4,6)] %>%
      left_join(MAP_GIJ, by = c("lat", "lon")) %>%
      rename(YEMF = i2) %>%
      group_by(YEMF, G) %>%
      summarise(
        N_deposition_Pas = sum(N_deposition_Pas, na.rm = TRUE),
        .groups = "drop"
      )

    rm(list = ls(pattern = "^varx"))

#N fixation
    VY_load5 <- VY_load4[, c("i1", "i2", "i3", "LUAREA", "lat", "lon")]
    LUGRID1 <- VY_load5 %>%
      filter(i3 %in% c("PDRIR")) %>%
      mutate(N_fix1 = LUAREA*25/1000000000) %>% #TgN/year
      group_by(i1, i2, lat, lon) %>%
      summarise(N_fix_A = sum(N_fix1))

    LUGRID2 <- VY_load5 %>%
      filter(i3 %in% c("OSDIR", "OSDRF")) %>%
      mutate(N_fix2 = LUAREA*60/1000000000) %>% #TgN/year
      group_by(i1, i2, lat, lon) %>%
      summarise(N_fix_B = sum(N_fix2))

    LUGRID3 <- VY_load5 %>%
      filter(i3 %in% c("WHTIR", "GROIR", "PDRRF", "WHTRF", "GRORF", "OTH_A")) %>%
      mutate(N_fix3 = LUAREA*12/1000000000) %>% #TgN/year
      group_by(i1, i2, lat, lon) %>%
      summarise(N_fix_C = sum(N_fix3))

    LUGRID4 <- VY_load5 %>%
      filter(i3 %in% c("PAS")) %>%
      mutate(N_fix4 = LUAREA*5/1000000000) %>% #TgN/year
      group_by(i1, i2, lat, lon) %>%
      summarise(N_fix_D = sum(N_fix4))

    NFIXCROP0 <- LUGRID1 %>%
      full_join(LUGRID2, c("i1", "i2", "lat", "lon")) %>%
      full_join(LUGRID3, c("i1", "i2", "lat", "lon")) %>%
      mutate(N_fix = N_fix_A+N_fix_B+N_fix_C)
    NFIXCROP0 <- nflow_replace_numeric_na(NFIXCROP0)
    NFIXCROP <- NFIXCROP0[, c("i1", "i2", "lat", "lon", "N_fix")] %>%
      rename(N_fix_crop = N_fix)

    NFIXPAS <- LUGRID4[, c("i1", "i2", "lat", "lon", "N_fix_D")] %>%
      rename(N_fix_pas = N_fix_D)

    NFIXTOTAL <- NFIXCROP %>%
    full_join(NFIXPAS, by = c("i1","i2","lat","lon"))
    NFIXTOTAL <- nflow_replace_numeric_na(NFIXTOTAL)

    INfix <- NFIXTOTAL %>%
      group_by(i2) %>%
      summarise(
        N_fix_crop = sum(N_fix_crop, na.rm = TRUE), N_fix_pas = sum(N_fix_pas, na.rm = TRUE)
      ) %>%
      ungroup() %>%
      mutate(INfix = N_fix_crop+N_fix_pas)

    INfixCropandPas <- NFIXTOTAL %>%
      group_by(i2) %>%
      summarise(
        N_fix_crop = sum(N_fix_crop, na.rm = TRUE), N_fix_pas = sum(N_fix_pas, na.rm = TRUE)
      ) %>%
      ungroup()

    INfixdis <- NFIXTOTAL %>%
      mutate(N_fix = N_fix_crop+N_fix_pas) %>%
      left_join(MAP_GIJ, by = c("lat", "lon")) %>%
      transmute(YEMF = i2, G, N_fix = replace_na(N_fix, 0)) %>%
      group_by(YEMF, G) %>%
      summarise(N_fix = sum(N_fix, na.rm = TRUE), .groups = "drop")

    INfixcropdis <- NFIXCROP %>%
      left_join(MAP_GIJ, by = c("lat", "lon")) %>%
      transmute(YEMF = i2, G, N_fix_crop = replace_na(N_fix_crop, 0)) %>%
      group_by(YEMF, G) %>%
      summarise(N_fix_crop = sum(N_fix_crop, na.rm = TRUE), .groups = "drop")

    INfixpasdis <- NFIXPAS %>%
      left_join(MAP_GIJ, by = c("lat", "lon")) %>%
      transmute(YEMF = i2, G, N_fix_pas = replace_na(N_fix_pas, 0)) %>%
      group_by(YEMF, G) %>%
      summarise(N_fix_pas = sum(N_fix_pas, na.rm = TRUE), .groups = "drop")

#Residue output
    ResidueN_by_Crop <- yieldgrid_save_combined[, c(1,2,4,6,8,10,12,14,15)] %>% #t
      mutate(ALL_Yield_PDR = ALL_Yield_PDR*1.4*9.05*0.85/1000000000,
      ALL_Yield_WHT = ALL_Yield_WHT*1.3*9.58*0.865/1000000000,
      ALL_Yield_C_B = ALL_Yield_C_B*1.6*2*0.372/1000000000,
      ALL_Yield_GRO = ALL_Yield_GRO*1.2*9.61*0.86/1000000000,
      ALL_Yield_OSD = ALL_Yield_OSD*1.5*15.95*0.8855/1000000000,
      ALL_Yield_OTH_A = ALL_Yield_OTH_A*2.89*0.4*0.876/1000000000) %>% #TgN
      filter(as.integer(as.character(Year)) == as.integer(YEAR))

    ResidueN_by_Crop2 <- ResidueN_by_Crop

    Rate_df2 <- Rate_df %>%
      filter(SCENARIO == SCENARIOset) #Scenario
    Rate_df2$YEMF <- as.numeric(as.character(Rate_df2$YEMF))
    Rate_df2$Ratio <- as.numeric(as.character(Rate_df2$Ratio)) 
    Rate_df2 <- Rate_df2 %>%
      rename(R = Ratio, RegionCode = REMF)
    Rate_df3 <- Rate_df2 %>%
      rename(Year = YEMF)

    OUTres <- ResidueN_by_Crop2 %>%
      mutate(ALL_Yield_Total = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT) %>%
      rename(YEMF = Year) %>%
      left_join(Rate_df2, by = c("YEMF", "RegionCode")) %>%
      mutate(ALL_Yield_Total = ALL_Yield_Total*R) %>%
      group_by(YEMF) %>%
      summarise(OUTres = sum(ALL_Yield_Total)) %>%
      rename(Year = YEMF)

    OUTresdis <- ResidueN_by_Crop2 %>%
      mutate(OUTresgrid = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT)%>%
      rename(YEMF = Year) %>%
      left_join(Rate_df2, by = c("YEMF", "RegionCode")) %>%
      mutate(OUTresgrid = OUTresgrid*R) %>%
      group_by(G, YEMF) %>%
      summarise(OUTresgrid = sum(OUTresgrid, na.rm = TRUE), .groups = "drop")
    
    

#Reuse Residue to Fertilizer
    INferex <- ResidueN_by_Crop %>%
      mutate(ALL_Yield_Total = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT) %>%
      mutate(INfer_EX = case_when(
        RegionCode %in% c("USA", "XE25", "XER", "TUR", "XOC", "JPN", "CAN", "XAF")~ ALL_Yield_Total * 0.65,
        RegionCode %in% c("CHN", "IND", "XSE", "XSA", "BRA", "XLM", "CIS", "XME", "XNF")~ ALL_Yield_Total * 0.50)) %>%
    left_join(Rate_df3, by = c("Year", "RegionCode")) %>%
         mutate(INfer_EX = INfer_EX*R) %>%
      group_by(Year) %>%
      summarise(INfer_EX = sum(INfer_EX)) %>%
      rename(YEMF = Year) %>%
      left_join(INfer, by = "YEMF") %>%
      mutate(INfer = INfer + INfer_EX)

    INfer <- INferex

    INfercropex <- ResidueN_by_Crop %>%
      mutate(ALL_Yield_Total = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT) %>%
      mutate(INfer_EX = case_when(
        RegionCode %in% c("USA", "XE25", "XER", "TUR", "XOC", "JPN", "CAN", "XAF")~ ALL_Yield_Total * 0.65,
        RegionCode %in% c("CHN", "IND", "XSE", "XSA", "BRA", "XLM", "CIS", "XME", "XNF")~ ALL_Yield_Total * 0.50)) %>%
      left_join(Rate_df3, by = c("Year", "RegionCode")) %>%
         mutate(INfer_EX = INfer_EX*R) %>%
      group_by(Year) %>%
      summarise(INfer_EX = sum(INfer_EX)) %>%
      rename(YEMF = Year) %>%
      left_join(INfercrop, by = "YEMF") %>%
      mutate(INfercrop = INfercrop + INfer_EX)

    INfercrop <- INfercropex

    # Aggregate returned crop-residue N before adding it to fertilizer. Border
    # grids can have multiple regional rows, while fertilizer is already one
    # row per grid-year; joining first would repeat the fertilizer value.
    residue_reuse_grid <- ResidueN_by_Crop %>%
      mutate(ALL_Yield_Total = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT) %>%
      mutate(INfer_EX = case_when(
        RegionCode %in% c("USA", "XE25", "XER", "TUR", "XOC", "JPN", "CAN", "XAF")~ ALL_Yield_Total * 0.65,
        RegionCode %in% c("CHN", "IND", "XSE", "XSA", "BRA", "XLM", "CIS", "XME", "XNF")~ ALL_Yield_Total * 0.50)) %>%
      left_join(Rate_df3, by = c("Year", "RegionCode")) %>%
      mutate(INfer_EX = INfer_EX*R) %>%
      rename(YEMF = Year) %>%
      group_by(G, YEMF) %>%
      summarise(INfer_EX = sum(INfer_EX, na.rm = TRUE), .groups = "drop")

    INferdis <- INferdis %>%
      left_join(residue_reuse_grid, by = c("G", "YEMF")) %>%
      mutate(
        INfer_EX = replace_na(INfer_EX, 0),
        Fert_Use_Grid = Fert_Use_Grid + INfer_EX
      ) %>%
      select(G, YEMF, SCENARIO, Fert_Use_Grid)

    INfercropdis <- INfercropdis %>%
      left_join(residue_reuse_grid, by = c("G", "YEMF")) %>%
      mutate(
        INfer_EX = replace_na(INfer_EX, 0),
        Fert_Use_Grid = Fert_Use_Grid + INfer_EX
      ) %>%
      select(G, YEMF, SCENARIO, Fert_Use_Grid)

    # Production-based cropland recovery, before any input-dependent limiter.
    # Use this same grid for estimating fertilizer and for the later outputs.
    Crop_N <- yieldgrid_save_combined[, c(1,2,4,6,8,10,12,14,15)] %>% #t
      mutate(ALL_Yield_PDR = ALL_Yield_PDR*12.44*0.85/1000000000,
      ALL_Yield_WHT = ALL_Yield_WHT*20.69*0.865/1000000000,
      ALL_Yield_C_B = ALL_Yield_C_B*3.52*0.372/1000000000,
      ALL_Yield_GRO = ALL_Yield_GRO*13.12*0.86/1000000000,
      ALL_Yield_OSD = ALL_Yield_OSD*40.9*0.8855/1000000000,
      ALL_Yield_OTH_A = ALL_Yield_OTH_A*2.81*0.876/1000000000) %>% #TgN
      filter(as.integer(as.character(Year)) == as.integer(YEAR))

    OUTcropcropdis <- Crop_N %>%
      rename(YEMF = Year)
    OUTcropcropdis <- nflow_replace_numeric_na(OUTcropcropdis)
    OUTcropcropdis <- OUTcropcropdis %>%
      mutate(CropN = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT) %>%
      select(RegionCode, G, YEMF, CropN)
    OUTcropcropdis <- OUTcropcropdis %>%
      left_join(Rate_df2, by = c("YEMF", "RegionCode")) %>%
      mutate(CropN = CropN*R) %>%
      group_by(G, YEMF) %>%
      summarise(CropN = sum(CropN, na.rm = TRUE), .groups = "drop")

    # The scenario runner supplies this switch only for the optional method.
    # Set fertilizer before gas partitioning, pasture recovery and leaching.
    if (isTRUE(get0("NFLOW_USE_NUE2010_FERT", envir = environment(), inherits = FALSE))) {
      nflow_set_nue2010_fertilizer(environment(), as.integer(YEAR), SCENARIOset, OUTcropcropdis)
    }

#Gas output
    #socref <- rast("../data/socref.tif")

    #target_res <- rast(ext = ext(socref), resolution = c(0.5, 0.5), crs = crs(socref))
    #resampled_image <- resample(socref, target_res, method = "average")
      
    #resampled_df <- as.data.frame(resampled_image, xy = TRUE, na.rm = TRUE)
    #colnames(resampled_df) <- c("x", "y", "SOC")
      
    #resampled_df$J <- (resampled_df$x + 179.75) / 0.5 + 1
    #resampled_df$I <- (89.75 - resampled_df$y) / 0.5 + 1.04406

    load("../data/resampled_df.rdat")
    resampled_df2 <- resampled_df[, c(4, 5, 3)] %>%
      rename(lat = I) %>%
      rename(lon = J) %>%
      mutate(lat = round(lat, 1), lon = round(lon, 1)) %>%
      left_join(MAP_GIJ, by = c("lat", "lon"))
    resampled_df2 <- resampled_df2[, c(3,4)]

    VY_load_CropPas <- VY_load2 %>%
      filter(i3 %in% c("PDRIR", "WHTIR", "GROIR", "OSDIR", "C_BIR", "PDRRF", "WHTRF", "GRORF", "OSDRF", "C_BRF", "OTH_A", "PAS")) %>%
      group_by(G, i2) %>%
      summarise(LUAREA = sum(LUAREA)) %>%
      rename(GA = LUAREA, YEMF = i2)

    SOC_Fert <- INferdis %>%
      left_join(resampled_df2, by = "G") %>%
      left_join(VY_load_CropPas, by = c("G", "YEMF")) 
      
    SOC_Fert <- SOC_Fert  %>%
      full_join(INmandis, by = c("G", "YEMF", "SCENARIO"))
    SOC_Fert <- nflow_replace_numeric_na(SOC_Fert)
    SOC_Fert <- SOC_Fert %>%
      mutate(Fert_Use_Grid = ((Fert_Use_Grid+ManureGrid)*1000000000)/(GA)) %>% #kgN/ha
      mutate(SOC = (SOC/1.6)*100/3000)  #% #1.6g/cm3
    SOC_Fert <- SOC_Fert[, c(1,2,3,4,5,6)]

    SOC_Fertcrop <- INfercropdis %>%
      left_join(resampled_df2, by = "G") %>%
      left_join(VY_load_CropPas, by = c( "G", "YEMF")) %>%
      full_join(INmancropdis, by = c("G", "YEMF", "SCENARIO"))
    SOC_Fertcrop <- nflow_replace_numeric_na(SOC_Fertcrop)
    SOC_Fertcrop <- SOC_Fertcrop %>%
      mutate(Fert_Use_Grid = ((Fert_Use_Grid+ManureCropGrid)*1000000000)/(GA)) %>% #kgN/ha
      mutate(SOC = (SOC/1.6)*100/3000)  #% #1.6g/cm3
    SOC_Fertcrop <- SOC_Fertcrop[, c(1,2,3,4,5,6)]


    SOC_Fertpas <- INferpasdis %>%
      left_join(resampled_df2, by = "G") %>%
      left_join(VY_load_CropPas, by = c("G", "YEMF")) %>%
      full_join(INmanpasdis, by = c("G", "YEMF", "SCENARIO"))
    SOC_Fertpas <- nflow_replace_numeric_na(SOC_Fertpas)
    SOC_Fertpas <- SOC_Fertpas %>%
      mutate(Fert_Use_Grid = ((Fert_Use_Grid+ManurePasGrid)*1000000000)/(GA)) %>% #kgN/ha
      mutate(SOC = (SOC/1.6)*100/3000)  #% #1.6g/cm3
    SOC_Fertpas <- SOC_Fertpas[, c(1,2,3,4,5,6)]


    PRECTOT <- nc_open("../data/0505PRECTOT_test.nc4") #mg/m2/year
    ncdims_P <- names(PRECTOT$dim) #get netcdf dimensions
    timevar_P <- ncdims_P[which(ncdims_P %in% c("time", "Time", "datetime", "Datetime", "date", "Date"))[1]] #find time variable
    variablelist_P <- names(PRECTOT$var)
    vart_P <- ncvar_get(PRECTOT,timevar_P)
    outdf <- data.frame()
    varx_P <- as.list(variablelist_P)
    names(varx_P) <- as.vector(variablelist_P)

    for (x in variablelist_P) {
        var_data_P <- ncvar_get(PRECTOT, x)
        }
        varx1P <- t(var_data_P[, , 1])
        varx2P <- t(var_data_P[, , 2])
        varx3P <- t(var_data_P[, , 3])
        varx4P <- t(var_data_P[, , 4])
        varx5P <- t(var_data_P[, , 5])
        varx6P <- t(var_data_P[, , 6])
        varx7P <- t(var_data_P[, , 7])
        varx8P <- t(var_data_P[, , 8])
        varx9P <- t(var_data_P[, , 9])
        varx10P <- t(var_data_P[, , 10])
        varx11P <- t(var_data_P[, , 11])
        varx12P <- t(var_data_P[, , 12])

    var_list_P <- list(varx1P, varx2P, varx3P, varx4P, varx5P, varx6P, varx7P, varx8P, varx9P, varx10P, varx11P, varx12P)
    outdf_P <- do.call(rbind, lapply(1:12, function(i) {
      data.frame(
        sector = rep(x, nrow(var_list_P[[i]]) * ncol(var_list_P[[i]])),
        lat = rep(lat, each = ncol(var_list_P[[i]])),
        lon = rep(lon, times = nrow(var_list_P[[i]])),
        month = i,
        Value = as.vector(t(var_list_P[[i]]))
      )
    }))

    outdf2_P <- outdf_P %>%
      group_by(lat, lon) %>%
      summarise(Value = sum(Value)) %>%
      mutate(lat = round(lat, 1), lon = round(lon, 1)) %>%
      left_join(MAP_GIJ, by = c("lat", "lon"))
    outdf2_P <- outdf2_P[, c(3,4)]

    SOC_Fert_P <- SOC_Fert %>%
      left_join(outdf2_P, by = "G") %>%
      rename(PREC = Value) %>%
      mutate(PREC = PREC) #mm/year

    SOC_Fertcrop_P <- SOC_Fertcrop %>%
      left_join(outdf2_P, by = "G") %>%
      rename(PREC = Value) %>%
      mutate(PREC = PREC) #mm/year

    SOC_Fertpas_P <- SOC_Fertpas %>%
      left_join(outdf2_P, by = "G") %>%
      rename(PREC = Value) %>%
      mutate(PREC = PREC) #mm/year

    OUTgasdis <- SOC_Fert_P %>%
      mutate(OUTgasgrid = ((0.025+0.000855*PREC+0.01725*Fert_Use_Grid+0.117*SOC)+(0.025+0.000855*PREC+0.01725*Fert_Use_Grid+0.117*SOC)*(14/8)+0.113*Fert_Use_Grid)*GA/1000000000) #TgN/year
    OUTgasdis <- OUTgasdis[, c(1,2,3,8)]
    OUTgasdis <- nflow_replace_numeric_na(OUTgasdis)

    OUTgascropdis <- SOC_Fertcrop_P %>%
      full_join(SOC_Fertpas_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgascropdis <- nflow_replace_numeric_na(OUTgascropdis)
    OUTgascropdis <- OUTgascropdis %>%
      mutate(OUTgascropgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)
      +((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)*(14/8)+0.113*Fert_Use_Grid.x)*GA/1000000000) #TgN/year
    OUTgascropdis <- OUTgascropdis[, c(1,2,3,9)]
    OUTgascropdis <- nflow_replace_numeric_na(OUTgascropdis)

    OUTgaspasdis <- SOC_Fertpas_P %>%
      full_join(SOC_Fertcrop_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgaspasdis <- nflow_replace_numeric_na(OUTgaspasdis)
    OUTgaspasdis <- OUTgaspasdis  %>%
      mutate(OUTgaspasgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)
      +((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)*(14/8)+0.113*Fert_Use_Grid.x)*GA/1000000000) #TgN/year
    OUTgaspasdis <- OUTgaspasdis[, c(1,2,3,9)]
    OUTgaspasdis <- nflow_replace_numeric_na(OUTgaspasdis)

    OUTgas <- OUTgasdis %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgas = sum(OUTgasgrid, na.rm = TRUE))

    OUTgascrop <- OUTgascropdis %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgascrop = sum(OUTgascropgrid, na.rm = TRUE))

    OUTgaspas <- OUTgaspasdis %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgaspas = sum(OUTgaspasgrid, na.rm = TRUE))


    OUTgasdis_NOx <- SOC_Fert_P %>%
      mutate(OUTgasgrid = ((0.025+0.000855*PREC+0.01725*Fert_Use_Grid+0.117*SOC))*GA/1000000000) #TgN/year
    OUTgasdis_NOx <- OUTgasdis_NOx[, c(1,2,3,8)]
    OUTgasdis_NOx <- nflow_replace_numeric_na(OUTgasdis_NOx)

    OUTgascropdis_NOx <- SOC_Fertcrop_P %>%
      full_join(SOC_Fertpas_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgascropdis_NOx <- nflow_replace_numeric_na(OUTgascropdis_NOx)
    OUTgascropdis_NOx <- OUTgascropdis_NOx %>%
      mutate(OUTgascropgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x))*GA/1000000000) #TgN/year
    OUTgascropdis_NOx <- OUTgascropdis_NOx[, c(1,2,3,9)]
    OUTgascropdis_NOx <- nflow_replace_numeric_na(OUTgascropdis_NOx)

    OUTgaspasdis_NOx <- SOC_Fertpas_P %>%
      full_join(SOC_Fertcrop_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgaspasdis_NOx <- nflow_replace_numeric_na(OUTgaspasdis_NOx)
    OUTgaspasdis_NOx <- OUTgaspasdis_NOx  %>%
      mutate(OUTgaspasgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x))*GA/1000000000) #TgN/year
    OUTgaspasdis_NOx <- OUTgaspasdis_NOx[, c(1,2,3,9)]
    OUTgaspasdis_NOx <- nflow_replace_numeric_na(OUTgaspasdis_NOx)

    OUTgas_NOx <- OUTgasdis_NOx %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgas = sum(OUTgasgrid, na.rm = TRUE))

    OUTgascrop_NOx <- OUTgascropdis_NOx %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgascrop = sum(OUTgascropgrid, na.rm = TRUE))

    OUTgaspas_NOx <- OUTgaspasdis_NOx %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgaspas = sum(OUTgaspasgrid, na.rm = TRUE))

    OUTgasdis_NH3 <- SOC_Fert_P %>%
      mutate(OUTgasgrid = ((0.113*Fert_Use_Grid))*GA/1000000000) #TgN/year
    OUTgasdis_NH3 <- OUTgasdis_NH3[, c(1,2,3,8)]
    OUTgasdis_NH3 <- nflow_replace_numeric_na(OUTgasdis_NH3)

    OUTgascropdis_NH3 <- SOC_Fertcrop_P %>%
      full_join(SOC_Fertpas_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgascropdis_NH3 <- nflow_replace_numeric_na(OUTgascropdis_NH3)
    OUTgascropdis_NH3 <- OUTgascropdis_NH3 %>%
      mutate(OUTgascropgrid = ((0.113*Fert_Use_Grid.x))*GA/1000000000) #TgN/year
    OUTgascropdis_NH3 <- OUTgascropdis_NH3[, c(1,2,3,9)]
    OUTgascropdis_NH3 <- nflow_replace_numeric_na(OUTgascropdis_NH3)

    OUTgaspasdis_NH3 <- SOC_Fertpas_P %>%
      full_join(SOC_Fertcrop_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgaspasdis_NH3 <- nflow_replace_numeric_na(OUTgaspasdis_NH3)
    OUTgaspasdis_NH3 <- OUTgaspasdis_NH3  %>%
      mutate(OUTgaspasgrid = ((0.113*Fert_Use_Grid.x)*GA/1000000000)) #TgN/year
    OUTgaspasdis_NH3 <- OUTgaspasdis_NH3[, c(1,2,3,9)]
    OUTgaspasdis_NH3 <- nflow_replace_numeric_na(OUTgaspasdis_NH3)

    OUTgas_NH3 <- OUTgasdis_NH3 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgas = sum(OUTgasgrid, na.rm = TRUE))

    OUTgascrop_NH3 <- OUTgascropdis_NH3 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgascrop = sum(OUTgascropgrid, na.rm = TRUE))

    OUTgaspas_NH3 <- OUTgaspasdis_NH3 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgaspas = sum(OUTgaspasgrid, na.rm = TRUE))

    OUTgasdis_N2 <- SOC_Fert_P %>%
      mutate(OUTgasgrid = ((0.025+0.000855*PREC+0.01725*Fert_Use_Grid+0.117*SOC)*(14/8))*GA/1000000000) #TgN/year
    OUTgasdis_N2 <- OUTgasdis_N2[, c(1,2,3,8)]
    OUTgasdis_N2 <- nflow_replace_numeric_na(OUTgasdis_N2)

    OUTgascropdis_N2 <- SOC_Fertcrop_P %>%
      full_join(SOC_Fertpas_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgascropdis_N2 <- nflow_replace_numeric_na(OUTgascropdis_N2)
    OUTgascropdis_N2 <- OUTgascropdis_N2 %>%
      mutate(OUTgascropgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)*(14/8))*GA/1000000000) #TgN/year
    OUTgascropdis_N2 <- OUTgascropdis_N2[, c(1,2,3,9)]
    OUTgascropdis_N2 <- nflow_replace_numeric_na(OUTgascropdis_N2)

    OUTgaspasdis_N2 <- SOC_Fertpas_P %>%
      full_join(SOC_Fertcrop_P, by = c("YEMF", "G", "SCENARIO", "SOC", "GA", "PREC")) 
    OUTgaspasdis_N2 <- nflow_replace_numeric_na(OUTgaspasdis_N2)
    OUTgaspasdis_N2 <- OUTgaspasdis_N2  %>%
      mutate(OUTgaspasgrid = (((0.025+0.000855*PREC+0.117*SOC)*(Fert_Use_Grid.x/(Fert_Use_Grid.x+Fert_Use_Grid.y))+0.01725*Fert_Use_Grid.x)*(14/8))*GA/1000000000) #TgN/year
    OUTgaspasdis_N2 <- OUTgaspasdis_N2[, c(1,2,3,9)]
    OUTgaspasdis_N2 <- nflow_replace_numeric_na(OUTgaspasdis_N2)

    OUTgas_N2 <- OUTgasdis_N2 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgas = sum(OUTgasgrid, na.rm = TRUE))

    OUTgascrop_N2 <- OUTgascropdis_N2 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgascrop = sum(OUTgascropgrid, na.rm = TRUE))

    OUTgaspas_N2 <- OUTgaspasdis_N2 %>%
      group_by(YEMF, SCENARIO) %>%
      summarise(OUTgaspas = sum(OUTgaspasgrid, na.rm = TRUE))


    #Scenario
    INferdis <- INferdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    INferdis <- INferdis[, c(1,2,4)]

    INfercropdis <- INfercropdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    INfercropdis <- INfercropdis[, c(1,2,4)]

    INferpasdis <- INferpasdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    INferpasdis <- INferpasdis[, c(1,2,4)]

    INmandis <- INmandis %>%
      filter(SCENARIO %in% SCENARIOset) #scenario
    INmandis <- INmandis[, c(1,2,4)]

    INmancropdis <- INmancropdis %>%
      filter(SCENARIO %in% SCENARIOset) #scenario
    INmancropdis <- INmancropdis[, c(1,2,4)]

    INmanpasdis <- INmanpasdis %>%
      filter(SCENARIO %in% SCENARIOset) #scenario
    INmanpasdis <- INmanpasdis[, c(1,2,4)]

    OUTgasdis <- OUTgasdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    OUTgasdis <- OUTgasdis[, c(1,2,4)]

    OUTgaspasdis <- OUTgaspasdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    OUTgaspasdis <- OUTgaspasdis[, c(1,2,4)]

    OUTgascropdis <- OUTgascropdis %>%
      filter(
        SCENARIO %in% SCENARIOset,
        as.integer(YEMF) == as.integer(YEAR)
      ) #scenario and model year
    OUTgascropdis <- OUTgascropdis[, c(1,2,4)]
    nflow_assert_unique_keys(OUTgasdis, c("YEMF", "G"), "Total gaseous-loss grid output")
    nflow_assert_unique_keys(OUTgascropdis, c("YEMF", "G"), "Cropland gaseous-loss grid output")
    nflow_assert_unique_keys(OUTgaspasdis, c("YEMF", "G"), "Pasture gaseous-loss grid output")

    INdepdis$YEMF <- as.integer(YEAR) #Substitute variable
    INfixdis <- INfixdis %>%
      filter(as.integer(YEMF) == as.integer(YEAR))
    INfixcropdis <- INfixcropdis %>%
      filter(as.integer(YEMF) == as.integer(YEAR))
    INfixpasdis <- INfixpasdis %>%
      filter(as.integer(YEMF) == as.integer(YEAR))
    nflow_assert_unique_keys(INferdis, c("YEMF", "G"), "Synthetic fertilizer grid input")
    nflow_assert_unique_keys(INmandis, c("YEMF", "G"), "Manure grid input")
    nflow_assert_unique_keys(INdepdis, c("YEMF", "G"), "N-deposition grid input")
    nflow_assert_unique_keys(INfixdis, c("YEMF", "G"), "N-fixation grid input")
    Inputdis <- INferdis %>%
      full_join(INmandis, by = c("YEMF", "G")) %>%
      full_join(INdepdis, by = c("YEMF", "G")) %>%
      full_join(INfixdis, by = c("YEMF", "G"))
    Inputdis <- nflow_replace_numeric_na(Inputdis)
    Inputdis <- Inputdis %>%
      mutate(Input = Fert_Use_Grid+ManureGrid+N_deposition_grid+N_fix)
    Inputdis <- Inputdis[, c(1,2,7)]

    INdeppasdis <- nflow_replace_numeric_na(INdeppasdis)

    nflow_assert_unique_keys(INferpasdis, c("YEMF", "G"), "Pasture fertilizer grid input")
    nflow_assert_unique_keys(INmanpasdis, c("YEMF", "G"), "Pasture manure grid input")
    nflow_assert_unique_keys(INdeppasdis, c("YEMF", "G"), "Pasture N-deposition grid input")
    nflow_assert_unique_keys(INfixpasdis, c("YEMF", "G"), "Pasture N-fixation grid input")
    Inputpasdis <- INferpasdis %>%
      full_join(INmanpasdis, by = c("YEMF", "G")) %>%
      full_join(INdeppasdis, by = c("YEMF", "G")) %>%
      full_join(INfixpasdis, by = c("YEMF", "G"))
    Inputpasdis <- nflow_replace_numeric_na(Inputpasdis)
    Inputpasdis <- Inputpasdis %>%
      mutate(Input = Fert_Use_Grid+ManurePasGrid+N_deposition_Pas+N_fix_pas)
    Inputpasdis <- Inputpasdis[,c(1,2,7)]

    OUTcroppas <- Inputpasdis %>%
      full_join(OUTgaspasdis, by = c("YEMF", "G"))
    OUTcroppas <- nflow_replace_numeric_na(OUTcroppas)
    OUTcroppas <- OUTcroppas %>%
      mutate(OUTcroppas = (Input-OUTgaspasgrid)*0.6)
    OUTcroppas <- OUTcroppas[,c(1,2,5)]

    OUTcropdis <- Crop_N %>%
      rename(YEMF = Year) %>%
      full_join(OUTcroppas, by = c("G", "YEMF"))
    OUTcropdis <- nflow_replace_numeric_na(OUTcropdis)
    OUTcropdis <- OUTcropdis %>%
      mutate(CropN = ALL_Yield_PDR+ALL_Yield_C_B+ALL_Yield_GRO+ALL_Yield_OSD+ALL_Yield_OTH_A+ALL_Yield_WHT+OUTcroppas)
    OUTcropdis <- OUTcropdis[, c(2,9,11)]

    OUTcroppasdis <- OUTcroppas

    OUTcropdis <- OUTcropcropdis %>%
      full_join(OUTcroppasdis, by = c("G", "YEMF"))
    OUTcropdis <- nflow_replace_numeric_na(OUTcropdis)
    OUTcropdis <- OUTcropdis %>%
      mutate(CropN = CropN + OUTcroppas) %>%
      select(YEMF, G, CropN)

    #NUE limit. The old fertilizer formulation is retained, but each grid-year
    # table must be unique before the limiter joins them.
    nflow_assert_unique_keys(Inputdis, c("YEMF", "G"), "Total N-input grid")
    nflow_assert_unique_keys(OUTcropdis, c("YEMF", "G"), "Crop-N recovery grid output")
    nflow_assert_unique_keys(OUTcropcropdis, c("YEMF", "G"), "Cropland crop-N recovery grid output")
    nflow_assert_unique_keys(OUTcroppasdis, c("YEMF", "G"), "Pasture crop-N recovery grid output")
    nflow_assert_unique_keys(OUTresdis, c("YEMF", "G"), "Residue-N recovery grid output")
    ratio_df <- Inputdis %>%
      select(G, YEMF, Input) %>%
      left_join(
        OUTcropdis %>% select(G, YEMF, CropN),
        by = c("G", "YEMF")
      ) %>%
      left_join(
        OUTresdis %>% select(G, YEMF, OUTresgrid),
        by = c("G", "YEMF")
      ) %>%
       mutate(
        CropN      = replace_na(CropN, 0),
        OUTresgrid = replace_na(OUTresgrid, 0)
      ) %>%
      mutate(
        ratio = (CropN + OUTresgrid) / Input,
        f = if_else(
          !is.na(ratio) & Input > 0 & ratio >= 0.9,
          0.9 / ratio,  
          1             
        )
      ) %>%
      select(G, YEMF, f)
    nflow_assert_unique_keys(ratio_df, c("YEMF", "G"), "NUE limiter ratio grid")

    OUTcropdis <- OUTcropdis %>%
      left_join(ratio_df, by = c("G", "YEMF")) %>%
      mutate(
        f     = replace_na(f, 1),
        CropN = CropN * f
      ) %>%
      select(-f)

    OUTcropcropdis <- OUTcropcropdis %>%
      left_join(ratio_df, by = c("G", "YEMF")) %>%
      mutate(
        f     = replace_na(f, 1),
        CropN = CropN * f
      ) %>%
      select(-f)

    OUTcroppasdis <- OUTcroppasdis %>%
      left_join(ratio_df, by = c("G", "YEMF")) %>%
      mutate(
        f         = replace_na(f, 1),
        OUTcroppas = OUTcroppas * f
      ) %>%
      select(-f)

    OUTresdis <- OUTresdis %>%
      left_join(ratio_df, by = c("G", "YEMF")) %>%
      mutate(
        f          = replace_na(f, 1),
        OUTresgrid = OUTresgrid * f
      ) %>%
      select(-f)

    OUTres <- OUTresdis %>%
      group_by(YEMF) %>%
      summarise(OUTres = sum(OUTresgrid))


    OUTcrop <- OUTcropdis %>%
      group_by(YEMF) %>%
      summarise(OUTcrop = sum(CropN))

    OUTcropcroptotal <- OUTcropcropdis %>%
      group_by(YEMF) %>%
      summarise(OUTcrop = sum(CropN))

    OUTcroppastotal <- OUTcroppasdis %>%
      group_by(YEMF) %>%
      summarise(OUTcrop = sum(OUTcroppas))

#Leaching
    OUTleadis <- Inputdis %>%
  full_join(OUTcropdis, by = c("G", "YEMF")) %>%
  full_join(OUTgasdis,  by = c("G", "YEMF")) %>%
  full_join(OUTresdis,  by = c("G", "YEMF"))

    OUTleadis <- nflow_replace_numeric_na(OUTleadis)

    OUTleadis <- OUTleadis %>%
      mutate(
        OUTleagrid = Input - (CropN + OUTgasgrid + OUTresgrid)
      ) %>%
      select(G, YEMF, OUTleagrid)

    OUTlea <- OUTleadis %>%
      group_by(YEMF) %>%
      summarise(OUTlea = sum(OUTleagrid))

    OUTleapasdis <- Inputpasdis %>%
      full_join(OUTcroppasdis, by = c("G", "YEMF")) %>%
      full_join(OUTgaspasdis,  by = c("G", "YEMF"))

    OUTleapasdis <- nflow_replace_numeric_na(OUTleapasdis)

    OUTleapasdis <- OUTleapasdis %>%
      mutate(
        OUTleagrid = Input - (OUTcroppas + OUTgaspasgrid)
      ) %>%
      select(G, YEMF, OUTleagrid)

    OUTleapas <- OUTleapasdis %>%
      group_by(YEMF) %>%
      summarise(OUTleapas = sum(OUTleagrid))

    OUTleacropdis <- OUTleadis %>%
      full_join(OUTleapasdis, by = c("G", "YEMF")) 

    OUTleacropdis <- nflow_replace_numeric_na(OUTleacropdis)

    OUTleacropdis <- OUTleacropdis %>%
      mutate(
        OUTleacrop = OUTleagrid.x - OUTleagrid.y
      ) %>%
      select(G, YEMF, OUTleacrop)

    OUTleacrop <- OUTleacropdis %>%
      group_by(YEMF) %>%
      summarise(OUTleacrop = sum(OUTleacrop))

#NH3 other loss
    # Keep the regional/livestock-species totals before global aggregation so
    # that manure-management NH3 can be allocated to the livestock grid.
    NH3_loss1_by_group <- final_df %>%
      group_by(R, slnum) %>%
      summarise(ManureStable = sum(Weight)*365*0.4/1000, .groups = "drop") %>% #1000kg #other loss
      ungroup() %>%
      mutate(ManureStable = case_when(
        slnum == 1 & R %in% c("USA", "CAN")~ ManureStable *( 1-(0.15*0.23+0.27*0.6+0.263*0.6+0.108*0.7+0.184*0.78))*(50/80)*0.44, #kgN
        slnum == 1 & R %in% c("XE25")~ ManureStable * (1-(0.357*0.6+0.368*0.6+0.2*0.7+0.07*0.78))*(50/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XER")~ ManureStable *(1- (0.175*0.6+0.6*0.6+0.18*0.7+0.025*0.78))*(50/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XSE", "XOC")~ ManureStable * (1-(0.16*0.23+0.01*0.6+0.76*0.7+0.08*0.78))*((50/80+40/60)/2)*(0.44+0.47)/2,
        slnum == 1 & R %in% c("BRA", "XLM")~ ManureStable * (1-(0.01*0.6+0.01*0.6+0.36*0.7+0.62*0.78))*(40/60)*0.48,
        slnum == 1 & R %in% c("XAF", "XNF")~ ManureStable * (1-(0.01*0.6+0.83*0.7+0.05*0.78))*((50/80+40/60)/2)*0.6,
        slnum == 1 & R %in% c("XME")~ ManureStable * (1-(0.01*0.6+0.02*0.6+0.8*0.7+0.02*0.78))*(40/60)*0.7,
        slnum == 1 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (1-(0.04*0.23+0.38*0.6+0.2*0.7+0.29*0.78+0.02*0.23))*((50/80+40/60)/2)*0.47,
        slnum == 1 & R %in% c("IND")~ ManureStable * (1-(0.01*0.6+0.27*0.7+0.19*0.78+0.01+0.23))*(40/60)*0.47,


        slnum == 2 & R %in% c("USA", "CAN")~ ManureStable * (1-(0.002*0.6+0.184*0.6+0.815*0.6))*(15/45)*0.31,
        slnum == 2 & R %in% c("XE25")~ ManureStable * (1-(0.252*0.6+0.39*0.5+0.32*0.6+0.018*0.6))*(15/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XER")~ ManureStable * (1-(0.225*0.6+0.44*0.5+0.2*0.6))*(15/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XSE", "XOC")~ ManureStable * (1-(0.09*0.6+0.91*0.6))*((15/45+10/40)/2)*(0.50+0.34)/2,
        slnum == 2 & R %in% c("BRA", "XLM")~ ManureStable * (1-(0.99*0.6))*(10/40)*0.36,
        slnum == 2 & R %in% c("XAF", "XNF")~ ManureStable * (1-(0.01*0.6+0.95*0.6+0.01*0.6))*((15/45+10/40)/2)*0.63,
        slnum == 2 & R %in% c("XME")~ ManureStable * (1-(0.01*0.6+0.79*0.6+0.02*0.6))*(10/40)*0.79,
        slnum == 2 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (1-(0.46*0.6+0.5*0.6+0.02*0.6))*((15/45+10/40)/2)*0.34,
        slnum == 2 & R %in% c("IND")~ ManureStable * (1-(0.01*0.6+0.04*0.6+0.22*0.6+0.2*0.6+0.01*0.6))*(10/40)*0.34,
        slnum == 3 & R %in% c("USA", "CAN")~ ManureStable * (1-(0.328*0.22+0.185*0.52+0.042*0.5+0.04*0.5+0.406*0.75))*(15/45)*0.32,
        slnum == 3 & R %in% c("XE25")~ ManureStable * (1-(0.087*0.22+0.137*0.5+0.028*0.75+0.698*0.75+0.02*0.78))*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("XER")~ ManureStable * (1-(0.03*0.22+0.42*0.5+0.247*0.75+0.247*0.75))*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("XSE", "XOC")~ ManureStable * (1-(0.54*0.22+0.03*0.5+0.15*0.5))*(15/45)*(0.32+0.32)/2,
        slnum == 3 & R %in% c("BRA", "XLM")~ ManureStable * (1-(0.08*0.52+0.1*0.5+0.41*0.5+0.02*0.78))*(15/45)*0.32,
        slnum == 3 & R %in% c("XAF", "XNF")~ ManureStable * (1-(0.06*0.52+0.06*0.5+0.87*0.5+0.01*0.75))*(15/45)*0.32,
        slnum == 3 & R %in% c("XME")~ ManureStable * (1-(0.14*0.52+0.69*0.5+0.17*0.75))*(15/45)*0.32,
        slnum == 3 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA")~ ManureStable * (1-(0.4*0.52+0.54*0.5))*(15/45)*0.32,
        slnum == 3 & R %in% c("IND")~ ManureStable * (1-(0.09*0.22+0.22*0.52+0.16*0.5+0.3*0.5+0.03*0.75+0.09*0.78))*(15/45)*0.32,
        slnum == 4 & R %in% c("USA", "CAN")~ ManureStable * (1-0.72)*(1/10)*0.42,
        slnum == 4 & R %in% c("XE25", "XER")~ ManureStable * (1-0.72)*(1/10)*(0.85+0.90)/2,
        slnum == 4 & R %in% c("XOC")~ ManureStable * (1-0.72)*(1/10)*1.13,
        slnum == 4 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * (1-0.72)*(1/10)*1.17,
        slnum == 5 & R %in% c("USA", "CAN")~ ManureStable * (1-0.72)*(1/9)*0.45,
        slnum == 5 & R %in% c("XE25", "XER")~ ManureStable * (1-0.72)*(1/9)*(1.28+1.28)/2,
        slnum == 5 & R %in% c("XOC")~ ManureStable * (1-0.72)*(1/9)*1.42,
        slnum == 5 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * (1-0.72)*(1/9)*1.37,
        slnum == 6 & R %in% c("USA", "CAN")~ ManureStable * (1-0.64) *0.4,
        slnum == 6 & R %in% c("XE25", "XER")~ ManureStable * (1-0.64)*(0.5+0.54)/2,
        slnum == 6 & R %in% c("XOC")~ ManureStable * (1-0.64)*0.52,
        slnum == 6 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME")~ ManureStable * (1-0.64)*1.47,
        slnum == 6 & R %in% c("CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE")~ ManureStable * (1-0.64)*0.4,
        slnum == 7 & R %in% c("USA", "CAN")~ ManureStable * (1-0.64)*0.83,
        slnum == 7 & R %in% c("XE25", "XER")~ ManureStable * (1-0.64)*(0.83+0.82),
        slnum == 7 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE", "XOC")~ ManureStable * (1-0.64)*0.82,
        slnum == 8 & R %in% c("USA", "CAN")~ ManureStable * (1-0.64)*0.83,
        slnum == 8 & R %in% c("XE25", "XER")~ ManureStable * (1-0.64)*(0.83+0.82),
        slnum == 8 & R %in% c("BRA", "XLM", "XAF", "XNF", "XME", "CHN", "CIS", "JPN", "TUR", "XSA", "IND", "XSE", "XOC")~ ManureStable * (1-0.64)*0.82,
        TRUE ~ NA_real_ 
      ))
    if (any(!is.finite(NH3_loss1_by_group$ManureStable) |
            NH3_loss1_by_group$ManureStable < 0)) {
      stop("Manure-management NH3 coefficients produced invalid values.")
    }
    NH3_loss1 <- NH3_loss1_by_group %>%
      summarise(ManureStable = sum(ManureStable)/1000000000)  #Tg N yr-1
    NH3_loss1dis <- nflow_allocate_group_loss_to_grid(
      livestock = final_df,
      group_loss = NH3_loss1_by_group,
      grid_map = livestock_grid_map,
      loss_column = "ManureStable",
      output_column = "NH3_MMS_TgN_yr",
      year = YEAR,
      scenario = SCENARIOset
    )


    # Direct-excretion NH3 is calculated separately from the manure-management
    # loss and allocated with the same target-year livestock distribution.
    NH3_loss2_by_group <- final_df %>%
      group_by(R, slnum) %>%
      summarise(ManureStable = sum(Weight)*365*0.4/1000, .groups = "drop") %>% #kg #other loss
      ungroup() %>%
       mutate(ManureStable = case_when(
        slnum == 1 & R %in% c("USA", "CAN")~ ManureStable * (1-0.92)*(30/80)*0.44,
        slnum == 1 & R %in% c("XE25", "XER")~ ManureStable * (1-0.92)*(30/80)*(0.48+0.35)/2,
        slnum == 1 & R %in% c("XOC")~ ManureStable * (1-0.92)*(30/80)*0.44,
        slnum == 1 & R %in% c("BRA", "XLM")~ ManureStable * (1-0.85)*(20/60)*0.48,
        slnum == 1 & R %in% c("XAF", "XNF")~ ManureStable * (1-0.85)*(20/60)*0.6,
        slnum == 1 & R %in% c("XME")~ ManureStable * (1-0.85)*(20/60)*0.6*0.7,
        slnum == 1 & R %in% c("TUR","JPN")~ ManureStable * (1-0.92)*(30/80)*0.47,
        slnum == 1 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * (1-0.85)*(20/60)*0.47,
        slnum == 2 & R %in% c("USA", "CAN")~ ManureStable * (1-0.92)*(30/45)*0.31,
        slnum == 2 & R %in% c("XE25", "XER")~ ManureStable * (1-0.92)*(30/45)*(0.33+0.35)/2,
        slnum == 2 & R %in% c("XOC")~ ManureStable * (1-0.92)*(30/45)*0.5,
        slnum == 2 & R %in% c("BRA", "XLM")~ ManureStable * (1-0.85)*(30/40)*0.36,
        slnum == 2 & R %in% c("XAF", "XNF")~ ManureStable * (1-0.85)*(30/40)*0.63,
        slnum == 2 & R %in% c("XME")~ ManureStable * (1-0.85)*(30/40)*0.79,
        slnum == 2 & R %in% c("TUR","JPN")~ ManureStable * (1-0.92)*(30/45)*0.34,
        slnum == 2 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * (1-0.85)*(30/40)*0.34,
        slnum == 3 ~ ManureStable * (1-0.85)*(30/45)*0.32,
        slnum == 4 & R %in% c("USA", "CAN")~ ManureStable * (1-0.96)*(9/10)*0.42,
        slnum == 4 & R %in% c("XE25", "XER")~ ManureStable * (1-0.96)*(9/10)*(0.85+0.9)/2,
        slnum == 4 & R %in% c("XOC")~ ManureStable * (1-0.96)*(9/10)*1.13,
        slnum == 4 & R %in% c("BRA", "XLM")~ ManureStable * (1-0.92)*(9/10)*1.17,
        slnum == 4 & R %in% c("XAF", "XNF")~ ManureStable * (1-0.92)*(9/10)*1.17,
        slnum == 4 & R %in% c("XME")~ ManureStable* (1-0.92)*(9/10)*1.17,
        slnum == 4 & R %in% c("TUR","JPN")~ ManureStable * (1-0.96)*(9/10)*1.17,
        slnum == 4 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * (1-0.92)*(9/10)*1.17,
        slnum == 5 & R %in% c("USA", "CAN")~ ManureStable * (1-0.96)*(8/9)*0.45,
        slnum == 5 & R %in% c("XE25", "XER")~ ManureStable * (1-0.96)*(8/9)*1.28,
        slnum == 5 & R %in% c("XOC")~ ManureStable * (1-0.96)*(8/9)*1.42,
        slnum == 5 & R %in% c("BRA", "XLM")~ ManureStable * (1-0.92)*(8/9)*1.37,
        slnum == 5 & R %in% c("XAF", "XNF")~ ManureStable * (1-0.92)*(8/9)*1.37,
        slnum == 5 & R %in% c("XME")~ ManureStable* (1-0.92)*(8/9)*1.37,
        slnum == 5 & R %in% c("TUR","JPN")~ ManureStable * (1-0.96)*(8/9)*1.37,
        slnum == 5 & R %in% c("CHN", "IND", "XSE", "XSA","CIS")~ ManureStable * (1-0.92)*(8/9)*1.37,
        slnum == 6 ~ ManureStable * (1-0.64)*0,
        slnum == 7 ~ ManureStable * (1-0.64)*0,
        slnum == 8 ~ ManureStable * (1-0.64)*0,
        TRUE ~ NA_real_ 
      ))
    if (any(!is.finite(NH3_loss2_by_group$ManureStable) |
            NH3_loss2_by_group$ManureStable < 0)) {
      stop("Direct-excretion NH3 coefficients produced invalid values.")
    }
    NH3_loss2 <- NH3_loss2_by_group %>%
      summarise(ManurePas = sum(ManureStable)/1000000000)  #Tg N yr-1
    NH3_loss2dis <- nflow_allocate_group_loss_to_grid(
      livestock = final_df,
      group_loss = NH3_loss2_by_group,
      grid_map = livestock_grid_map,
      loss_column = "ManureStable",
      output_column = "NH3_direct_TgN_yr",
      year = YEAR,
      scenario = SCENARIOset
    )

    NH3_loss_total <- NH3_loss1[1,1]+NH3_loss2[1,1]

    # GEOS-Chem CEDS feedback fields.  OUTgasdis_NOx is the model's combined
    # NOx+N2O nitrogen pool; only its 5/14 NOx-N share belongs in CEDS NO_agr.
    # N2O (9/14) is deliberately excluded.  Agricultural NH3 includes soil,
    # manure-management-system, and direct-excretion volatilisation.
    OUTgasdis_NO_agriculture <- OUTgasdis_NOx %>%
      transmute(
        G = as.character(G),
        YEMF = as.integer(as.character(YEMF)),
        SCENARIO = as.character(SCENARIO),
        OUTgasgrid = as.numeric(OUTgasgrid) * 5 / 14
      )

    OUTgasdis_NH3_agriculture <- bind_rows(
      OUTgasdis_NH3 %>%
        transmute(
          G = as.character(G),
          YEMF = as.integer(as.character(YEMF)),
          SCENARIO = as.character(SCENARIO),
          OUTgasgrid = as.numeric(OUTgasgrid)
        ),
      NH3_loss1dis %>%
        transmute(G, YEMF, SCENARIO, OUTgasgrid = NH3_MMS_TgN_yr),
      NH3_loss2dis %>%
        transmute(G, YEMF, SCENARIO, OUTgasgrid = NH3_direct_TgN_yr)
    ) %>%
      group_by(G, YEMF, SCENARIO) %>%
      summarise(OUTgasgrid = sum(OUTgasgrid), .groups = "drop")

    nflow_check_emission_total <- function(actual, expected, label,
                                            tolerance = 1e-10) {
      scale <- max(1, abs(expected))
      if (!is.finite(actual) || !is.finite(expected) ||
          abs(actual - expected) > tolerance * scale) {
        stop(label, " failed its mass-balance check: expected ", expected,
             ", obtained ", actual, ".")
      }
      invisible(TRUE)
    }
    nflow_check_emission_total(
      sum(OUTgasdis_NO_agriculture$OUTgasgrid),
      sum(OUTgasdis_NOx$OUTgasgrid) * 5 / 14,
      "Agricultural NO grid"
    )
    nflow_check_emission_total(
      sum(OUTgasdis_NH3_agriculture$OUTgasgrid),
      sum(OUTgasdis_NH3$OUTgasgrid) +
        NH3_loss1$ManureStable + NH3_loss2$ManurePas,
      "Agricultural NH3 grid"
    )
    
# Feed N amount
    FAO_feed <- read_csv("../data/FAOSTAT_feed.csv") %>% #t
          select("Area Code (M49)","Element","Item", "Value") %>%
          mutate(`Area Code (M49)` = str_pad(`Area Code (M49)`, width = 3, pad = "0")) %>%
          mutate(`Area Code (M49)` = as.character(`Area Code (M49)`)) %>%
          left_join(Areacode_17, by = c("Area Code (M49)"))

    FAO_feed2 <- FAO_feed %>% 
      mutate(
        Feed_group = case_when(
          str_detect(Item, regex("rice|husked rice|rice, milled|rice, broken|rice, gluten", ignore_case = TRUE)) ~ "PDR",
          
          str_detect(Item, regex("wheat|triticale|barley", ignore_case = TRUE)) ~ "WHT",

          str_detect(Item, regex("maize|corn|millet|sorghum", ignore_case = TRUE)) ~ "GRO",
          
          str_detect(Item, regex("sugar cane|sugar beet|raw cane or beet sugar|refined sugar|cane sugar|molasses|isoglucose|sugarcane|sugar", 
                                ignore_case = TRUE)) ~ "C_B",
          
          str_detect(Item, regex("soya bean|soya beans|soybean|soy beans|cake of  soya beans|beans",
                                ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("sunflower seed|cake of sunflower seed|sunflower-seed oil", 
                                ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("rapeseed|colza seed|cake of rapeseed|canola", 
                                ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("linseed|cake of  linseed", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("sesame seed|cake of sesame seed|oil of sesame seed", 
                                ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("groundnuts|cake of groundnuts", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("cotton seed|cake of cottonseed", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("palm kernel|cake of palm kernel|copra|cake of copra|palm oil", 
                                ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("safflower seed|cake of safflowerseed", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("mustard seed|cake of mustard seed", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("hempseed|cake of hempseed", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("castor oil seeds", ignore_case = TRUE)) ~ "OSD",
          str_detect(Item, regex("other oil seeds|cake, oilseeds nes|flours and meals of oil seeds|coconuts", 
                                ignore_case = TRUE)) ~ "OSD",
          
          TRUE ~ "OTH_A"
        )
      ) %>% 
      mutate(
        coef = case_when(
          Feed_group == "PDR"   ~ 12.43,
          Feed_group == "WHT"   ~ 20.69,
          Feed_group == "GRO"   ~ 13.12,
          Feed_group == "OSD"   ~ 40.9,
          Feed_group == "C_B"   ~ 3.52,
          Feed_group == "OTH_A" ~ 2.81,
          TRUE ~ NA_real_
        ),
        Value_adj = Value * coef/1000000000 #TgN
      ) %>%
      group_by(RegionCode) %>%
      summarise(Value = sum(Value_adj, na.rm = TRUE), .groups = "drop")

# livstock production N
    FAO_liv <- read_csv("../data/FAOSTAT_livstock2010.csv") %>%
    filter(Unit == "t") %>%
    select(Item, Value)

    FAO_pro <- read_csv("../data/WAFCT_2019.csv") 
    FAO_pro2 <- FAO_pro %>%
  transmute(
    Item    = `Food name in English`,
    Protein = `Protein, total\n(g)`
  )

FAO_liv2 <- FAO_liv %>%
  mutate(Item_clean = str_squish(str_to_lower(Item)))

FAO_pro2c <- FAO_pro2 %>%
  transmute(
    Item_clean = str_squish(str_to_lower(Item)),
    Protein_g_per_100g = as.numeric(Protein)  
  )

liv_joined <- FAO_liv2 %>%
  left_join(FAO_pro2c, by = "Item_clean")


prot_rep <- FAO_pro2c %>%
  mutate(group = case_when(
    str_detect(Item_clean, "^beef") & str_detect(Item_clean, "meat") ~ "beef_meat",
    str_detect(Item_clean, "^pork") & str_detect(Item_clean, "meat") ~ "pork_meat",
    str_detect(Item_clean, "^chicken") & str_detect(Item_clean, "meat") ~ "chicken_meat",
    str_detect(Item_clean, "lamb|mutton") & str_detect(Item_clean, "meat") ~ "sheep_meat",
    str_detect(Item_clean, "^goat") & str_detect(Item_clean, "meat") ~ "goat_meat",

    str_detect(Item_clean, "milk, cow") ~ "cow_milk",
    str_detect(Item_clean, "milk, goat") ~ "goat_milk",
    str_detect(Item_clean, "milk, sheep") ~ "sheep_milk",

    str_detect(Item_clean, "^egg") ~ "egg",
    str_detect(Item_clean, "offal|liver|kidney|tripe|giblets|brain") ~ "offal",

    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(group), !is.na(Protein_g_per_100g)) %>%
  group_by(group) %>%
  summarise(Protein_g_per_100g_rep = mean(Protein_g_per_100g, na.rm = TRUE), .groups = "drop")

edible_frac_tbl <- tibble::tibble(
  group = c("beef_meat","pork_meat","chicken_meat","sheep_meat","goat_meat",
            "offal","cow_milk","goat_milk","sheep_milk","egg","fat","nonfood"),
  edible_frac = c(0.50, 0.50, 0.50, 0.50, 0.50,
                  1.00, 1.00, 1.00, 1.00, 0.88, 0.00, 0.00)
)

liv_with_group <- liv_joined %>%
  mutate(group = case_when(
    str_detect(Item_clean, "meat of cattle") ~ "beef_meat",
    str_detect(Item_clean, "meat of buffalo") ~ "beef_meat",
    str_detect(Item_clean, "meat of pig") ~ "pork_meat",
    str_detect(Item_clean, "meat of chickens|meat of ducks|meat of geese|meat of turkeys|meat of pigeons") ~ "chicken_meat",
    str_detect(Item_clean, "meat of sheep") ~ "sheep_meat",
    str_detect(Item_clean, "meat of goat") ~ "goat_meat",

    str_detect(Item_clean, "raw milk of cattle") ~ "cow_milk",
    str_detect(Item_clean, "raw milk of buffalo") ~ "cow_milk",
    str_detect(Item_clean, "raw milk of goats") ~ "goat_milk",
    str_detect(Item_clean, "raw milk of sheep") ~ "sheep_milk",

    str_detect(Item_clean, "hen eggs|eggs") ~ "egg",
    str_detect(Item_clean, "edible offal") ~ "offal",

    str_detect(Item_clean, "\\bfat\\b") ~ "fat",
    str_detect(Item_clean, "hides|skins|wool|beeswax|silk") ~ "nonfood",

    TRUE ~ NA_character_
  )) %>%
  left_join(prot_rep, by = "group") %>%
  left_join(edible_frac_tbl, by = "group") %>% 
  mutate(
    edible_frac = dplyr::coalesce(edible_frac, 1), 
    Protein_g_per_100g_final = case_when(
      group %in% c("fat", "nonfood") ~ 0,
      TRUE ~ coalesce(Protein_g_per_100g, Protein_g_per_100g_rep)
    ),
    Protein_ton = Value * (Protein_g_per_100g_final / 100) * edible_frac  
  )

FAO_liv_protein <- liv_with_group %>%
  select(Item, Value_ton = Value, Protein_g_per_100g = Protein_g_per_100g_final,
         edible_frac, Protein_ton, group)

total_protein_ton <- FAO_liv_protein %>%
  summarise(total_protein_ton = sum(Protein_ton, na.rm = TRUE)) %>%
  pull(total_protein_ton)

total_protein_ton


