create_intermediate_price_deflators <- function(raw_data_path, na_time_series_path, global_params) {

  # Create per-fingreen-industry price deflators for correcting inflation.
  # The main principle is to first calculate each years per-fingreen-industry
  # inflation using current price (CP) and previous year price (PYP).
  # Then we can create deflators relative to the base year by chaining the
  # annual inflation rates.
  # We do this separately for output and capital, since the inflation development
  # can be different.

  # libraries ---------------------------------------------------------------

  library(dplyr)
  source("R/fingreen-r-utils.R")
  source("R/transform-categorization.R")

  # directory setup ---------------------------------------------------------

  working_directory <- getwd()

  results_dir <- paste0(working_directory, "/results/intermediate/")
  create_dir_if_not_exists(results_dir, "intermediate")

  # source data --------------------------------------------------------------

  base_year <- global_params$base_year

  gva_and_output <- readODS::read_ods(
    path = raw_data_path, sheet = "gva_and_output"
  )
  
  capital_stock_by_industry <- readODS::read_ods(
    path = na_time_series_path, sheet = "capital_stock_by_industry"
  )

  # Previous year replacement costs
  capital_stock_by_industry_pyr <- readODS::read_ods(
    path = na_time_series_path, sheet = "capital_stock_by_industry_pyr"
  )

  eurostat_nama_to_fingreen_industry_map <- readxl::read_xlsx(
    "source-data/mappings/eurostat-nama-industry-to-fingreen-industry-map.xlsx",
    sheet = "nama"
  ) |> 
    filter(relationship != "extra", fingreen_industry_code != "U")

  # transform industries ------------------------------------------------------------------
  
  cp_and_pyp_output_by_fingreen_industry <- gva_and_output |> 
    filter(unit %in% c("CP_MEUR", "PYP_MEUR"), na_item == "P1") |> 
    rename(eurostat_nace_r2 = nace_r2) |> 
    transform_categorization(
      new_mapping = eurostat_nama_to_fingreen_industry_map,
      old_mapping_name = "eurostat_nace_r2",
      new_mapping_name = "fingreen_industry_code",
      value_vars = "values",
      grouping_vars = c("unit", "time")
    ) |>
    tidyr::pivot_wider(names_from = unit, values_from = values)
  
  cp_and_pyp_total_output <- gva_and_output |> 
    filter(unit %in% c("CP_MEUR", "PYP_MEUR"), na_item == "P1", nace_r2 == "TOTAL") |> 
    select(unit, time, fingreen_industry_code = nace_r2, values) |> 
    tidyr::pivot_wider(names_from = unit, values_from = values)
  
  capital_stock_by_fingreen_industry <- capital_stock_by_industry |> 
    bind_rows(capital_stock_by_industry_pyr) |> 
    rename(eurostat_nace_r2 = nace_r2) |> 
    transform_categorization(
      new_mapping = eurostat_nama_to_fingreen_industry_map,
      old_mapping_name = "eurostat_nace_r2",
      new_mapping_name = "fingreen_industry_code",
      value_vars = "values",
      grouping_vars = c("unit", "time")
    ) |>
    tidyr::pivot_wider(names_from = unit, values_from = values)
  
  # output -----------------------------------------------------------------
  
  price_deflators_earliest_year <- cp_and_pyp_output_by_fingreen_industry |> 
    # Add total to calculate it at the same time
    bind_rows(cp_and_pyp_total_output) |> 
    # Proceed
    mutate(
      deflator_previous_year = if_else(
        time == min(time),
        NA,
        CP_MEUR / PYP_MEUR
      )
    ) |> 
    group_by(fingreen_industry_code) |> 
    arrange(time) |> 
    # coalesce with 1 because deflator previous year is missing for the first year
    mutate(deflator_earliest_year = cumprod(coalesce(deflator_previous_year, 1L))) |> 
    ungroup() |> 
    select(-CP_MEUR, -PYP_MEUR)
  
  prices_base_year <- price_deflators_earliest_year |> 
    filter(time == base_year) |> 
    mutate(base_year_value = deflator_earliest_year) |> 
    select(-time, -deflator_previous_year, -deflator_earliest_year)
  
  # These are deflators/inflators relative to base year, i.e. base year is 1.
  # This is what we want and use.
  price_deflators <- price_deflators_earliest_year |> 
    left_join(prices_base_year, by = c("fingreen_industry_code")) |> 
    mutate(deflator_base_year = deflator_earliest_year / base_year_value) |> 
    select(-deflator_earliest_year, -base_year_value)

  # capital ----------------------------------------------------------------

  price_deflators_earliest_year_capital <- capital_stock_by_fingreen_industry |> 
    mutate(
      deflator_previous_year = if_else(
        time == min(time),
        NA,
        CRC_MEUR / PYR_MEUR
      )
    ) |> 
    group_by(fingreen_industry_code) |> 
    arrange(time) |> 
    # coalesce with 1 because deflator previous year is missing for the first year
    mutate(deflator_earliest_year = cumprod(coalesce(deflator_previous_year, 1L))) |> 
    ungroup() |> 
    select(-CRC_MEUR, -PYR_MEUR)
  
  prices_base_year_capital <- price_deflators_earliest_year_capital |> 
    filter(time == base_year) |> 
    mutate(base_year_value = deflator_earliest_year) |> 
    select(-time, -deflator_previous_year, -deflator_earliest_year)
  
  # These are deflators/inflators relative to base year, i.e. base year is 1.
  # This is what we want and use.
  price_deflators_capital <- price_deflators_earliest_year_capital |> 
    left_join(prices_base_year_capital, by = c("fingreen_industry_code")) |> 
    mutate(deflator_base_year = deflator_earliest_year / base_year_value) |> 
    select(-deflator_earliest_year, -base_year_value)

  # export -------------------------------------------------------------------
  
  datasets_to_write <- c("price_deflators", "price_deflators_capital")

  output_path <- paste0(results_dir, "price_deflators.ods")

  readODS::write_ods(mget(datasets_to_write), path = output_path)

  return(output_path)

}