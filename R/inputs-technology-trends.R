create_inputs_technology_trends <- function(raw_data_path, price_deflator_path, global_params) {

  # libraries ---------------------------------------------------------------

  library(dplyr)
  source("R/fingreen-r-utils.R")
  source("R/transform-categorization.R")

  # directory setup ---------------------------------------------------------

  working_directory <- getwd()

  results_dir <- paste0(working_directory, "/results/inputs-technology/")
  create_dir_if_not_exists(results_dir, "results")

  # source data --------------------------------------------------------------

  geo <- global_params$geo

  catn("Reading the data.")

  io_annual <- readODS::read_ods(
    path = raw_data_path,
    sheet = "io_annual"
  ) |> 
    filter(ind_ava != "U" & ind_use != "U")
  
  price_deflators_by_fingreen_industry <- readODS::read_ods(
    path = price_deflator_path,
    sheet = "price_deflators"
  )
  
  eurostat_to_fingreen_industry_ava_map <- readxl::read_xlsx("source-data/mappings/eurostat-io-industry-to-fingreen-industry-map.xlsx", sheet = "ava")
  eurostat_to_fingreen_industry_use_map <- readxl::read_xlsx("source-data/mappings/eurostat-io-industry-to-fingreen-industry-map.xlsx", sheet = "use")

  # transform industry structure --------------------------------------------

  catn("Processing data.")

  transform_io <- function(io_df) {

    # Transform the ind_ava
    io_transform_ava <- io_df %>%
      inner_join(
        filter(eurostat_to_fingreen_industry_ava_map),
        by = c("ind_ava" = "eurostat_industry_code"),
        relationship = "many-to-many"
      ) %>% 
      mutate(
        fingreen_industry_code_ava = coalesce(fingreen_industry_code, ind_ava),
        industry_code_type_ava = industry_code_type
      ) %>% 
      group_by(geo, time, industry_code_type_ava, fingreen_industry_code_ava, ind_use, stk_flow) %>% 
      summarise(
        values = sum(values * coalesce(disaggregation_coefficient, 1), na.rm = T),
        .groups = "drop"
      )

    # Transform the ind_use
    io_transform_use <- io_transform_ava %>% 
      inner_join(
        filter(eurostat_to_fingreen_industry_use_map),
        by = c("ind_use" = "eurostat_industry_code"),
        relationship = "many-to-many"
      ) %>% 
      mutate(
        fingreen_industry_code_use = coalesce(fingreen_industry_code, ind_use),
        industry_code_type_use = industry_code_type
      ) %>% 
      group_by(geo, time, industry_code_type_ava, fingreen_industry_code_ava, industry_code_type_use, fingreen_industry_code_use, stk_flow) %>% 
      summarise(
        values = sum(values * coalesce(disaggregation_coefficient, 1), na.rm = T),
        .groups = "drop"
      )
      
    return(io_transform_use)
  }
  
  io_annual_by_fingreen_industry <- transform_io(io_annual)

  # inflation correction ----------------------------------------------------

  io_inflation_corrected <- io_annual_by_fingreen_industry |> 
    left_join(price_deflators_by_fingreen_industry, by = c("time", "fingreen_industry_code_ava" = "fingreen_industry_code")) |> 
    select(-deflator_previous_year) |> 
    mutate(values = values / deflator_base_year) |> 
    select(-deflator_base_year)

  # FD import shares ---------------------------------------------------------

  # Import shares for final demand of households (P3_S14), final demand of government (P3_S13)
  # and GFCF (P51G)

  calculate_import_share_trend <- function(io_data, grouping_vars){
    # note that the "trend" is just annualization of the relative change during the period
    res <- io_data %>% 
      filter(time == min(time) | time == max(time)) |> 
      tidyr::pivot_wider(names_from = "stk_flow", values_from = "values") %>%
      mutate(import_share = coalesce(IMP, 0) / TOTAL) %>%
      group_by(pick(all_of(grouping_vars))) %>% 
      arrange(time) %>% 
      summarise(
        rel_change_import_share = if_else(
          first(import_share) == 0,
          0,
          # Add a small term in case imports went to zero, to be able to calculate a trend
          (replace_values(last(import_share), 0 ~ 1e-09) - first(import_share)) / first(import_share)
        ),
        time_period_years = last(time) - first(time),
        .groups = "drop"
      ) |>
      mutate(
        annual_rel_change_import_share = coalesce(
          (1 + rel_change_import_share)^(1 / time_period_years) - 1,
          0
        )
      ) |> 
      select(-time_period_years)
    return(res)
  }

  fd_import_share_changes <- io_inflation_corrected %>% 
    filter(
      industry_code_type_ava == "nace-rev-2" &
        fingreen_industry_code_use %in% c("P3_S14", "P3_S13", "P51G")
    ) %>% 
    calculate_import_share_trend(
      grouping_vars = c("geo", "fingreen_industry_code_ava", "fingreen_industry_code_use")
    )

  res_fd_import_shares <- fd_import_share_changes %>% 
    mutate(
      category = factor(
        fingreen_industry_code_use,
        levels = c("P3_S14", "P3_S13", "P51G"),
        labels = c("CONS_h", "CONS_g", "GFCF")
      )
    ) %>%
    select(-fingreen_industry_code_use, -geo, -rel_change_import_share) %>% 
    arrange(category, fingreen_industry_code_ava) %>% 
    tidyr::pivot_wider(names_from = "fingreen_industry_code_ava", values_from = "annual_rel_change_import_share")

  # Z cell import shares ----------------------------------------------------

  # Import shares for intermediate input use by industry (io matrix)

  io_import_share_changes <- io_inflation_corrected %>% 
    filter(
      industry_code_type_ava == "nace-rev-2" &
        industry_code_type_use == "nace-rev-2"
    ) %>% 
    calculate_import_share_trend(
      grouping_vars = c("geo", "fingreen_industry_code_ava", "fingreen_industry_code_use")
    )

  res_z_cell_import_shares <- io_import_share_changes %>%
    arrange(geo, fingreen_industry_code_ava, fingreen_industry_code_use) %>%
    select(-geo, -rel_change_import_share) %>% 
    tidyr::pivot_wider(names_from = "fingreen_industry_code_use", values_from = "annual_rel_change_import_share")

  # trend gvex --------------------------------------------------------------

  # Trends in exports (P6) and government final demand (P3_S13)

  export_and_government_fd_changes <- io_inflation_corrected %>% 
    filter(
      industry_code_type_ava == "nace-rev-2" &
        fingreen_industry_code_use %in% c("P6", "P3_S13") &
        stk_flow == "TOTAL"
    ) %>% 
    filter(time == min(time) | time == max(time)) |> 
    group_by(geo, fingreen_industry_code_ava, fingreen_industry_code_use) %>% 
      arrange(time) %>% 
      summarise(
        rel_change = if_else(
          first(values) == 0,
          0,
          # Add a small term in case value went to 0, to be able to calculate a rate
          (replace_values(last(values), 0 ~ 1e-9) - first(values)) / first(values)          
        ),
        time_period_years = last(time) - first(time),
        .groups = "drop"
      ) |> 
      mutate(
        annual_rel_change = coalesce(
          (1 + rel_change)^(1/time_period_years) - 1,
          0
        ),
      ) |> 
      select(-time_period_years)

  res_trend_gvex <- export_and_government_fd_changes %>% 
    mutate(
      category = factor(fingreen_industry_code_use, levels = c("P6", "P3_S13"), labels = c("exp", "gov"))
    ) %>% 
    select(-fingreen_industry_code_use, -geo, -rel_change) %>% 
    arrange(category, fingreen_industry_code_ava) %>% 
    tidyr::pivot_wider(names_from = "fingreen_industry_code_ava", values_from = "annual_rel_change")

  # validations -------------------------------------------------------------

  catn("Data processing done. Validating...")

  # Check for right number of cols and rows
  stopifnot(ncol(res_fd_import_shares) == 40)
  stopifnot(ncol(res_z_cell_import_shares) == 40)
  stopifnot(ncol(res_fd_import_shares) == 40)

  stopifnot(nrow(res_fd_import_shares) == 3)
  stopifnot(nrow(res_z_cell_import_shares) == 39)
  stopifnot(nrow(res_trend_gvex) == 2)


  # Check the means of the resulting data. Reference values are ad hoc, if tests do not pass
  # the data might still be fine but it's good to check.

  mean_import_share_trends <- res_fd_import_shares %>% 
    rowwise(category) %>% 
    summarise(mean_import_share_trend = mean(c_across(A1:ST)), .groups = "drop") %>% 
    pull(mean_import_share_trend, name = category)

  stopifnot(between(mean_import_share_trends["CONS_h"], 0, 0.04))
  stopifnot(between(mean_import_share_trends["CONS_g"], -0.03, 0.03))
  stopifnot(between(mean_import_share_trends["GFCF"], -0.03, 0.03))

  catn("Validation tests passed. Writing results...")

  # write results -----------------------------------------------------------

  res_list <- list(res_fd_import_shares, res_z_cell_import_shares, res_trend_gvex)
  names(res_list) <- c("FD import shares", "Z cell import shares", "trend gvex")

  output_path <- paste0(results_dir, "trends.ods")

  readODS::write_ods(res_list, path = output_path)

  catn("...finished.")
  
  return(output_path)

}

