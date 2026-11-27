# Generate household equipment comparison table (HTML kable + Wikitable) for a
# municipality: television, telephone (fixed or cellular), and car ownership,
# comparing the 2001 and 2024 censuses.
#
# Modeled on src/generate-muni-poverty-tables.R. Source this script and call
# generate_muni_equipment_tables(id_muni) to get both formats.
#
# Returns: list(kable = kable_html, wikitable = wikitext_string)
#
# USAGE:
#   source("src/generate-muni-equipment-tables.R")
#   tables <- generate_muni_equipment_tables("020101")
#   tables$kable           # Render in Quarto/RMarkdown
#   cat(tables$wikitable)  # Print wikitext
#
# DATA: INE's published percentages from the CPV 2024 tabulados
# (TECNOLOGÍAS DE INFORMACIÓN Y COMUNICACIÓN.xlsx and EQUIPAMIENTO DEL HOGAR.xlsx,
# complete download), ingested by censo-2024-equipamiento.qmd. The three items are
# the only equipment series defined for all three censuses with comparable
# wording (2001: Televisor / Teléfono o celular / Vehículo automotor).
# Refrigerator and the other appliances are 2024-only in the published tables,
# and the 2001 census did not ask about internet access.
#
# REQUIRED LIBRARIES: tidyverse, kableExtra, glue

# ============================================================================
# Build / load shared per-geography comparison tables
# ============================================================================
# Same lazy-load convention as the poverty script: load
# data/cpv2024/equipment_compare_{muni,dept}.rds if present; otherwise build
# from the household_* RDS files and save.

.build_equipment_data_muni <- function() {
  tic_m <- readRDS("data/cpv2024/household_tic_muni.rds")
  tr_m  <- readRDS("data/cpv2024/household_transport_muni.rds")

  tv <- tic_m |>
    transmute(
      id_muni, id_muni_cpv2024, municipality, department,
      television_2001 = pct_television_2001,
      television_2024 = pct_television_2024,
      phone_2001      = pct_phone_any_2001,
      phone_2024      = pct_phone_any_2024
    )

  car <- tr_m |>
    transmute(
      id_muni, id_muni_cpv2024,
      car_2001 = pct_car_2001,
      car_2024 = pct_car_2024
    )

  out <- tv |>
    left_join(car, by = c("id_muni", "id_muni_cpv2024")) |>
    mutate(
      television_change = television_2024 - television_2001,
      phone_change      = phone_2024 - phone_2001,
      car_change        = car_2024 - car_2001
    )

  saveRDS(out, here::here("data", "cpv2024", "equipment_compare_muni.rds"))
  out
}

.build_equipment_data_dept <- function() {
  tic_d <- readRDS("data/cpv2024/household_tic_dept.rds")
  tr_d  <- readRDS("data/cpv2024/household_transport_dept.rds")
  tic_c <- readRDS("data/cpv2024/household_tic_country.rds")
  tr_c  <- readRDS("data/cpv2024/household_transport_country.rds")

  dept_rows <- tic_d |>
    transmute(
      id_dep,
      department     = str_to_title(area),
      television_2001 = pct_television_2001,
      television_2024 = pct_television_2024,
      phone_2001      = pct_phone_any_2001,
      phone_2024      = pct_phone_any_2024
    ) |>
    left_join(
      tr_d |> transmute(id_dep, car_2001 = pct_car_2001, car_2024 = pct_car_2024),
      by = "id_dep"
    )

  # Bolivia row from the published country rows ("BOLIVIA" / "Bolivia" by sheet)
  bolivia_row <- tibble(
    id_dep          = "00",
    department      = "Bolivia",
    television_2001 = tic_c$pct_television_2001[tic_c$area %in% c("BOLIVIA", "Bolivia")],
    television_2024 = tic_c$pct_television_2024[tic_c$area %in% c("BOLIVIA", "Bolivia")],
    phone_2001      = tic_c$pct_phone_any_2001[tic_c$area %in% c("BOLIVIA", "Bolivia")],
    phone_2024      = tic_c$pct_phone_any_2024[tic_c$area %in% c("BOLIVIA", "Bolivia")],
    car_2001        = tr_c$pct_car_2001[tr_c$area %in% c("BOLIVIA", "Bolivia")],
    car_2024        = tr_c$pct_car_2024[tr_c$area %in% c("BOLIVIA", "Bolivia")]
  )

  out <- bind_rows(dept_rows, bolivia_row) |>
    mutate(
      television_change = television_2024 - television_2001,
      phone_change      = phone_2024 - phone_2001,
      car_change        = car_2024 - car_2001
    )

  saveRDS(out, here::here("data", "cpv2024", "equipment_compare_dept.rds"))
  out
}

if (!exists("equipment_data_muni")) {
  rds_path <- here::here("data", "cpv2024", "equipment_compare_muni.rds")
  if (file.exists(rds_path)) {
    message("Loading equipment_data_muni from RDS...")
    equipment_data_muni <- readRDS(rds_path)
  } else {
    message("Building equipment_data_muni from household RDS files...")
    equipment_data_muni <- .build_equipment_data_muni()
  }
}

if (!exists("equipment_data_dept")) {
  rds_path <- here::here("data", "cpv2024", "equipment_compare_dept.rds")
  if (file.exists(rds_path)) {
    message("Loading equipment_data_dept from RDS...")
    equipment_data_dept <- readRDS(rds_path)
  } else {
    message("Building equipment_data_dept from household RDS files...")
    equipment_data_dept <- .build_equipment_data_dept()
  }
}

# ============================================================================
# Formatting helpers (same conventions as the poverty script)
# ============================================================================

.format_pct_eq <- function(x) ifelse(is.na(x), "-", sprintf("%.0f%%", x))

.format_chg_eq <- function(x) {
  ifelse(is.na(x), "-",
         paste0(ifelse(x > 0, "+", ""), sprintf("%.0f%%", x)))
}

.format_change_wt_eq <- function(x) {
  if (is.na(x)) return("-")
  if (x > 0) sprintf("{{Increase}} +%.0f%%", x)
  else if (x < 0) sprintf("{{Decrease}} %.0f%%", x)
  else "0.0%"
}

.wikitext_shade_eq <- function(value_pct, color) {
  if (is.na(value_pct)) return("-")
  numeric_val <- floor(as.numeric(gsub("%", "", value_pct)))
  sprintf("{{shade|color=%s|%s}}%%", color, numeric_val)
}

# ============================================================================
# Context table helpers (municipality | department | Bolivia)
# ============================================================================

.create_equipment_context_table <- function(id_muni, muni_display_name = NULL,
                                            dept_display_name = NULL) {
  if (is.null(muni_display_name) || is.null(dept_display_name)) {
    muni_meta <- equipment_data_muni |>
      filter(id_muni == !!id_muni) |>
      slice(1)
    if (is.null(muni_display_name)) muni_display_name <- muni_meta$municipality
    if (is.null(dept_display_name)) dept_display_name <- muni_meta$department
  }

  muni_row <- equipment_data_muni |>
    filter(id_muni == !!id_muni) |>
    slice(1) |>
    select(-id_muni, -municipality, -department) |>
    mutate(location = muni_display_name)

  dept_row <- equipment_data_dept |>
    filter(department == dept_display_name) |>
    slice(1) |>
    select(-department, -id_dep) |>
    mutate(location = dept_display_name)

  bolivia_row <- equipment_data_dept |>
    filter(department == "Bolivia") |>
    slice(1) |>
    select(-department, -id_dep) |>
    mutate(location = "Bolivia")

  bind_rows(muni_row, dept_row, bolivia_row) |>
    select(location, everything())
}

.format_equipment_context <- function(df) {
  df |>
    mutate(
      tv_01 = .format_pct_eq(television_2001),
      tv_24 = .format_pct_eq(television_2024),
      tv_ch = .format_chg_eq(television_change),
      ph_01 = .format_pct_eq(phone_2001),
      ph_24 = .format_pct_eq(phone_2024),
      ph_ch = .format_chg_eq(phone_change),
      ca_01 = .format_pct_eq(car_2001),
      ca_24 = .format_pct_eq(car_2024),
      ca_ch = .format_chg_eq(car_change)
    ) |>
    select(location, tv_01, tv_24, tv_ch, ph_01, ph_24, ph_ch, ca_01, ca_24, ca_ch)
}

.format_equipment_wikitable <- function(df) {
  df |>
    mutate(
      tv_01_wt = map_chr(television_2001, ~.wikitext_shade_eq(.format_pct_eq(.), "blue")),
      tv_24_wt = map_chr(television_2024, ~.wikitext_shade_eq(.format_pct_eq(.), "blue")),
      tv_ch_wt = map_chr(television_change,  .format_change_wt_eq),
      ph_01_wt = map_chr(phone_2001,      ~.wikitext_shade_eq(.format_pct_eq(.), "green")),
      ph_24_wt = map_chr(phone_2024,      ~.wikitext_shade_eq(.format_pct_eq(.), "green")),
      ph_ch_wt = map_chr(phone_change,       .format_change_wt_eq),
      ca_01_wt = map_chr(car_2001,        ~.wikitext_shade_eq(.format_pct_eq(.), "red")),
      ca_24_wt = map_chr(car_2024,        ~.wikitext_shade_eq(.format_pct_eq(.), "red")),
      ca_ch_wt = map_chr(car_change,         .format_change_wt_eq)
    ) |>
    select(location, tv_01_wt, tv_24_wt, tv_ch_wt,
           ph_01_wt, ph_24_wt, ph_ch_wt, ca_01_wt, ca_24_wt, ca_ch_wt)
}

# ============================================================================
# Main function
# ============================================================================

#' Generate household equipment comparison table for a municipality
#'
#' @param id_muni           6-digit INE municipality code (e.g., "020101")
#' @param muni_display_name Display name for municipality (defaults to data value)
#' @param dept_display_name Display name for department (defaults to data value)
#'
#' @return list(kable = <kable HTML>, wikitable = <wikitext string>)
#'
#' @details Each table shows 3 rows (Municipality / Department / Bolivia) and
#'   10 columns (Television 2001/2024/Change, Telephone 2001/2024/Change,
#'   Motor Vehicle 2001/2024/Change). All values are INE's published
#'   percentages from the CPV 2024 tabulados.

generate_muni_equipment_tables <- function(id_muni,
                                          muni_display_name = NULL,
                                          dept_display_name = NULL) {
  if (is.null(muni_display_name) || is.null(dept_display_name)) {
    muni_meta <- equipment_data_muni |>
      filter(id_muni == !!id_muni) |>
      slice(1)
    if (is.null(muni_display_name)) muni_display_name <- muni_meta$municipality
    if (is.null(dept_display_name)) dept_display_name <- muni_meta$department
  }

  # Department row label: add " Department" suffix when names collide
  dept_label <- if (muni_display_name == dept_display_name) {
    paste0(dept_display_name, " Department")
  } else {
    dept_display_name
  }

  ctx <- .create_equipment_context_table(id_muni, muni_display_name, dept_display_name)

  ctx_labeled <- ctx |>
    mutate(location = if_else(row_number() == 2L, dept_label, location))

  # ---- HTML kable ----
  kable_html <- ctx_labeled |>
    .format_equipment_context() |>
    rename(Location = location) |>
    kbl(
      caption   = paste("Household Equipment:", muni_display_name, "Municipality"),
      col.names = c("Location",
                    "2001", "2024", "Change",
                    "2001", "2024", "Change",
                    "2001", "2024", "Change"),
      align  = "lccccccccc",
      escape = FALSE
    ) |>
    kable_classic(full_width = FALSE) |>
    add_header_above(c(" " = 1,
                       "Television" = 3,
                       "Telephone (fixed or cellular)" = 3,
                       "Motor Vehicle" = 3)) |>
    column_spec(1, border_right = TRUE) |>
    column_spec(4, border_right = TRUE) |>
    column_spec(7, border_right = TRUE)

  # ---- Wikitable ----
  wt_rows_df <- ctx_labeled |>
    .format_equipment_wikitable() |>
    mutate(display = if_else(row_number() == 1L,
                             paste0("'''", location, "'''"), location))

  wt_header <- paste0(
    "{| class=\"wikitable\"\n",
    "|+ ", muni_display_name, " Municipality: Household Equipment Ownership\n",
    "|-\n",
    "! align=left | Location",
    " !! colspan=3 | Television",
    " !! colspan=3 | Telephone (fixed or cellular)",
    " !! colspan=3 | Motor Vehicle\n",
    "|-\n",
    "! align=left | !! 2001 !! 2024 !! Change !! 2001 !! 2024 !! Change !! 2001 !! 2024 !! Change\n"
  )

  wt_body <- wt_rows_df |>
    glue::glue_data(
      "|-\n| align=left | {display}",
      " || {tv_01_wt} || {tv_24_wt} || {tv_ch_wt}",
      " || {ph_01_wt} || {ph_24_wt} || {ph_ch_wt}",
      " || {ca_01_wt} || {ca_24_wt} || {ca_ch_wt}"
    )

  source_text <- paste0(
    "Percentages are of households. ",
    "'''Source:''' [[National Institute of Statistics of Bolivia|INE Bolivia]], 2024 Bolivian Census"
  )
  source_refs <- paste0(
    '{{Cite| last = Instituto Nacional de Estadística',
    '| title = Tecnologías de Información y Comunicación: Tabulados por Municipio/TIOC',
    '| access-date = 2026-11-21| date = 2025',
    '| url = https://cpv2024.ine.gob.bo/index.php/tabulados-sobre-la-tematica-pobreza/}}',
    '<br/>',
    '{{Cite| last = Instituto Nacional de Estadística',
    '| title = Equipamiento del Hogar: Tabulados por Municipio/TIOC',
    '| access-date = 2026-11-21| date = 2025',
    '| url = https://cpv2024.ine.gob.bo/index.php/tabulados-sobre-la-tematica-pobreza/}}'
  )
  source_line <- paste0('|-\n|colspan="10"|', source_text, '<ref>', source_refs, '</ref>')

  wikitable_text <- paste0(
    wt_header,
    paste(wt_body, collapse = "\n"),
    "\n", source_line, "\n|}"
  )

  list(kable = kable_html, wikitable = wikitable_text)
}
