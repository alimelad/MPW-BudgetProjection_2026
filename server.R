# WMP Dashboard – Server
# All paths are relative to the repo root so the app deploys cleanly on shinyapps.io
rm(list = ls())

# Load packages
library(shiny)
library(ggplot2)
library(ggiraph)
library(ggthemes)
library(tidyverse)
library(extrafont)
library(patchwork)
library(tibble)
library(readxl)
library(writexl)

# Source helper functions (relative to repo root)
source("Do/init_fct.R")
source("Do/simulation_fct.R")
source("Do/init_df_hc_el.R")

years <- 2024:2097

# Compute baseline at startup
df_projections      <- init_model(df_hc_el = init_df_hc_el())
baseline_projections <- estimate_model(df_projections = df_projections,
                                       years = years) %>%
  mutate(
    debt_to_gdp     = (D / Y) * 100,
    deficit_to_gdp  = (deficit / Y) * 100,
    nhe_to_gdp      = ((f_2 * p_rel) / Y) * 100,
    welfare         = ((C - f_2 * p_rel) * 1e12) / population,
    welfare_growth  = ((welfare - lag(welfare)) / lag(welfare)) * 100,
    tooltip_text_debt    = paste0(year, "\n", round(debt_to_gdp,    1), "%"),
    tooltip_text_deficit = paste0(year, "\n", round(deficit_to_gdp, 1), "%"),
    tooltip_text_nhe     = paste0(year, "\n", round(nhe_to_gdp,     1), "%"),
    tooltip_text_welfare = paste0(year, "\n", round(welfare_growth,  1), "%")
  )

# Storage frames for up to 4 alternative scenarios
df_debt    <- data.frame(year = years, baseline = baseline_projections$debt_to_gdp,
                         alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
df_deficit <- data.frame(year = years, baseline = baseline_projections$deficit_to_gdp,
                         alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
df_nhe     <- data.frame(year = years, baseline = baseline_projections$nhe_to_gdp,
                         alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
df_welfare <- data.frame(year = years, baseline = baseline_projections$welfare_growth,
                         alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)

# Shared plot settings
base_size_set    <- 10
base_plot_size   <- 1
background_color <- "gray97"

# Scenario label lookup
scenario_labels <- c(
  baseline = "Baseline",
  alt_1    = "Alternative 1",
  alt_2    = "Alternative 2",
  alt_3    = "Alternative 3",
  alt_4    = "Alternative 4"
)

# Re-run the model for a given parameter set
simulate_model <- function(
    a1                       = 0.213,
    g1_input                 = 0.018,
    g3_input                 = 0.004,
    rgov_0_input             = 0.022,
    hc_inc_el_input          = 1.2,
    hc_pri_el_input          = -0.5,
    non_health_spending_cut  = 1,
    income_tax_raise_input   = 0,
    payroll_tax_raise_input  = 0,
    ssa_rep_rate_raise_input = 0
) {
  df_proj <- init_model(
    g1_input               = g1_input,
    g3_input               = g3_input,
    inv_coeff_input        = a1,
    rgov_0_input           = rgov_0_input,
    income_tax_raise       = income_tax_raise_input,
    payroll_tax_raise      = payroll_tax_raise_input,
    non_health_spending_cut = non_health_spending_cut,
    ssa_rep_rate_raise     = ssa_rep_rate_raise_input,
    df_hc_el               = init_df_hc_el(
      years             = years,
      hc_inc_el_input   = hc_inc_el_input,
      hc_pri_el_input   = hc_pri_el_input
    )
  )
  df_proj <- estimate_model(
    inv_coeff               = a1,
    df_projections          = df_proj,
    non_health_spending_cut = non_health_spending_cut,
    years                   = years
  )
  df_proj %>%
    mutate(
      debt_to_gdp     = (D / Y) * 100,
      deficit_to_gdp  = (deficit / Y) * 100,
      nhe_to_gdp      = ((f_2 * p_rel) / Y) * 100,
      welfare         = ((C - (f_2 * p_rel)) * 1e12) / population,
      welfare_growth  = ((welfare - lag(welfare)) / lag(welfare)) * 100,
      tooltip_text_debt    = paste0(year, "\n", round(debt_to_gdp,    1), "%"),
      tooltip_text_deficit = paste0(year, "\n", round(deficit_to_gdp, 1), "%"),
      tooltip_text_nhe     = paste0(year, "\n", round(nhe_to_gdp,     1), "%"),
      tooltip_text_welfare = paste0(year, "\n", round(welfare_growth,  1), "%")
    )
}

# Shared ggplot theme (no external fonts required — works on shinyapps.io)
theme_wmp <- theme_bw(base_family = "", base_size = base_size_set) +
  theme(
    plot.title       = element_text(face = "bold", size = 9.5),
    plot.background  = element_rect(color = background_color, fill = NA, linewidth = 1),
    panel.grid.minor = element_blank(),
    axis.title       = element_text(size = 8),
    axis.text        = element_text(size = 8)
  )

# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  values <- reactiveValues(
    inv_coeff_input          = 0.213,
    g1_input                 = 0.018,
    g3_input                 = 0.004,
    rgov_0_input             = 0.022,
    hc_inc_el_input          = 1.2,
    hc_pri_el_input          = -0.5,
    non_health_spending_cut  = 1,
    income_tax_raise_input   = 0,
    payroll_tax_raise_input  = 0,
    ssa_rep_rate_raise_input = 0,
    alt_counter              = 0
  )

  output$debt_gdp <- renderGirafe({

    df_projections <- simulate_model(
      a1                       = values$inv_coeff_input,
      g1_input                 = values$g1_input,
      g3_input                 = values$g3_input,
      rgov_0_input             = values$rgov_0_input,
      non_health_spending_cut  = values$non_health_spending_cut,
      income_tax_raise_input   = values$income_tax_raise_input,
      payroll_tax_raise_input  = values$payroll_tax_raise_input,
      ssa_rep_rate_raise_input = values$ssa_rep_rate_raise_input,
      hc_inc_el_input          = values$hc_inc_el_input,
      hc_pri_el_input          = values$hc_pri_el_input
    )

    # ── Baseline-only display ────────────────────────────────────────────────
    if (values$alt_counter == 0) {

      gg_plot_debt <- ggplot() + theme_wmp +
        geom_point_interactive(data = baseline_projections, color = "#002868",
                               size = base_plot_size,
                               aes(x = year, y = debt_to_gdp,
                                   data_id = year, tooltip = tooltip_text_debt)) +
        xlim(2020, 2100) +
        labs(title = "Panel A. Projected Debt to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_deficit <- ggplot() + theme_wmp +
        geom_point_interactive(data = baseline_projections, color = "#BF0A30",
                               size = base_plot_size,
                               aes(x = year, y = deficit_to_gdp,
                                   data_id = year, tooltip = tooltip_text_deficit)) +
        xlim(2020, 2100) +
        labs(title = "Panel B. Projected Deficit to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_nhe <- ggplot() + theme_wmp +
        geom_point_interactive(data = baseline_projections, color = "darkred",
                               size = base_plot_size,
                               aes(x = year, y = nhe_to_gdp,
                                   data_id = year, tooltip = tooltip_text_nhe)) +
        xlim(2020, 2100) +
        labs(title = "Panel C. Projected NHE to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_welfare <- ggplot() + theme_wmp +
        geom_point_interactive(data = baseline_projections, color = "darkgreen",
                               size = base_plot_size,
                               aes(x = year, y = welfare_growth,
                                   data_id = year, tooltip = tooltip_text_welfare)) +
        xlim(2026, 2100) +
        labs(title = "Panel D. Projected Welfare Growth Rate, 2026\u20132097 (%)",
             x = "Year", y = "Annual Percent Change")

    # ── Multi-scenario display ───────────────────────────────────────────────
    } else {

      alt_num <- if (values$alt_counter >= 5) {
        paste0("alt_", (values$alt_counter %% 5) + 1)
      } else {
        paste0("alt_", values$alt_counter %% 5)
      }

      # Persist latest scenario series in global storage frames
      df_debt[[alt_num]]    <<- df_projections$debt_to_gdp
      df_deficit[[alt_num]] <<- df_projections$deficit_to_gdp
      df_nhe[[alt_num]]     <<- df_projections$nhe_to_gdp
      df_welfare[[alt_num]] <<- df_projections$welfare_growth

      # Helper to build a long scenario frame with display labels + tooltip
      make_long <- function(df_wide, col, tooltip_col) {
        df_wide %>%
          pivot_longer(!year, names_to = "Scenario", values_to = col) %>%
          mutate(
            Scenario_disp  = recode(Scenario, !!!scenario_labels),
            !!tooltip_col := paste0(Scenario_disp, "\n", year, "\n",
                                    round(.data[[col]], 1), "%")
          )
      }

      df_debt_fig    <- make_long(df_debt, "debt_to_gdp", "tooltip_text_debt")
      df_deficit_fig <- make_long(df_deficit, "deficit_to_gdp", "tooltip_text_deficit")
      df_nhe_fig     <- make_long(df_nhe, "nhe_to_gdp", "tooltip_text_nhe")
      df_welfare_fig <- make_long(df_welfare, "welfare_growth", "tooltip_text_welfare")

      shape_vals <- c(baseline = 19, alt_1 = 1, alt_2 = 1, alt_3 = 1, alt_4 = 1)

      gg_plot_debt <- ggplot() + theme_wmp + theme(legend.position = "") +
        geom_point_interactive(data = df_debt_fig, size = base_plot_size,
                               aes(x = year, y = debt_to_gdp,
                                   shape = Scenario, color = Scenario,
                                   data_id = year, tooltip = tooltip_text_debt)) +
        scale_shape_manual_interactive(values = shape_vals) +
        scale_color_manual_interactive(
          values = c(baseline = "#002868", alt_1 = "#002868",
                     alt_2 = "gray40", alt_3 = "gray70", alt_4 = "gray85")) +
        xlim(2020, 2100) +
        labs(title = "Panel A. Projected Debt to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_deficit <- ggplot() + theme_wmp + theme(legend.position = "") +
        geom_point_interactive(data = df_deficit_fig, size = base_plot_size,
                               aes(x = year, y = deficit_to_gdp,
                                   shape = Scenario, color = Scenario,
                                   data_id = year, tooltip = tooltip_text_deficit)) +
        scale_shape_manual_interactive(values = shape_vals) +
        scale_color_manual_interactive(
          values = c(baseline = "#BF0A30", alt_1 = "#BF0A30",
                     alt_2 = "salmon3", alt_3 = "salmon", alt_4 = "lightsalmon")) +
        xlim(2020, 2100) +
        labs(title = "Panel B. Projected Deficit to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_nhe <- ggplot() + theme_wmp + theme(legend.position = "") +
        geom_point_interactive(data = df_nhe_fig, size = base_plot_size,
                               aes(x = year, y = nhe_to_gdp,
                                   shape = Scenario, color = Scenario,
                                   data_id = year, tooltip = tooltip_text_nhe)) +
        scale_shape_manual_interactive(values = shape_vals) +
        scale_color_manual_interactive(
          values = c(baseline = "darkred", alt_1 = "darkred",
                     alt_2 = "red1", alt_3 = "salmon3", alt_4 = "salmon")) +
        xlim(2020, 2100) +
        labs(title = "Panel C. Projected NHE to GDP, 2024\u20132097 (%)",
             x = "Year", y = "Percentage of GDP")

      gg_plot_welfare <- ggplot() + theme_wmp + theme(legend.position = "") +
        geom_point_interactive(data = df_welfare_fig, size = base_plot_size,
                               aes(x = year, y = welfare_growth,
                                   shape = Scenario, color = Scenario,
                                   data_id = year, tooltip = tooltip_text_welfare)) +
        scale_shape_manual_interactive(values = shape_vals) +
        scale_color_manual_interactive(
          values = c(baseline = "darkgreen", alt_1 = "darkgreen",
                     alt_2 = "green3", alt_3 = "green", alt_4 = "springgreen")) +
        xlim(2026, 2100) +
        labs(title = "Panel D. Projected Welfare Growth Rate, 2026\u20132097 (%)",
             x = "Year", y = "Annual Percent Change")
    }

    final_plot <- (gg_plot_debt + gg_plot_deficit) / (gg_plot_nhe + gg_plot_welfare)
    girafe(ggobj = final_plot, height_svg = 6, width_svg = 9)
  })

  # ── Run Model ───────────────────────────────────────────────────────────────
  observeEvent(input$run_model, {
    values$inv_coeff_input          <- input$inv_coeff_input
    values$g1_input                 <- input$g1_input
    values$g3_input                 <- input$g3_input
    values$rgov_0_input             <- input$rgov_0_input / 100
    values$hc_inc_el_input          <- input$hc_inc_el_input
    values$hc_pri_el_input          <- input$hc_pri_el_input
    values$non_health_spending_cut  <- 1 - input$non_health_cut_input / 100
    values$income_tax_raise_input   <- input$income_tax_raise_input / 100
    values$payroll_tax_raise_input  <- input$payroll_tax_raise_input / 100
    values$ssa_rep_rate_raise_input <- input$ssa_rep_rate_raise_input / 100
    values$alt_counter              <- values$alt_counter + 1
  })

  # ── Reset ───────────────────────────────────────────────────────────────────
  observeEvent(input$reset_sliders, {
    updateSliderInput(session, "inv_coeff_input",          value = 0.21)
    updateSliderInput(session, "g1_input",                 value = 0.018)
    updateSliderInput(session, "g3_input",                 value = 0.004)
    updateSliderInput(session, "rgov_0_input",             value = 2.2)
    updateSliderInput(session, "hc_inc_el_input",          value = 1.2)
    updateSliderInput(session, "hc_pri_el_input",          value = -0.5)
    updateSliderInput(session, "non_health_cut_input",     value = 0)
    updateSliderInput(session, "income_tax_raise_input",   value = 0)
    updateSliderInput(session, "payroll_tax_raise_input",  value = 0)
    updateSliderInput(session, "ssa_rep_rate_raise_input", value = 0)

    values$inv_coeff_input          <- 0.213
    values$g1_input                 <- 0.018
    values$g3_input                 <- 0.004
    values$rgov_0_input             <- 0.022
    values$hc_inc_el_input          <- 1.2
    values$hc_pri_el_input          <- -0.5
    values$non_health_spending_cut  <- 1
    values$income_tax_raise_input   <- 0
    values$payroll_tax_raise_input  <- 0
    values$ssa_rep_rate_raise_input <- 0
    values$alt_counter              <- 0

    df_debt    <<- data.frame(year = years, baseline = baseline_projections$debt_to_gdp,
                              alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
    df_deficit <<- data.frame(year = years, baseline = baseline_projections$deficit_to_gdp,
                              alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
    df_nhe     <<- data.frame(year = years, baseline = baseline_projections$nhe_to_gdp,
                              alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
    df_welfare <<- data.frame(year = years, baseline = baseline_projections$welfare_growth,
                              alt_1 = NA, alt_2 = NA, alt_3 = NA, alt_4 = NA)
  })
}
