# WMP Dashboard – UI
library(shiny)
library(ggplot2)
library(ggiraph)
library(ggthemes)
library(tidyverse)
library(extrafont)
library(patchwork)
library(tibble)
library(readxl)

ui <- fluidPage(

  # ── Custom CSS ───────────────────────────────────────────────────────────────
  tags$head(tags$style(HTML("

    /* ── Base ── */
    body {
      font-family: 'Helvetica Neue', Arial, sans-serif;
      font-size: 14px;
      background-color: #f0f2f5;
      color: #2c2c2c;
    }

    /* ── Top header bar ── */
    .app-header {
      background-color: #002868;
      color: #ffffff;
      padding: 16px 24px 12px 24px;
      margin: -15px -15px 18px -15px;
      border-bottom: 4px solid #BF0A30;
    }
    .app-header h3 {
      margin: 0 0 3px 0;
      font-size: 18px;
      font-weight: 700;
      letter-spacing: 0.2px;
    }
    .app-header .subtitle {
      font-size: 12.5px;
      opacity: 0.82;
      margin: 0 0 7px 0;
    }
    .app-header a { color: #a8c8ff; text-decoration: none; }
    .app-header a:hover { color: #ffffff; text-decoration: underline; }

    /* ── Intro description box ── */
    .intro-box {
      background-color: #ffffff;
      border: 1px solid #d0d5de;
      border-left: 4px solid #002868;
      border-radius: 4px;
      padding: 11px 15px;
      margin-bottom: 16px;
      font-size: 13px;
      color: #444;
      line-height: 1.6;
    }

    /* ── Sidebar card ── */
    .well {
      background-color: #ffffff;
      border: 1px solid #d0d5de;
      border-radius: 6px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.07);
      padding: 14px 16px 10px 16px;
    }

    /* ── Section dividers inside sidebar ── */
    .section-label {
      font-size: 10.5px;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.9px;
      color: #002868;
      border-bottom: 2px solid #002868;
      padding-bottom: 4px;
      margin: 14px 0 10px 0;
    }
    .section-label:first-child { margin-top: 2px; }

    /* ── Slider track colour ── */
    .irs--shiny .irs-bar {
      background-color: #002868;
      border-top-color: #002868;
      border-bottom-color: #002868;
    }
    .irs--shiny .irs-handle { border-color: #002868; }
    .irs--shiny .irs-from,
    .irs--shiny .irs-to,
    .irs--shiny .irs-single { background-color: #002868; }

    /* ── Action buttons ── */
    .btn-run {
      background-color: #002868;
      color: #ffffff;
      border: none;
      border-radius: 4px;
      font-size: 13px;
      font-weight: 600;
      width: 100%;
      padding: 7px 0;
      margin-top: 4px;
      cursor: pointer;
    }
    .btn-run:hover, .btn-run:focus {
      background-color: #001a45;
      color: #ffffff;
      outline: none;
    }
    .btn-reset {
      background-color: #ffffff;
      color: #555;
      border: 1px solid #bbb;
      border-radius: 4px;
      font-size: 13px;
      width: 100%;
      padding: 7px 0;
      margin-top: 4px;
      cursor: pointer;
    }
    .btn-reset:hover { background-color: #f0f0f0; }

    /* ── Chart container ── */
    .chart-panel {
      background-color: #ffffff;
      border: 1px solid #d0d5de;
      border-radius: 6px;
      padding: 14px 16px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.07);
      min-height: 580px;
    }

    /* ── Footer ── */
    .footer-bar {
      font-size: 11.5px;
      color: #888;
      padding: 12px 4px 6px 4px;
      border-top: 1px solid #d0d5de;
      margin-top: 14px;
      line-height: 1.7;
    }

  "))),

  # ── Header ───────────────────────────────────────────────────────────────────
  div(class = "app-header",
    h3("WMP Macroeconomic Model Dashboard"),
    div(class = "subtitle",
        "A Long-Run Economic Model for Projecting the Finances of the US Government"),
    tags$small(
      tags$a(
        href   = "https://www.aei.org/research-products/working-paper/a-new-long-run-economic-model-basis-for-projecting-the-finances-of-the-us-government/",
        target = "_blank", "AEI Working Paper (2025)"
      ),
      HTML(" &nbsp;&bull;&nbsp; "),
      tags$a(
        href   = "https://www.aei.org/economics/updated-fiscal-projections/",
        target = "_blank", "2026 Updated Projections"
      )
    )
  ),

  # ── Intro ─────────────────────────────────────────────────────────────────────
  div(class = "intro-box",
    "This dashboard is a companion to ",
    tags$strong("Warshawsky, Mantus, and Pang (2025)"),
    " and the 2026 updated projections by Warshawsky. Adjust the sliders and click ",
    tags$strong("Run Model"), " to generate alternative scenarios alongside the baseline.",
    " Up to 4 alternatives can be shown simultaneously."
  ),

  # ── Layout ───────────────────────────────────────────────────────────────────
  sidebarLayout(

    sidebarPanel(
      width = 3,

      # Economic parameters
      div(class = "section-label", "Economic Parameters"),

      sliderInput("inv_coeff_input", "Investment Share of GDP",
                  ticks = FALSE, min = 0.18, max = 0.24, value = 0.21, step = 0.005),
      sliderInput("g1_input", "General Productivity Growth",
                  ticks = FALSE, min = 0.014, max = 0.022, value = 0.018, step = 0.001),
      sliderInput("g3_input", "Health Care Productivity Growth",
                  ticks = FALSE, min = 0, max = 0.008, value = 0.004, step = 0.001),
      sliderInput("hc_inc_el_input", "HC Income Elasticity",
                  ticks = FALSE, min = 0.8, max = 1.6, value = 1.2, step = 0.1),
      sliderInput("hc_pri_el_input", "HC Price Elasticity",
                  ticks = FALSE, min = -1.1, max = 0.1, value = -0.5, step = 0.1),
      sliderInput("rgov_0_input", "Initial Real Interest Rate (%)",
                  ticks = FALSE, min = 1.7, max = 2.7, value = 2.2, step = 0.1),

      # Fiscal parameters
      div(class = "section-label", "Fiscal Policy Parameters"),

      sliderInput("non_health_cut_input", "Cut Non-Health Spending (%)",
                  ticks = FALSE, min = 0, max = 15, value = 0, step = 1),
      sliderInput("income_tax_raise_input", "Raise Income Tax (%)",
                  ticks = FALSE, min = 0, max = 2, value = 0, step = 0.5),
      sliderInput("payroll_tax_raise_input", "Raise Payroll Tax (%)",
                  ticks = FALSE, min = 0, max = 2, value = 0, step = 0.5),
      sliderInput("ssa_rep_rate_raise_input", "Reduce SS Replacement Rate (%)",
                  ticks = FALSE, min = 0, max = 10, value = 0, step = 1),

      br(),
      fluidRow(
        column(5, actionButton("reset_sliders", "Reset",     class = "btn-reset")),
        column(7, actionButton("run_model",     "Run Model", class = "btn-run"))
      )
    ),

    mainPanel(
      width = 9,
      div(class = "chart-panel",
          girafeOutput("debt_gdp", height = "560px"))
    )
  ),

  # ── Footer ───────────────────────────────────────────────────────────────────
  div(class = "footer-bar",
    "The American Enterprise Institute (AEI) is a nonpartisan, nonprofit, 501(c)(3)
     educational organization and does not take institutional positions on any issues.
     The views expressed are those of the authors.", tags$br(),
    "Dashboard developed by Ali Melad."
  )
)
