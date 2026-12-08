ui <- page_sidebar(
  title = "STS3409: Interactive MLE for Malaysian Climate Indicators (Kuala lumpur,1964–2014)",
  theme = bs_theme(bootswatch = "flatly"),
  
  sidebar = sidebar(
    width = 300,
    selectInput(
      "var", "1. Climate Variable:",
      choices = c(
        "Temperature (°C)" = "temp_C",
        "Precipitation (mm/day)" = "rain_mm",
        "Wind Speed (m/s)" = "wind_ms"
      )
    ),
    selectInput(
      "season", "2. Temporal / Monsoon Subset:",
      choices = c(
        "Full Daily Series (All Months)" = "all",
        "Northeast Monsoon (Nov–Mar)" = "NEM",
        "Southwest Monsoon (May–Sep)" = "SWM",
        "Annual Maxima (Block Maxima)" = "max"
      )
    ),
    selectInput(
      "dist", "3. Parametric Distribution:",
      choices = c(
        "Normal (Gaussian)" = "norm",
        "Gamma" = "gamma",
        "Weibull" = "weibull"
      )
    ),
    radioButtons(
      "surf_type", "4. Likelihood Surface View:",
      choices = c("2D Contour Plot" = "2d", "Interactive 3D Surface" = "3d"),
      inline = TRUE
    ),
    hr(),
    helpText("Data Source: NASA Earthdata GLDAS-2.0 Daily (0.25°), Malaysia Domain.")
  ),
  
  navset_card_tab(
    nav_panel(
      "1. Data Explorer",
      layout_columns(
        plotOutput("ts_plot", height = "340px"),
        plotOutput("monthly_box", height = "340px")
      ),
      plotOutput("eda_hist", height = "300px")
    ),
    nav_panel(
      "2. MLE & Score Engine",
      verbatimTextOutput("mle_out"),
      tableOutput("param_table")
    ),
    nav_panel(
      "3. Likelihood Surface",
      conditionalPanel("input.surf_type == '2d'", plotOutput("contour_2d", height = "520px")),
      conditionalPanel("input.surf_type == '3d'", plotlyOutput("surface_3d", height = "520px"))
    ),
    nav_panel(
      "4. Fisher Info & Profile CIs",
      verbatimTextOutput("fisher_out"),
      tableOutput("ci_compare_table"),
      plotOutput("profile_plot", height = "340px")
    ),
    nav_panel(
      "5. Goodness-of-Fit Diagnostics",
      layout_columns(
        plotOutput("dens_overlay", height = "360px"),
        plotOutput("cdf_overlay", height = "360px")
      ),
      plotOutput("qq_plot", height = "360px")
    )
  )
)
