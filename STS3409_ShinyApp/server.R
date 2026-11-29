server <- function(input, output, session) {
  
  # Filter by monsoon season or annual maxima to address temporal dependence
  filtered_df <- reactive({
    df <- climate_df
    if (input$season == "NEM") {
      df <- df[df$month %in% c(11, 12, 1, 2, 3), ]
    } else if (input$season == "SWM") {
      df <- df[df$month %in% c(5, 6, 7, 8, 9), ]
    } else if (input$season == "max") {
      agg <- aggregate(df[[input$var]], by = list(year = df$year), FUN = max, na.rm = TRUE)
      df <- data.frame(date = as.Date(paste0(agg$year, "-12-31")), val = agg$x)
      names(df)[2] <- input$var
    }
    df
  })
  
  sample_vec <- reactive({
    x <- filtered_df()[[input$var]]
    x <- x[!is.na(x)]
    if (input$dist %in% c("gamma", "weibull")) x <- x[x > 0]
    x
  })
  
  # Core MLE computation via optim(), Score gradient, and Observed Fisher Information
  mle_res <- reactive({
    x <- sample_vec()
    init <- switch(input$dist,
                   "norm"    = c(mean(x), sd(x)),
                   "gamma"   = c((mean(x) / sd(x))^2, mean(x) / var(x)),
                   "weibull" = c(1.5, mean(x))
    )
    
    opt <- optim(
      par = init,
      fn = function(p) -loglik_fn(p, x, input$dist),
      method = "BFGS",
      hessian = TRUE
    )
    
    est <- opt$par
    names(est) <- switch(input$dist,
                         "norm"    = c("mu (Mean)", "sigma (SD)"),
                         "gamma"   = c("alpha (Shape)", "beta (Rate)"),
                         "weibull" = c("k (Shape)", "lambda (Scale)")
    )
    
    score_vec <- grad(function(p) loglik_fn(p, x, input$dist), est)
    fisher_mat <- opt$hessian
    cov_mat <- solve(fisher_mat)
    se <- sqrt(diag(cov_mat))
    
    wald_low  <- est - 1.96 * se
    wald_high <- est + 1.96 * se
    prof <- compute_profile_ci(x, est, -opt$value, input$dist)
    
    list(
      x = x, est = est, logLik = -opt$value, aic = 2 * 2 - 2 * (-opt$value),
      score = score_vec, fisher = fisher_mat, cov = cov_mat, se = se,
      wald = cbind(wald_low, wald_high), prof = prof
    )
  })
  
  # Tab 1: Data Explorer
  output$ts_plot <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    df <- filtered_df()
    plot(df$date, df[[input$var]], type = "l", col = "#2c7fb8",
         main = paste("Time Series:", input$var), xlab = "Date", ylab = input$var)
  })
  
  output$monthly_box <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    boxplot(climate_df[[input$var]] ~ climate_df$month, col = "#7fcdbb",
            main = "Seasonal Climatology by Month (1–12)", xlab = "Month", ylab = input$var)
  })
  
  output$eda_hist <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    hist(sample_vec(), breaks = 45, col = "#41b6c4", border = "white",
         main = paste("Empirical Distribution (", input$season, ")"), xlab = input$var)
  })
  
  # Tab 2: MLE & Score Engine
  output$mle_out <- renderPrint({
    r <- mle_res()
    cat("Sample Size (n)          :", length(r$x), "\n")
    cat("Maximized Log-Likelihood :", round(r$logLik, 4), "\n")
    cat("AIC                      :", round(r$aic, 4), "\n")
    cat("Score Vector U(theta_hat):", round(r$score, 6), " (≈ 0 at MLE root)\n")
  })
  
  output$param_table <- renderTable({
    r <- mle_res()
    data.frame(
      Parameter = names(r$est),
      MLE_Estimate = round(r$est, 5),
      Standard_Error = round(r$se, 5),
      z_value = round(r$est / r$se, 3)
    )
  })
  
  # Tab 3: Likelihood Surfaces (2D Contour & 3D Plotly)
  surface_grid <- reactive({
    r <- mle_res(); x <- r$x; p1 <- r$est[1]; p2 <- r$est[2]
    g1 <- seq(p1 - 4 * r$se[1], p1 + 4 * r$se[1], length.out = 45)
    g2 <- seq(max(1e-5, p2 - 4 * r$se[2]), p2 + 4 * r$se[2], length.out = 45)
    z <- outer(g1, g2, Vectorize(function(a, b) loglik_fn(c(a, b), x, input$dist)))
    list(g1 = g1, g2 = g2, z = z, p1 = p1, p2 = p2, names = names(r$est))
  })
  
  output$contour_2d <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    s <- surface_grid()
    contour(s$g1, s$g2, s$z, nlevels = 22, col = "#253494",
            xlab = s$names[1], ylab = s$names[2], main = "2D Log-Likelihood Contour Surface")
    points(s$p1, s$p2, pch = 19, col = "red", cex = 1.6)
    legend("topright", legend = "MLE Optimum", pch = 19, col = "red")
  })
  
  output$surface_3d <- renderPlotly({
    s <- surface_grid()
    plot_ly(x = s$g1, y = s$g2, z = t(s$z), type = "surface") %>%
      layout(scene = list(xaxis = list(title = s$names[1]),
                          yaxis = list(title = s$names[2]),
                          zaxis = list(title = "Log-Likelihood")))
  })
  
  # Tab 4: Fisher Info & Wald vs Profile Likelihood CIs
  output$fisher_out <- renderPrint({
    r <- mle_res()
    cat("=== Observed Fisher Information Matrix I(theta_hat) ===\n")
    print(round(r$fisher, 4))
    cat("\n=== Asymptotic Covariance Matrix I(theta_hat)^(-1) ===\n")
    print(round(r$cov, 6))
  })
  
  output$ci_compare_table <- renderTable({
    r <- mle_res()
    data.frame(
      Parameter = names(r$est),
      MLE = round(r$est, 5),
      Wald_95_Lower = round(r$wald[, 1], 5),
      Wald_95_Upper = round(r$wald[, 2], 5),
      Profile_95_Lower = round(r$prof$ci[, 1], 5),
      Profile_95_Upper = round(r$prof$ci[, 2], 5)
    )
  })
  
  output$profile_plot <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    r <- mle_res(); p1 <- r$est[1]
    span <- max(3.5 * r$se[1], abs(p1) * 0.002)
    grid_p1 <- seq(p1 - span, p1 + span, length.out = 50)
    prof_vals <- sapply(grid_p1, function(v) r$prof$prof_p1(v) + r$prof$cutoff)
    plot(grid_p1, prof_vals, type = "l", lwd = 2.5, col = "#253494",
         xlab = names(r$est)[1], ylab = "Profile Log-Likelihood",
         main = paste("Profile Log-Likelihood Curve & 95% Cutoff:", names(r$est)[1]))
    abline(h = r$prof$cutoff, col = "red", lty = 2, lwd = 2)
    abline(v = r$prof$ci[1, ], col = "darkgreen", lty = 3, lwd = 2)
    legend("bottomright", legend = c("Profile LL", "95% Chi-Sq Cutoff", "Profile 95% CI"),
           col = c("#253494", "red", "darkgreen"), lty = c(1, 2, 3), lwd = 2)
  })
  
  # Tab 5: Goodness-of-Fit Diagnostics (Density, Empirical vs Theoretical CDF, Q-Q Plot)
  output$dens_overlay <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    r <- mle_res(); x <- r$x
    hist(x, prob = TRUE, breaks = 45, col = "lightgray", border = "white",
         main = "Empirical Histogram + Fitted Density", xlab = input$var)
    gx <- seq(min(x), max(x), length.out = 250)
    dens <- switch(input$dist,
                   "norm"    = dnorm(gx, r$est[1], r$est[2]),
                   "gamma"   = dgamma(gx, r$est[1], r$est[2]),
                   "weibull" = dweibull(gx, r$est[1], r$est[2])
    )
    lines(gx, dens, col = "red", lwd = 2.5)
  })
  
  output$cdf_overlay <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    r <- mle_res(); x <- r$x
    plot(ecdf(x), col = "#2c7fb8", main = "Empirical vs Theoretical CDF", xlab = input$var)
    gx <- seq(min(x), max(x), length.out = 250)
    cdf_vals <- switch(input$dist,
                       "norm"    = pnorm(gx, r$est[1], r$est[2]),
                       "gamma"   = pgamma(gx, r$est[1], r$est[2]),
                       "weibull" = pweibull(gx, r$est[1], r$est[2])
    )
    lines(gx, cdf_vals, col = "red", lwd = 2.5)
    legend("bottomright", legend = c("Empirical CDF", "Fitted Theoretical CDF"),
           col = c("#2c7fb8", "red"), lwd = 2)
  })
  
  output$qq_plot <- renderPlot({
    op <- par(mar = c(4.5, 4.5, 3, 1.5))
    on.exit(par(op))
    r <- mle_res(); x <- sort(r$x); p <- ppoints(length(x))
    tq <- switch(input$dist,
                 "norm"    = qnorm(p, r$est[1], r$est[2]),
                 "gamma"   = qgamma(p, r$est[1], r$est[2]),
                 "weibull" = qweibull(p, r$est[1], r$est[2])
    )
    plot(tq, x, pch = 16, cex = 0.5, col = "#2c7fb8",
         xlab = "Theoretical Quantiles", ylab = "Empirical Quantiles",
         main = "Goodness-of-Fit Q-Q Plot")
    abline(0, 1, col = "red", lwd = 2)
  })
}