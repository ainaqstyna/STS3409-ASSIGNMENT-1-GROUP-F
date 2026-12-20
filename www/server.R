library(shiny)
library(dplyr)
library(plotly)

clean_data <- read.csv("cleaned_asean_climate.csv") %>%
  mutate(Date = as.Date(Date), MonthLabel = factor(month.abb[Month], month.abb))

vars <- list(
  Tair_C   = list(lab = "Air temperature (°C)", col = "#e76f51", scale = "RdBu",   emoji = "🌡️", mood = "Solar Heatwave Skin"),
  Wind_ms  = list(lab = "Wind speed (m/s)",     col = "#087e8b", scale = "Viridis", emoji = "🌬️", mood = "Typhoon Cyan Skin"),
  Qair_gkg = list(lab = "Specific humidity (g/kg)", col = "#4361ee", scale = "PuBuGn", emoji = "💧", mood = "Rainforest Indigo Skin")
)

dists <- list(
  norm = list(label = "Normal", names = c("Mean (μ)", "SD (σ)"), pos = c(FALSE, TRUE),
              d = dnorm, p = pnorm, q = qnorm, start = function(m, s) c(m, s)),
  gamma = list(label = "Gamma", names = c("Shape (α)", "Rate (β)"), pos = c(TRUE, TRUE),
               d = dgamma, p = pgamma, q = qgamma, start = function(m, s) c(m^2, m) / s^2),
  weibull = list(label = "Weibull", names = c("Shape (k)", "Scale (λ)"), pos = c(TRUE, TRUE),
                 d = dweibull, p = pweibull, q = qweibull,
                 start = function(m, s) { k <- (m / s)^1.086; c(k, m / gamma(1 + 1 / k)) })
)

loglik <- function(th, x, D) {
  if (any(th[D$pos] <= 0)) return(-1e12)
  sum(D$d(x, th[1], th[2], log = TRUE))
}

fit_mle <- function(x, D) {
  start <- D$start(mean(x), sd(x))
  start[D$pos] <- log(start[D$pos])
  nat <- function(p) { p[D$pos] <- exp(p[D$pos]); p }
  opt <- optim(start, function(p) -loglik(nat(p), x, D), method = "BFGS",
               control = list(maxit = 500, reltol = 1e-12))
  est <- nat(opt$par)
  list(est = est, max_ll = loglik(est, x, D))
}

style <- function(p, x = "", y = "") {
  layout(
    p,
    xaxis = list(title = x),
    yaxis = list(title = y),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    font = list(family = "Nunito"),
    legend = list(orientation = "h", y = 1.12)
  )
}

gev_ll <- function(th, x) {
  mu <- th[1]; s <- th[2]; xi <- th[3]
  if (s <= 0) return(-1e10)
  z <- (x - mu) / s
  if (abs(xi) < 1e-6) return(sum(-log(s) - z - exp(-z)))
  t <- 1 + xi * z
  if (any(t <= 0)) return(-1e10)
  sum(-log(s) - (1 + 1 / xi) * log(t) - t^(-1 / xi))
}

gev_q <- function(p, th) {
  y <- -log(p)
  if (abs(th[3]) < 1e-6) th[1] - th[2] * log(y) else th[1] + th[2] / th[3] * (y^(-th[3]) - 1)
}

calc_skew <- function(x) {
  s <- sd(x)
  if (is.na(s) || s == 0) return(0)
  mean(((x - mean(x)) / s)^3)
}

server <- function(input, output, session) {
  v <- reactive(vars[[input$var]])
  D <- reactive(dists[[input$dist]])
  
  # Adaptive Weather-Mood Skin switcher
  observe({
    session$sendCustomMessage("setMood", paste0("theme-", input$var))
  })
  
  # Reveal toggle for MLE Game
  game_show <- reactiveVal(FALSE)
  observeEvent(input$game_reveal, { game_show(!game_show()) })
  observeEvent(list(input$var, input$dist, input$subset_mode), { game_show(FALSE) })
  
  observeEvent(input$reset_btn, {
    updateSelectInput(session, "var", selected = "Wind_ms")
    updateRadioButtons(session, "subset_mode", selected = "all")
    updateSelectInput(session, "selected_month", selected = 1)
    updateSliderInput(session, "year_range", value = c(1961, 2014))
    updateSelectInput(session, "dist", selected = "weibull")
    updateSliderInput(session, "conf_level", value = 0.95)
    game_show(FALSE)
  })
  
  # Base data filtered by variable & year range
  year_df <- reactive({
    clean_data %>%
      filter(Year >= input$year_range[1], Year <= input$year_range[2],
             is.finite(.data[[input$var]]))
  })
  
  # Active subset filtered by season / single month / annual maxima
  filtered_df <- reactive({
    df <- year_df()
    seasons <- c(nem = "Northeast Monsoon", swm = "Southwest Monsoon", inter = "Inter-Monsoon")
    if (input$subset_mode %in% names(seasons)) {
      df <- filter(df, Season == seasons[[input$subset_mode]])
    } else if (input$subset_mode == "month") {
      df <- filter(df, Month == as.integer(input$selected_month))
    } else if (input$subset_mode == "ann_max") {
      df <- df %>% group_by(Year) %>%
        slice_max(.data[[input$var]], n = 1, with_ties = FALSE) %>% ungroup()
    }
    df
  })
  
  x_vec <- reactive(filtered_df()[[input$var]])
  
  subset_label <- reactive({
    switch(
      input$subset_mode,
      nem     = "Northeast Monsoon (Nov–Mar)",
      swm     = "Southwest Monsoon (May–Sep)",
      inter   = "Inter-Monsoon (Apr, Oct)",
      month   = paste0("Month: ", month.name[as.integer(input$selected_month)]),
      ann_max = "Annual Maxima",
      all     = "All Days"
    )
  })
  
  # Fit MLE once; confidence slider only recomputes intervals
  mle_fit <- reactive({
    x <- x_vec(); d <- D()
    validate(
      need(length(x) > 5, "Not enough observations. Pick a wider year window or another subset."),
      need(input$dist == "norm" || all(x > 0), "This distribution needs strictly positive values.")
    )
    f <- fit_mle(x, d)
    f$fisher <- optimHess(f$est, function(th) -loglik(th, x, d))
    cov <- tryCatch(solve(f$fisher), error = function(e) NULL)
    validate(need(!is.null(cov) && all(diag(cov) > 0), "Fisher information could not be inverted."))
    f$se <- sqrt(diag(cov))
    f$score <- sapply(1:2, function(i) {
      h <- replace(c(0, 0), i, 1e-5)
      (loglik(f$est + h, x, d) - loglik(f$est - h, x, d)) / 2e-5
    })
    f
  })
  
  # Safe Profile Likelihood + Wald CIs
  intervals <- reactive({
    f <- mle_fit(); x <- x_vec(); d <- D()
    cutoff <- f$max_ll - qchisq(input$conf_level, 1) / 2
    bound <- function(i, k) {
      b <- f$est[i] + c(-k, k) * f$se[i]
      if (d$pos[i]) b <- pmax(b, 1e-5)
      b
    }
    prof <- function(i, val) {
      optimize(function(u) {
        th <- f$est; th[i] <- val; th[3 - i] <- u
        loglik(th, x, d)
      }, bound(3 - i, 6), maximum = TRUE, tol = 1e-8)$objective
    }
    ci <- sapply(1:2, function(i) {
      g <- function(a) prof(i, a) - cutoff
      b <- bound(i, 6)
      lo <- tryCatch(uniroot(g, c(b[1], f$est[i]), tol = 1e-8)$root, error = function(e) NA_real_)
      hi <- tryCatch(uniroot(g, c(f$est[i], b[2]), tol = 1e-8)$root, error = function(e) NA_real_)
      c(lo, hi)
    })
    z <- qnorm(1 - (1 - input$conf_level) / 2)
    curves <- lapply(1:2, function(i) {
      a <- seq(bound(i, 4)[1], bound(i, 4)[2], length.out = 40)
      data.frame(a = a, ll = sapply(a, function(u) prof(i, u)))
    })
    list(ci = ci, curves = curves, cutoff = cutoff,
         wald = rbind(f$est - z * f$se, f$est + z * f$se))
  })
  
  # Header, Static Pulse Bar & KPI value boxes
  output$story <- renderText({
    paste0(v()$emoji, " Cambodia Climate MLE · ASEAN Climate Indicators (", input$year_range[1], "–", input$year_range[2], ") · ",
           tolower(v()$lab), " with a ", D()$label, " model")
  })
  output$mood_badge <- renderText({
    paste0("Active: ", subset_label(), "  •  ", v()$mood, "  •  ", round(input$conf_level * 100), "% CI")
  })
  output$pulse_text <- renderText({
    df <- filtered_df(); x <- x_vec()
    p95 <- quantile(x, 0.95, na.rm = TRUE)
    n_ext <- sum(x > p95, na.rm = TRUE)
    hi_date <- df$Date[which.max(x)]
    lo_date <- df$Date[which.min(x)]
    sprintf("⚡ LIVE PULSE (Cambodia)  |  Peak: %.2f (%s)  |  Lowest: %.2f (%s)  |  Skewness: %.2f  |  Extreme Days (>P95 = %.2f): %d  |  NASA GLDAS Daily Data",
            max(x), hi_date, min(x), lo_date, calc_skew(x), p95, n_ext)
  })
  output$vb_n    <- renderText(format(length(x_vec()), big.mark = ","))
  output$vb_mean <- renderText(sprintf("%.2f", mean(x_vec())))
  output$vb_max  <- renderText(sprintf("%.2f", max(x_vec())))
  output$vb_fit  <- renderText({
    x <- sort(x_vec()); f <- mle_fit()
    u <- D()$p(x, f$est[1], f$est[2]); n <- length(x)
    sprintf("%.3f", max(seq_len(n) / n - u, u - (seq_len(n) - 1) / n))
  })
  
  # Explore tab
  output$stripes <- renderPlotly({
    a <- year_df() %>% group_by(Year) %>%
      summarise(value = mean(.data[[input$var]], na.rm = TRUE), .groups = "drop")
    plot_ly(a, x = ~Year, y = rep(1, nrow(a)), type = "bar", text = ~round(value, 2),
            textposition = "none", hovertemplate = "%{x}: %{text}<extra></extra>",
            marker = list(color = a$value, colorscale = v()$scale)) %>%
      style() %>% layout(bargap = 0, yaxis = list(visible = FALSE))
  })
  
  output$heatmap <- renderPlotly({
    hm <- year_df() %>% group_by(Year, Month) %>%
      summarise(val = mean(.data[[input$var]], na.rm = TRUE), .groups = "drop")
    plot_ly(hm, x = ~Year, y = ~factor(month.abb[Month], rev(month.abb)),
            z = ~val, type = "heatmap", colorscale = v()$scale,
            hovertemplate = "%{y} %{x}: %{z:.2f}<extra></extra>") %>%
      style("Year", "Month")
  })
  
  output$clock <- renderPlotly({
    a <- year_df() %>% group_by(Year, Month) %>%
      summarise(value = mean(.data[[input$var]], na.rm = TRUE), .groups = "drop") %>%
      mutate(M = month.abb[Month])
    r <- range(a$value); pad <- diff(r) * 0.15
    plot_ly(a, r = ~value, theta = ~M, frame = ~Year, type = "scatterpolar",
            mode = "lines+markers", fill = "toself",
            line = list(color = v()$col, width = 3),
            marker = list(color = v()$col)) %>%
      layout(polar = list(radialaxis = list(range = c(r[1] - pad, r[2] + pad)),
                          angularaxis = list(direction = "clockwise",
                                             categoryorder = "array", categoryarray = month.abb)),
             paper_bgcolor = "rgba(0,0,0,0)") %>%
      animation_opts(frame = 350, transition = 250, redraw = TRUE)
  })
  
  output$ts_plot <- renderPlotly({
    plot_ly(filtered_df(), x = ~Date, y = x_vec(), type = "scatter", mode = "lines",
            line = list(color = v()$col, width = 1.2)) %>%
      style("Date", v()$lab) %>% rangeslider()
  })
  
  output$eda_hist <- renderPlotly({
    plot_ly(x = x_vec(), type = "histogram", nbinsx = 40,
            marker = list(color = v()$col, line = list(color = "#fff", width = 0.5))) %>%
      style(v()$lab, "Count")
  })
  
  output$season_plot <- renderPlotly({
    plot_ly(year_df(), x = ~MonthLabel, y = ~.data[[input$var]], color = ~MonthLabel,
            colors = "Spectral", type = "box") %>%
      style("Month", v()$lab) %>% layout(showlegend = FALSE)
  })
  
  output$top_extremes <- renderTable({
    filtered_df() %>%
      arrange(desc(.data[[input$var]])) %>%
      slice_head(n = 10) %>%
      transmute(
        Rank = row_number(),
        Date = format(Date, "%Y-%m-%d"),
        Month = month.name[Month],
        Season = Season,
        Value = round(.data[[input$var]], 3)
      )
  }, digits = 3)
  
  # Left-Sidebar Every-Month Mini Snapshot (Jan–Dec)
  output$sb_monthly_mini <- renderPlotly({
    ms <- year_df() %>%
      group_by(Month) %>%
      summarise(Mean = mean(.data[[input$var]], na.rm = TRUE), .groups = "drop") %>%
      mutate(M = month.abb[Month])
    plot_ly(
      ms, x = ~M, y = ~Mean, type = "bar",
      text = ~sprintf("%.2f", Mean), textposition = "none",
      hovertemplate = "%{x}: %{y:.2f}<extra></extra>",
      marker = list(color = ms$Mean, colorscale = v()$scale)
    ) %>%
      layout(
        margin = list(l = 28, r = 8, t = 6, b = 26),
        xaxis = list(title = "", categoryorder = "array", categoryarray = month.abb,
                     tickfont = list(size = 9)),
        yaxis = list(title = "", tickfont = list(size = 9)),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        showlegend = FALSE
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Estimate tab
  output$ci_insight <- renderText({
    i <- intervals()
    if (any(is.na(i$ci))) {
      return("AI Statistician Verdict: Profile CI hit the search boundary for this subset—try widening the year window or lowering the confidence level.")
    }
    w_width <- diff(i$wald[, 1])
    p_width <- diff(i$ci[, 1])
    sprintf("AI Statistician Verdict — %s: Wald width = %.4f vs. Profile Likelihood width = %.4f. %s",
            D()$names[1], w_width, p_width,
            if (abs(p_width - w_width) / max(w_width, 1e-8) < 0.03)
              "The likelihood surface is nearly symmetric here, so Wald and Profile agree closely."
            else
              "Notice the asymmetry—Profile Likelihood captures the skewed likelihood surface better than Wald.")
  })
  
  output$mle_table <- renderTable({
    f <- mle_fit()
    data.frame(Parameter = D()$names, Estimate = f$est, SE = f$se,
               Score = formatC(f$score, format = "e", digits = 2))
  }, digits = 5)
  
  output$ll_summary <- renderText({
    f <- mle_fit()
    sprintf("n = %d | Subset: %s\nLog-likelihood = %.3f\nAIC = %.3f",
            length(x_vec()), subset_label(), f$max_ll, 4 - 2 * f$max_ll)
  })
  
  # What-If Tail-Risk Simulator
  output$threshold_ui <- renderUI({
    x <- x_vec()
    rng <- range(x, na.rm = TRUE)
    sliderInput("risk_thr", paste0("Threshold value (", v()$lab, ")"),
                min = round(rng[1], 2), max = round(rng[2], 2),
                value = round(quantile(x, 0.90, na.rm = TRUE), 2),
                step = max(round(diff(rng) / 100, 2), 0.01))
  })
  
  output$risk_output <- renderText({
    req(input$risk_thr)
    f <- mle_fit(); d <- D()
    p_exc <- 1 - d$p(input$risk_thr, f$est[1], f$est[2])
    ret <- if (p_exc > 1e-9) sprintf("1 in %.1f observations", 1 / p_exc) else "> 1 in 1 billion"
    sprintf("P(X > %.2f) = %.4f (%.2f%%)\nExpected frequency under %s MLE: %s",
            input$risk_thr, p_exc, p_exc * 100, d$label, ret)
  })
  
  output$fisher_out <- renderPrint({
    m <- mle_fit()$fisher
    dimnames(m) <- list(D()$names, D()$names)
    round(m, 4)
  })
  
  output$ci_table <- renderTable({
    i <- intervals()
    data.frame(Parameter = D()$names, MLE = mle_fit()$est,
               Wald_low = i$wald[1, ], Wald_high = i$wald[2, ],
               Profile_low = i$ci[1, ], Profile_high = i$ci[2, ])
  }, digits = 4)
  
  prof_plot <- function(k) renderPlotly({
    i <- intervals(); a <- i$curves[[k]]; top <- range(a$ll)
    add_v <- function(p, at, name, col, dash) {
      if (any(is.na(at))) return(p)
      add_trace(p, x = rep(at, each = 3), y = rep(c(top, NA), 2), name = name,
                type = "scatter", mode = "lines", line = list(color = col, dash = dash),
                inherit = FALSE)
    }
    plot_ly(a, x = ~a, y = ~ll, type = "scatter", mode = "lines", name = "Profile",
            line = list(color = "#023047", width = 4)) %>%
      add_lines(y = rep(i$cutoff, nrow(a)), name = "Cutoff",
                line = list(color = "#999999", width = 1)) %>%
      add_v(i$ci[, k], "Profile CI", "#e76f51", "dot") %>%
      add_v(i$wald[, k], "Wald CI", "#2bb673", "dash") %>%
      style(D()$names[k], "Log-likelihood")
  })
  output$prof1 <- prof_plot(1)
  output$prof2 <- prof_plot(2)
  
  # Likelihood surfaces
  surf <- reactive({
    f <- mle_fit(); x <- x_vec(); d <- D()
    g <- lapply(1:2, function(i) {
      a <- seq(f$est[i] - 3.5 * f$se[i], f$est[i] + 3.5 * f$se[i], length.out = 30)
      if (d$pos[i]) a[a > 0] else a
    })
    z <- outer(g[[1]], g[[2]], Vectorize(function(a, b) loglik(c(a, b), x, d)))
    list(p1 = g[[1]], p2 = g[[2]], z = z, est = f$est, names = d$names)
  })
  
  output$surface_3d <- renderPlotly({
    s <- surf()
    plot_ly(x = s$p2, y = s$p1, z = s$z, type = "surface", colorscale = "Viridis") %>%
      layout(scene = list(xaxis = list(title = s$names[2]),
                          yaxis = list(title = s$names[1]),
                          zaxis = list(title = "Log-likelihood")),
             paper_bgcolor = "rgba(0,0,0,0)")
  })
  
  output$contour_plot <- renderPlotly({
    s <- surf()
    plot_ly(x = s$p1, y = s$p2, z = t(s$z), type = "contour", colorscale = "Viridis") %>%
      add_markers(x = s$est[1], y = s$est[2], inherit = FALSE, name = "MLE",
                  marker = list(color = "#e76f51", symbol = "x", size = 14)) %>%
      style(s$names[1], s$names[2])
  })
  
  # Interactive MLE Guessing Game
  output$game_sliders <- renderUI({
    f <- mle_fit(); d <- D()
    p1 <- f$est[1]; p2 <- f$est[2]
    lo1 <- if (d$pos[1]) max(p1 * 0.4, 0.05) else p1 - max(sd(x_vec()), 1) * 1.5
    hi1 <- if (d$pos[1]) p1 * 1.6 else p1 + max(sd(x_vec()), 1) * 1.5
    lo2 <- max(p2 * 0.4, 0.05)
    hi2 <- p2 * 1.6
    tagList(
      sliderInput("g_p1", d$names[1], min = round(lo1, 2), max = round(hi1, 2),
                  value = round(lo1 + 0.35 * (hi1 - lo1), 2), step = round((hi1 - lo1) / 80, 3)),
      sliderInput("g_p2", d$names[2], min = round(lo2, 2), max = round(hi2, 2),
                  value = round(lo2 + 0.65 * (hi2 - lo2), 2), step = round((hi2 - lo2) / 80, 3))
    )
  })
  
  output$game_score <- renderText({
    req(input$g_p1, input$g_p2)
    x <- x_vec(); d <- D(); f <- mle_fit()
    guess_ll <- loglik(c(input$g_p1, input$g_p2), x, d)
    if (!game_show()) {
      return(sprintf("Your Log-Likelihood:\n  %.2f\n\nKeep tuning until it stops going up!\n(Click 'Reveal True MLE' to check)", guess_ll))
    }
    gap <- f$max_ll - guess_ll
    sprintf("Your Log-Likelihood: %.2f\nTrue MLE Log-Lik:    %.2f\nGap from optimum:    %.2f\n\nTrue MLE:\n  %s = %.4f\n  %s = %.4f",
            guess_ll, f$max_ll, gap, d$names[1], f$est[1], d$names[2], f$est[2])
  })
  
  output$game_plot <- renderPlotly({
    req(input$g_p1, input$g_p2)
    x <- x_vec(); d <- D(); f <- mle_fit()
    grid <- seq(min(x), max(x), length.out = 250)
    p <- plot_ly() %>%
      add_histogram(x = x, histnorm = "probability density", nbinsx = 35,
                    name = "Data", marker = list(color = "#a8dadc")) %>%
      add_lines(x = grid, y = d$d(grid, input$g_p1, input$g_p2),
                name = "Your Guess", line = list(color = "#ff9f1c", width = 3, dash = "dash"))
    if (game_show()) {
      p <- p %>% add_lines(x = grid, y = d$d(grid, f$est[1], f$est[2]),
                           name = "True MLE", line = list(color = "#06d6a0", width = 3.5))
    }
    p %>% style(v()$lab, "Density")
  })
  
  # Diagnostics
  output$race <- renderPlotly({
    x <- x_vec()
    use <- if (all(x > 0)) dists else dists["norm"]
    aic <- sapply(use, function(d) 4 - 2 * fit_mle(x, d)$max_ll)
    a <- data.frame(model = sapply(use, `[[`, "label"), delta = aic - min(aic))
    plot_ly(a, x = ~delta, y = ~model, type = "bar", orientation = "h",
            text = ~round(delta, 1), textposition = "outside",
            marker = list(color = ifelse(a$delta == 0, "#2bb673", "#f4a261"))) %>%
      style("AIC difference")
  })
  
  model <- reactive({
    f <- mle_fit(); x <- x_vec()
    n <- min(length(x), 500); pr <- ppoints(n)
    grid <- seq(min(x), max(x), length.out = 300)
    a <- f$est[1]; b <- f$est[2]; d <- D()
    list(x = x, grid = grid, dens = d$d(grid, a, b), cdf = d$p(grid, a, b),
         theo = d$q(pr, a, b), emp = unname(quantile(x, pr)),
         res = qnorm(pmin(pmax(d$p(x, a, b), 1e-6), 1 - 1e-6)))
  })
  
  red <- list(color = "#e76f51", width = 3)
  output$fit_hist <- renderPlotly({
    m <- model()
    plot_ly() %>%
      add_histogram(x = m$x, histnorm = "probability density", nbinsx = 40,
                    name = "Data", marker = list(color = "#a8dadc")) %>%
      add_lines(x = m$grid, y = m$dens, name = "Fitted", line = red) %>%
      style(v()$lab, "Density")
  })
  
  output$qq_plot <- renderPlotly({
    m <- model()
    plot_ly() %>%
      add_markers(x = m$theo, y = m$emp, name = "Quantiles", marker = list(color = v()$col)) %>%
      add_lines(x = range(m$theo), y = range(m$theo), name = "Perfect fit", line = red) %>%
      style("Theoretical", "Empirical")
  })
  
  output$cdf_plot <- renderPlotly({
    m <- model()
    plot_ly() %>%
      add_lines(x = m$grid, y = ecdf(m$x)(m$grid), name = "Empirical",
                line = list(color = "#023047", width = 3)) %>%
      add_lines(x = m$grid, y = m$cdf, name = "Fitted", line = red) %>%
      style(v()$lab, "Cumulative probability")
  })
  
  output$resid_plot <- renderPlotly({
    plot_ly(x = filtered_df()$Date, y = model()$res, type = "scattergl", mode = "markers",
            marker = list(color = v()$col, opacity = 0.35)) %>%
      style("Date", "Quantile residual")
  })
  
  score_plot <- function(k) renderPlotly({
    f <- mle_fit(); x <- x_vec(); d <- D()
    g <- seq(f$est[k] - 3 * f$se[k], f$est[k] + 3 * f$se[k], length.out = 40)
    if (d$pos[k]) g <- g[g > 1e-4]
    sc <- sapply(g, function(a) {
      h <- replace(c(0, 0), k, 1e-5); th <- replace(f$est, k, a)
      (loglik(th + h, x, d) - loglik(th - h, x, d)) / 2e-5
    })
    plot_ly(x = g, y = sc, type = "scatter", mode = "lines", name = "Score",
            line = list(color = v()$col, width = 3)) %>%
      add_markers(x = f$est[k], y = 0, inherit = FALSE, name = "Root (MLE)",
                  marker = list(color = "#e76f51", size = 12)) %>%
      style(d$names[k], "Score")
  })
  output$score1 <- score_plot(1)
  output$score2 <- score_plot(2)
  
  output$dl <- downloadHandler(
    filename = function() paste0("cambodia_climate_mle_", input$subset_mode, ".csv"),
    content = function(file) write.csv(filtered_df(), file, row.names = FALSE)
  )
  
  # GEV for annual maxima
  annmax <- reactive({
    year_df() %>% group_by(Year) %>%
      summarise(m = max(.data[[input$var]], na.rm = TRUE), .groups = "drop") %>% pull(m)
  })
  
  gev <- reactive({
    x <- annmax()
    validate(need(length(x) >= 10, "Select at least 10 years for a stable GEV fit."))
    s0 <- sd(x) * sqrt(6) / pi
    nll <- function(p) -gev_ll(p, x)
    p <- c(mean(x) - 0.5772 * s0, s0, 0.01)
    for (r in 1:3) p <- optim(p, nll, control = list(maxit = 4000, reltol = 1e-12,
                                                     parscale = c(s0, s0, 0.1)))$par
    info <- optimHess(p, nll, control = list(ndeps = rep(1e-4, 3)))
    cov <- tryCatch(solve(info), error = function(e) NULL)
    validate(need(!is.null(cov) && all(diag(cov) > 0), "GEV fit is unstable for this variable."))
    se <- sqrt(diag(cov))
    cutoff <- -nll(p) - qchisq(input$conf_level, 1) / 2
    prof <- function(i, v) -optim(p[-i], function(q) {
      th <- numeric(3); th[i] <- v; th[-i] <- q; nll(th)
    }, control = list(maxit = 3000, reltol = 1e-12, parscale = se[-i]))$value
    ci <- sapply(1:3, function(i) sapply(c(-1, 1), function(side) tryCatch(
      uniroot(function(v) prof(i, v) - cutoff, sort(c(p[i], p[i] + side * 4 * se[i])),
              tol = 1e-6)$root, error = function(e) NA_real_)))
    list(x = x, est = p, se = se, info = info, cov = cov, ci = ci,
         prof = prof, cutoff = cutoff)
  })
  
  output$gev_table <- renderTable({
    g <- gev(); z <- qnorm(1 - (1 - input$conf_level) / 2)
    data.frame(Parameter = c("Location (μ)", "Scale (σ)", "Shape (ξ)"),
               MLE = g$est, SE = g$se,
               Wald_low = g$est - z * g$se, Wald_high = g$est + z * g$se,
               Profile_low = g$ci[1, ], Profile_high = g$ci[2, ])
  }, digits = 4)
  
  output$gev_fisher <- renderPrint({
    m <- gev()$info
    dimnames(m) <- rep(list(c("mu", "sigma", "xi")), 2)
    round(m, 3)
  })
  
  output$gev_return <- renderPlotly({
    g <- gev(); z <- qnorm(1 - (1 - input$conf_level) / 2)
    period <- c(2, 3, 5, 10, 20, 30, 50, 75, 100)
    level <- sapply(period, function(t) gev_q(1 - 1 / t, g$est))
    se <- sapply(period, function(t) {
      grad <- sapply(1:3, function(i) {
        h <- replace(numeric(3), i, 1e-5)
        (gev_q(1 - 1 / t, g$est + h) - gev_q(1 - 1 / t, g$est - h)) / 2e-5
      })
      sqrt(drop(t(grad) %*% g$cov %*% grad))
    })
    plot_ly(x = period) %>%
      add_ribbons(ymin = level - z * se, ymax = level + z * se,
                  name = "Delta-method CI", fillcolor = "rgba(8,126,139,0.22)",
                  line = list(color = "transparent")) %>%
      add_trace(y = level, type = "scatter", mode = "lines+markers",
                name = "Return level", line = list(color = v()$col, width = 3)) %>%
      style("Return period (years)", v()$lab)
  })
  
  output$gev_prof <- renderPlotly({
    g <- gev()
    a <- seq(g$est[3] - 3 * g$se[3], g$est[3] + 3 * g$se[3], length.out = 40)
    ll <- sapply(a, function(u) g$prof(3, u))
    ll[ll < -1e9] <- NA
    plot_ly(x = a, y = ll, type = "scatter", mode = "lines", name = "Profile",
            line = list(color = "#023047", width = 3)) %>%
      add_lines(x = a, y = rep(g$cutoff, 40), name = "Cutoff",
                line = list(color = "#e76f51", dash = "dash")) %>%
      style("Shape ξ", "Profile log-likelihood")
  })
  
  output$gev_qq <- renderPlotly({
    g <- gev(); q <- gev_q(ppoints(length(g$x)), g$est)
    plot_ly() %>%
      add_markers(x = q, y = sort(g$x), name = "Yearly maxima", marker = list(color = v()$col)) %>%
      add_lines(x = range(q), y = range(q), name = "Perfect fit", line = red) %>%
      style("Theoretical", "Empirical")
  })
  
  # Temporal dependence
  acf_vals <- function(x, k) drop(acf(x, lag.max = k, plot = FALSE)$acf)[-1]
  
  output$acf_insight <- renderText({
    y <- year_df()[[input$var]]
    r1_d <- acf_vals(y, 1)[1]
    r1_m <- acf_vals(annmax(), 1)[1]
    sprintf("AI Statistician Verdict: Daily Lag-1 autocorrelation = %.3f (%s), whereas Annual Maxima Lag-1 autocorrelation = %.3f. Modeling annual maxima with GEV greatly reduces dependence and satisfies i.i.d. assumptions much better.",
            r1_d, if (abs(r1_d) > 0.3) "strong daily persistence" else "mild persistence", r1_m)
  })
  
  output$acf_daily <- renderPlotly({
    y <- year_df()[[input$var]]
    anom <- y - ave(y, format(year_df()$Date, "%m-%d"))
    plot_ly(x = 1:60) %>%
      add_bars(y = acf_vals(y, 60), name = "Daily values",
               marker = list(color = "#087e8b")) %>%
      add_bars(y = acf_vals(anom, 60), name = "Seasonal anomalies",
               marker = list(color = "#e76f51")) %>%
      style("Lag (days)", "Autocorrelation")
  })
  
  output$acf_max <- renderPlotly({
    plot_ly(x = 1:15, y = acf_vals(annmax(), 15), type = "bar",
            name = "Annual maxima", marker = list(color = "#2bb673")) %>%
      style("Lag (years)", "Autocorrelation")
  })
}