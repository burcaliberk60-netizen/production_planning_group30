# R/forecasting.R

forecasting_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Forecasting Controls", class = "pp-section-title"),
      radioButtons(
        ns("data_source"), "Data Source",
        choices = c("Built-in Sample Series" = "sample", "Upload Excel / CSV" = "upload"),
        inline = TRUE
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
        fileInput(ns("file"), "Upload File (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv"))
      ),
      uiOutput(ns("col_select_ui")),
      selectInput(
        ns("method"), "Forecasting Method",
        choices = list(
          "Stationary Series" = c(
            "Moving Average (MA)" = "ma",
            "Weighted Moving Average (WMA)" = "wma",
            "Simple Exponential Smoothing (SES)" = "ses",
            "Seasonal Factors (Quick & Dirty)" = "qd"
          ),
          "Trend Series" = c(
            "Holt's Method (Double ES)" = "holt"
          ),
          "Seasonal Series" = c(
            "Seasonal Decomposition (CMA)" = "decomp",
            "Winters' Method (Multiplicative)" = "winters"
          ),
          "Box-Jenkins" = c(
            "AR / MA / ARMA / ARIMA" = "bj"
          )
        )
      ),
      hr(),
      uiOutput(ns("param_ui"))
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("summary_banner")),
      div(class = "pp-card", plotOutput(ns("main_plot"), height = "340px")),
      uiOutput(ns("bj_acf_ui")),
      div(
        class = "pp-card",
        h4("Accuracy Measures", class = "pp-section-title"),
        tableOutput(ns("error_table"))
      ),
      uiOutput(ns("extra_card_ui")),
      div(
        class = "pp-card",
        h4("Forecasts by Period", class = "pp-section-title"),
        tableOutput(ns("forecast_table"))
      )
    )
  )
}

forecasting_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    PAL_NAVY   <- "#1B2A4A"
    PAL_COPPER <- "#B85028"
    PAL_STEEL  <- "#4A7C9B"
    PAL_TEAL   <- "#2E7D6B"

    read_any_table <- function(path, name) {
      ext <- tolower(tools::file_ext(name))
      if (ext %in% c("xlsx", "xls")) {
        as.data.frame(readxl::read_excel(path))
      } else {
        first_line <- readLines(path, n = 1, warn = FALSE)
        sep <- if (grepl(";", first_line)) ";" else ","
        read.csv(path, sep = sep, check.names = FALSE)
      }
    }

    raw_df <- reactive({
      if (input$data_source == "upload" && !is.null(input$file)) {
        read_any_table(input$file$datapath, input$file$name)
      } else {
        data.frame(
          Period = 1:16,
          Demand = c(108, 125, 150, 141, 116, 134, 159, 152, 123, 142, 168, 165, 131, 151, 178, 173)
        )
      }
    })

    output$col_select_ui <- renderUI({
      df <- raw_df()
      num_cols <- names(df)[sapply(df, is.numeric)]
      if (length(num_cols) == 0) num_cols <- names(df)
      default_col <- if ("Demand" %in% num_cols) "Demand" else tail(num_cols, 1)
      selectInput(ns("series_col"), "Select Demand Column", choices = num_cols, selected = default_col)
    })

    demand_vec <- reactive({
      df <- raw_df()
      req(input$series_col)
      y <- as.numeric(df[[input$series_col]])
      y[!is.na(y)]
    })

    output$param_ui <- renderUI({
      m <- input$method
      if (m == "ma") {
        tagList(
          radioButtons(ns("ma_mode"), "Parameter Selection", c("Manual N" = "manual", "Find Best N" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("ma_mode")),
            numericInput(ns("ma_n"), "N (Past Periods)", value = 3, min = 1, max = 50, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("ma_mode")),
            selectInput(ns("ma_crit"), "Optimization Criterion", c("MAD", "MSE", "MAPE"))
          )
        )
      } else if (m == "wma") {
        tagList(
          textInput(ns("wma_weights"), "Weights (Most Recent First, comma-separated)", value = "3, 2, 1"),
          helpText("Example: 3, 2, 1 applies weight 3 to t, 2 to t-1, and 1 to t-2.")
        )
      } else if (m == "ses") {
        tagList(
          radioButtons(ns("es_mode"), "Alpha Selection", c("Manual Alpha" = "manual", "Find Best Alpha" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("es_mode")),
            sliderInput(ns("es_alpha"), "Smoothing Constant (Alpha)", min = 0.01, max = 0.99, value = 0.20, step = 0.01)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("es_mode")),
            selectInput(ns("es_crit"), "Optimization Criterion", c("MAD", "MSE", "MAPE"))
          ),
          radioButtons(
            ns("es_init_mode"), "Initial Level (F1)",
            c("First Observation (D1)" = "first", "Regression Intercept" = "reg", "Manual Value" = "manual")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("es_init_mode")),
            numericInput(ns("es_f1"), "Manual Initial Level (F1)", value = 110)
          )
        )
      } else if (m == "qd") {
        tagList(
          numericInput(ns("qd_L"), "Season Length (L)", value = 4, min = 2, max = 24, step = 1),
          helpText("Computes multiplicative seasonal factors using the Quick & Dirty average ratio method.")
        )
      } else if (m == "holt") {
        tagList(
          radioButtons(ns("holt_mode"), "Parameter Selection", c("Manual Alpha & Beta" = "manual", "Find Best Alpha & Beta" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("holt_mode")),
            sliderInput(ns("holt_alpha"), "Level Constant (Alpha)", min = 0.01, max = 0.99, value = 0.20, step = 0.01),
            sliderInput(ns("holt_beta"), "Trend Constant (Beta)", min = 0.01, max = 0.99, value = 0.15, step = 0.01)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("holt_mode")),
            selectInput(ns("holt_crit"), "Optimization Criterion", c("MAD", "MSE", "MAPE"))
          ),
          radioButtons(
            ns("holt_init_mode"), "Initial Level & Slope",
            c("Fit Linear Regression" = "reg", "Enter Manually" = "manual")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("holt_init_mode")),
            numericInput(ns("holt_s0"), "Initial Level (S0)", value = 105),
            numericInput(ns("holt_g0"), "Initial Slope (G0)", value = 4)
          ),
          numericInput(ns("holt_h"), "Forecast Horizon (Periods)", value = 4, min = 1, max = 24, step = 1)
        )
      } else if (m == "decomp") {
        tagList(
          numericInput(ns("decomp_L"), "Season Length (L)", value = 4, min = 2, max = 24, step = 1),
          numericInput(ns("decomp_h"), "Forecast Horizon (Periods)", value = 4, min = 1, max = 24, step = 1),
          helpText("Uses Centered Moving Averages (CMA), deseasonalized linear regression, and reseasonalization.")
        )
      } else if (m == "winters") {
        tagList(
          numericInput(ns("winters_L"), "Season Length (L)", value = 4, min = 2, max = 24, step = 1),
          radioButtons(ns("winters_mode"), "Parameter Selection", c("Manual Parameters" = "manual", "Find Best Parameters" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("winters_mode")),
            sliderInput(ns("winters_alpha"), "Level (Alpha)", min = 0.01, max = 0.99, value = 0.20, step = 0.01),
            sliderInput(ns("winters_beta"), "Trend (Beta)", min = 0.01, max = 0.99, value = 0.10, step = 0.01),
            sliderInput(ns("winters_gamma"), "Seasonality (Gamma)", min = 0.01, max = 0.99, value = 0.20, step = 0.01)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("winters_mode")),
            selectInput(ns("winters_crit"), "Optimization Criterion", c("MAD", "MSE", "MAPE"))
          ),
          radioButtons(
            ns("winters_init_mode"), "Initial Level & Slope",
            c("Fit Deseasonalized Regression" = "reg", "Enter Manually" = "manual")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("winters_init_mode")),
            numericInput(ns("winters_s0"), "Initial Level (S0)", value = 110),
            numericInput(ns("winters_g0"), "Initial Slope (G0)", value = 3)
          ),
          numericInput(ns("winters_h"), "Forecast Horizon (Periods)", value = 4, min = 1, max = 24, step = 1)
        )
      } else if (m == "bj") {
        tagList(
          selectInput(ns("bj_type"), "Model Family", c("AR(p)" = "AR", "MA(q)" = "MA", "ARMA(p,q)" = "ARMA", "ARIMA(p,d,q)" = "ARIMA")),
          conditionalPanel(
            condition = sprintf("input['%s'] != 'MA'", ns("bj_type")),
            numericInput(ns("bj_p"), "AR Order (p)", value = 1, min = 0, max = 5, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'ARIMA'", ns("bj_type")),
            numericInput(ns("bj_d"), "Differencing Order (d)", value = 1, min = 0, max = 2, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] != 'AR'", ns("bj_type")),
            numericInput(ns("bj_q"), "MA Order (q)", value = 1, min = 0, max = 5, step = 1)
          ),
          numericInput(ns("bj_h"), "Forecast Horizon (Periods)", value = 4, min = 1, max = 24, step = 1)
        )
      }
    })

    calc_errors <- function(actual, fitted) {
      valid <- !is.na(actual) & !is.na(fitted)
      if (sum(valid) == 0) return(list(MAD = NA, MSE = NA, MAPE = NA, eval = "-"))
      e <- fitted[valid] - actual[valid]
      idx <- which(valid)
      list(
        MAD = mean(abs(e)),
        MSE = mean(e^2),
        MAPE = mean(abs(e / actual[valid])) * 100,
        eval = paste0(min(idx), " - ", max(idx))
      )
    }

    res <- reactive({
      y <- demand_vec()
      n <- length(y)
      req(n >= 4, input$method)
      m <- input$method

      if (m == "ma") {
        run_ma <- function(N) {
          N <- max(1, min(N, n - 1))
          f <- rep(NA, n)
          for (t in (N + 1):n) f[t] <- mean(y[(t - N):(t - 1)])
          f_next <- mean(y[(n - N + 1):n])
          list(fitted = f, future = f_next, N = N, err = calc_errors(y, f))
        }
        mode <- input$ma_mode %||% "manual"
        if (mode == "auto") {
          crit <- input$ma_crit %||% "MAD"
          cand <- 1:min(12, n - 2)
          scores <- sapply(cand, function(k) run_ma(k)$err[[crit]])
          best_N <- cand[which.min(scores)]
          out <- run_ma(best_N)
          title <- sprintf("Moving Average — Best N = %d | Next-Period Forecast: %.2f", out$N, out$future)
        } else {
          out <- run_ma(input$ma_n %||% 3)
          title <- sprintf("MA(%d) — Next-Period Forecast: %.2f", out$N, out$future)
        }
        return(list(title = title, y = y, fitted = out$fitted, future = out$future, err = out$err, extra = NULL))
      }

      if (m == "wma") {
        w_raw <- as.numeric(trimws(strsplit(input$wma_weights %||% "3,2,1", ",")[[1]]))
        w_raw <- w_raw[!is.na(w_raw) & w_raw >= 0]
        if (length(w_raw) == 0) w_raw <- c(3, 2, 1)
        k <- min(length(w_raw), n - 1)
        w <- w_raw[1:k] / sum(w_raw[1:k])
        f <- rep(NA, n)
        for (t in (k + 1):n) {
          f[t] <- sum(w * rev(y[(t - k):(t - 1)]))
        }
        f_next <- sum(w * rev(y[(n - k + 1):n]))
        err <- calc_errors(y, f)
        title <- sprintf("Weighted Moving Average (k = %d) — Next-Period Forecast: %.2f", k, f_next)
        return(list(title = title, y = y, fitted = f, future = f_next, err = err, extra = NULL))
      }

      if (m == "ses") {
        init_mode <- input$es_init_mode %||% "first"
        f1 <- if (init_mode == "reg") {
          coef(lm(y ~ seq_along(y)))[1]
        } else if (init_mode == "manual") {
          input$es_f1 %||% y[1]
        } else {
          y[1]
        }
        run_ses <- function(alpha) {
          f <- numeric(n)
          f[1] <- f1
          for (t in 2:n) f[t] <- alpha * y[t - 1] + (1 - alpha) * f[t - 1]
          f_next <- alpha * y[n] + (1 - alpha) * f[n]
          list(fitted = f, future = f_next, alpha = alpha, err = calc_errors(y, f))
        }
        if ((input$es_mode %||% "manual") == "auto") {
          crit <- input$es_crit %||% "MAD"
          grid <- seq(0.05, 0.95, by = 0.01)
          scores <- sapply(grid, function(a) run_ses(a)$err[[crit]])
          out <- run_ses(grid[which.min(scores)])
          title <- sprintf("Simple Exponential Smoothing — Optimal Alpha = %.2f | Next Forecast: %.2f", out$alpha, out$future)
        } else {
          out <- run_ses(input$es_alpha %||% 0.2)
          title <- sprintf("Simple Exponential Smoothing (Alpha = %.2f) — Next Forecast: %.2f", out$alpha, out$future)
        }
        return(list(title = title, y = y, fitted = out$fitted, future = out$future, err = out$err, extra = NULL))
      }

      if (m == "qd") {
        L <- max(2, min(input$qd_L %||% 4, floor(n / 2)))
        grand_mean <- mean(y)
        ratios <- y / grand_mean
        season_idx <- ((seq_len(n) - 1) %% L) + 1
        factors <- tapply(ratios, season_idx, mean)
        factors <- as.numeric(factors) * (L / sum(factors))
        fitted <- grand_mean * factors[season_idx]
        future_idx <- ((n + seq_len(L) - 1) %% L) + 1
        future <- grand_mean * factors[future_idx]
        err <- calc_errors(y, fitted)
        extra_df <- data.frame(
          `Season Period` = paste("Season", 1:L),
          `Seasonal Factor` = round(factors, 4),
          `Baseline Forecast` = round(grand_mean * factors, 2),
          check.names = FALSE
        )
        title <- sprintf("Quick & Dirty Seasonal Method (L = %d, Mean = %.2f)", L, grand_mean)
        return(list(title = title, y = y, fitted = fitted, future = future, err = err, extra = extra_df, extra_title = "Seasonal Factors"))
      }

      if (m == "holt") {
        h <- max(1, input$holt_h %||% 4)
        if ((input$holt_init_mode %||% "reg") == "reg") {
          fit <- lm(y ~ seq_along(y))
          s0 <- as.numeric(coef(fit)[1])
          g0 <- as.numeric(coef(fit)[2])
        } else {
          s0 <- input$holt_s0 %||% y[1]
          g0 <- input$holt_g0 %||% 0
        }
        run_holt <- function(a, b) {
          S <- numeric(n); G <- numeric(n); f <- numeric(n)
          for (t in 1:n) {
            s_prev <- if (t == 1) s0 else S[t - 1]
            g_prev <- if (t == 1) g0 else G[t - 1]
            f[t] <- s_prev + g_prev
            S[t] <- a * y[t] + (1 - a) * (s_prev + g_prev)
            G[t] <- b * (S[t] - s_prev) + (1 - b) * g_prev
          }
          future <- S[n] + seq_len(h) * G[n]
          list(fitted = f, future = future, a = a, b = b, err = calc_errors(y, f))
        }
        if ((input$holt_mode %||% "manual") == "auto") {
          crit <- input$holt_crit %||% "MAD"
          grid <- expand.grid(a = seq(0.05, 0.90, by = 0.05), b = seq(0.05, 0.90, by = 0.05))
          scores <- mapply(function(a, b) run_holt(a, b)$err[[crit]], grid$a, grid$b)
          best <- which.min(scores)
          out <- run_holt(grid$a[best], grid$b[best])
          title <- sprintf("Holt's Method — Optimal Alpha = %.2f, Beta = %.2f", out$a, out$b)
        } else {
          out <- run_holt(input$holt_alpha %||% 0.2, input$holt_beta %||% 0.15)
          title <- sprintf("Holt's Method (Alpha = %.2f, Beta = %.2f)", out$a, out$b)
        }
        return(list(title = title, y = y, fitted = out$fitted, future = out$future, err = out$err, extra = NULL))
      }

      if (m == "decomp") {
        L <- max(2, min(input$decomp_L %||% 4, floor(n / 2)))
        h <- max(1, input$decomp_h %||% 4)
        cma <- rep(NA, n)
        if (L %% 2 == 1) {
          half <- (L - 1) / 2
          for (t in (half + 1):(n - half)) cma[t] <- mean(y[(t - half):(t + half)])
        } else {
          half <- L / 2
          for (t in (half + 1):(n - half)) {
            vals <- y[(t - half):(t + half)]
            w <- c(0.5, rep(1, L - 1), 0.5)
            cma[t] <- sum(vals * w) / L
          }
        }
        s_ratio <- y / cma
        season_idx <- ((seq_len(n) - 1) %% L) + 1
        raw_ind <- tapply(s_ratio, season_idx, mean, na.rm = TRUE)
        raw_ind[is.na(raw_ind)] <- 1
        indices <- as.numeric(raw_ind) * (L / sum(raw_ind))
        deseas <- y / indices[season_idx]
        t_seq <- seq_len(n)
        tr_fit <- lm(deseas ~ t_seq)
        b0 <- as.numeric(coef(tr_fit)[1])
        b1 <- as.numeric(coef(tr_fit)[2])
        fitted <- (b0 + b1 * t_seq) * indices[season_idx]
        f_t <- (n + 1):(n + h)
        f_s <- ((f_t - 1) %% L) + 1
        future <- (b0 + b1 * f_t) * indices[f_s]
        err <- calc_errors(y, fitted)
        extra_df <- data.frame(
          `Season` = paste("Season", 1:L),
          `Seasonal Index` = round(indices, 4),
          `Trend Intercept` = round(b0, 3),
          `Trend Slope` = round(b1, 3),
          check.names = FALSE
        )
        title <- sprintf("Seasonal Decomposition (L = %d) — Trend: %.2f + %.2ft", L, b0, b1)
        return(list(title = title, y = y, fitted = fitted, future = future, err = err, extra = extra_df, extra_title = "Seasonal Indices & Trend"))
      }

      if (m == "winters") {
        L <- max(2, min(input$winters_L %||% 4, floor(n / 2)))
        h <- max(1, input$winters_h %||% 4)
        season_idx <- ((seq_len(n) - 1) %% L) + 1
        s_means <- tapply(y[1:(floor(n / L) * L)], rep(seq_len(floor(n / L)), each = L), mean)
        init_c <- numeric(L)
        for (j in 1:L) {
          idx_j <- seq(j, floor(n / L) * L, by = L)
          init_c[j] <- mean(y[idx_j] / s_means)
        }
        init_c <- init_c * (L / sum(init_c))
        if ((input$winters_init_mode %||% "reg") == "reg") {
          deseas <- y / init_c[season_idx]
          fit <- lm(deseas ~ seq_len(n))
          s0 <- as.numeric(coef(fit)[1])
          g0 <- as.numeric(coef(fit)[2])
        } else {
          s0 <- input$winters_s0 %||% y[1]
          g0 <- input$winters_g0 %||% 0
        }
        run_winters <- function(a, b, g) {
          S <- numeric(n); G <- numeric(n); C <- numeric(n + L); f <- numeric(n)
          C[1:L] <- init_c
          for (t in 1:n) {
            s_prev <- if (t == 1) s0 else S[t - 1]
            g_prev <- if (t == 1) g0 else G[t - 1]
            c_prev <- C[t]
            f[t] <- (s_prev + g_prev) * c_prev
            S[t] <- a * (y[t] / c_prev) + (1 - a) * (s_prev + g_prev)
            G[t] <- b * (S[t] - s_prev) + (1 - b) * g_prev
            C[t + L] <- g * (y[t] / max(S[t], 1e-6)) + (1 - g) * c_prev
          }
          future <- numeric(h)
          for (tau in 1:h) {
            c_idx <- n + ((tau - 1) %% L) + 1
            future[tau] <- (S[n] + tau * G[n]) * C[c_idx]
          }
          list(fitted = f, future = future, a = a, b = b, g = g, C_final = tail(C, L), err = calc_errors(y, f))
        }
        if ((input$winters_mode %||% "manual") == "auto") {
          crit <- input$winters_crit %||% "MAD"
          grid <- expand.grid(a = c(0.1, 0.2, 0.4, 0.6), b = c(0.05, 0.15, 0.3), g = c(0.1, 0.25, 0.5))
          scores <- mapply(function(a, b, g) run_winters(a, b, g)$err[[crit]], grid$a, grid$b, grid$g)
          best <- which.min(scores)
          out <- run_winters(grid$a[best], grid$b[best], grid$g[best])
          title <- sprintf("Winters' Method — Optimal Alpha=%.2f, Beta=%.2f, Gamma=%.2f", out$a, out$b, out$g)
        } else {
          out <- run_winters(input$winters_alpha %||% 0.2, input$winters_beta %||% 0.1, input$winters_gamma %||% 0.2)
          title <- sprintf("Winters' Method (Alpha=%.2f, Beta=%.2f, Gamma=%.2f)", out$a, out$b, out$g)
        }
        extra_df <- data.frame(`Season` = paste("Season", 1:L), `Final Seasonal Factor` = round(out$C_final, 4), check.names = FALSE)
        return(list(title = title, y = y, fitted = out$fitted, future = out$future, err = out$err, extra = extra_df, extra_title = "Updated Seasonal Factors"))
      }

      if (m == "bj") {
        btype <- input$bj_type %||% "AR"
        p <- if (btype == "MA") 0 else max(0, input$bj_p %||% 1)
        d <- if (btype == "ARIMA") max(0, input$bj_d %||% 1) else 0
        q <- if (btype == "AR") 0 else max(0, input$bj_q %||% 1)
        h <- max(1, input$bj_h %||% 4)
        fit <- tryCatch(stats::arima(y, order = c(p, d, q)), error = function(e) stats::arima(y, order = c(1, 0, 0)))
        fitted <- as.numeric(y - residuals(fit))
        pred <- predict(fit, n.ahead = h)
        future <- as.numeric(pred$pred)
        err <- calc_errors(y, fitted)
        coefs <- coef(fit)
        ses <- sqrt(diag(vcov(fit)))
        param_df <- data.frame(
          Parameter = names(coefs),
          Estimate = round(as.numeric(coefs), 4),
          `Std. Error` = round(as.numeric(ses), 4),
          AIC = round(AIC(fit), 2),
          check.names = FALSE
        )
        title <- sprintf("Box-Jenkins %s(%d,%d,%d) — AIC: %.2f", btype, p, d, q, AIC(fit))
        return(list(title = title, y = y, fitted = fitted, future = future, err = err, extra = param_df, extra_title = "Parameter Estimates"))
      }
    })

    output$summary_banner <- renderUI({
      r <- res()
      div(class = "pp-banner", r$title)
    })

    output$main_plot <- renderPlot({
      r <- res()
      y <- r$y
      n <- length(y)
      h <- length(r$future)
      all_vals <- c(y, r$fitted, r$future)
      ylim <- range(all_vals, na.rm = TRUE)
      pad <- diff(ylim) * 0.12
      if (pad == 0) pad <- 10
      ylim <- c(ylim[1] - pad, ylim[2] + pad)

      par(mar = c(4.2, 4.5, 2.5, 1.5), family = "sans")
      plot(1:n, y, type = "o", pch = 16, col = PAL_NAVY, lwd = 2,
           xlim = c(1, n + h), ylim = ylim,
           xlab = "Period", ylab = "Demand",
           main = "Actual Demand vs. Forecast", col.main = PAL_NAVY,
           bty = "l", las = 1)
      grid(col = "#E2E8F0", lty = 1)
      lines(1:n, r$fitted, type = "o", pch = 17, col = PAL_STEEL, lwd = 2, lty = 2)
      fut_x <- (n + 1):(n + h)
      lines(c(n, fut_x), c(tail(na.omit(r$fitted), 1), r$future), col = PAL_COPPER, lwd = 2, lty = 3)
      points(fut_x, r$future, pch = 18, cex = 1.6, col = PAL_COPPER)
      legend("topleft",
             legend = c("Actual Demand", "In-Sample Forecast", "Future Forecast"),
             col = c(PAL_NAVY, PAL_STEEL, PAL_COPPER),
             pch = c(16, 17, 18), lty = c(1, 2, 3), lwd = 2, bty = "n")
    })

    output$bj_acf_ui <- renderUI({
      if ((input$method %||% "") == "bj") {
        div(
          class = "pp-card",
          h4("ACF & PACF Diagnostics", class = "pp-section-title"),
          plotOutput(ns("bj_acf_plot"), height = "250px")
        )
      }
    })

    output$bj_acf_plot <- renderPlot({
      y <- demand_vec()
      d <- if ((input$bj_type %||% "") == "ARIMA") max(0, input$bj_d %||% 1) else 0
      y_stat <- if (d > 0 && length(y) > d + 2) diff(y, differences = d) else y
      par(mfrow = c(1, 2), mar = c(4, 4, 2.5, 1), family = "sans")
      acf(y_stat, main = "Autocorrelation (ACF)", col = PAL_NAVY, lwd = 2, bty = "l", las = 1)
      pacf(y_stat, main = "Partial Autocorrelation (PACF)", col = PAL_COPPER, lwd = 2, bty = "l", las = 1)
    })

    output$error_table <- renderTable({
      e <- res()$err
      data.frame(
        Measure = c("MAD (Mean Absolute Deviation)", "MSE (Mean Squared Error)", "MAPE (%)"),
        Value = round(c(e$MAD, e$MSE, e$MAPE), 3),
        `Periods Evaluated` = rep(e$eval, 3),
        check.names = FALSE
      )
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$extra_card_ui <- renderUI({
      r <- res()
      if (!is.null(r$extra)) {
        div(
          class = "pp-card",
          h4(r$extra_title, class = "pp-section-title"),
          tableOutput(ns("extra_table"))
        )
      }
    })

    output$extra_table <- renderTable({
      res()$extra
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$forecast_table <- renderTable({
      r <- res()
      y <- r$y
      n <- length(y)
      h <- length(r$future)
      period_col <- c(as.character(1:n), paste0(n + seq_len(h), " (Forecast)"))
      dem_col <- c(round(y, 2), rep(NA, h))
      for_col <- round(c(r$fitted, r$future), 2)
      err_col <- round(for_col - dem_col, 2)
      data.frame(
        Period = period_col,
        `Actual Demand (D)` = dem_col,
        `Forecast (F)` = for_col,
        `Error (F - D)` = err_col,
        check.names = FALSE
      )
    }, striped = TRUE, hover = TRUE, na = "-", width = "100%")
  })
}
