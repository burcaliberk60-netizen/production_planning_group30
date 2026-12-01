# R/aggregate_planning.R

aggregate_planning_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Aggregate Planning Controls", class = "pp-section-title"),
      selectInput(
        ns("method"), "Planning Method",
        choices = list(
          "Heuristic Plans" = c(
            "Zero-Inventory (Chase) Plan" = "chase",
            "Constant-Workforce (Level) Plan" = "level",
            "Mixed (Hybrid) Workforce Plan" = "mixed"
          ),
          "Optimization Models" = c(
            "Linear Programming (LP)" = "lp",
            "Transportation Method" = "transport"
          ),
          "Product Family Allocation" = c(
            "Disaggregation (Square-Root Rule)" = "disagg"
          )
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] != 'disagg'", ns("method")),
        radioButtons(
          ns("data_source"), "Demand & Workdays Source",
          c("Built-in Sample Plan" = "sample", "Upload Excel / CSV" = "upload"),
          inline = TRUE
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
          fileInput(ns("file"), "Upload File (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv"))
        ),
        uiOutput(ns("period_edit_ui")),
        hr(),
        h5("Productivity (K: Units / Worker / Day)", style = "font-weight:700; color:#1B2A4A;"),
        radioButtons(ns("k_mode"), NULL, c("Enter K Directly" = "direct", "Compute from Past Data" = "past"), inline = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'direct'", ns("k_mode")),
          numericInput(ns("k_direct"), "K Value", value = 0.3421, min = 0.0001, step = 0.01)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'past'", ns("k_mode")),
          numericInput(ns("k_units"), "Past Units Produced", value = 520, min = 1),
          numericInput(ns("k_workers"), "Past Workers", value = 38, min = 1),
          numericInput(ns("k_days"), "Past Working Days", value = 40, min = 1)
        ),
        hr(),
        h5("Plant & Inventory Parameters", style = "font-weight:700; color:#1B2A4A;"),
        fluidRow(
          column(4, numericInput(ns("w0"), "Init. Workers", value = 40, min = 0)),
          column(4, numericInput(ns("i0"), "Init. Inv.", value = 200, min = 0)),
          column(4, numericInput(ns("i_end"), "End Inv.", value = 100, min = 0))
        ),
        h5("Unit Cost Parameters ($)", style = "font-weight:700; color:#1B2A4A;"),
        fluidRow(
          column(6, numericInput(ns("c_hire"), "Hiring / Worker", value = 800, min = 0)),
          column(6, numericInput(ns("c_fire"), "Firing / Worker", value = 1250, min = 0))
        ),
        fluidRow(
          column(6, numericInput(ns("c_hold"), "Holding / Unit", value = 8.5, min = 0)),
          column(6, numericInput(ns("c_reg"), "Regular / Unit", value = 50, min = 0))
        ),
        fluidRow(
          column(4, numericInput(ns("c_ot"), "Overtime / Unit", value = 75, min = 0)),
          column(4, numericInput(ns("c_idle"), "Idle / Unit", value = 25, min = 0)),
          column(4, numericInput(ns("c_sub"), "Subcontract / Unit", value = 95, min = 0))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'mixed'", ns("method")),
          textInput(ns("mixed_periods"), "Workforce Change Periods (comma-separated)", value = "1, 4, 6"),
          helpText("Example: 1, 4, 6 adjusts workforce at the start of periods 1, 4, and 6.")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'lp'", ns("method")),
          checkboxInput(ns("lp_allow_ot"), "Allow Overtime", TRUE),
          checkboxInput(ns("lp_allow_idle"), "Allow Idle Time", TRUE),
          checkboxInput(ns("lp_allow_sub"), "Allow Subcontracting", TRUE),
          numericInput(ns("lp_ot_cap"), "Max Overtime Units / Period", value = 150, min = 0),
          numericInput(ns("lp_sub_cap"), "Max Subcontract Units / Period", value = 300, min = 0)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'transport'", ns("method")),
          numericInput(ns("tr_ot_cap"), "Overtime Capacity / Period (Units)", value = 80, min = 0),
          numericInput(ns("tr_sub_cap"), "Subcontract Capacity / Period (Units)", value = 250, min = 0)
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'disagg'", ns("method")),
        numericInput(ns("disagg_x"), "Total Aggregate Production (X*)", value = 2400, min = 1),
        textAreaInput(
          ns("disagg_table_txt"),
          "Product Families (Family, SetupCost_K, AnnualDemand_Lambda, Min_a, Max_b)",
          value = "Model_A, 500, 1200, 100, 1500\nModel_B, 800, 900, 100, 1500\nModel_C, 350, 600, 50, 1200\nModel_D, 950, 1500, 150, 1800",
          rows = 6
        ),
        helpText("One row per product family: Name, Setup Cost (K), Demand Rate (Lambda), Min Bound, Max Bound.")
      )
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("ap_banner")),
      div(class = "pp-card", plotOutput(ns("ap_plot"), height = "320px")),
      div(
        class = "pp-card",
        h4("Cost Breakdown Comparison", class = "pp-section-title"),
        tableOutput(ns("ap_cost_table"))
      ),
      div(
        class = "pp-card",
        uiOutput(ns("plan1_title_ui")),
        tableOutput(ns("ap_table_exact"))
      ),
      uiOutput(ns("plan2_card_ui"))
    )
  )
}

aggregate_planning_server <- function(id) {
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

    ap_raw <- reactive({
      if ((input$data_source %||% "sample") == "upload" && !is.null(input$file)) {
        df <- read_any_table(input$file$datapath, input$file$name)
        num_cols <- names(df)[sapply(df, is.numeric)]
        per <- as.character(df[[1]])
        dem <- as.numeric(df[[num_cols[1]]])
        days <- if (length(num_cols) >= 2) as.numeric(df[[num_cols[2]]]) else rep(22, length(dem))
        data.frame(Period = per, Demand = dem, Days = days, stringsAsFactors = FALSE)
      } else {
        data.frame(
          Period = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug"),
          Demand = c(420, 280, 460, 190, 310, 145, 110, 125),
          Days   = c(22, 16, 23, 20, 21, 22, 21, 22),
          stringsAsFactors = FALSE
        )
      }
    })

    output$period_edit_ui <- renderUI({
      df <- ap_raw()
      textInput(ns("period_names"), "Editable Period Names (comma-separated)", value = paste(df$Period, collapse = ", "))
    })

    periods_vec <- reactive({
      df <- ap_raw()
      n <- nrow(df)
      raw_txt <- input$period_names %||% paste(df$Period, collapse = ", ")
      parts <- trimws(strsplit(raw_txt, ",")[[1]])
      if (length(parts) == n && all(nzchar(parts))) parts else df$Period
    })

    k_val <- reactive({
      if ((input$k_mode %||% "direct") == "past") {
        u <- max(1, input$k_units %||% 520)
        w <- max(1, input$k_workers %||% 38)
        d <- max(1, input$k_days %||% 40)
        u / (w * d)
      } else {
        max(1e-5, input$k_direct %||% 0.3421)
      }
    })

    # Helper to build schedule & cost from a worker trajectory W_vec
    eval_workforce_plan <- function(periods, demand, net_dem, days, K, W_vec, W0, I0, costs) {
      T_len <- length(demand)
      H <- numeric(T_len); F_w <- numeric(T_len); P <- numeric(T_len); Inv <- numeric(T_len)
      for (t in 1:T_len) {
        w_prev <- if (t == 1) W0 else W_vec[t - 1]
        H[t] <- max(0, W_vec[t] - w_prev)
        F_w[t] <- max(0, w_prev - W_vec[t])
        P[t] <- W_vec[t] * K * days[t]
        inv_prev <- if (t == 1) I0 else Inv[t - 1]
        Inv[t] <- inv_prev + P[t] - demand[t]
      }
      c_h <- sum(H) * costs$hire
      c_f <- sum(F_w) * costs$fire
      c_i <- sum(pmax(0, Inv)) * costs$hold
      c_r <- sum(P) * costs$reg
      tot <- c_h + c_f + c_i + c_r
      tbl <- data.frame(
        Period = periods,
        `Work Days` = days,
        `Demand` = round(demand, 1),
        `Net Demand` = round(net_dem, 1),
        `Workers` = round(W_vec, 2),
        `Hired` = round(H, 2),
        `Fired` = round(F_w, 2),
        `Production` = round(P, 2),
        `Ending Inv.` = round(Inv, 2),
        check.names = FALSE
      )
      list(table = tbl, cum_prod = cumsum(P), cum_net = cumsum(net_dem),
           costs = c(Hiring = c_h, Firing = c_f, Holding = c_i, Regular = c_r, Overtime = 0, Idle = 0, Subcontract = 0, Total = tot))
    }

    ap_res <- reactive({
      m <- input$method %||% "chase"

      # --- Disaggregation (Square-Root Rule) ---
      if (m == "disagg") {
        X_star <- max(1, input$disagg_x %||% 2400)
        lines <- trimws(strsplit(input$disagg_table_txt %||% "", "\n")[[1]])
        lines <- lines[nzchar(lines)]
        rows <- lapply(lines, function(ln) {
          p <- trimws(strsplit(ln, ",")[[1]])
          data.frame(
            Family = p[1],
            K = as.numeric(p[2]),
            Lambda = as.numeric(p[3]),
            a = if (length(p) >= 4 && !is.na(as.numeric(p[4]))) as.numeric(p[4]) else 0,
            b = if (length(p) >= 5 && !is.na(as.numeric(p[5]))) as.numeric(p[5]) else Inf,
            stringsAsFactors = FALSE
          )
        })
        df <- do.call(rbind, rows)
        df <- df[!is.na(df$K) & !is.na(df$Lambda), ]
        J <- nrow(df)
        req(J >= 1)

        # Iterative projection for bounds a_j <= Y_j <= b_j
        Y <- rep(NA_real_, J)
        free <- rep(TRUE, J)
        rem_X <- X_star
        repeat {
          if (!any(free)) break
          w <- sqrt(df$K[free] * df$Lambda[free])
          Y_try <- rem_X * (w / sum(w))
          idx_free <- which(free)
          low_viol <- Y_try < df$a[idx_free]
          high_viol <- Y_try > df$b[idx_free]
          if (!any(low_viol) && !any(high_viol)) {
            Y[idx_free] <- Y_try
            break
          }
          if (any(low_viol)) {
            fix_i <- idx_free[low_viol]
            Y[fix_i] <- df$a[fix_i]
            free[fix_i] <- FALSE
          }
          if (any(high_viol)) {
            fix_i <- idx_free[high_viol]
            Y[fix_i] <- df$b[fix_i]
            free[fix_i] <- FALSE
          }
          rem_X <- X_star - sum(Y[!free])
        }
        setup_cost <- df$K * (df$Lambda / pmax(Y, 1e-6))
        out_tbl <- data.frame(
          `Product Family` = df$Family,
          `Setup Cost (K)` = round(df$K, 2),
          `Annual Rate (Lambda)` = round(df$Lambda, 2),
          `Min Bound (a)` = df$a,
          `Max Bound (b)` = df$b,
          `Optimal Batch (Y*)` = round(Y, 2),
          `Annual Setup Cost` = round(setup_cost, 2),
          check.names = FALSE
        )
        cost_tbl <- data.frame(
          `Cost Component` = c("Total Allocated Units (X*)", "Total Annual Setup Cost"),
          Value = round(c(sum(Y), sum(setup_cost)), 2),
          check.names = FALSE
        )
        return(list(
          type = "disagg",
          banner = sprintf("Square-Root Disaggregation — Total Batch X* = %.1f | Minimum Annual Setup Cost = $%.2f", sum(Y), sum(setup_cost)),
          cost_tbl = cost_tbl,
          tbl1 = out_tbl,
          tbl1_title = "Optimal Product Family Disaggregation",
          tbl2 = NULL,
          disagg_df = out_tbl
        ))
      }

      df <- ap_raw()
      periods <- periods_vec()
      demand <- df$Demand
      days <- df$Days
      T_len <- length(demand)
      K <- k_val()
      W0 <- input$w0 %||% 40
      I0 <- input$i0 %||% 200
      I_end <- input$i_end %||% 100
      costs <- list(
        hire = input$c_hire %||% 800,
        fire = input$c_fire %||% 1250,
        hold = input$c_hold %||% 8.5,
        reg  = input$c_reg %||% 50,
        ot   = input$c_ot %||% 75,
        idle = input$c_idle %||% 25,
        sub  = input$c_sub %||% 95
      )

      net_dem <- demand
      net_dem[1] <- max(0, demand[1] - I0)
      net_dem[T_len] <- net_dem[T_len] + I_end
      cum_net <- cumsum(net_dem)
      cum_days <- cumsum(days)

      if (m == "chase") {
        W_exact <- net_dem / (K * days)
        W_round <- ceiling(W_exact)
        p_exact <- eval_workforce_plan(periods, demand, net_dem, days, K, W_exact, W0, I0, costs)
        p_round <- eval_workforce_plan(periods, demand, net_dem, days, K, W_round, W0, I0, costs)
        cost_tbl <- data.frame(
          `Cost Item` = names(p_exact$costs),
          `Exact (Fractional Workers)` = round(as.numeric(p_exact$costs), 2),
          `Whole Workers (Rounded Up)` = round(as.numeric(p_round$costs), 2),
          check.names = FALSE
        )
        return(list(
          type = "plan",
          banner = sprintf("Zero-Inventory (Chase) Plan — Exact Total: $%.2f | Whole-Worker Total: $%.2f", p_exact$costs["Total"], p_round$costs["Total"]),
          cost_tbl = cost_tbl,
          tbl1 = p_exact$table,
          tbl1_title = "Plan A: Exact Fractional Workers",
          tbl2 = p_round$table,
          tbl2_title = "Plan B: Whole Workers (Rounded Up)",
          periods = periods,
          cum_net = p_round$cum_net,
          cum_prod = p_round$cum_prod
        ))
      }

      if (m == "level") {
        W_star <- max(cum_net / (K * cum_days))
        W_exact <- rep(W_star, T_len)
        W_round <- rep(ceiling(W_star), T_len)
        p_exact <- eval_workforce_plan(periods, demand, net_dem, days, K, W_exact, W0, I0, costs)
        p_round <- eval_workforce_plan(periods, demand, net_dem, days, K, W_round, W0, I0, costs)
        cost_tbl <- data.frame(
          `Cost Item` = names(p_exact$costs),
          `Exact (W* = Fractional)` = round(as.numeric(p_exact$costs), 2),
          `Whole Workers (W = Ceiling)` = round(as.numeric(p_round$costs), 2),
          check.names = FALSE
        )
        return(list(
          type = "plan",
          banner = sprintf("Constant-Workforce (Level) Plan — W* = %.2f (Rounded: %d) | Whole-Worker Total: $%.2f",
                           W_star, ceiling(W_star), p_round$costs["Total"]),
          cost_tbl = cost_tbl,
          tbl1 = p_exact$table,
          tbl1_title = "Plan A: Exact Constant Workforce",
          tbl2 = p_round$table,
          tbl2_title = "Plan B: Whole-Worker Constant Workforce",
          periods = periods,
          cum_net = p_round$cum_net,
          cum_prod = p_round$cum_prod
        ))
      }

      if (m == "mixed") {
        chg <- as.integer(trimws(strsplit(input$mixed_periods %||% "1", ",")[[1]]))
        chg <- sort(unique(c(1, chg[!is.na(chg) & chg >= 1 & chg <= T_len])))
        W_exact <- numeric(T_len)
        for (idx in seq_along(chg)) {
          s_p <- chg[idx]
          e_p <- if (idx < length(chg)) chg[idx + 1] - 1 else T_len
          prev_prod <- if (s_p == 1) 0 else sum(W_exact[1:(s_p - 1)] * K * days[1:(s_p - 1)])
          req_w <- 0
          for (t in s_p:e_p) {
            rem_dem <- max(0, cum_net[t] - prev_prod)
            rem_days <- sum(days[s_p:t])
            req_w <- max(req_w, rem_dem / (K * rem_days))
          }
          W_exact[s_p:e_p] <- req_w
        }
        W_round <- ceiling(W_exact)
        p_exact <- eval_workforce_plan(periods, demand, net_dem, days, K, W_exact, W0, I0, costs)
        p_round <- eval_workforce_plan(periods, demand, net_dem, days, K, W_round, W0, I0, costs)
        cost_tbl <- data.frame(
          `Cost Item` = names(p_exact$costs),
          `Exact Mixed Plan` = round(as.numeric(p_exact$costs), 2),
          `Whole-Worker Mixed Plan` = round(as.numeric(p_round$costs), 2),
          check.names = FALSE
        )
        return(list(
          type = "plan",
          banner = sprintf("Mixed Workforce Plan (Adjustments at Periods %s) — Whole-Worker Total: $%.2f",
                           paste(chg, collapse = ", "), p_round$costs["Total"]),
          cost_tbl = cost_tbl,
          tbl1 = p_exact$table,
          tbl1_title = "Plan A: Exact Mixed Workforce",
          tbl2 = p_round$table,
          tbl2_title = "Plan B: Whole-Worker Mixed Workforce",
          periods = periods,
          cum_net = p_round$cum_net,
          cum_prod = p_round$cum_prod
        ))
      }

      if (m == "lp") {
        validate(need(requireNamespace("lpSolve", quietly = TRUE), "Package 'lpSolve' is required for Linear Programming. Run install.packages('lpSolve')."))
        # Variables per period t (8*T): W_t, P_t, I_t, H_t, F_t, O_t, U_t, S_t
        n_vars <- 8 * T_len
        obj <- rep(c(0, costs$reg, costs$hold, costs$hire, costs$fire, costs$ot, costs$idle, costs$sub), times = T_len)
        con_list <- list(); dir_list <- c(); rhs_list <- c()

        for (t in 1:T_len) {
          off <- (t - 1) * 8
          # 1. W_t - W_{t-1} - H_t + F_t = 0
          row1 <- numeric(n_vars)
          row1[off + 1] <- 1; row1[off + 4] <- -1; row1[off + 5] <- 1
          if (t > 1) row1[(t - 2) * 8 + 1] <- -1
          con_list[[length(con_list) + 1]] <- row1
          dir_list <- c(dir_list, "=")
          rhs_list <- c(rhs_list, if (t == 1) W0 else 0)

          # 2. P_t - K*n_t*W_t - O_t + U_t = 0
          row2 <- numeric(n_vars)
          row2[off + 2] <- 1; row2[off + 1] <- -K * days[t]; row2[off + 6] <- -1; row2[off + 7] <- 1
          con_list[[length(con_list) + 1]] <- row2
          dir_list <- c(dir_list, "=")
          rhs_list <- c(rhs_list, 0)

          # 3. I_t - I_{t-1} - P_t - S_t = -D_t
          row3 <- numeric(n_vars)
          row3[off + 3] <- 1; row3[off + 2] <- -1; row3[off + 8] <- -1
          if (t > 1) row3[(t - 2) * 8 + 3] <- -1
          con_list[[length(con_list) + 1]] <- row3
          dir_list <- c(dir_list, "=")
          rhs_list <- c(rhs_list, if (t == 1) I0 - demand[1] else -demand[t])

          # Caps / toggles
          ot_cap <- if (isTRUE(input$lp_allow_ot)) (input$lp_ot_cap %||% 150) else 0
          r_ot <- numeric(n_vars); r_ot[off + 6] <- 1
          con_list[[length(con_list) + 1]] <- r_ot; dir_list <- c(dir_list, "<="); rhs_list <- c(rhs_list, ot_cap)

          if (!isTRUE(input$lp_allow_idle)) {
            r_id <- numeric(n_vars); r_id[off + 7] <- 1
            con_list[[length(con_list) + 1]] <- r_id; dir_list <- c(dir_list, "="); rhs_list <- c(rhs_list, 0)
          }

          sub_cap <- if (isTRUE(input$lp_allow_sub)) (input$lp_sub_cap %||% 300) else 0
          r_sb <- numeric(n_vars); r_sb[off + 8] <- 1
          con_list[[length(con_list) + 1]] <- r_sb; dir_list <- c(dir_list, "<="); rhs_list <- c(rhs_list, sub_cap)
        }
        # Ending inventory >= I_end
        r_end <- numeric(n_vars); r_end[(T_len - 1) * 8 + 3] <- 1
        con_list[[length(con_list) + 1]] <- r_end; dir_list <- c(dir_list, ">="); rhs_list <- c(rhs_list, I_end)

        con_mat <- do.call(rbind, con_list)
        sol <- lpSolve::lp("min", obj, con_mat, dir_list, rhs_list)
        validate(need(sol$status == 0, "No feasible LP solution found. Try increasing Overtime or Subcontract capacities."))

        mat <- matrix(sol$solution, nrow = T_len, byrow = TRUE)
        W_lp <- mat[, 1]; P_lp <- mat[, 2]; I_lp <- mat[, 3]
        H_lp <- mat[, 4]; F_lp <- mat[, 5]; O_lp <- mat[, 6]; U_lp <- mat[, 7]; S_lp <- mat[, 8]

        lp_tbl <- data.frame(
          Period = periods,
          `Demand` = round(demand, 1),
          `Workers` = round(W_lp, 2),
          `Hired` = round(H_lp, 2),
          `Fired` = round(F_lp, 2),
          `Production` = round(P_lp, 2),
          `Overtime` = round(O_lp, 2),
          `Idle` = round(U_lp, 2),
          `Subcontract` = round(S_lp, 2),
          `Ending Inv.` = round(I_lp, 2),
          check.names = FALSE
        )

        # Whole-worker rounded plan keeping LP overtime/subcontract
        W_rnd <- ceiling(W_lp)
        H_r <- numeric(T_len); F_r <- numeric(T_len); P_r <- numeric(T_len); U_r <- numeric(T_len); I_r <- numeric(T_len)
        for (t in 1:T_len) {
          wp <- if (t == 1) W0 else W_rnd[t - 1]
          H_r[t] <- max(0, W_rnd[t] - wp)
          F_r[t] <- max(0, wp - W_rnd[t])
          cap_r <- W_rnd[t] * K * days[t]
          P_r[t] <- cap_r + O_lp[t]
          U_r[t] <- 0
          ip <- if (t == 1) I0 else I_r[t - 1]
          I_r[t] <- ip + P_r[t] + S_lp[t] - demand[t]
        }
        rnd_tbl <- data.frame(
          Period = periods,
          `Demand` = round(demand, 1),
          `Workers` = W_rnd,
          `Hired` = H_r,
          `Fired` = F_r,
          `Production` = round(P_r, 2),
          `Overtime` = round(O_lp, 2),
          `Subcontract` = round(S_lp, 2),
          `Ending Inv.` = round(I_r, 2),
          check.names = FALSE
        )

        c_lp <- c(
          Hiring = sum(H_lp) * costs$hire, Firing = sum(F_lp) * costs$fire,
          Holding = sum(I_lp) * costs$hold, Regular = sum(P_lp) * costs$reg,
          Overtime = sum(O_lp) * costs$ot, Idle = sum(U_lp) * costs$idle,
          Subcontract = sum(S_lp) * costs$sub, Total = sol$objval
        )
        c_rnd <- c(
          Hiring = sum(H_r) * costs$hire, Firing = sum(F_r) * costs$fire,
          Holding = sum(pmax(0, I_r)) * costs$hold, Regular = sum(P_r) * costs$reg,
          Overtime = sum(O_lp) * costs$ot, Idle = 0,
          Subcontract = sum(S_lp) * costs$sub, Total = 0
        )
        c_rnd["Total"] <- sum(c_rnd[1:7])

        cost_tbl <- data.frame(
          `Cost Item` = names(c_lp),
          `Optimal LP (Continuous)` = round(as.numeric(c_lp), 2),
          `Whole-Worker Rounded` = round(as.numeric(c_rnd), 2),
          check.names = FALSE
        )
        return(list(
          type = "plan",
          banner = sprintf("Linear Programming Solution — Optimal LP Cost: $%.2f | Whole-Worker Cost: $%.2f", c_lp["Total"], c_rnd["Total"]),
          cost_tbl = cost_tbl,
          tbl1 = lp_tbl,
          tbl1_title = "Optimal LP Schedule",
          tbl2 = rnd_tbl,
          tbl2_title = "Whole-Worker Rounded Schedule",
          periods = periods,
          cum_net = cum_net,
          cum_prod = cumsum(P_lp + S_lp)
        ))
      }

      if (m == "transport") {
        # Sources per period s: Regular, Overtime, Subcontract (3*T sources)
        # Destinations: Periods 1..T (net_dem) + Excess capacity
        reg_cap <- round(W0 * K * days)
        ot_cap <- rep(input$tr_ot_cap %||% 80, T_len)
        sub_cap <- rep(input$tr_sub_cap %||% 250, T_len)

        src_names <- c()
        supply <- c()
        src_period <- c()
        src_type <- c()
        base_cost <- c()
        for (s in 1:T_len) {
          src_names <- c(src_names, paste0(periods[s], " - Regular"), paste0(periods[s], " - Overtime"), paste0(periods[s], " - Subcontract"))
          supply <- c(supply, reg_cap[s], ot_cap[s], sub_cap[s])
          src_period <- c(src_period, s, s, s)
          src_type <- c(src_type, "Regular", "Overtime", "Subcontract")
          base_cost <- c(base_cost, costs$reg, costs$ot, costs$sub)
        }
        tot_sup <- sum(supply)
        tot_dem <- sum(net_dem)
        validate(need(tot_sup >= tot_dem, sprintf("Total capacity (%.0f) is less than total net demand (%.0f). Increase Overtime or Subcontract capacity.", tot_sup, tot_dem)))

        dest_names <- c(periods, "Excess")
        dem_vec <- c(net_dem, tot_sup - tot_dem)
        n_s <- length(supply); n_d <- length(dem_vec)
        BIG_M <- 1e7
        c_mat <- matrix(BIG_M, nrow = n_s, ncol = n_d)
        for (i in 1:n_s) {
          sp <- src_period[i]
          for (j in sp:T_len) {
            c_mat[i, j] <- base_cost[i] + (j - sp) * costs$hold
          }
          c_mat[i, n_d] <- 0 # Excess has zero cost
        }

        # 1. North-West Corner Method
        alloc_nw <- matrix(0, n_s, n_d)
        sup_rem <- supply; dem_rem <- dem_vec
        i <- 1; j <- 1
        while (i <= n_s && j <= n_d) {
          qty <- min(sup_rem[i], dem_rem[j])
          alloc_nw[i, j] <- qty
          sup_rem[i] <- sup_rem[i] - qty
          dem_rem[j] <- dem_rem[j] - qty
          if (sup_rem[i] == 0) i <- i + 1
          if (dem_rem[j] == 0) j <- j + 1
        }

        # 2. Optimal (Cheapest Cell First / Exact Transportation LP)
        alloc_opt <- matrix(0, n_s, n_d)
        sup_rem <- supply; dem_rem <- dem_vec
        repeat {
          rem_cells <- which(outer(sup_rem > 0, dem_rem > 0), arr.ind = TRUE)
          if (nrow(rem_cells) == 0) break
          cell_costs <- c_mat[rem_cells]
          best_idx <- which.min(cell_costs)
          r_i <- rem_cells[best_idx, 1]; c_j <- rem_cells[best_idx, 2]
          qty <- min(sup_rem[r_i], dem_rem[c_j])
          alloc_opt[r_i, c_j] <- qty
          sup_rem[r_i] <- sup_rem[r_i] - qty
          dem_rem[c_j] <- dem_rem[c_j] - qty
        }

        calc_tr_cost <- function(al) {
          used <- al[, 1:T_len, drop = FALSE]
          reg_u <- sum(used[src_type == "Regular", ])
          ot_u  <- sum(used[src_type == "Overtime", ])
          sub_u <- sum(used[src_type == "Subcontract", ])
          hold_u <- 0
          for (i in 1:n_s) {
            for (j in src_period[i]:T_len) {
              hold_u <- hold_u + al[i, j] * (j - src_period[i])
            }
          }
          c_r <- reg_u * costs$reg; c_o <- ot_u * costs$ot; c_s <- sub_u * costs$sub; c_h <- hold_u * costs$hold
          c(Regular = c_r, Overtime = c_o, Subcontract = c_s, Holding = c_h, Total = c_r + c_o + c_s + c_h)
        }

        cnw <- calc_tr_cost(alloc_nw)
        copt <- calc_tr_cost(alloc_opt)
        cost_tbl <- data.frame(
          `Cost Item` = names(cnw),
          `North-West Corner` = round(as.numeric(cnw), 2),
          `Optimal (Cheapest Cell)` = round(as.numeric(copt), 2),
          check.names = FALSE
        )

        fmt_tr <- function(al) {
          df_out <- as.data.frame(round(al, 1))
          names(df_out) <- dest_names
          cbind(Source = src_names, Capacity = supply, df_out)
        }

        opt_prod_per_period <- sapply(1:T_len, function(s) sum(alloc_opt[src_period == s, 1:T_len]))
        return(list(
          type = "plan",
          banner = sprintf("Transportation Method — North-West Corner: $%.2f | Optimal (Cheapest Cell): $%.2f", cnw["Total"], copt["Total"]),
          cost_tbl = cost_tbl,
          tbl1 = fmt_tr(alloc_nw),
          tbl1_title = "Table 1: North-West Corner Starting Solution",
          tbl2 = fmt_tr(alloc_opt),
          tbl2_title = "Table 2: Optimal (Cheapest Cell First) Solution",
          periods = periods,
          cum_net = cum_net,
          cum_prod = cumsum(opt_prod_per_period)
        ))
      }
    })

    output$ap_banner <- renderUI({
      div(class = "pp-banner", ap_res()$banner)
    })

    output$ap_plot <- renderPlot({
      r <- ap_res()
      par(mar = c(4.2, 4.8, 2.5, 1.5), family = "sans")
      if (r$type == "disagg") {
        df <- r$disagg_df
        barplot(
          df$`Optimal Batch (Y*)`, names.arg = df$`Product Family`,
          col = PAL_STEEL, border = NA, las = 1,
          ylab = "Allocated Production Units (Y*)",
          main = "Optimal Batch Allocation Across Product Families", col.main = PAL_NAVY
        )
        grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 1)
      } else {
        n <- length(r$periods)
        ylim <- range(c(0, r$cum_net, r$cum_prod))
        plot(1:n, r$cum_net, type = "o", pch = 16, col = PAL_NAVY, lwd = 2.5,
             xaxt = "n", ylim = c(0, ylim[2] * 1.12),
             xlab = "Period", ylab = "Cumulative Units",
             main = "Cumulative Production vs. Cumulative Net Demand", col.main = PAL_NAVY,
             bty = "l", las = 1)
        axis(1, at = 1:n, labels = r$periods)
        grid(col = "#E2E8F0", lty = 1)
        lines(1:n, r$cum_prod, type = "o", pch = 17, col = PAL_COPPER, lwd = 2.5, lty = 2)
        legend("topleft",
               legend = c("Cumulative Net Demand", "Cumulative Production"),
               col = c(PAL_NAVY, PAL_COPPER), pch = c(16, 17), lty = c(1, 2), lwd = 2.5, bty = "n")
      }
    })

    output$ap_cost_table <- renderTable({
      ap_res()$cost_tbl
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$plan1_title_ui <- renderUI({
      h4(ap_res()$tbl1_title, class = "pp-section-title")
    })

    output$ap_table_exact <- renderTable({
      ap_res()$tbl1
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$plan2_card_ui <- renderUI({
      r <- ap_res()
      if (!is.null(r$tbl2)) {
        div(
          class = "pp-card",
          h4(r$tbl2_title, class = "pp-section-title"),
          tableOutput(ns("ap_table_round"))
        )
      }
    })

    output$ap_table_round <- renderTable({
      ap_res()$tbl2
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}
