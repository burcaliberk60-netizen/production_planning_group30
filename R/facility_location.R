# R/facility_location.R

facility_location_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Facility Location Controls", class = "pp-section-title"),
      selectInput(
        ns("submod"), "Location Method",
        choices = c(
          "Weighted Factor Rating" = "wfactor",
          "Locational Break-Even Analysis" = "breakeven",
          "Load-Distance & Centre of Gravity" = "ld_cog",
          "Single New Facility (Minisum)" = "minisum"
        )
      ),
      hr(),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'wfactor'", ns("submod")),
        textInput(ns("wf_sites"), "Candidate Sites", value = "Site A, Site B, Site C"),
        textAreaInput(
          ns("wf_scores"), "Factors (FactorName, Weight, Score_SiteA, Score_SiteB, ...)",
          value = "Material Supply, 0.10, 5, 9, 8\nQuality of Life, 0.20, 9, 8, 4\nMild Climate, 0.30, 10, 6, 8\nLabor Skills, 0.40, 3, 4, 7",
          rows = 6
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'breakeven'", ns("submod")),
        numericInput(ns("be_vol"), "Target Production Volume (Units)", value = 2500, min = 0, step = 100),
        textAreaInput(
          ns("be_sites"), "Sites (SiteName, FixedCost, VariableCostPerUnit)",
          value = "Site A, 30000, 75\nSite B, 60000, 45\nSite C, 110000, 25",
          rows = 5
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'ld_cog'", ns("submod")),
        radioButtons(ns("ld_metric"), "Distance Metric", c("Rectilinear" = "rect", "Euclidean" = "eucl"), inline = TRUE),
        textAreaInput(
          ns("ld_points"), "Existing Points (Name, X, Y, Load)",
          value = "Cincinnati, 11, 6, 15\nDayton, 6, 10, 20\nCleveland, 14, 12, 30\nToledo, 9, 12, 25\nLima, 13, 8, 40",
          rows = 6
        ),
        textAreaInput(
          ns("ld_candidates"), "Candidate Sites to Evaluate (Name, X, Y)",
          value = "Cincinnati, 11, 6\nDayton, 6, 10\nCleveland, 14, 12\nToledo, 9, 12\nLima, 13, 8",
          rows = 5
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'minisum'", ns("submod")),
        textAreaInput(
          ns("sn_points"), "Existing Facilities (Name, X, Y, Weight)",
          value = "Supplier 1, 1, 1, 5\nSupplier 2, 5, 2, 6\nSupplier 3, 2, 8, 2\nSupplier 4, 4, 4, 4\nSupplier 5, 8, 6, 8",
          rows = 6
        ),
        numericInput(ns("sn_tol"), "Weiszfeld Stopping Tolerance", value = 0.0001, min = 1e-8, step = 0.0001),
        numericInput(ns("sn_max_iter"), "Max Weiszfeld Iterations", value = 25, min = 5, max = 200, step = 1)
      )
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("loc_banner")),
      div(class = "pp-card", plotOutput(ns("loc_plot"), height = "320px")),
      div(
        class = "pp-card",
        uiOutput(ns("loc_t1_title")),
        tableOutput(ns("loc_table1"))
      ),
      uiOutput(ns("loc_card2_ui"))
    )
  )
}

facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    PAL_NAVY   <- "#1B2A4A"
    PAL_COPPER <- "#B85028"
    PAL_STEEL  <- "#4A7C9B"
    PAL_TEAL   <- "#2E7D6B"

    loc_res <- reactive({
      sub <- input$submod %||% "wfactor"

      # --- 1. Weighted Factor Rating ---
      if (sub == "wfactor") {
        sites <- trimws(strsplit(input$wf_sites %||% "", ",")[[1]])
        lines <- trimws(strsplit(input$wf_scores %||% "", "\n")[[1]])
        lines <- lines[nzchar(lines)]
        rows <- lapply(lines, function(ln) trimws(strsplit(ln, ",")[[1]]))
        n_s <- length(sites)
        validate(need(n_s >= 1 && length(rows) >= 1, "Enter at least one site and one factor."))

        fac_names <- sapply(rows, `[`, 1)
        weights <- as.numeric(sapply(rows, `[`, 2))
        scores_mat <- t(sapply(rows, function(r) as.numeric(r[3:(2 + n_s)])))
        if (nrow(scores_mat) != length(fac_names)) scores_mat <- matrix(scores_mat, nrow = length(fac_names))

        w_scores <- sweep(scores_mat, 1, weights, `*`)
        totals <- colSums(w_scores, na.rm = TRUE)
        ranks <- rank(-totals, ties.method = "min")

        detail_tbl <- data.frame(Factor = fac_names, Weight = weights, round(w_scores, 3), check.names = FALSE)
        names(detail_tbl)[3:(2 + n_s)] <- paste0(sites, " (Weighted)")

        rank_tbl <- data.frame(
          Rank = ranks,
          `Candidate Site` = sites,
          `Total Weighted Score` = round(totals, 3),
          check.names = FALSE
        )
        rank_tbl <- rank_tbl[order(rank_tbl$Rank), ]
        best_site <- rank_tbl$`Candidate Site`[1]
        best_val  <- rank_tbl$`Total Weighted Score`[1]

        return(list(
          sub = "wfactor",
          banner = sprintf("Weighted Factor Rating — Preferred Location: %s (Score: %.3f)", best_site, best_val),
          t1_title = "Site Ranking Summary",
          t1 = rank_tbl,
          t2_title = "Weighted Factor Breakdown",
          t2 = detail_tbl,
          sites = sites,
          totals = totals
        ))
      }

      # --- 2. Locational Break-Even Analysis ---
      if (sub == "breakeven") {
        vol <- max(0, input$be_vol %||% 2500)
        lines <- trimws(strsplit(input$be_sites %||% "", "\n")[[1]])
        lines <- lines[nzchar(lines)]
        df <- do.call(rbind, lapply(lines, function(ln) {
          p <- trimws(strsplit(ln, ",")[[1]])
          data.frame(Site = p[1], FC = as.numeric(p[2]), VC = as.numeric(p[3]), stringsAsFactors = FALSE)
        }))
        df <- df[!is.na(df$FC) & !is.na(df$VC), ]
        n <- nrow(df)
        validate(need(n >= 2, "Enter at least two sites with Fixed Cost and Variable Cost."))

        df$TC_at_Vol <- df$FC + df$VC * vol
        best_idx <- which.min(df$TC_at_Vol)
        eval_tbl <- data.frame(
          Site = df$Site,
          `Fixed Cost ($)` = round(df$FC, 2),
          `Variable Cost ($/unit)` = round(df$VC, 2),
          `Total Cost at Target Volume ($)` = round(df$TC_at_Vol, 2),
          check.names = FALSE
        )

        # Pairwise crossover volumes
        cross_list <- list()
        for (i in 1:(n - 1)) {
          for (j in (i + 1):n) {
            if (abs(df$VC[i] - df$VC[j]) > 1e-8) {
              q_cross <- (df$FC[j] - df$FC[i]) / (df$VC[i] - df$VC[j])
              if (q_cross > 0) {
                tc_cross <- df$FC[i] + df$VC[i] * q_cross
                cross_list[[length(cross_list) + 1]] <- data.frame(
                  `Site Pair` = paste(df$Site[i], "vs.", df$Site[j]),
                  `Crossover Volume (Units)` = round(q_cross, 2),
                  `Total Cost at Crossover ($)` = round(tc_cross, 2),
                  check.names = FALSE
                )
              }
            }
          }
        }
        cross_tbl <- if (length(cross_list) > 0) do.call(rbind, cross_list) else NULL
        return(list(
          sub = "breakeven",
          banner = sprintf("Break-Even Analysis at Q = %.0f — Cheapest Site: %s ($%.2f)",
                           vol, df$Site[best_idx], df$TC_at_Vol[best_idx]),
          t1_title = "Site Cost Comparison",
          t1 = eval_tbl,
          t2_title = "Crossover (Indifference) Volumes",
          t2 = cross_tbl,
          df = df,
          vol = vol
        ))
      }

      # --- 3. Load-Distance & Centre of Gravity ---
      if (sub == "ld_cog") {
        metric <- input$ld_metric %||% "rect"
        p_lines <- trimws(strsplit(input$ld_points %||% "", "\n")[[1]])
        p_lines <- p_lines[nzchar(p_lines)]
        pts <- do.call(rbind, lapply(p_lines, function(ln) {
          p <- trimws(strsplit(ln, ",")[[1]])
          data.frame(Name = p[1], X = as.numeric(p[2]), Y = as.numeric(p[3]), Load = as.numeric(p[4]), stringsAsFactors = FALSE)
        }))
        pts <- pts[!is.na(pts$X) & !is.na(pts$Y) & !is.na(pts$Load), ]

        c_lines <- trimws(strsplit(input$ld_candidates %||% "", "\n")[[1]])
        c_lines <- c_lines[nzchar(c_lines)]
        cands <- do.call(rbind, lapply(c_lines, function(ln) {
          p <- trimws(strsplit(ln, ",")[[1]])
          data.frame(Site = p[1], X = as.numeric(p[2]), Y = as.numeric(p[3]), stringsAsFactors = FALSE)
        }))
        cands <- cands[!is.na(cands$X) & !is.na(cands$Y), ]

        cog_x <- sum(pts$Load * pts$X) / sum(pts$Load)
        cog_y <- sum(pts$Load * pts$Y) / sum(pts$Load)

        all_cands <- rbind(cands, data.frame(Site = "Centre of Gravity (x*, y*)", X = cog_x, Y = cog_y))
        calc_ld <- function(x0, y0) {
          if (metric == "rect") {
            sum(pts$Load * (abs(x0 - pts$X) + abs(y0 - pts$Y)))
          } else {
            sum(pts$Load * sqrt((x0 - pts$X)^2 + (y0 - pts$Y)^2))
          }
        }
        all_cands$LD_Score <- mapply(calc_ld, all_cands$X, all_cands$Y)
        all_cands$Rank <- rank(all_cands$LD_Score, ties.method = "min")
        out_tbl <- data.frame(
          Rank = all_cands$Rank,
          `Location` = all_cands$Site,
          `X` = round(all_cands$X, 3),
          `Y` = round(all_cands$Y, 3),
          `Load-Distance Score` = round(all_cands$LD_Score, 2),
          check.names = FALSE
        )
        out_tbl <- out_tbl[order(out_tbl$Rank), ]

        return(list(
          sub = "ld_cog",
          banner = sprintf("Centre of Gravity: (%.2f, %.2f) | Best Candidate (%s): %s (LD = %.2f)",
                           cog_x, cog_y, ifelse(metric == "rect", "Rectilinear", "Euclidean"),
                           out_tbl$Location[1], out_tbl$`Load-Distance Score`[1]),
          t1_title = "Candidate Sites & Centre of Gravity Evaluation",
          t1 = out_tbl,
          t2_title = NULL,
          t2 = NULL,
          pts = pts,
          cog = c(cog_x, cog_y)
        ))
      }

      # --- 4. Single New Facility (Minisum: Weighted Median & Weiszfeld) ---
      if (sub == "minisum") {
        lines <- trimws(strsplit(input$sn_points %||% "", "\n")[[1]])
        lines <- lines[nzchar(lines)]
        pts <- do.call(rbind, lapply(lines, function(ln) {
          p <- trimws(strsplit(ln, ",")[[1]])
          data.frame(Name = p[1], X = as.numeric(p[2]), Y = as.numeric(p[3]), W = as.numeric(p[4]), stringsAsFactors = FALSE)
        }))
        pts <- pts[!is.na(pts$X) & !is.na(pts$Y) & !is.na(pts$W), ]
        validate(need(nrow(pts) >= 2, "Enter at least two existing facilities."))

        half_w <- sum(pts$W) / 2

        # Rectilinear X (Weighted Median)
        ord_x <- pts[order(pts$X), ]
        ord_x$CumW <- cumsum(ord_x$W)
        idx_x <- which(ord_x$CumW >= half_w)[1]
        opt_rx <- ord_x$X[idx_x]

        # Rectilinear Y (Weighted Median)
        ord_y <- pts[order(pts$Y), ]
        ord_y$CumW <- cumsum(ord_y$W)
        idx_y <- which(ord_y$CumW >= half_w)[1]
        opt_ry <- ord_y$Y[idx_y]

        rect_cost <- sum(pts$W * (abs(opt_rx - pts$X) + abs(opt_ry - pts$Y)))

        median_tbl <- data.frame(
          `Sorted X Facility` = ord_x$Name,
          `X Coord` = ord_x$X,
          `Weight (X)` = ord_x$W,
          `Cum. Weight (X)` = ord_x$CumW,
          `Sorted Y Facility` = ord_y$Name,
          `Y Coord` = ord_y$Y,
          `Weight (Y)` = ord_y$W,
          `Cum. Weight (Y)` = ord_y$CumW,
          check.names = FALSE
        )

        # Euclidean Minisum (Weiszfeld Iterative Method from Gravity)
        xk <- sum(pts$W * pts$X) / sum(pts$W)
        yk <- sum(pts$W * pts$Y) / sum(pts$W)
        tol <- max(1e-9, input$sn_tol %||% 0.0001)
        max_it <- max(5, input$sn_max_iter %||% 25)
        iter_list <- list()

        for (k in 0:max_it) {
          d <- sqrt((xk - pts$X)^2 + (yk - pts$Y)^2)
          e_cost <- sum(pts$W * d)
          iter_list[[length(iter_list) + 1]] <- data.frame(
            Iteration = k,
            `X` = round(xk, 5),
            `Y` = round(yk, 5),
            `Total Euclidean Distance` = round(e_cost, 4),
            check.names = FALSE
          )
          d_safe <- pmax(d, 1e-8)
          w_over_d <- pts$W / d_safe
          x_next <- sum(w_over_d * pts$X) / sum(w_over_d)
          y_next <- sum(w_over_d * pts$Y) / sum(w_over_d)
          if (sqrt((x_next - xk)^2 + (y_next - yk)^2) < tol) {
            xk <- x_next; yk <- y_next
            break
          }
          xk <- x_next; yk <- y_next
        }
        weisz_df <- do.call(rbind, iter_list)

        return(list(
          sub = "minisum",
          banner = sprintf("Rectilinear Optimum: (%.2f, %.2f) [Cost: %.2f] | Euclidean Weiszfeld Optimum: (%.3f, %.3f) [Cost: %.2f]",
                           opt_rx, opt_ry, rect_cost, xk, yk, tail(weisz_df$`Total Euclidean Distance`, 1)),
          t1_title = sprintf("Weighted Median Rule (Half Total Weight = %.2f)", half_w),
          t1 = median_tbl,
          t2_title = "Euclidean Minisum — Weiszfeld Iterations (Started from Gravity)",
          t2 = weisz_df,
          pts = pts,
          rect_opt = c(opt_rx, opt_ry),
          eucl_opt = c(xk, yk),
          weisz_df = weisz_df
        ))
      }
    })

    output$loc_banner <- renderUI({
      div(class = "pp-banner", loc_res()$banner)
    })

    output$loc_plot <- renderPlot({
      r <- loc_res()
      par(mar = c(4.2, 4.5, 2.5, 1.5), family = "sans")
      if (r$sub == "wfactor") {
        cols <- ifelse(r$totals == max(r$totals), PAL_COPPER, PAL_STEEL)
        barplot(r$totals, names.arg = r$sites, col = cols, border = NA, las = 1,
                ylab = "Total Weighted Score", main = "Candidate Site Weighted Scores", col.main = PAL_NAVY)
        grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 1)
      } else if (r$sub == "breakeven") {
        df <- r$df
        max_q <- max(r$vol * 1.5, 1000)
        q_seq <- seq(0, max_q, length.out = 100)
        tc_mat <- sapply(1:nrow(df), function(i) df$FC[i] + df$VC[i] * q_seq)
        palette_lines <- c(PAL_NAVY, PAL_COPPER, PAL_STEEL, PAL_TEAL, "#64748B")
        plot(q_seq, tc_mat[, 1], type = "l", lwd = 2.5, col = palette_lines[1],
             ylim = range(tc_mat), xlab = "Production Volume (Q)", ylab = "Total Cost ($)",
             main = "Locational Break-Even Total Cost Lines", col.main = PAL_NAVY, bty = "l", las = 1)
        grid(col = "#E2E8F0", lty = 1)
        if (nrow(df) >= 2) {
          for (i in 2:nrow(df)) {
            lines(q_seq, tc_mat[, i], lwd = 2.5, col = palette_lines[(i - 1) %% length(palette_lines) + 1])
          }
        }
        abline(v = r$vol, col = "#94A3B8", lty = 2, lwd = 1.5)
        legend("topleft", legend = df$Site, col = palette_lines[seq_len(nrow(df))], lwd = 2.5, bty = "n")
      } else if (r$sub == "ld_cog") {
        pts <- r$pts
        xr <- range(c(pts$X, r$cog[1])) + c(-2, 2)
        yr <- range(c(pts$Y, r$cog[2])) + c(-2, 2)
        plot(pts$X, pts$Y, pch = 16, cex = 1.8, col = PAL_NAVY,
             xlim = xr, ylim = yr, xlab = "X Coordinate", ylab = "Y Coordinate",
             main = "Existing Points & Centre of Gravity", col.main = PAL_NAVY, bty = "l", las = 1)
        grid(col = "#E2E8F0", lty = 1)
        text(pts$X, pts$Y, labels = paste0(pts$Name, " (", pts$Load, ")"), pos = 3, col = PAL_NAVY, cex = 0.85)
        points(r$cog[1], r$cog[2], pch = 18, cex = 2.4, col = PAL_COPPER)
        text(r$cog[1], r$cog[2], labels = "Centre of Gravity", pos = 1, col = PAL_COPPER, font = 2)
      } else if (r$sub == "minisum") {
        pts <- r$pts
        xr <- range(c(pts$X, r$rect_opt[1], r$eucl_opt[1])) + c(-1.5, 1.5)
        yr <- range(c(pts$Y, r$rect_opt[2], r$eucl_opt[2])) + c(-1.5, 1.5)
        plot(pts$X, pts$Y, pch = 16, cex = 1.8, col = PAL_NAVY,
             xlim = xr, ylim = yr, xlab = "X Coordinate", ylab = "Y Coordinate",
             main = "Single New Facility Minisum Locations", col.main = PAL_NAVY, bty = "l", las = 1)
        grid(col = "#E2E8F0", lty = 1)
        text(pts$X, pts$Y, labels = pts$Name, pos = 3, col = PAL_NAVY, cex = 0.85)
        lines(r$weisz_df$X, r$weisz_df$Y, col = PAL_STEEL, lty = 2, lwd = 1.5)
        points(r$rect_opt[1], r$rect_opt[2], pch = 15, cex = 2, col = PAL_COPPER)
        points(r$eucl_opt[1], r$eucl_opt[2], pch = 17, cex = 2, col = PAL_TEAL)
        legend("topleft",
               legend = c("Existing Facilities", "Rectilinear Optimum (Median)", "Euclidean Optimum (Weiszfeld)"),
               col = c(PAL_NAVY, PAL_COPPER, PAL_TEAL), pch = c(16, 15, 17), bty = "n")
      }
    })

    output$loc_t1_title <- renderUI({
      h4(loc_res()$t1_title, class = "pp-section-title")
    })

    output$loc_table1 <- renderTable({
      loc_res()$t1
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$loc_card2_ui <- renderUI({
      r <- loc_res()
      if (!is.null(r$t2)) {
        div(
          class = "pp-card",
          h4(r$t2_title, class = "pp-section-title"),
          tableOutput(ns("loc_table2"))
        )
      }
    })

    output$loc_table2 <- renderTable({
      loc_res()$t2
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}
