# R/facility_layout.R

facility_layout_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Facility Layout Controls", class = "pp-section-title"),
      selectInput(
        ns("submod"), "Layout Method",
        choices = c(
          "From-To Chart (Material Handling Cost)" = "fromto",
          "Assignment Model (Hungarian Method)" = "assign",
          "Pairwise Exchange (CRAFT Idea)" = "craft"
        )
      ),
      hr(),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'fromto'", ns("submod")),
        textInput(ns("ft_names"), "Department Names", value = "Saws, Milling, Punch, Drills"),
        numericInput(ns("ft_unit_cost"), "Cost per Unit Distance ($)", value = 2.5, min = 0.01, step = 0.5),
        textAreaInput(
          ns("ft_trips"), "Trips Matrix (rows comma-separated)",
          value = "0, 12, 30, 18\n5, 0, 22, 40\n15, 10, 0, 25\n8, 35, 14, 0",
          rows = 5
        ),
        textAreaInput(
          ns("ft_dist"), "Distance Matrix (rows comma-separated)",
          value = "0, 18, 40, 30\n18, 0, 38, 75\n40, 38, 0, 22\n30, 75, 22, 0",
          rows = 5
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'assign'", ns("submod")),
        textInput(ns("as_machines"), "Machines (Rows)", value = "Machine 1, Machine 2, Machine 3"),
        textInput(ns("as_locations"), "Locations (Columns)", value = "Loc A, Loc B, Loc C, Loc D"),
        textAreaInput(
          ns("as_cost_mat"), "Cost Matrix (use 'M' for not allowed)",
          value = "14, 18, 22, 16\n19, M, 15, 20\n17, 13, 21, 14",
          rows = 5
        ),
        helpText("If Locations > Machines, dummy machines with zero cost are added automatically.")
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'craft'", ns("submod")),
        textInput(ns("cr_names"), "Departments", value = "Dept A, Dept B, Dept C, Dept D"),
        textAreaInput(
          ns("cr_coords"), "Initial Centroids (x, y per line)",
          value = "10, 10\n30, 10\n10, 30\n30, 30",
          rows = 5
        ),
        textAreaInput(
          ns("cr_flow"), "Flow Matrix (trips per day)",
          value = "0, 10, 45, 30\n10, 0, 20, 50\n45, 20, 0, 15\n30, 50, 15, 0",
          rows = 5
        )
      )
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("fl_banner")),
      uiOutput(ns("fl_main_ui")),
      div(class = "pp-card", plotOutput(ns("fl_plot"), height = "310px")),
      uiOutput(ns("fl_sec_ui"))
    )
  )
}

facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    PAL_NAVY   <- "#1B2A4A"
    PAL_COPPER <- "#B85028"
    PAL_STEEL  <- "#4A7C9B"
    PAL_TEAL   <- "#2E7D6B"

    parse_matrix <- function(txt, allow_M = FALSE) {
      lines <- trimws(strsplit(txt, "\n")[[1]])
      lines <- lines[nzchar(lines)]
      rows <- lapply(lines, function(ln) {
        vals <- trimws(strsplit(ln, ",")[[1]])
        sapply(vals, function(v) {
          if (allow_M && toupper(v) %in% c("M", "INF", "NA", "X")) Inf else as.numeric(v)
        })
      })
      do.call(rbind, rows)
    }

    # Exact Hungarian Algorithm for n x n square cost matrix
    solve_hungarian <- function(cost_mat) {
      n <- nrow(cost_mat)
      BIG <- 1e9
      C <- cost_mat
      C[!is.finite(C)] <- BIG
      u <- numeric(n + 1); v <- numeric(n + 1)
      p <- integer(n + 1); way <- integer(n + 1)

      for (i in 1:n) {
        p[1] <- i
        j0 <- 1
        minv <- rep(Inf, n + 1)
        used <- rep(FALSE, n + 1)
        repeat {
          used[j0] <- TRUE
          i0 <- p[j0]
          delta <- Inf
          j1 <- 1
          for (j in 2:(n + 1)) {
            if (!used[j]) {
              cur <- C[i0, j - 1] - u[i0] - v[j]
              if (cur < minv[j]) {
                minv[j] <- cur
                way[j] <- j0
              }
              if (minv[j] < delta) {
                delta <- minv[j]
                j1 <- j
              }
            }
          }
          for (j in 1:(n + 1)) {
            if (used[j]) {
              u[p[j]] <- u[p[j]] + delta
              v[j] <- v[j] - delta
            } else {
              minv[j] <- minv[j] - delta
            }
          }
          j0 <- j1
          if (p[j0] == 0) break
        }
        repeat {
          j1 <- way[j0]
          p[j0] <- p[j1]
          j0 <- j1
          if (j0 == 1) break
        }
      }
      assign_col <- integer(n)
      for (j in 2:(n + 1)) assign_col[p[j]] <- j - 1
      assign_col
    }

    fl_res <- reactive({
      sub <- input$submod %||% "fromto"

      # --- 1. From-To Chart ---
      if (sub == "fromto") {
        trips <- parse_matrix(input$ft_trips %||% "")
        dist  <- parse_matrix(input$ft_dist %||% "")
        validate(need(is.matrix(trips) && is.matrix(dist) && all(dim(trips) == dim(dist)),
                      "Trips and Distance matrices must have identical dimensions."))
        n <- nrow(trips)
        names_raw <- trimws(strsplit(input$ft_names %||% "", ",")[[1]])
        depts <- if (length(names_raw) == n) names_raw else paste("Dept", 1:n)
        uc <- max(0, input$ft_unit_cost %||% 2.5)
        c_mat <- trips * dist * uc
        row_tot <- rowSums(c_mat)
        col_tot <- colSums(c_mat)
        tot_cost <- sum(c_mat)

        # Highlight top 3 largest non-zero cost cells
        nz_vals <- sort(c_mat[c_mat > 0], decreasing = TRUE)
        thresh <- if (length(nz_vals) >= 3) nz_vals[3] else if (length(nz_vals) > 0) min(nz_vals) else Inf

        html_rows <- lapply(1:n, function(i) {
          cells <- lapply(1:n, function(j) {
            val <- c_mat[i, j]
            is_hi <- (val >= thresh && val > 0)
            st <- if (is_hi) "background-color:#FDECE6; color:#B85028; font-weight:700;" else ""
            tags$td(style = st, sprintf("%.2f", val))
          })
          tags$tr(
            tags$td(style = "font-weight:700; color:#1B2A4A;", depts[i]),
            cells,
            tags$td(style = "font-weight:700; background-color:#F1F5F9;", sprintf("%.2f", row_tot[i]))
          )
        })
        col_tot_row <- tags$tr(
          tags$td(style = "font-weight:700; background-color:#F1F5F9;", "Column Total"),
          lapply(col_tot, function(x) tags$td(style = "font-weight:700; background-color:#F1F5F9;", sprintf("%.2f", x))),
          tags$td(style = "font-weight:700; background-color:#1B2A4A; color:#FFFFFF;", sprintf("%.2f", tot_cost))
        )
        tbl_html <- tags$table(
          class = "table table-bordered table-hover",
          tags$thead(tags$tr(tags$th("From \\ To"), lapply(depts, tags$th), tags$th("Row Total"))),
          tags$tbody(html_rows, col_tot_row)
        )
        return(list(
          sub = "fromto",
          banner = sprintf("From-To Cost Matrix — Total Material Handling Cost: $%.2f (Top cells highlighted in copper)", tot_cost),
          main_html = tbl_html,
          depts = depts,
          dept_cost = row_tot + col_tot,
          sec_tbl = NULL
        ))
      }

      # --- 2. Assignment Model (Hungarian Method) ---
      if (sub == "assign") {
        c_raw <- parse_matrix(input$as_cost_mat %||% "", allow_M = TRUE)
        validate(need(is.matrix(c_raw), "Please enter a valid cost matrix."))
        n_m <- nrow(c_raw); n_l <- ncol(c_raw)
        m_names <- trimws(strsplit(input$as_machines %||% "", ",")[[1]])
        l_names <- trimws(strsplit(input$as_locations %||% "", ",")[[1]])
        if (length(m_names) != n_m) m_names <- paste("Machine", 1:n_m)
        if (length(l_names) != n_l) l_names <- paste("Loc", 1:n_l)

        # Pad with Dummy Machines if Locations > Machines (or Dummy Locations if Machines > Locations)
        c_sq <- c_raw
        if (n_l > n_m) {
          diff_n <- n_l - n_m
          c_sq <- rbind(c_sq, matrix(0, nrow = diff_n, ncol = n_l))
          m_names <- c(m_names, paste0("Dummy Machine ", seq_len(diff_n)))
        } else if (n_m > n_l) {
          diff_n <- n_m - n_l
          c_sq <- cbind(c_sq, matrix(0, nrow = n_m, ncol = diff_n))
          l_names <- c(l_names, paste0("Dummy Loc ", seq_len(diff_n)))
        }

        cols <- solve_hungarian(c_sq)
        pair_costs <- sapply(seq_along(cols), function(i) c_sq[i, cols[i]])
        validate(need(all(is.finite(pair_costs)), "No valid assignment exists without using a forbidden (M) pair."))
        tot_cost <- sum(pair_costs)

        res_tbl <- data.frame(
          Machine = m_names,
          `Assigned Location` = l_names[cols],
          `Assignment Cost ($)` = round(pair_costs, 2),
          check.names = FALSE
        )
        return(list(
          sub = "assign",
          banner = sprintf("Optimal Assignment (Hungarian Method) — Minimum Total Cost: $%.2f", tot_cost),
          res_tbl = res_tbl,
          pair_costs = pair_costs,
          m_names = m_names
        ))
      }

      # --- 3. Pairwise Exchange (CRAFT Idea) ---
      if (sub == "craft") {
        coords <- parse_matrix(input$cr_coords %||% "")
        flow   <- parse_matrix(input$cr_flow %||% "")
        validate(need(is.matrix(coords) && ncol(coords) == 2 && is.matrix(flow) && nrow(coords) == nrow(flow),
                      "Ensure Centroids has 2 columns (x, y) and Flow Matrix matches the number of departments."))
        n <- nrow(coords)
        d_names <- trimws(strsplit(input$cr_names %||% "", ",")[[1]])
        if (length(d_names) != n) d_names <- paste("Dept", 1:n)

        calc_craft_cost <- function(xy) {
          tot <- 0
          for (i in 1:(n - 1)) {
            for (j in (i + 1):n) {
              d_rect <- abs(xy[i, 1] - xy[j, 1]) + abs(xy[i, 2] - xy[j, 2])
              tot <- tot + (flow[i, j] + flow[j, i]) * d_rect
            }
          }
          tot
        }

        cur_xy <- coords
        init_xy <- coords
        cur_cost <- calc_craft_cost(cur_xy)
        init_cost <- cur_cost
        iter_records <- list()
        iter <- 1

        repeat {
          best_cost <- cur_cost
          best_pair <- NULL
          for (i in 1:(n - 1)) {
            for (j in (i + 1):n) {
              cand_xy <- cur_xy
              cand_xy[c(i, j), ] <- cur_xy[c(j, i), ]
              c_val <- calc_craft_cost(cand_xy)
              iter_records[[length(iter_records) + 1]] <- data.frame(
                Iteration = iter,
                `Candidate Swap` = paste(d_names[i], "<->", d_names[j]),
                `Resulting Cost` = round(c_val, 2),
                `Improvement` = round(cur_cost - c_val, 2),
                check.names = FALSE
              )
              if (c_val < best_cost - 1e-6) {
                best_cost <- c_val
                best_pair <- c(i, j)
              }
            }
          }
          if (is.null(best_pair) || iter >= 20) break
          cur_xy[best_pair, ] <- cur_xy[rev(best_pair), ]
          cur_cost <- best_cost
          iter <- iter + 1
        }

        iter_df <- do.call(rbind, iter_records)
        final_tbl <- data.frame(
          Department = d_names,
          `Initial X` = init_xy[, 1],
          `Initial Y` = init_xy[, 2],
          `Final X` = cur_xy[, 1],
          `Final Y` = cur_xy[, 2],
          check.names = FALSE
        )
        return(list(
          sub = "craft",
          banner = sprintf("Pairwise Exchange (CRAFT) — Initial Cost: %.2f | Final Optimal Cost: %.2f (Iterations: %d)",
                           init_cost, cur_cost, iter),
          final_tbl = final_tbl,
          iter_df = iter_df,
          init_xy = init_xy,
          cur_xy = cur_xy,
          d_names = d_names
        ))
      }
    })

    output$fl_banner <- renderUI({
      div(class = "pp-banner", fl_res()$banner)
    })

    output$fl_main_ui <- renderUI({
      r <- fl_res()
      if (r$sub == "fromto") {
        div(class = "pp-card", h4("Material Handling Cost Matrix ($)", class = "pp-section-title"), r$main_html)
      } else if (r$sub == "assign") {
        div(class = "pp-card", h4("Optimal Machine-to-Location Assignment", class = "pp-section-title"), tableOutput(ns("fl_t1")))
      } else {
        div(class = "pp-card", h4("Final Department Locations (Centroids)", class = "pp-section-title"), tableOutput(ns("fl_t1")))
      }
    })

    output$fl_t1 <- renderTable({
      r <- fl_res()
      if (r$sub == "assign") r$res_tbl else r$final_tbl
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$fl_plot <- renderPlot({
      r <- fl_res()
      par(mar = c(4.2, 4.5, 2.5, 1.5), family = "sans")
      if (r$sub == "fromto") {
        barplot(r$dept_cost, names.arg = r$depts, col = PAL_STEEL, border = NA, las = 1,
                ylab = "Inbound + Outbound Cost ($)", main = "Total Handling Cost by Department", col.main = PAL_NAVY)
        grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 1)
      } else if (r$sub == "assign") {
        barplot(r$pair_costs, names.arg = r$m_names, col = PAL_TEAL, border = NA, las = 1,
                ylab = "Cost ($)", main = "Optimal Assignment Cost per Machine", col.main = PAL_NAVY)
        grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 1)
      } else {
        xr <- range(c(r$init_xy[, 1], r$cur_xy[, 1])) + c(-5, 5)
        yr <- range(c(r$init_xy[, 2], r$cur_xy[, 2])) + c(-5, 5)
        plot(r$cur_xy[, 1], r$cur_xy[, 2], pch = 19, cex = 2.2, col = PAL_COPPER,
             xlim = xr, ylim = yr, xlab = "X Coordinate", ylab = "Y Coordinate",
             main = "Optimized Department Centroid Positions", col.main = PAL_NAVY, bty = "l", las = 1)
        grid(col = "#E2E8F0", lty = 1)
        text(r$cur_xy[, 1], r$cur_xy[, 2], labels = r$d_names, pos = 3, col = PAL_NAVY, font = 2)
      }
    })

    output$fl_sec_ui <- renderUI({
      r <- fl_res()
      if (r$sub == "craft") {
        div(
          class = "pp-card",
          h4("Candidate Pairwise Exchanges by Iteration", class = "pp-section-title"),
          tableOutput(ns("fl_t2"))
        )
      }
    })

    output$fl_t2 <- renderTable({
      fl_res()$iter_df
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}
