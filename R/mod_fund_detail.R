# Shiny module: "Check a fund". Should I pay for this fund today?

mod_fund_detail_ui <- function(id, bench = "S&P 500") {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(bslib::card_body(
      class = "py-2",
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::selectizeInput(ns("fund"), "Search for a fund", choices = NULL, width = "100%",
                              options = list(placeholder = "Type a fund name or ticker, e.g. Contrafund or FCNTX",
                                             maxOptions = 30)),
        shiny::helpText(class = "mt-4",
                        "Start typing and pick from the matches, or click a row on the Scorecard.",
                        "Every result below uses periods ending at the latest month of data.")
      )
    )),
    bslib::card(class = "border-primary", bslib::card_body(shiny::uiOutput(ns("verdict")))),
    bslib::card(
      fill = FALSE,
      bslib::card_header("Has its edge lasted? The same fund over the last 3, 5, 10 and 15 years"),
      bslib::card_body(class = "pb-0", shiny::uiOutput(ns("periods")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("breakdown_title"), inline = TRUE)),
        plotly::plotlyOutput(ns("breakdown"), height = "330px"),
        bslib::card_footer("Blue added to the return, orange took away. The pieces add up to the grey total (average per year).")
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(paste("Year by year: fund vs.", bench)),
        plotly::plotlyOutput(ns("yearly"), height = "330px"),
        bslib::card_footer(shiny::textOutput(ns("yearly_note")))
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Has it kept winning? Its skill over every 3-year stretch of its history"),
      plotly::plotlyOutput(ns("rolling_alpha"), height = "300px"),
      bslib::card_footer(shiny::textOutput(ns("rolling_note")))
    ),
    bslib::accordion(
      open = FALSE,
      bslib::accordion_panel(
        "More detail: growth of $10,000 and style drift",
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::div(
            shiny::h6("Growth of $10,000: the fund vs. its factor twin (last 10 years)"),
            plotly::plotlyOutput(ns("growth"), height = "280px"),
            shiny::helpText("The factor twin has the same market and style exposures but zero skill. The gap is the skill.")
          ),
          shiny::div(
            shiny::h6("Style drift: size and value tilt over time"),
            plotly::plotlyOutput(ns("rolling"), height = "280px"),
            shiny::helpText("Size tilt above 0 = smaller companies than the market. Value tilt above 0 = value stocks,",
                            "below 0 = growth stocks, near 0 = a mix. Rolling 3-year estimates: a line that moves a lot means",
                            "the fund's style is drifting.")
          )
        )
      )
    )
  )
}

#' @param d prepared data.
#' @param all_scores reactive: named list of score_funds() for the standard periods.
#' @param bench benchmark name for labels.
#' @param model reactive: factor model name.
#' @param default_fund reactive: fund_id to preselect.
mod_fund_detail_server <- function(id, d, all_scores, bench, model, default_fund) {
  shiny::moduleServer(id, function(input, output, session) {
    end_year <- d$ym_max %/% 12L

    shiny::observe({
      ids <- unique(unlist(lapply(all_scores(), function(s) s$fund_id)))
      f <- d$funds[d$funds$fund_id %in% ids & !is.na(d$funds$search_label), ]
      f <- f[order(f$search_label), ]
      current <- shiny::isolate(input$fund)
      selected <- if (!is.null(current) && current %in% f$fund_id) current else default_fund()
      shiny::updateSelectizeInput(session, "fund", choices = stats::setNames(f$fund_id, f$search_label),
                                  selected = selected, server = FALSE)
    })

    fp <- shiny::reactive({
      shiny::req(input$fund)
      out <- fund_periods(all_scores(), input$fund)
      shiny::validate(shiny::need(any(out$available), "This fund does not have enough history to judge."))
      out
    })

    # The main period: the last 10 years, or the longest period the fund has.
    main_years <- shiny::reactive({
      av <- fp()[fp()$available, ]
      if (10L %in% av$years) 10L else max(av$years)
    })
    main_row <- shiny::reactive({
      s <- all_scores()[[as.character(main_years())]]
      s[s$fund_id == input$fund, ]
    })
    info <- shiny::reactive(d$funds[d$funds$fund_id == input$fund, ])
    breakdown <- shiny::reactive(return_breakdown(d, main_row(), d$ym_max, main_years(), model()))
    yearly_all <- shiny::reactive(yearly_vs_bench(d, input$fund))

    output$verdict <- shiny::renderUI({
      v <- fund_verdict_multi(fp(), breakdown(), yearly_all(), bench, end_year)
      shiny::validate(shiny::need(!is.null(v), "Not enough data for this fund."))
      f <- info()
      fee <- if (is.na(f$exp_ratio)) "Fee not reported." else paste0("Fee: ", fmt_pct(f$exp_ratio), " a year.")
      shiny::tagList(
        shiny::div(class = "d-flex align-items-center gap-3 flex-wrap mb-2",
          shiny::h4(class = "mb-0", f$fund_name),
          if (!is.na(f$ticker)) shiny::span(class = "text-muted", f$ticker),
          shiny::span(class = paste0("badge fs-6 bg-", v$badge_class), v$badge)
        ),
        shiny::p(class = "mb-1 fs-5", v$headline),
        shiny::tags$ul(class = "mb-1", lapply(v$lines, shiny::tags$li)),
        shiny::p(class = "mb-0 text-muted small",
                 paste(f$size, f$style, "fund.", fee, if (!f$alive) "This fund has closed." else ""))
      )
    })

    output$periods <- shiny::renderUI({
      x <- fp()
      short_bench <- sub(" \\(.*", "", bench)
      pct <- function(v, plus = FALSE) ifelse(is.na(v), "", fmt_pct(v, digits = 1, plus = plus))
      head <- c("Period", "Return / yr", paste(short_bench, "/ yr"), "Beat it?", "Skill after fees / yr", "Likely range of skill", "Evidence")
      rows <- lapply(seq_len(nrow(x)), function(i) {
        r <- x[i, ]
        skill_style <- if (is.na(r$alpha)) "" else paste0("font-weight:600;color:", if (r$alpha >= 0) "#00603F" else "#B5400A")
        shiny::tags$tr(
          shiny::tags$td(paste("Last", r$years, "years")),
          shiny::tags$td(pct(r$ann_return)),
          shiny::tags$td(pct(r$bench_return)),
          shiny::tags$td(if (!r$available) "" else if (r$beat) "\u2713 Yes" else "\u2717 No"),
          shiny::tags$td(style = skill_style, pct(r$alpha, plus = TRUE)),
          shiny::tags$td(if (r$available) paste0(pct(r$lo, TRUE), " to ", pct(r$hi, TRUE)) else ""),
          shiny::tags$td(if (r$available) as.character(confidence_label(r$t)) else "Not enough history")
        )
      })
      shiny::tags$table(class = "table table-sm table-striped mb-2",
        shiny::tags$thead(shiny::tags$tr(lapply(head, shiny::tags$th))),
        shiny::tags$tbody(rows))
    })

    output$breakdown_title <- shiny::renderText(
      paste0("Why was it up or down? Where its return came from (last ", main_years(), " years)"))

    output$breakdown <- plotly::renderPlotly({
      b <- breakdown()
      shiny::validate(shiny::need(!is.null(b), "Not enough data for this chart."))
      b$text <- sprintf("%+.1f%%", 100 * b$value)
      b$label <- paste0(b$component, "  ", b$text)
      b$label <- factor(b$label, levels = rev(b$label))
      b$colour <- ifelse(b$kind == "total", okabe_ito[["grey"]],
                         ifelse(b$value >= 0, okabe_ito[["blue"]], okabe_ito[["vermillion"]]))
      plotly::plot_ly(b, x = ~value * 100, y = ~label, type = "bar", orientation = "h",
                      marker = list(color = ~colour), textposition = "none",
                      hovertext = ~paste0(component, ": ", text, " a year"), hoverinfo = "text") |>
        plotly::layout(xaxis = list(title = "% per year", zeroline = TRUE, zerolinewidth = 2),
                       yaxis = list(title = "", automargin = TRUE), showlegend = FALSE) |>
        plotly::config(displaylogo = FALSE)
    })

    output$yearly <- plotly::renderPlotly({
      yr <- yearly_all()
      shiny::validate(shiny::need(!is.null(yr) && nrow(yr) > 0, "This fund has no full calendar years of returns."))
      long <- data.frame(
        year = rep(yr$year, 2),
        who = factor(rep(c("This fund", bench), each = nrow(yr)), levels = c("This fund", bench)),
        ret = c(yr$fund, yr$bench) * 100,
        diff = rep(yr$diff, 2) * 100
      )
      plotly::plot_ly(long, x = ~year, y = ~ret, color = ~who, type = "bar",
                      colors = c(okabe_ito[["blue"]], okabe_ito[["grey"]]),
                      text = ~paste0(year, " ", who, ": ", sprintf("%.1f%%", ret),
                                     "<br>Fund minus ", bench, ": ", sprintf("%+.1f%%", diff)),
                      hoverinfo = "text", textposition = "none") |>
        plotly::layout(barmode = "group", yaxis = list(title = "Calendar-year return (%)"),
                       xaxis = list(title = "", dtick = if (nrow(yr) > 12) 2 else 1),
                       legend = list(orientation = "h", y = -0.15)) |>
        plotly::config(displaylogo = FALSE)
    })

    output$yearly_note <- shiny::renderText({
      yr <- yearly_all()
      if (is.null(yr) || !nrow(yr)) return("")
      paste0("Beat the ", bench, " in ", sum(yr$beat), " of ", nrow(yr), " full calendar years (",
             min(yr$year), " to ", max(yr$year), ").")
    })

    roll <- shiny::reactive(rolling_alpha(d, input$fund, model(), window = 36L))

    output$rolling_alpha <- plotly::renderPlotly({
      ra <- roll()
      shiny::validate(shiny::need(nrow(ra) > 0, "This fund needs at least 3 years of history for this chart."))
      plotly::plot_ly(ra, x = ~date) |>
        plotly::add_ribbons(ymin = ~lo * 100, ymax = ~hi * 100, name = "Likely range of skill",
                            fillcolor = "rgba(0,114,178,0.15)", line = list(width = 0), hoverinfo = "skip") |>
        plotly::add_lines(y = ~alpha * 100, name = "Skill after fees", line = list(color = okabe_ito[["blue"]], width = 2),
                          hovertemplate = "3 years to %{x|%b %Y}<br>Skill: %{y:+.1f}% a year<extra></extra>") |>
        plotly::layout(yaxis = list(title = "Skill after fees (% per year)", zeroline = TRUE, zerolinewidth = 2,
                                    zerolinecolor = "#333333"),
                       xaxis = list(title = "End of each 3-year stretch"),
                       legend = list(orientation = "h", y = -0.2)) |>
        plotly::config(displaylogo = FALSE)
    })

    output$rolling_note <- shiny::renderText({
      ra <- roll()
      if (!nrow(ra)) return("")
      clear <- mean(ra$lo > 0)
      paste0("Above the line means the fund was adding value over the 3 years before that date. ",
             "Its skill was positive in ", fmt_pct(mean(ra$alpha > 0), digits = 0), " of its 3-year stretches, and clearly ",
             "positive (whole shaded range above zero) in ", fmt_pct(clear, digits = 0), ".")
    })

    output$growth <- plotly::renderPlotly({
      g <- growth_of_10k(d, input$fund, d$ym_max, main_years(), model())
      shiny::validate(shiny::need(!is.null(g), "Not enough data to draw this chart."))
      g$series <- ifelse(grepl("^This", g$series), "This fund (after fees)", "Factor twin (zero skill)")
      plotly::plot_ly(g, x = ~date, y = ~value, color = ~series, linetype = ~series,
                      colors = c(okabe_ito[["grey"]], okabe_ito[["blue"]]),
                      type = "scatter", mode = "lines",
                      hovertemplate = "%{x|%b %Y}<br>$%{y:,.0f}<extra>%{fullData.name}</extra>") |>
        plotly::layout(yaxis = list(title = "Value of $10,000", tickformat = "$,.0f"),
                       xaxis = list(title = ""), legend = list(orientation = "h", y = -0.2)) |>
        plotly::config(displaylogo = FALSE)
    })

    output$rolling <- plotly::renderPlotly({
      rb <- rolling_betas(d, input$fund, model = "FF3", window = 36L)
      shiny::validate(shiny::need(nrow(rb) > 0, "This fund needs at least 36 months of history for this chart."))
      rb <- rb[rb$factor != "mktrf", ]
      rb$factor_label <- ifelse(rb$factor == "smb", "Size tilt", "Value tilt")
      plotly::plot_ly(rb, x = ~date, y = ~beta, color = ~factor_label, linetype = ~factor_label,
                      colors = c(okabe_ito[["orange"]], okabe_ito[["blue"]]),
                      type = "scatter", mode = "lines",
                      hovertemplate = "%{x|%b %Y}<br>%{y:.2f}<extra>%{fullData.name}</extra>") |>
        plotly::layout(yaxis = list(title = "Exposure", zeroline = TRUE),
                       xaxis = list(title = ""), legend = list(orientation = "h", y = -0.25)) |>
        plotly::config(displaylogo = FALSE)
    })
  })
}
