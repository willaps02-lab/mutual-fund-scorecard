# Mutual Fund Scorecard
# Is an active fund worth its fee, or would a cheap S&P 500 index fund do just as well?
#
# Shiny automatically sources every file in R/ before running this script.
# Start it with shiny::runApp() or the "Run App" button, not by running lines one at a time.

library(shiny)
library(bslib)

d <- load_scorecard_data("data")
is_demo <- identical(d$meta$source, "demo")
bench <- d$meta$bench_name
short_bench <- sub(" \\(.*", "", bench)
end_label <- format(ym_to_date(d$ym_max), "%b %Y")
persist <- d$meta$persistence

# bslib 0.9+ moved navbar colours into navbar_options(); older versions use bg/inverse.
navbar_page <- function(...) {
  if ("navbar_options" %in% getNamespaceExports("bslib")) {
    page_navbar(..., navbar_options = bslib::navbar_options(bg = "#1f2d3d", theme = "dark"))
  } else {
    page_navbar(..., bg = "#1f2d3d", inverse = TRUE)
  }
}

info <- function(label, text) {
  bslib::tooltip(span(label, span("ⓘ", class = "text-muted", style = "cursor:help;")), text)
}

purpose <- div(class = "text-muted mb-2",
  em("The question: is an active fund worth its fee, or would a cheap S&P 500 index fund do just as well?"))

demo_banner <- if (is_demo) {
  div(class = "alert alert-warning py-2 mb-2", role = "alert",
      strong("Demo data. "),
      "These funds are simulated so the app runs without a WRDS login. ",
      "Run the scripts in data-raw/ to load real CRSP mutual fund data.")
}

period_choices <- stats::setNames(as.character(standard_periods), paste("Last", standard_periods, "years"))
evidence_choices <- c(
  "Show every fund" = "-99",
  "Some evidence (t >= 1)" = "1",
  "Good evidence (t >= 1.5)" = "1.5",
  "Strong evidence (t >= 2)" = "2"
)

# ---- UI ---------------------------------------------------------------------

ui <- function(request) {
  navbar_page(
    id = "navbar",
    title = "Mutual Fund Scorecard",
    theme = bs_theme(version = 5, primary = "#0072B2"),
    fillable = FALSE,

    nav_panel(
      "Scorecard",
      purpose, demo_banner,
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          width = 280,
          radioButtons("period", info("Period ", paste0("Every fund is judged on the same window, ending ", end_label,
                                                       ". Like Morningstar, the app uses standard periods instead of custom dates.")),
                       choices = period_choices, selected = "10"),
          radioButtons("min_t", info("How strong must the evidence of skill be? ",
                                     "Skill is alpha: return beyond what the fund's market and style exposures explain. The t-stat says how sure we are it is not luck. Around 2 is about 95% confidence."),
                       choices = evidence_choices, selected = "2"),
          checkboxGroupInput("styles", "Style", choices = c("Growth", "Blend", "Value"),
                             selected = c("Growth", "Blend", "Value"), inline = TRUE),
          checkboxGroupInput("sizes", "Company size", choices = c("Large", "Mid", "Small"),
                             selected = c("Large", "Mid", "Small"), inline = TRUE),
          accordion(
            open = FALSE,
            accordion_panel(
              "Advanced settings",
              selectInput("model", "Factor model", choices = names(factor_sets()), selected = "FF5"),
              uiOutput("model_help"),
              numericInput("min_tna", info("Minimum fund size ($ millions) ", "Very small funds are harder to invest in and their returns are noisier."),
                           value = 100, min = 0, step = 50),
              selectInput("max_fee", info("Maximum expense ratio ", "Drop funds that charge more than this each year. Skill is already after fees, so this only narrows the list."),
                          choices = c("No limit" = "none", "1.25%" = "1.25", "1.00%" = "1", "0.75%" = "0.75", "0.50%" = "0.5"),
                          selected = "none")
            )
          ),
          bookmarkButton(label = "Share these settings", title = "Copy a link that reopens the app with these inputs")
        ),
        card(class = "border-primary", card_body(uiOutput("headline"))),
        layout_columns(
          col_widths = c(6, 6),
          value_box("Funds that pass", textOutput("vb_pass"), p(textOutput("vb_pass_sub", inline = TRUE)), theme = "primary"),
          value_box(paste("Beat the", short_bench, "after fees"), textOutput("vb_beat"), p(textOutput("vb_beat_sub", inline = TRUE)))
        ),
        card(
          full_screen = TRUE,
          card_header(class = "d-flex justify-content-between align-items-center",
                      textOutput("table_title", inline = TRUE),
                      downloadButton("download", "Download CSV", class = "btn-sm btn-outline-primary")),
          DT::DTOutput("table")
        ),
        card(
          full_screen = TRUE,
          card_header("How sure are we? Skill after fees with its likely range (top 20)"),
          plotly::plotlyOutput("ci_plot", height = "460px"),
          card_footer(helpText("Each dot is the best estimate of the fund's yearly skill after fees. The bar shows where the",
                               "true value likely falls. A bar that crosses zero means the result could be luck."))
        )
      )
    ),

    nav_panel("Check a fund", purpose, demo_banner, mod_fund_detail_ui("detail", bench)),

    nav_panel("How it works", purpose, demo_banner, uiOutput("methodology")),

    nav_spacer(),
    nav_item(tags$small(class = "text-light", paste0("Data: ", format(ym_to_date(d$ym_min), "%b %Y"), " to ", end_label)))
  )
}

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  min_t <- reactive(as.numeric(input$min_t))
  max_fee <- reactive(if (identical(input$max_fee, "none")) Inf else as.numeric(input$max_fee) / 100)
  years <- reactive(as.integer(input$period))
  window_label <- reactive(paste0(format(ym_to_date(d$ym_max - years() * 12L + 1L), "%b %Y"), " to ", end_label))
  showing_all <- reactive(min_t() < -10)

  output$model_help <- renderUI(helpText(model_descriptions[[input$model]], class = "mt-n2"))

  # The heavy step: one regression per fund for each of the four periods. Cached by model.
  all_scores <- reactive({
    withProgress(message = "Measuring every fund over the last 3, 5, 10 and 15 years", value = 0.5, {
      score_all_periods(d, input$model)
    })
  }) |> bindCache(input$model)

  consistency <- reactive(consistency_table(all_scores()))
  scores <- reactive(all_scores()[[input$period]])

  filters_ok <- reactive({
    validate(
      need(length(input$styles) > 0, "Pick at least one style."),
      need(length(input$sizes) > 0, "Pick at least one company size."),
      need(is.numeric(input$min_tna) && !is.na(input$min_tna) && input$min_tna >= 0,
           "Minimum fund size must be zero or more.")
    )
    TRUE
  })

  shortlist <- reactive({
    filters_ok()
    sl <- make_shortlist(scores(), input$styles, input$sizes, min_t(), input$min_tna, max_fee())
    sl <- merge(sl, consistency(), by = "fund_id", all.x = TRUE)
    sl[order(sl$rank), ]
  })

  summ <- reactive({
    filters_ok()
    scorecard_summary(scores(), shortlist(), input$styles, input$sizes, input$min_tna, max_fee())
  })

  # ---- Headline and value boxes ----
  output$headline <- renderUI({
    s <- summ()
    top <- shortlist()
    level <- tolower(sub(" \\(.*", "", names(evidence_choices)[evidence_choices == input$min_t]))
    lead <- if (showing_all()) {
      paste0("Showing all ", s$n_universe, " active funds, ranked by skill after fees.")
    } else if (s$n_pass == 0) {
      paste0("No active funds show ", level, " of skill over the last ", years(), " years.")
    } else {
      paste0("Only ", s$n_pass, " of ", s$n_universe, " active funds show ", level, " of skill over the last ", years(), " years.")
    }
    trail <- if (is.na(s$median_vs_bench)) "" else if (s$median_vs_bench < 0) "trailed it by " else "beat it by "
    detail <- paste0(
      window_label(), ": ", fmt_pct(s$share_beat, digits = 0), " of funds beat the ", short_bench,
      " after fees, and the typical fund ", trail, fmt_pct(abs(s$median_vs_bench), digits = 1), " a year."
    )
    best <- if (nrow(top)) {
      p(strong("Top fund: "), paste0(top$fund_name[1], if (!is.na(top$ticker[1])) paste0(" (", top$ticker[1], ")") else "",
        ", with skill of ", fmt_pct(top$alpha[1], plus = TRUE), " a year after fees. Positive skill in ",
        top$consistency[1], " periods checked. Open it in Check a fund to see whether its edge has lasted."), class = "mb-0")
    } else {
      p("Try asking for less evidence or widening the style and size filters.", class = "mb-0")
    }
    tagList(h4(lead, class = "mb-1"), p(detail, class = "mb-1"), best)
  })

  output$vb_pass <- renderText(if (showing_all()) "All" else summ()$n_pass)
  output$vb_pass_sub <- renderText(paste0("out of ", summ()$n_universe, " active funds"))
  output$vb_beat <- renderText(fmt_pct(summ()$share_beat, digits = 0))
  output$vb_beat_sub <- renderText({
    v <- summ()$median_vs_bench
    paste0("Typical fund ", if (is.na(v)) "" else if (v < 0) "trailed it by " else "beat it by ", fmt_pct(abs(v), digits = 1), " a year")
  })
  output$table_title <- renderText(
    paste0(if (showing_all()) "All funds" else "Funds that pass", ", ranked by skill after fees (", window_label(), ")"))

  # ---- Table ----
  table_data <- reactive({
    sl <- shortlist()
    data.frame(
      Rank = sl$rank,
      Fund = sl$fund_name,
      Ticker = ifelse(is.na(sl$ticker), "", sl$ticker),
      Style = paste(sl$size, sl$style),
      `Return / yr` = sl$ann_return,
      `S&P 500 / yr` = sl$bench_return,
      `Beat S&P 500?` = ifelse(sl$beat_bench, "✓ Yes", "✗ No"),
      `Skill after fees / yr` = sl$alpha,
      Evidence = paste0(as.character(confidence_label(sl$t_alpha)), " (t = ", formatC(sl$t_alpha, format = "f", digits = 1), ")"),
      `Positive skill in` = paste(sl$consistency, "periods"),
      Fee = sl$exp_ratio,
      Note = trimws(paste(ifelse(!is.na(sl$fading) & sl$fading, "Edge fading", ""),
                          ifelse(sl$drift_flag, "Style drift", ""), ifelse(!sl$alive, "Closed", ""))),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })

  output$table <- DT::renderDT({
    td <- table_data()
    validate(need(nrow(td) > 0, "No funds pass these settings. Ask for less evidence or widen the filters."))
    names(td)[names(td) == "S&P 500 / yr"] <- paste(short_bench, "/ yr")
    names(td)[names(td) == "Beat S&P 500?"] <- paste0("Beat ", short_bench, "?")
    DT::datatable(
      td, rownames = FALSE, selection = "single",
      options = list(pageLength = 10, scrollX = TRUE, dom = "ftip",
                     columnDefs = list(list(className = "dt-left", targets = c(1, 2, 3, 6, 8, 9, 11)))),
      caption = paste0("All figures are per year over the ", window_label(), " period. 'Positive skill in' counts the last 3, 5, 10 and 15 years. Click a row to check that fund.")
    ) |>
      DT::formatPercentage(c("Return / yr", paste(short_bench, "/ yr"), "Skill after fees / yr"), digits = 1) |>
      DT::formatPercentage("Fee", digits = 2) |>
      DT::formatStyle("Skill after fees / yr", fontWeight = "bold",
                      color = DT::styleInterval(0, c("#B5400A", "#00603F")))
  })

  output$download <- downloadHandler(
    filename = function() paste0("fund-scorecard-last-", years(), "-years-", input$model, ".csv"),
    content = function(file) {
      sl <- shortlist()
      out <- data.frame(
        Rank = sl$rank, Fund = sl$fund_name, Ticker = sl$ticker, Family = sl$family, Style = sl$style, Size = sl$size,
        Return_per_year = sl$ann_return, Benchmark_per_year = sl$bench_return, Beat_benchmark = sl$beat_bench,
        Alpha_after_fees = sl$alpha, Alpha_95_low = sl$alpha_lo, Alpha_95_high = sl$alpha_hi,
        t_stat = sl$t_alpha, Alpha_before_fees = sl$alpha_gross, Expense_ratio = sl$exp_ratio,
        Positive_skill_periods = sl$consistency, Edge_fading = sl$fading,
        Fund_size_millions = sl$tna, Months = sl$n_months, Style_drift_flag = sl$drift_flag, Closed = !sl$alive,
        Period = window_label(), Factor_model = input$model, Benchmark = bench,
        Data_source = if (is_demo) "Simulated demo data" else "CRSP Survivor-Bias-Free Mutual Fund Database via WRDS"
      )
      utils::write.csv(out, file, row.names = FALSE)
    }
  )

  # ---- Confidence-interval chart ----
  output$ci_plot <- plotly::renderPlotly({
    sl <- shortlist()
    validate(need(nrow(sl) > 0, "No funds to plot."))
    top <- utils::head(sl, 20)
    top$label <- factor(top$fund_name, levels = rev(top$fund_name))
    plotly::plot_ly(
      top, x = ~alpha * 100, y = ~label, type = "scatter", mode = "markers",
      color = ~style, colors = style_palette, symbol = ~style, symbols = style_symbols,
      marker = list(size = 10),
      error_x = ~list(type = "data", symmetric = FALSE,
                      array = (alpha_hi - alpha) * 100, arrayminus = (alpha - alpha_lo) * 100,
                      color = "#555555", thickness = 1.2),
      text = ~paste0(fund_name, "<br>Skill after fees: ", fmt_pct(alpha, plus = TRUE), " a year",
                     "<br>Likely range of skill: ", fmt_pct(alpha_lo, plus = TRUE), " to ", fmt_pct(alpha_hi, plus = TRUE),
                     "<br>Fee: ", fmt_pct(exp_ratio)),
      hoverinfo = "text"
    ) |>
      plotly::layout(
        xaxis = list(title = "Skill after fees (alpha, % per year)", zeroline = TRUE, zerolinewidth = 2, zerolinecolor = "#333333"),
        yaxis = list(title = "", automargin = TRUE),
        legend = list(orientation = "h", y = -0.15, title = list(text = "Style ")),
        margin = list(l = 10)
      ) |>
      plotly::config(displaylogo = FALSE)
  })

  # ---- Check a fund ----
  default_fund <- reactive({
    sl <- shortlist()
    if (nrow(sl)) sl$fund_id[1] else scores()$fund_id[1]
  })

  mod_fund_detail_server("detail", d, all_scores, bench, model = reactive(input$model), default_fund = default_fund)

  observeEvent(input$table_rows_selected, {
    sl <- shortlist()
    i <- input$table_rows_selected
    if (length(i) && i <= nrow(sl)) {
      ids <- unique(unlist(lapply(all_scores(), function(s) s$fund_id)))
      f <- d$funds[d$funds$fund_id %in% ids, ]
      updateSelectizeInput(session, "detail-fund", selected = sl$fund_id[i],
                           choices = stats::setNames(f$fund_id, f$search_label), server = FALSE)
      nav_select("navbar", "Check a fund", session = session)
    }
  })

  # ---- How it works ----
  output$methodology <- renderUI({
    s10 <- all_scores()[["10"]]
    sp_idx <- if ("sp500_index" %in% names(s10)) s10[!is.na(s10$sp500_index) & s10$sp500_index, ] else s10[0, ]
    if (!nrow(sp_idx)) sp_idx <- s10[s10$index_fund, ]
    idx_alpha <- if (nrow(sp_idx)) stats::median(sp_idx$alpha) else NA_real_
    idx_fee <- if (nrow(sp_idx)) stats::median(sp_idx$exp_ratio, na.rm = TRUE) else NA_real_
    bench_src <- if (is.null(d$meta$bench_source)) "S&P 500" else sub(" \\(.*", "", d$meta$bench_source)
    models <- list(
      c("CAPM", "The stock market only"),
      c("FF3", "Market + company size + value vs. growth"),
      c("Carhart", "FF3 + momentum (buying recent winners)"),
      c("FF5 (default)", "FF3 + profitability + investment style"),
      c("FF5 + Mom", "All six: the strictest test")
    )
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("How to read it"), card_body(tags$ul(class = "mb-0",
        tags$li(strong("Beat the S&P 500: "), "did the fund earn more than an S&P 500 index fund, after fees?"),
        tags$li(strong("Skill (alpha): "), "the return left after removing what cheap index funds could have given you:",
                " the market and style tilts like small or value stocks."),
        tags$li(strong("Why tilts don't count: "), "a small-value index fund costs about 0.1% a year; an active fund costs",
                " about 0.5-1%. If a fund beats the S&P 500 by 2% but its tilt explains 1.8%, its skill is only 0.2%,",
                " and the cheap index fund would have left you better off."),
        tags$li(strong("Evidence level: "), "how sure we are the skill isn't luck. Weak, Some, Good or Strong",
                " (Strong = about 95% sure, the whole likely range is above zero)."),
        tags$li(strong("Periods: "), paste0("the last 3, 5, 10 and 15 years, all ending ", end_label, "."))
      ))),
      card(card_header("Factor models (Advanced settings)"), card_body(
        p(class = "mb-2", "What each model strips out before calling the rest skill:"),
        tags$table(class = "table table-sm mb-0",
          tags$tbody(lapply(models, function(m) tags$tr(tags$td(strong(m[1])), tags$td(m[2])))))
      )),
      card(card_header("Data"), card_body(tags$ul(class = "mb-0",
        tags$li(if (is_demo) "Demo: simulated funds with fictional names." else
          "CRSP Survivor-Bias-Free Mutual Fund Database (WRDS), Fama-French factors (Ken French Data Library)."),
        tags$li(paste0("Benchmark: ", bench_src, ", after its fee.")),
        tags$li(paste0("Coverage: ", format(ym_to_date(d$ym_min), "%b %Y"), " to ", end_label, ".")),
        tags$li(strong("Check: "), paste0("S&P 500 index funds should show skill near minus their fee. Median: ",
                fmt_pct(idx_alpha, plus = TRUE), " vs. a fee of ", fmt_pct(idx_fee), "."))
      ))),
      card(card_header("Limitations"), card_body(tags$ul(class = "mb-0",
        tags$li("A big skill number can still be luck. Trust it only when the evidence next to it is Good or Strong",
                " (the likely range stays above zero)."),
        tags$li("Even real skill often fades. Check a fund's \"Has it kept winning?\" chart before paying for it."),
        tags$li("Funds that closed are included, but long periods still lean toward survivors."),
        tags$li("Factor models are not perfect, and taxes, trading costs and manager changes are not modeled."),
        tags$li("A screening tool, not investment advice.")
      ),
      p(class = "text-muted small mt-2 mb-0", "Carhart (1997); Fama-French (1993, 2015); Newey-West (1987); Evans (2010).")))
    )
  })
}

enableBookmarking("url")
shinyApp(ui, server)
