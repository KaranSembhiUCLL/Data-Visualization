# purpose = one short line that says what the area is for; tone = its colour
dashboard_panel <- function(id, title, ..., purpose = NULL, tone = NULL, step = NULL) {
  tags$section(id = id, class = paste("panel", if (!is.null(tone)) paste0("tone-", tone)), tabindex = "-1",
    `aria-labelledby` = paste0(id, "-title"),
    div(class = "panel-heading",
      if (!is.null(step)) span(class = "panel-step", step),
      tags$h2(id = paste0(id, "-title"), title)),
    if (!is.null(purpose)) p(class = "panel-purpose", purpose),
    ...
  )
}

screen_heading <- function(title, description, ...) {
  div(class = "screen-heading",
    div(tags$h1(title), tags$p(description)),
    ...)
}

review_filters <- function(dataset) {
  c("All submissions" = "all",
    if (dataset == "text") c("Barcode matches" = "barcode") else c("Nutrition issues" = "issues"),
    "Possible copies (at or above the threshold)" = "above", "Likely new (below the threshold)" = "below",
    if (dataset == "numeric") c("Not enough data to compare" = "insufficient"))
}

status_badge <- function(label, tone) span(class = paste("signal", tone), label)

queue_progress <- function(todo, done) {
  checked <- sum(done)
  total <- todo + checked
  share <- function(n) sprintf("width:%.2f%%", if (total) 100 * n / total else 0)
  labels <- c(duplicate = "duplicates", new = "new products", reject = "rejected")
  div(class = "queue-progress",
    div(class = "progress-top",
      span(class = "progress-num", strong(checked), sprintf(" of %d checked", total)),
      span(class = "progress-todo", strong(todo), " still to do")),
    div(class = "progress-bar-track", role = "img",
      `aria-label` = sprintf("%d of %d submissions checked", checked, total),
      lapply(names(done), function(k) span(class = paste("progress-seg", k), style = share(done[[k]])))),
    tags$ul(class = "progress-legend", lapply(names(done), function(k)
      tags$li(class = k, strong(done[[k]]), span(labels[[k]])))))
}

queue_flow <- function(counts, cutoff, barcode_count = NULL, done = NULL) {
  labels <- c(above = "Possible copies", below = "Likely new",
              insufficient = "Not enough data")
  hints <- c(above = "at or above the threshold", below = "below the threshold",
             insufficient = "fewer than 5 nutrients")
  total <- sum(counts)
  height <- 60 * length(counts)
  widths <- 44 * unname(counts) / max(total, 1)
  starts <- (height - sum(widths)) / 2 + c(0, head(cumsum(widths), -1))
  ends <- (seq_along(counts) - 0.5) * 60 - widths / 2
  paths <- lapply(which(counts > 0), function(i) {
    start <- starts[i]
    end <- ends[i]
    width <- widths[i]
    htmltools::tag("path", list(
      class = paste("flow-ribbon", names(counts)[i]),
      d = sprintf(paste("M0 %.4f C106 %.4f 134 %.4f 240 %.4f",
        "V%.4f C134 %.4f 106 %.4f 0 %.4f Z"),
        start, start, end, end, end + width, end + width, start + width, start + width)))
  })

  tagList(
    if (!is.null(done)) queue_progress(sum(counts), done),
    div(class = "flow-heading",
      tags$h2("Still to do"),
      span(class = "flow-cutoff", "Live threshold", strong(sprintf("%.2f", cutoff)))),
    div(class = "queue-flow", style = sprintf("--flow-rows:%d", length(counts)),
      tags$button(type = "button", class = "flow-total", `data-queue-flow` = "all",
        strong(total), span("To check")),
      div(class = "flow-graphic",
        htmltools::tag("svg", list(class = "flow-connectors", viewBox = sprintf("0 0 240 %d", height),
          preserveAspectRatio = "none", `aria-hidden` = "true", paths))),
      tags$ul(class = "flow-outcomes", lapply(names(counts), function(group) {
        tags$li(class = paste("flow-outcome", group),
          div(
            tags$button(type = "button", class = "flow-group", `data-queue-flow` = group,
              strong(counts[[group]]), span(labels[[group]], span(class = "flow-hint", hints[[group]]))),
            if (group == "above" && isTRUE(barcode_count > 0)) tags$button(
              type = "button", class = "flow-barcode", `data-queue-flow` = "barcode",
              sprintf("Includes %d barcode %s", barcode_count, if (barcode_count == 1) "match" else "matches")))
        )
      })))
  )
}

score_text <- function(score, cutoff = NULL) {
  label <- sprintf("%.2f", score)
  if (score < 1 && label == "1.00") return("<1.00")
  if (score > 0 && label == "0.00") return(">0.00")
  if (!is.null(cutoff) && score < cutoff && label == sprintf("%.2f", cutoff)) return(paste0("<", label))
  label
}

score_badge <- function(score, cutoff) {
  if (!is.finite(score)) return(span(class = "score-unavailable", title = "Similarity unavailable",
    span(`aria-hidden` = "true", "\u2014"), span(class = "visually-hidden", "Similarity unavailable")))
  if (score == 1) {
    tone <- "maximum"
    meaning <- "Maximum similarity"
  } else if (score >= cutoff) {
    tone <- "above"
    meaning <- sprintf("Meets the %.2f threshold", cutoff)
  } else {
    tone <- "below"
    meaning <- sprintf("Below the %.2f threshold", cutoff)
  }
  span(class = paste("score-badge", tone), title = meaning,
    span(class = "score-value", score_text(score, cutoff)),
    span(class = "visually-hidden", paste0(" (", meaning, ")")))
}

keyboard_rows <- function() DT::JS("
  function focusableRows() {
    $(table.rows({page:'current'}).nodes()).attr('tabindex', '0');
  }
  table.on('draw.dt', focusableRows);
  focusableRows();
  $(table.table().body()).on('keydown', 'tr[tabindex]', function(event) {
    if (event.key === 'Enter' || event.key === ' ') {
      event.preventDefault();
      $(this).trigger('mousedown');
    }
  });
")

review_step_title <- function(step, title, id = NULL) {
  tags$h3(id = id, class = "review-step-title",
    if (!is.null(step)) span(class = "review-step-number", step), span(title))
}

# One coloured area of the product review, like the dashboard panels
review_area <- function(step, title, purpose, tone, ..., id = NULL) {
  tags$section(class = paste("review-area", paste0("tone-", tone)), id = id,
    review_step_title(step, title),
    p(class = "panel-purpose", purpose),
    ...)
}

review_panel <- function() {
  div(id = "review-layer", class = "review-layer", hidden = NA,
    div(class = "review-backdrop", `aria-hidden` = "true", `data-close-review` = ""),
    tags$section(id = "case", class = "review-sheet", role = "dialog", tabindex = "-1",
      `aria-modal` = "true", `aria-labelledby` = "review-title",
      tags$header(class = "review-header",
        tags$h2(id = "review-title", "Product review"),
        tags$button(id = "close_review", type = "button", class = "btn btn-outline-secondary",
          `aria-label` = "Close product review", `data-close-review` = "", "Close")),
      div(class = "review-body",
        p(class = "review-loading-message", role = "status", "Loading review"),
        div(class = "review-content",
          tags$section(class = "review-notice", `aria-label` = "What the app noticed",
            span(class = "notice-label", "What the app noticed"),
            uiOutput("compare_table")),
          conditionalPanel("output.has_selection",
            uiOutput("enrich_table"),
            review_area(1, "How similar is it?",
              "Best match in the database.", "score",
              id = "evidence-title",
              uiOutput("match_context"),
              uiOutput("score_why")),
            review_area(2, "Same or different?",
              "Green = same, orange = close, red = different.", "compare",
              uiOutput("nutrient_chart", `aria-live` = "polite"),
              uiOutput("comparison_details")),
            conditionalPanel("output.has_alternate_matches",
              review_area(3, "Other similar products",
                "Pick another one to compare.", "others",
                uiOutput("match_summary"),
                selectInput("candidate_pick", "Compare with", choices = NULL, width = "100%")))))),
      tags$footer(class = "review-footer", uiOutput("review_actions"))))
}

review_dashboard <- function() {
  tagList(
    div(class = "dashboard-overview",
      tags$section(class = "overview-card", `aria-label` = "Progress and backlog summary",
        span(class = "area-label", "Your progress"),
        p(class = "panel-purpose", "Click a group to filter the list."),
        uiOutput("status_counts", class = "backlog-flow")),
      uiOutput("priority_action")),
    div(class = "dashboard-grid",
      dashboard_panel("queue", "Review queue",
        div(class = "inbox-toolbar",
          div(class = "queue-search-row",
            textInput("queue_search", NULL, placeholder = "🔍  Search product, brand, category or ID"),
            tags$button(type = "button", class = "btn filter-toggle", `aria-expanded` = "false",
              `aria-controls` = "queue-filters", title = "Filters and sorting",
              icon("sliders"), span(class = "filter-toggle-text", "Filters"), uiOutput("filter_count", inline = TRUE))),
          div(id = "queue-filters", class = "queue-controls", hidden = NA,
            selectInput("queue_filter", "Show", review_filters(DEFAULT_DATASET)),
            selectInput("queue_category", "Category", c("All categories" = "")),
            selectInput("queue_sort", "Sort by", c("Most similar first" = "score_desc",
              "Least similar first" = "score_asc", "Most urgent first" = "priority",
              "Name A–Z" = "name", "Category A–Z" = "category")))),
        div(class = "queue-context", uiOutput("queue_summary", `aria-live` = "polite"), uiOutput("queue_chip")),
        DTOutput("pending_table"),
        purpose = "Click a product to review it.", tone = "queue"),
      dashboard_panel("thresholds", "How sure is the app?",
        purpose = "Score of each product’s best match. Click a bar to filter the list.",
        tone = "score",
        uiOutput("howsure_lead"),
        div(class = "threshold-chart",
          d3Output("score_hist", "hist", "195px"),
          div(class = "chart-legend", `aria-label` = "Histogram legend",
            span(class = "legend-flagged", "At or above the threshold"),
            span(class = "legend-other", "Below the threshold"),
            span(class = "legend-preview", "Preview threshold"))),
        div(class = "score-chart-actions",
          uiOutput("lower_score_note")),
        div(class = "live-threshold",
          sliderInput("threshold", "Threshold", min = 0, max = 1,
            value = DEFAULT_THRESHOLD[[DEFAULT_DATASET]], step = 0.01, ticks = FALSE),
          p(class = "hint threshold-explain", "At or above this line = ", strong("possible copy"), " (orange)."),
          uiOutput("threshold_story")),
        tags$details(class = "dashboard-options scenario-details",
          tags$summary("Preview another threshold"),
        div(class = "dashboard-scenario",
          div(class = "threshold-control preview-control",
            sliderInput("scenario_threshold", "Preview threshold", min = 0, max = 1,
              value = DEFAULT_THRESHOLD[[DEFAULT_DATASET]], step = 0.01, ticks = FALSE)),
          uiOutput("threshold_counts")),
        uiOutput("threshold_changes")),
        uiOutput("howsure")),
      dashboard_panel("categories", "Which categories have the most to check?",
        purpose = "Click a category to filter the list.", tone = "category",
        d3Output("category_bar", "bar", "auto"),
        uiOutput("uncat_note"),
        tags$details(class = "dashboard-options", tags$summary("Category options"),
          selectInput("sort_by", "Rank by",
            c("Number of pending products" = "count", "Share of category that is pending" = "proportion")),
          checkboxInput("all_categories", "Show all named categories", value = FALSE))),
      conditionalPanel("input.dataset === 'numeric'",
        dashboard_panel("nutrition-checks", "Do the numbers look wrong?",
          purpose = "Click a check to filter the list.",
          tone = "quality",
          uiOutput("dashboard_quality"),
          actionLink("show_data_quality", "Open data quality"))),
      if (!is.null(TEXT_MODEL)) conditionalPanel("input.dataset === 'text'",
        dashboard_panel("rankings", "Which method finds the copies?",
          purpose = "Switch method and compare the results.",
          tone = "model",
          selectInput("model_method", "Text ranking", c("Learned ranking (recommended)" = "learned",
            "Name and brand rules" = "baseline"), selected = "learned"),
          uiOutput("rankings_calibration"),
          tags$details(class = "dashboard-options", tags$summary("Compare methods and evaluation"),
            uiOutput("ranking_comparison"), uiOutput("model_evaluation")))))
  )
}

foodcheck_ui <- function() {
  asset <- function(name) paste0(name, "?v=", tools::md5sum(file.path("www", name)))
  fluidPage(
    tags$head(
      tags$link(rel = "stylesheet", href = asset("style.css")),
      tags$script(src = asset("d3.min.js")),
      tags$script(src = asset("charts.js")),
      tags$script(src = asset("dashboard.js"))
    ),
    title = "FoodCheck | Review Desk", lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#274cc5"),
    tags$a(class = "skip-link", href = "#workspace", "Skip to dashboard"),
    tags$header(class = "masthead", div(class = "shell masthead-inner",
      div(class = "brand-group",
        div(class = "wordmark", span(class = "brand-mark", `aria-hidden` = "true"), "FoodCheck"),
        tags$span(class = "team", "Team F8")),
      div(class = "workspace-controls",
        selectInput("dataset", "Dataset", c("Product details" = "text", "Nutrient profiles" = "numeric"),
          selected = DEFAULT_DATASET),
        actionButton("intake", "Add submission", class = "btn-outline-light"),
        downloadButton("download_work", "Download my work", class = "btn-outline-light"))
    )),
    tags$main(id = "workspace", class = "shell workspace", tabindex = "-1",
      tabsetPanel(id = "section", selected = "inbox",
        tabPanel("Dashboard", value = "inbox", review_dashboard()),
        tabPanel("Data quality", value = "quality",
          screen_heading("Data quality", "Missing or wrong values in the new products. Click one to review it."),
          dashboard_panel("quality", "What looks wrong?",
            conditionalPanel("input.dataset === 'numeric'",
              uiOutput("quality_overview"),
              tags$section(id = "quality-results", tabindex = "-1", `aria-labelledby` = "quality-results-title",
                tags$h3(id = "quality-results-title", class = "evidence-title", "Flagged submissions"),
                p(class = "hint", "Choose a row to open the submission."),
                div(class = "inline-controls quality-controls",
                  selectInput("nutrient", "Nutrient", c("All nutrients" = "all", setNames(names(NUTRIENTS), NUTRIENTS))),
                  selectInput("quality_issue", "Issue", c("All issues" = "all", setNames(names(QUALITY_LABELS), QUALITY_LABELS))),
                  uiOutput("quality_counts", `aria-live` = "polite")),
                DTOutput("quality_table"))),
            conditionalPanel("input.dataset === 'text'",
              uiOutput("text_quality_overview"),
              div(class = "inline-controls quality-controls",
                selectInput("text_issue", "Issue", c("All issues" = "all", setNames(names(TEXT_ISSUES), TEXT_ISSUES))),
                uiOutput("text_quality_counts", `aria-live` = "polite")),
              p(class = "hint", "Click a row to open the product."),
              DTOutput("text_quality_table"))
          )
        ),
        tabPanel("History", value = "history",
          screen_heading("History", "Everything done so far, in both datasets, newest first."),
          dashboard_panel("history", "What has been done?",
            uiOutput("history_summary", `aria-live` = "polite"),
            p(class = "hint", "\"Download my work\" (top right) saves this list as a CSV file."),
            DTOutput("history_table")))
      )
    ),
    review_panel()
  )
}
