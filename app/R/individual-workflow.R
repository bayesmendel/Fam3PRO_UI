# Single-person entry uses the existing model wrapper and visualization helper.
# This module does not modify PED(), persist patient inputs, or alter the package.
riskPercentText <- function(x) {
  ifelse(is.finite(x), paste0(formatC(100 * x, format = "fg", digits = 5), "%"), "NA")
}

riskAxis <- function(values) {
  values <- values[is.finite(values)]
  maximum <- if (length(values)) max(values) else 0
  upper <- if (maximum > 0) min(1, maximum * 1.08) else 0.01
  ticks <- pretty(c(0, upper), n = 5)
  ticks <- ticks[ticks >= 0 & ticks <= 1]
  if (length(ticks) < 2) ticks <- c(0, upper)
  if (max(ticks) < maximum) ticks <- c(ticks, min(1, upper))
  list(title = "Future cancer risk", range = c(0, max(ticks)),
    tickmode = "array", tickvals = ticks, ticktext = riskPercentText(ticks),
    zeroline = TRUE)
}

individualRiskUI <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Cancer Risk Assessment for Carriers Without Pedigree"),
    p("Enter information for one person. Family history is not included in this workflow."),
    p("For people with a known pathogenic or likely pathogenic variant in one gene. This version does not provide risk estimates incorporating prophylactic surgery."),
    fluidRow(column(4,
      selectInput(ns("gene"), "Gene", c("Select a gene" = "", Fam3PRO:::GENE_TYPES)),
      numericInput(ns("age"), "Current age", NA, min = min.age, max = max.age, step = 1),
      selectInput(ns("sex"), "Sex",
        c("Select sex" = "", "Female" = "0", "Male" = "1")),
      selectInput(ns("race"), "Race", choices = c(
        "All races" = "All_Races", "American Indian or Alaska Native" = "AIAN",
        "Asian or Pacific Islander" = "Asian", "Black" = "Black", "White" = "White",
        "Hispanic" = "Hispanic", "White Hispanic" = "WH", "White non-Hispanic" = "WNH"),
        selected = "All_Races"),
      selectInput(ns("ancestry"), "Ancestry",
        c("Ashkenazi Jewish" = "AJ", "Non-Ashkenazi Jewish" = "nonAJ", "Italian" = "Italian"),
        selected = "nonAJ"),
      selectInput(ns("cancer"), "Any personal history of cancer?",
        c("Select an answer" = "", "No" = "no", "Yes" = "yes", "Unknown" = "unknown")),
      conditionalPanel("input.cancer == 'yes'", ns = ns,
        selectizeInput(ns("cancerTypes"), "Cancer diagnoses",
          choices = setNames(Fam3PRO:::CANCER_NAME_MAP$short,
            Fam3PRO:::CANCER_NAME_MAP$long), multiple = TRUE),
        p("Select all diagnosed cancer types and enter the age at diagnosis for each. Unselected cancer types are treated as no history. Pure DCIS is not supported."),
        uiOutput(ns("diagnosisAges")),
        conditionalPanel("input.cancerTypes && (input.cancerTypes.indexOf('BC') >= 0 || input.cancerTypes.indexOf('CBC') >= 0)", ns = ns,
          selectInput(ns("bcType"), "First breast cancer type",
            c("Unknown" = "", "Invasive" = "Invasive", "Mixed invasive and DCIS" = "Invasive_DCIS")),
          selectInput(ns("antiE"), "Anti-estrogen therapy for first breast cancer",
            c("Unknown" = "", "No" = "0", "Yes" = "1")),
          selectInput(ns("hrp"), "High-risk preneoplasia (atypical hyperplasia or LCIS)",
            c("Unknown" = "", "No" = "0", "Yes" = "1")),
          selectInput(ns("density"), "Breast density",
            c("Unknown" = "", "Almost entirely fatty" = "a", "Scattered fibroglandular density" = "b",
              "Heterogeneously dense" = "c", "Extremely dense" = "d")),
          selectInput(ns("tumorSize"), "First breast cancer tumor size category",
            c("Unknown" = "", "T0/T1/T2" = "T0/T1/T2", "T3/T4" = "T3/T4", "Tis" = "Tis"))
        )
      ),

      radioButtons(ns("risk"), "Risk type",
        c("Crude (accounts for competing mortality)" = "crude",
          "Net (assumes no competing mortality)" = "net"), selected = "crude"),
      actionLink(ns("riskHelp"), "What do crude and net risk mean?"),
      p("Other genetic test results are treated as unknown."),
      actionButton(ns("run"), "Calculate future risk"),
      textOutput(ns("status"))
    ), column(8,
      p("Future risk is measured from the entered current age to the age shown. Estimates are displayed as percentages."),
      tabsetPanel(
        tabPanel("Risk overview",
          plotly::plotlyOutput(ns("plot"), height = "580px")),
        tabPanel("Compare carrier and noncarrier risk",
          uiOutput(ns("comparisonChoices")),
          p("Solid line: estimated cancer risk with the selected pathogenic variant. Dashed line: estimated risk for a person with no pathogenic variants in the genes included in this model. Both calculations use the same age, sex, race, ancestry, cancer history and risk type."),
          textOutput(ns("referenceStatus")),
          plotly::plotlyOutput(ns("comparisonPlot"), height = "520px")),
        tabPanel("Risk table", DT::DTOutput(ns("table")))
      ),
      uiOutput(ns("estimateNote")),
      p("CSV downloads contain probabilities from 0 to 1; the table displays percentages."),
      downloadButton(ns("csv"), "Download risks CSV"),
      downloadButton(ns("rds"), "Download inputs and results (RDS)"),
      tags$details(tags$summary("Calculation settings"), verbatimTextOutput(ns("details")))
    ))
  )
}

makeIndividualPedigree <- function(age, sex, gene, race, ancestry,
    history = numeric(0), breast = list()) {
  stopifnot(length(age) == 1L, is.finite(age), age == floor(age),
    age >= min.age, age <= max.age, sex %in% c(0, 1),
    gene %in% Fam3PRO:::GENE_TYPES,
    race %in% Fam3PRO:::RACE_TYPES, ancestry %in% Fam3PRO:::ANCESTRY_TYPES)
  ped <- data.frame(ID = 1, Sex = as.numeric(sex), MotherID = NA_real_,
    FatherID = NA_real_, isProband = 1, CurAge = age, isDead = 0,
    race = race, Ancestry = ancestry, Twins = 0,
    riskmodMast = 0, interAgeMast = NA_real_,
    riskmodOoph = 0, interAgeOoph = NA_real_,
    riskmodHyst = 0, interAgeHyst = NA_real_)
  map <- Fam3PRO:::CANCER_NAME_MAP
  codes <- map$short[match(Fam3PRO:::MODELPARAMS$Fam3PRO22$CANCERS, map$long)]
  stopifnot(!anyNA(codes))
  for (code in codes) {
    ped[[paste0("isAff", code)]] <- 0
    ped[[paste0("Age", code)]] <- NA_real_
  }
  for (g in Fam3PRO:::MODELPARAMS$Fam3PRO22$GENES) ped[[g]] <- NA_real_
  ped[[gene]] <- 1
  if (length(history)) {
    if (is.null(names(history)) || anyDuplicated(names(history)) ||
        any(!names(history) %in% codes) || any(!is.finite(history)) ||
        any(history != floor(history) | history < 1 | history > age)) {
      stop("Enter a valid diagnosis age (whole years, no later than current age) for every selected cancer.")
    }
    if (sex == 0 && "PROS" %in% names(history))
      stop("Prostate history is incompatible with the selected model sex. Review the inputs.")
    if (sex == 1 && any(names(history) %in% c("OC", "ENDO")))
      stop("Ovarian and endometrial history is incompatible with the selected model sex. Review the inputs or use Full pedigree.")
    if ("CBC" %in% names(history) &&
        (!"BC" %in% names(history) || history[["CBC"]] < history[["BC"]]))
      stop("Contralateral history requires first breast cancer history, with first diagnosis no later than the contralateral diagnosis.")
    for (code in names(history)) {
      ped[[paste0("isAff", code)]] <- 1
      ped[[paste0("Age", code)]] <- history[[code]]
    }
  }
  for (field in names(breast)) ped[[field]] <- breast[[field]]
  ped
}

individualRiskServer <- function(id, authorized, workflow, goFull) {
  moduleServer(id, function(input, output, session) {
    state <- reactiveValues(result = NULL, pedigree = NULL, table = NULL,
      reference = NULL, referenceStatus = NULL, plot = NULL, status = "Enter information, then calculate.", settings = NULL)
    clear <- function(message = "Inputs changed. Calculate again to see updated results.") {
      state$result <- NULL; state$pedigree <- NULL; state$table <- NULL
      state$plot <- NULL; state$reference <- NULL; state$referenceStatus <- NULL
      state$settings <- NULL; state$status <- message
    }
    observeEvent(input$riskHelp, {
      showModal(modalDialog(title = "Crude and net cancer risk",
        p("First choose a time period. For example, for someone aged 60, the point at age 80 describes the chance of developing that cancer between ages 60 and 80, not the chance each year."),
        h4("Crude risk (default)"),
        p("A crude risk of 60% by age 80 means that, among 100 people with the same characteristics at age 60, about 60 would be expected to develop that cancer before age 80 and before dying of another cause. This calculation allows for the possibility that some people die of other causes first."),
        h4("Net risk"),
        p("A net risk of 60% by age 80 means that, among 100 similar people aged 60, about 60 would be expected to develop that cancer by age 80 in a hypothetical situation where no one dies of other causes first."),
        p("For the same starting group, the model might give a net risk of 60% and a crude risk of 50%. The crude estimate is lower because it allows for deaths from other causes. These numbers are illustrations, not results for your inputs; there is no fixed conversion between the two."),
        p("A 60% risk is an estimate for a group of similar people, not a prediction that a particular person will or will not develop cancer."),
        easyClose = TRUE, footer = modalButton("Close")))
    })
    output$diagnosisAges <- renderUI({
      codes <- input$cancerTypes
      tagList(lapply(codes, function(code) {
        label <- Fam3PRO:::CANCER_NAME_MAP$long[match(code, Fam3PRO:::CANCER_NAME_MAP$short)]
        old <- isolate(input[[paste0("dx_", code)]])
        numericInput(session$ns(paste0("dx_", code)), paste(label, "diagnosis age"),
          value = if (is.null(old)) NA_real_ else old, min = 1, max = max.age, step = 1)
      }))
    })
    cancerInputs <- reactive({
      codes <- if (identical(input$cancer, "yes")) input$cancerTypes else character(0)
      ages <- setNames(vapply(codes, function(code) {
        value <- input[[paste0("dx_", code)]]
        if (is.null(value) || length(value) != 1L) NA_real_ else as.numeric(value)
      }, numeric(1)), codes)
      list(ages = ages, bcType = input$bcType, antiE = input$antiE,
        hrp = input$hrp, density = input$density, tumorSize = input$tumorSize)
    })
    observeEvent(workflow(), clear(), ignoreInit = TRUE)
    observeEvent(list(input$gene, input$age, input$sex,
      input$race, input$ancestry, input$cancer, cancerInputs(), input$risk), {
      clear()
    }, ignoreInit = TRUE)
    observeEvent(authorized(), { if (!isTRUE(authorized())) clear("Please log in.") }, ignoreInit = TRUE)
    observeEvent(input$run, {
      req(isTRUE(authorized()))
      clear("Calculating...")
      if (!input$cancer %in% c("no", "yes")) {
        state$status <- "Answer the cancer-history question. If cancer history is unknown, use the pedigree assessment."
        return()
      }
      tryCatch({
        ci <- cancerInputs()
        if (identical(input$cancer, "yes") && !length(ci$ages))
          stop("Select at least one cancer diagnosis and enter its diagnosis age.")
        optionalText <- function(x) if (is.null(x) || !nzchar(x)) NA_character_ else x
        optionalNumber <- function(x) if (is.null(x) || !nzchar(x)) NA_real_ else as.numeric(x)
        breast <- if ("BC" %in% names(ci$ages)) list(
          FirstBCType = optionalText(ci$bcType), AntiEstrogen = optionalNumber(ci$antiE),
          HRPreneoplasia = optionalNumber(ci$hrp), BreastDensity = optionalText(ci$density),
          FirstBCTumorSize = optionalText(ci$tumorSize)) else list()
        if (is.null(input$sex) || !input$sex %in% c("0", "1")) stop("Select Sex.")
        if (is.null(input$gene) || !nzchar(input$gene)) stop("Select a gene.")
        ped <- makeIndividualPedigree(input$age, as.numeric(input$sex),
          input$gene, input$race, input$ancestry, history = ci$ages, breast = breast)
        # Match the existing app wrapper and retain its package-default settings.
        defaults <- formals(Fam3PRO::Fam3PRO)
        getDefault <- function(name) eval(defaults[[name]], envir = environment(Fam3PRO::Fam3PRO))
        opts <- list(model_spec = "Fam3PRO22", genes = NULL, cancers = NULL,
          max.mut = 2, age.by = 5,
          use.mult.variants = getDefault("use.mult.variants"),
          breakloop = getDefault("breakloop"), unknown.race = input$race,
          unknown.ancestry = input$ancestry, allow.intervention = TRUE,
          ignore.proband.germ = FALSE, iterations = 1,
          max.iter.tries = getDefault("max.iter.tries"),
          random.seed = getDefault("random.seed"), net = identical(input$risk, "net"))
        res <- do.call(f3pResultsAndConsole, c(list(pedigree = ped), opts))
        if (is.null(res) || !is.list(res$future.risk[["1"]])) stop("No future-risk results were returned.")
        rows <- lapply(names(res$future.risk[["1"]]), function(cancer) {
          x <- res$future.risk[["1"]][[cancer]]
          if (!is.data.frame(x) || !all(c("ByAge", "estimate") %in% names(x))) return(NULL)
          data.frame(Cancer = cancer, x, row.names = NULL)
        })
        tab <- do.call(rbind, rows)
        if (is.null(tab) || !any(is.finite(tab$estimate))) stop("No finite risk estimates were returned.")
        state$pedigree <- ped; state$result <- res; state$table <- tab
        state$settings <- c(list(package_version = as.character(packageVersion("Fam3PRO"))), opts)
        state$status <- "Calculation complete."
        # Matched noncarrier reference: same pipeline, all model gene tests negative.
        # This is explicitly labelled a noncarrier reference, not population SEER.
        tryCatch({
          refPed <- ped
          for (g in Fam3PRO:::MODELPARAMS$Fam3PRO22$GENES) refPed[[g]] <- 0
          ref <- do.call(f3pResultsAndConsole, c(list(pedigree = refPed), opts))
          if (is.null(ref) || !is.list(ref$future.risk[["1"]])) stop("No reference risks returned.")
          state$reference <- ref
          state$referenceStatus <- NULL
        }, error = function(e) {
          state$referenceStatus <- paste("Reference comparison unavailable:", conditionMessage(e))
        })
      }, error = function(e) { state$status <- paste("Unable to calculate:", conditionMessage(e)) })
    })
    output$status <- renderText(state$status)
    availability <- reactive({
      req(state$table, state$pedigree)
      cancers <- unique(state$table$Cancer)
      map <- Fam3PRO:::CANCER_NAME_MAP
      do.call(rbind, lapply(cancers, function(cancer) {
        code <- map$short[match(cancer, map$long)]
        sex <- state$pedigree$Sex[1]
        incompatible <- (sex == 0 && cancer == "Prostate") ||
          (sex == 1 && cancer %in% c("Ovarian", "Endometrial"))
        finite <- any(is.finite(state$table$estimate[state$table$Cancer == cancer]))
        had <- !is.na(code) && isTRUE(state$pedigree[[paste0("isAff", code)]][1] == 1)
        reason <- if (incompatible) "Not applicable for selected model sex" else if (!finite && had)
          "No estimate returned after reported diagnosis; not a recurrence estimate" else if (!finite)
          "No estimate returned for this input" else "Available"
        data.frame(Cancer = cancer, Available = !incompatible && finite, Reason = reason)
      }))
    })
    output$comparisonChoices <- renderUI({
      req(state$result)
      a <- availability()
      choices <- a$Cancer[a$Available]
      first <- if (length(choices)) choices[1] else ""
      div(class = "form-group shiny-input-container",
        tags$label(`for` = session$ns("comparisonCancer"), "Cancer to compare"),
        tags$select(id = session$ns("comparisonCancer"), class = "form-control",
          lapply(seq_len(nrow(a)), function(i) {
            label <- if (a$Available[i]) a$Cancer[i] else paste0(a$Cancer[i], " — ", a$Reason[i])
            tags$option(value = a$Cancer[i], selected = if (a$Cancer[i] == first) "selected" else NULL,
              disabled = if (!a$Available[i]) "disabled" else NULL, label)
          })))
    })
    output$estimateNote <- renderUI({
      req(state$table)
      a <- availability()
      unavailable <- a$Cancer[!a$Available & grepl("reported diagnosis", a$Reason, fixed = TRUE)]
      note <- if (length(unavailable)) paste0(
        "No future-risk estimate is provided for ", paste(unavailable, collapse = ", "),
        " after the reported diagnosis. This does not mean the risk is zero; the tool does not estimate recurrence or another occurrence of those outcomes.") else
        "NA means no risk estimate is available; it does not mean zero risk."
      tagList(p(note), if ("BC" %in% names(cancerInputs()$ages))
        p("Contralateral breast cancer means a new primary cancer in the opposite breast. It is assessed separately from first breast cancer and is not recurrence or metastasis."))
    })
    output$plot <- plotly::renderPlotly({
      req(isTRUE(authorized()), state$table)
      a <- availability()
      cancers <- a$Cancer[a$Available]
      x <- state$table[state$table$Cancer %in% cancers & is.finite(state$table$estimate), ]
      req(nrow(x) > 0)
      x$hover <- paste0(x$Cancer, "<br>Age: ", x$ByAge, "<br>Risk: ", riskPercentText(x$estimate))
      plotly::plot_ly(x, x = ~ByAge, y = ~estimate, color = ~Cancer,
        text = ~hover, hoverinfo = "text", type = "scatter", mode = "lines+markers") %>%
        plotly::layout(xaxis = list(title = "Age"),
          yaxis = list(title = "Future cancer risk", autorange = TRUE,
            rangemode = "tozero", tickformat = ".3p"),
          height = 550, margin = list(t = 30, b = 70, l = 70, r = 20))
    })
    output$referenceStatus <- renderText(state$referenceStatus)
    output$comparisonPlot <- plotly::renderPlotly({
      req(isTRUE(authorized()), state$table, input$comparisonCancer)
      a <- availability()
      cancer <- input$comparisonCancer
      req(cancer %in% a$Cancer[a$Available])
      x <- state$table[state$table$Cancer == cancer & is.finite(state$table$estimate), ]
      req(nrow(x) > 0)
      x$hover <- paste0("Carrier risk<br>Age: ", x$ByAge, "<br>Risk: ", riskPercentText(x$estimate))
      axisValues <- x$estimate
      fig <- plotly::plot_ly(x, x = ~ByAge, y = ~estimate, name = "Carrier risk",
        text = ~hover, hoverinfo = "text", type = "scatter", mode = "lines+markers", line = list(color = "#2166ac"))
      if (!is.null(state$reference)) {
        r <- state$reference$future.risk[["1"]][[cancer]]
        if (is.data.frame(r) && all(c("ByAge", "estimate") %in% names(r))) {
          r <- r[is.finite(r$estimate), , drop = FALSE]
          if (nrow(r)) {
            axisValues <- c(axisValues, r$estimate)
            r$hover <- paste0("Noncarrier risk<br>Age: ", r$ByAge, "<br>Risk: ", riskPercentText(r$estimate))
            fig <- plotly::add_trace(fig, data = r, x = ~ByAge, y = ~estimate,
              inherit = FALSE, name = "Noncarrier risk", type = "scatter", mode = "lines",
              text = ~hover, hoverinfo = "text", line = list(color = "#2166ac", dash = "dash"))
          }
        }
      }
      plotly::layout(fig, title = cancer, xaxis = list(title = "Age"),
        yaxis = riskAxis(axisValues),
        height = 490, legend = list(orientation = "h", y = -0.2))
    })
    output$table <- DT::renderDT({
      req(isTRUE(authorized()), state$table)
      tab <- state$table
      for (nm in intersect(c("estimate", "lower", "upper"), names(tab))) tab[[nm]] <- 100 * as.numeric(tab[[nm]])
      names(tab)[names(tab) == "estimate"] <- "Risk (%)"
      names(tab)[names(tab) == "lower"] <- "Lower (%)"
      names(tab)[names(tab) == "upper"] <- "Upper (%)"
      DT::datatable(tab, rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE)) %>%
        DT::formatRound(columns = c("Risk (%)", "Lower (%)", "Upper (%)"), digits = 3)
    })
    output$details <- renderPrint({ req(state$settings); state$settings })
    output$csv <- downloadHandler(filename = function() "individual-future-risk.csv",
      content = function(file) { req(isTRUE(authorized()), state$table); write.csv(state$table, file, row.names = FALSE, na = "NA") })
    output$rds <- downloadHandler(filename = function() "individual-fam3pro-results.rds",
      content = function(file) { req(isTRUE(authorized()), state$result)
        saveRDS(list(pedigree = state$pedigree, settings = state$settings, result = state$result, reference = state$reference), file) })
  })
}
