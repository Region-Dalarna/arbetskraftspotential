shinyServer(function(input, output, session) {
  rdshinyappar::telemetri_server(telemetry, navigation_id = 'flikval', forsta_flik = 'Försörjning')

  # ---- Områdesval ----
  # aktivt_omrade är tomt tills webbläsaren skickat det sparade valet (input$omrade_sparat). Allt som beror på
  # området väntar på det, så att appen inte först ritas för Dalarna och sedan ritas om för det område som valdes senast.
  aktivt_omrade <- reactiveVal(NULL)

  observeEvent(input$omrade_sparat, {
    omr <- if (input$omrade_sparat %in% names(OMRADEN$namn)) input$omrade_sparat else OMRADE_STANDARD
    aktivt_omrade(omr)
    updateSelectInput(session, "omrade", selected = omr)
  }, once = TRUE)

  observeEvent(input$omrade, {
    if (!is.null(aktivt_omrade()) && input$omrade %in% names(OMRADEN$namn) && input$omrade != aktivt_omrade()) {
      aktivt_omrade(input$omrade)
    }
  }, ignoreInit = TRUE)

  omrade_kod  <- reactive({ req(aktivt_omrade()); aktivt_omrade() })
  omrade_namn <- reactive(unname(OMRADEN$namn[omrade_kod()]))

  # ---- Hjälpare för nyckeltalskort ----
  kort <- function(rubrik, varde, delta = NULL) {
    div(class = "rd-kort",
        div(class = "rd-kort__rubrik", rubrik),
        div(class = "rd-kort__varde", varde),
        if (!is.null(delta)) div(class = "rd-kort__delta", delta))
  }
  delta_pp <- function(nu, fore) {
    if (is.na(fore)) return("Ingen jämförelse föregående år")
    d <- 100 * (nu - fore)
    paste0(ifelse(d >= 0, "+", "−"), formatC(abs(d), format = "f", digits = 1, decimal.mark = ","),
           " procentenheter mot samma månad föregående år")
  }
  delta_proc <- function(nu, fore) {
    if (is.na(fore) || fore == 0) return("Ingen jämförelse föregående år")
    d <- 100 * (nu / fore - 1)
    paste0(ifelse(d >= 0, "+", "−"), formatC(abs(d), format = "f", digits = 1, decimal.mark = ","),
           " % mot samma månad föregående år")
  }
  ett_ar_fore <- function(d) seq(d, by = "-1 year", length.out = 2)[2]

  # ======================= Helårsekvivalenter =======================

  hae_finns <- reactive(omrade_kod() %in% OMRADEN$hae_koder)
  output$hae_finns <- reactive(hae_finns())
  outputOptions(output, "hae_finns", suspendWhenHidden = FALSE)

  output$hae_meddelande <- renderUI({
    if (!hae_finns()) {
      div(class = "rd-saknas", "Helårsekvivalenter finns för Dalarnas län, Dalarnas kommuner och riket. Välj något av dem i listan Område.")
    }
  })

  hae_val <- reactive({
    req(hae_finns(), input$hae_kon, input$hae_alder)
    hae |> filter(region_kod == omrade_kod(), kön == input$hae_kon, åldersgrupp == input$hae_alder)
  })

  # Andel av befolkningen = summa helårsekvivalenter / folkmängd, för valda regioner
  hae_andelar <- function(koder) {
    req(hae_finns(), input$hae_kon, input$hae_alder)
    hae |>
      filter(region_kod %in% koder, kön == input$hae_kon, åldersgrupp == input$hae_alder,
             tabellinnehåll %in% c(HAE_SUMMA, HAE_FOLKMANGD)) |>
      select(region_kod, region, datum, tabellinnehåll, value) |>
      tidyr::pivot_wider(names_from = tabellinnehåll, values_from = value) |>
      transmute(region_kod, region, datum, summa = .data[[HAE_SUMMA]], andel = .data[[HAE_SUMMA]] / .data[[HAE_FOLKMANGD]])
  }

  output$hae_nyckeltal <- renderUI({
    v <- hae_andelar(omrade_kod())
    req(nrow(v) > 0)
    d <- max(v$datum); nu <- v[v$datum == d, ]; fore <- v[v$datum == ett_ar_fore(d), ]
    div(class = "rd-nyckeltal__rad",
      kort(paste("Helårsekvivalenter,", manad_text(d)), tal(nu$summa),
           delta_proc(nu$summa, if (nrow(fore)) fore$summa else NA)),
      kort("Andel av befolkningen", procent(nu$andel),
           delta_pp(nu$andel, if (nrow(fore)) fore$andel else NA))
    )
  })

  output$hae_utveckling <- renderGirafe({
    df <- hae_val() |> filter(!tabellinnehåll %in% c(HAE_SUMMA, HAE_FOLKMANGD)) |> select(datum, tabellinnehåll, value)
    hae_utveckling(df, omrade_namn())
  })

  output$hae_andel_tid <- renderGirafe({
    koder <- unique(c(omrade_kod(), "20", "00"))
    hae_andel_tid(hae_andelar(koder), omrade_kod())
  })

  output$hae_rankning <- renderGirafe({
    koder <- unique(c(grep("^20", OMRADEN$hae_koder, value = TRUE), "00"))
    v <- hae_andelar(koder)
    req(nrow(v) > 0)
    d <- max(v$datum)
    hae_rankning(v |> filter(datum == d), omrade_kod(), d)
  })

  # ======================= BAS =======================

  bas_urval <- function(koder) {
    req(input$bas_kon, input$bas_fodelse, input$bas_alder)
    d <- bas |> filter(region_kod %in% koder, ålder == input$bas_alder)
    if (input$bas_kon != "totalt") d <- d |> filter(kön == input$bas_kon)
    if (input$bas_fodelse != "alla") d <- d |> filter(födelseregion == input$bas_fodelse)
    d
  }

  bas_val <- reactive(bas_bred(bas_urval(omrade_kod())))

  output$bas_alder_info <- renderUI({
    req(input$bas_alder)
    if (input$bas_alder == "20–66 år") {
      div(class = "rd-saknas rd-saknas--info",
          "För 20–66 år finns historik före 2026 bara för sysselsatta och totalt. Välj 20–64 år för att följa alla grupper över hela perioden.")
    }
  })

  output$bas_nyckeltal <- renderUI({
    w <- bas_val()
    req(nrow(w) > 0)
    mått <- list(c("Sysselsättningsgrad", "sysselsattningsgrad"), c("Arbetslöshet", "arbetsloshet"),
                 c("Andel utanför arbetskraften", "andel_utanfor"))
    div(class = "rd-nyckeltal__rad", lapply(mått, \(m) {
      d <- senaste_datum(w, m[2])
      if (is.na(d)) return(kort(m[1], "–", "Data saknas för valt urval"))
      nu <- w[[m[2]]][w$datum == d]
      fore <- w[[m[2]]][w$datum == ett_ar_fore(d)]
      kort(paste0(m[1], ", ", manad_text(d)), procent(nu), delta_pp(nu, if (length(fore)) fore else NA))
    }))
  })

  output$bas_fordelning <- renderGirafe({
    w <- bas_val()
    d <- senaste_datum(w, "andel_utanfor")
    req(!is.na(d))
    andel_vid <- function(dd) {
      r <- w[w$datum == dd, ]
      if (nrow(r) == 0) return(rep(NA_real_, length(BAS_FORDELNING)))
      unlist(r[1, BAS_FORDELNING]) / r$totalt[1]
    }
    df <- tibble::tibble(status = BAS_FORDELNING, andel = andel_vid(d), foregaende = andel_vid(ett_ar_fore(d)),
                         antal = unlist(w[w$datum == d, BAS_FORDELNING][1, ]))
    bas_fordelning(df, d)
  })

  output$bas_tid <- renderGirafe({
    w <- bas_val()
    df <- w |>
      filter(if_all(all_of(BAS_FORDELNING), is.finite)) |>
      select(datum, totalt, all_of(BAS_FORDELNING)) |>
      tidyr::pivot_longer(all_of(BAS_FORDELNING), names_to = "status", values_to = "antal") |>
      mutate(andel = antal / totalt)
    bas_tid(df)
  })

  indikator_namn <- reactive({ req(input$bas_indikator); names(BAS_INDIKATORER)[match(input$bas_indikator, BAS_INDIKATORER)] })

  output$bas_sasong <- renderGirafe({
    w <- bas_val()
    req(input$bas_indikator)
    bas_sasong(tibble::tibble(datum = w$datum, varde = w[[input$bas_indikator]]),
               paste0(indikator_namn(), ", ", omrade_namn()))
  })

  output$bas_jamforelse <- renderGirafe({
    req(input$bas_indikator, input$bas_jamfor_niva)
    kol <- input$bas_indikator
    koder <- if (input$bas_jamfor_niva == "lan") {
      unique(c("00", unlist(OMRADEN$val[["Län"]], use.names = FALSE)))
    } else {
      unique(c("00", "20", unlist(OMRADEN$val[["Dalarnas kommuner"]], use.names = FALSE)))
    }
    d <- senaste_datum(bas_val(), kol)
    req(!is.na(d))
    v <- bas_bred(bas_urval(koder) |> filter(datum == d)) |> mutate(varde = .data[[kol]])
    bas_jamforelse(v, omrade_kod(), indikator_namn(), d,
                   if (input$bas_jamfor_niva == "lan") "Övriga län" else "Övriga kommuner")
  })
})
