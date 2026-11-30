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
  delta_text <- function(nu, fore, typ = c("pp", "proc"), jfr_datum) {
    typ <- match.arg(typ)
    if (length(fore) == 0 || is.na(fore) || (typ == "proc" && fore == 0)) return("Ingen jämförelse föregående år")
    d <- if (typ == "pp") 100 * (nu - fore) else 100 * (nu / fore - 1)
    if (abs(d) < 0.05) return(paste("\u25b6 Oförändrat mot", manad_text(jfr_datum)))
    paste0(ifelse(d >= 0, "\u25b2 +", "\u25bc \u2212"), formatC(abs(d), format = "f", digits = 1, decimal.mark = ","),
           if (typ == "pp") " procentenheter" else " %", " mot ", manad_text(jfr_datum))
  }
  ett_ar_fore <- function(d) seq(d, by = "-1 year", length.out = 2)[2]

  # Områdena som jämförs i korten och i linjediagrammet: valt område, länet (för en kommun) och riket
  roller_for <- function(kod) unique(c(kod, if (nchar(kod) == 4) substr(kod, 1, 2), "00"))

  # Ett nyckeltalskort för en kolumn i df (region_kod, datum, <kol>). jamfor = TRUE ger rader för länet och riket,
  # och en linje över de senaste 24 månaderna.
  kort_fran_serie <- function(df, kol, rubrik, info, vald_kod, fmt = procent, delta_typ = "pp", jamfor = TRUE) {
    vald <- df[df$region_kod == vald_kod & is.finite(df[[kol]]), ]
    if (nrow(vald) == 0) return(kort_html(rubrik, "", "\u2013", "Data saknas för valt urval", info))
    d <- max(vald$datum)
    varde_vid <- function(kod, dd) { x <- df[[kol]][df$region_kod == kod & df$datum == dd]; if (length(x)) x[1] else NA_real_ }
    nu <- varde_vid(vald_kod, d)
    delta <- delta_text(nu, varde_vid(vald_kod, ett_ar_fore(d)), delta_typ, ett_ar_fore(d))

    roller <- roller_for(vald_kod)
    roll_namn <- unname(OMRADEN$namn[roller])
    roll_roll <- roll_av_region(roller, vald_kod)
    jmf <- NULL
    man <- rev(seq(d, by = "-1 month", length.out = 24))
    # Utan jämförelse (antal personer går inte att jämföra mellan områden av olika storlek) ritas bara valt område
    visa <- if (jamfor) seq_along(roller) else 1
    if (jamfor) {
      jmf <- tibble::tibble(roll = roll_roll, namn = roll_namn, text = vapply(roller, \(k) { v <- varde_vid(k, d); if (is.na(v)) "\u2013" else fmt(v) }, character(1)))
    }
    serier <- stats::setNames(lapply(roller[visa], \(k) vapply(man, \(m) varde_vid(k, m), numeric(1))), roll_roll[visa])
    spark <- list(serier = serier, start = format(man[1], "%b %Y"), slut = format(d, "%b %Y"))
    kort_html(rubrik, manad_text(d), fmt(nu), delta, info, jmf, spark)
  }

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
    v <- hae_andelar(roller_for(omrade_kod()))
    req(nrow(v) > 0)
    div(class = "rd-nyckeltal__rad",
      kort_fran_serie(v, "summa", "Helårsekvivalenter",
                      "En helårsekvivalent motsvarar en person som försörjs med ersättningen på heltid under ett helt år.",
                      omrade_kod(), fmt = tal, delta_typ = "proc", jamfor = FALSE),
      kort_fran_serie(v, "andel", "Andel av befolkningen",
                      "Summa helårsekvivalenter delat med folkmängden i vald ålder.", omrade_kod())
    )
  })

  output$hae_utveckling <- renderGirafe({
    df <- hae_val() |> filter(!tabellinnehåll %in% c(HAE_SUMMA, HAE_FOLKMANGD)) |> select(datum, tabellinnehåll, value)
    hae_utveckling(df, omrade_namn())
  })

  output$hae_andel_tid <- renderGirafe({
    hae_andel_tid(hae_andelar(roller_for(omrade_kod())), omrade_kod())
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
    w <- bas_bred(bas_urval(roller_for(omrade_kod())))
    req(nrow(w) > 0)
    div(class = "rd-nyckeltal__rad",
      kort_fran_serie(w, "sysselsattningsgrad", "Sysselsättningsgrad",
                      "Sysselsatta i procent av befolkningen i vald ålder.", omrade_kod()),
      kort_fran_serie(w, "arbetsloshet", "Arbetslöshet",
                      "Arbetslösa i procent av arbetskraften (sysselsatta och arbetslösa).", omrade_kod()),
      kort_fran_serie(w, "andel_utanfor", "Andel utanför arbetskraften",
                      "Studerande, pensionärer, sjuka och övriga i procent av befolkningen i vald ålder.", omrade_kod())
    )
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
