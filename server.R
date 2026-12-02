shinyServer(function(input, output, session) {
  rdshinyappar::telemetri_server(telemetry, navigation_id = 'flikval', forsta_flik = 'Översikt')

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
  # typ: "pp" = procentenheter (andelar), "proc" = procentuell förändring (antal), "enh" = enheter (kvoter)
  # hogre_bra: TRUE om en ökning är positiv (grön), FALSE om den är negativ (röd)
  delta_text <- function(nu, fore, typ = c("pp", "proc", "enh"), jfr_datum, hogre_bra = FALSE) {
    typ <- match.arg(typ)
    if (length(fore) == 0 || is.na(fore) || (typ == "proc" && fore == 0)) return("Ingen jämförelse föregående år")
    d <- switch(typ, pp = 100 * (nu - fore), proc = 100 * (nu / fore - 1), enh = nu - fore)
    etikett <- if (inherits(jfr_datum, "Date")) manad_text(jfr_datum) else as.character(jfr_datum)
    if (abs(d) < 0.05) return(paste("\u25b6 Oförändrat mot", etikett))
    bra <- (d > 0) == hogre_bra   # NA (neutralt mått) ger grå pil
    tagList(span(class = if (is.na(bra)) "rd-pil" else if (bra) "rd-pil rd-pil--bra" else "rd-pil rd-pil--dalig", ifelse(d >= 0, "\u25b2", "\u25bc")),
            paste0(ifelse(d >= 0, " +", " \u2212"), formatC(abs(d), format = "f", digits = 1, decimal.mark = ","),
                   switch(typ, pp = " procentenheter", proc = " %", enh = " enheter"), " mot ", etikett))
  }
  # Text för valt urval (ålder, kön, födelseregion) som visas i kort och diagram. Totalt/alla utelämnas.
  urval_vektor <- function(alder, kon = "totalt", fodelse = "alla") {
    c(alder, if (!identical(kon, "totalt")) kon, if (!identical(fodelse, "alla")) sub("född$", "födda", fodelse))
  }
  hae_urval <- reactive(urval_vektor(input$hae_alder, input$hae_kon))
  bas_urval_text <- reactive(urval_vektor(input$bas_alder, input$bas_kon, input$bas_fodelse))
  ett_ar_fore <- function(d) seq(d, by = "-1 year", length.out = 2)[2]

  # Områdena som jämförs i korten och i linjediagrammet: valt område, länet (för en kommun) och riket
  roller_for <- function(kod) unique(c(kod, if (nchar(kod) == 4) substr(kod, 1, 2), "00"))

  # Ett nyckeltalskort för en kolumn i df (region_kod, datum, <kol>). jamfor = TRUE ger rader för länet och riket,
  # och en linje över de senaste 24 månaderna.
  kort_fran_serie <- function(df, kol, rubrik, info, vald_kod, fmt = procent, delta_typ = "pp", jamfor = TRUE,
                              period_extra = NULL, antal_kol = NULL, hogre_bra = FALSE) {
    vald <- df[df$region_kod == vald_kod & is.finite(df[[kol]]), ]
    if (nrow(vald) == 0) return(kort_html(rubrik, "", "\u2013", "Data saknas för valt urval", info))
    d <- max(vald$datum)
    varde_vid <- function(kod, dd) { x <- df[[kol]][df$region_kod == kod & df$datum == dd]; if (length(x)) x[1] else NA_real_ }
    varde_vid_kol <- function(k, kod, dd) { x <- df[[k]][df$region_kod == kod & df$datum == dd]; if (length(x)) x[1] else NA_real_ }
    nu <- varde_vid(vald_kod, d)
    delta <- delta_text(nu, varde_vid(vald_kod, ett_ar_fore(d)), delta_typ, ett_ar_fore(d), hogre_bra)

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
    underrad <- if (!is.null(antal_kol)) paste(tal(varde_vid_kol(antal_kol, vald_kod, d)), "helårsekvivalenter")
    kort_html(rubrik, paste(c(manad_text(d), period_extra), collapse = " \u00b7 "), fmt(nu), delta, info, jmf, spark, underrad)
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

  # Huvudgrupper (och totalt) per region och månad: antal helårsekvivalenter, folkmängd och andel av befolkningen
  hae_serie <- function(koder) {
    req(hae_finns(), input$hae_kon, input$hae_alder)
    d <- hae |> filter(region_kod %in% koder, kön == input$hae_kon, åldersgrupp == input$hae_alder)
    folk <- d |> filter(tabellinnehåll == HAE_FOLKMANGD) |> select(region_kod, datum, folk = value)
    tot  <- d |> filter(tabellinnehåll == HAE_SUMMA) |> transmute(region_kod, region, datum, grupp = "Totalt", antal = value)
    grp  <- d |> filter(grupp %in% HAE_GRUPPER) |>
      group_by(region_kod, region, datum, grupp) |> summarise(antal = sum(value), .groups = "drop")
    bind_rows(tot, grp) |> left_join(folk, by = c("region_kod", "datum")) |> mutate(andel = antal / folk)
  }

  hae_serie_roller <- reactive(hae_serie(roller_for(omrade_kod())))

  output$hae_nyckeltal <- renderUI({
    gl <- hae_serie_roller()
    req(nrow(gl) > 0)
    kort <- \(g, rubrik, info) kort_fran_serie(gl |> filter(grupp == g), "andel", rubrik, info, omrade_kod(),
                                              period_extra = hae_urval(), antal_kol = "antal")
    div(class = "rd-nyckeltal__rad",
      kort("Totalt", "Försörjs med ersättning",
           "Alla ersättningar och bidrag tillsammans. Helårsekvivalenter delat med folkmängden i vald ålder. En helårsekvivalent motsvarar en person som försörjs på heltid under ett helt år."),
      kort("Ohälsa", "Ohälsa", "Sjukpenning samt sjuk- och aktivitetsersättning, i procent av befolkningen."),
      kort("Arbetslöshet", "Arbetslöshet", "Arbetslöshetsersättning, arbetsmarknadsåtgärder och etableringsersättning, i procent av befolkningen."),
      kort("Ekonomiskt bistånd", "Ekonomiskt bistånd", "Försörjningsstöd från kommunen, i procent av befolkningen.")
    )
  })

  output$hae_grupper_tid <- renderGirafe({
    hae_grupper_tid(hae_serie_roller() |> filter(grupp %in% HAE_GRUPPER), omrade_kod(), hae_urval())
  })

  output$hae_sammansattning <- renderGirafe({
    req(hae_finns(), input$hae_kon, input$hae_alder)
    detaljerad <- identical(input$hae_detalj, "alla")
    d <- hae |> filter(region_kod == omrade_kod(), kön == input$hae_kon, åldersgrupp == input$hae_alder,
                       if (detaljerad) !is.na(grupp) else grupp %in% HAE_GRUPPER) |>
      transmute(datum, grupp, kategori = tabellinnehåll, antal = value)
    hae_sammansattning(d, omrade_namn(), hae_urval(), detaljerad)
  })

  output$hae_kon_diagram <- renderGirafe({
    req(hae_finns(), input$hae_alder)
    d <- hae |> filter(region_kod == omrade_kod(), kön %in% c("kvinnor", "män"), åldersgrupp == input$hae_alder)
    req(nrow(d) > 0)
    senaste <- max(d$datum)
    d <- d |> filter(datum == senaste)
    folk <- d |> filter(tabellinnehåll == HAE_FOLKMANGD) |> select(kön, folk = value)
    df <- d |> filter(grupp %in% HAE_GRUPPER) |> group_by(kön, grupp) |> summarise(antal = sum(value), .groups = "drop") |>
      left_join(folk, by = "kön") |> mutate(andel = antal / folk)
    hae_kon(df, senaste, input$hae_alder, omrade_namn())
  })

  output$hae_rankning <- renderGirafe({
    req(input$hae_rank_grupp)
    koder <- unique(c(grep("^20", OMRADEN$hae_koder, value = TRUE), "00"))
    v <- hae_serie(koder) |> filter(grupp == input$hae_rank_grupp)
    req(nrow(v) > 0)
    d <- max(v$datum)
    hae_rankning(v |> filter(datum == d), omrade_kod(), d, urval = hae_urval(),
                 titel = if (input$hae_rank_grupp == "Totalt") "Jämförelse mellan kommuner" else paste("Jämförelse mellan kommuner:", tolower(input$hae_rank_grupp)))
  })

  # Excel-filer: ett blad med data och ett med källa. (Radantalet är långt under Excels gräns på 1 048 576 rader.)
  output$hae_ladda <- downloadHandler(
    filename = function() paste0("helarsekvivalenter_", omrade_kod(), ".xlsx"),
    content = function(file) {
      writexl::write_xlsx(list(
        Data = hae |> filter(region_kod == omrade_kod()) |>
          select(region, kön, åldersgrupp, tabellinnehåll, månad, värde = value) |>
          arrange(kön, åldersgrupp, tabellinnehåll, månad),
        Källa = tibble::tibble(uppgift = c("Område", "Källa", "Anmärkning"),
                               text = c(omrade_namn(), "SCB, Helårsekvivalenter, personer 20–66 år, som försörjs med sociala ersättningar och bidrag (TAB1386)",
                                        "Dalarnas län är summerat från kommunerna. Andel av befolkningen = summa helårsekvivalenter / folkmängd."))
      ), file)
    }
  )

  # ======================= BAS =======================

  bas_urval <- function(koder) {
    req(input$bas_kon, input$bas_fodelse, input$bas_alder)
    d <- bas |> filter(region_kod %in% koder, ålder == input$bas_alder)
    if (input$bas_kon != "totalt") d <- d |> filter(kön == input$bas_kon)
    if (input$bas_fodelse != "alla") d <- d |> filter(födelseregion == input$bas_fodelse)
    d
  }

  bas_val <- reactive(bas_bred(bas_urval(omrade_kod())))

  output$bas_indikator_info <- renderUI({
    req(input$bas_indikator)
    if (input$bas_indikator == BAS_KVOT) {
      div(class = "rd-saknas rd-saknas--info",
          "Antal ej sysselsatta (arbetslösa, studerande, pensionärer, sjuka och övriga) per 100 sysselsatta i vald ålder. ",
          "Ett högre värde betyder fler ej sysselsatta per sysselsatt. Måttet är inte detsamma som den demografiska försörjningskvoten, ",
          "som jämför unga och äldre med befolkningen i arbetsför ålder.")
    }
  })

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
                      "Sysselsatta i procent av befolkningen i vald ålder.", omrade_kod(),
                      period_extra = bas_urval_text(), hogre_bra = TRUE),
      kort_fran_serie(w, "arbetsloshet", "Arbetslöshet",
                      "Arbetslösa i procent av arbetskraften (sysselsatta och arbetslösa).", omrade_kod(),
                      period_extra = bas_urval_text()),
      kort_fran_serie(w, "andel_utanfor", "Andel utanför arbetskraften",
                      "Studerande, pensionärer, sjuka och övriga i procent av befolkningen i vald ålder.", omrade_kod(),
                      period_extra = bas_urval_text()),
      kort_fran_serie(w, BAS_KVOT, "Ej sysselsatta per 100 sysselsatta",
                      "Antal ej sysselsatta per 100 sysselsatta i vald ålder. Ett mått på försörjningsbördan: ju högre kvot, desto fler ska försörjas av varje sysselsatt.",
                      omrade_kod(), fmt = kvot_text, delta_typ = "enh", period_extra = bas_urval_text())
    )
  })

  # Fördelningen (andel av befolkningen per grupp) för en tidsserie w, vid månaden d och året före
  bas_fordelning_df <- function(w, d) {
    rad_vid <- function(dd) w[w$datum == dd & is.finite(w$totalt), ]
    andel_vid <- function(dd) { r <- rad_vid(dd); if (nrow(r) == 0) rep(NA_real_, length(BAS_FORDELNING)) else unlist(r[1, BAS_FORDELNING]) / r$totalt[1] }
    antal_vid <- function(dd) { r <- rad_vid(dd); if (nrow(r) == 0) rep(NA_real_, length(BAS_FORDELNING)) else unlist(r[1, BAS_FORDELNING]) }
    tibble::tibble(status = BAS_FORDELNING, andel = andel_vid(d), foregaende = andel_vid(ett_ar_fore(d)), antal = antal_vid(d))
  }

  output$bas_fordelning <- renderGirafe({
    req(input$bas_fordelning_vy)
    vy <- input$bas_fordelning_vy
    if (vy == "totalt") {
      w <- bas_val()
      d <- senaste_datum(w, "andel_utanfor")
      req(!is.na(d))
      return(bas_fordelning(bas_fordelning_df(w, d), d, bas_urval_text(), omrade_namn()))
    }
    # Könsuppdelat respekterar inte kön-filtret, inrikes/utrikes respekterar inte födelseregion-filtret
    d0 <- bas |> filter(region_kod == omrade_kod(), ålder == input$bas_alder)
    if (vy == "kon") {
      d0 <- d0 |> filter(kön %in% c("kvinnor", "män"))
      if (input$bas_fodelse != "alla") d0 <- d0 |> filter(födelseregion == input$bas_fodelse)
      d0$grupp <- d0$kön
      urval <- urval_vektor(input$bas_alder, "totalt", input$bas_fodelse)
    } else {
      d0 <- d0 |> filter(födelseregion %in% c("inrikes född", "utrikes född"))
      if (input$bas_kon != "totalt") d0 <- d0 |> filter(kön == input$bas_kon)
      d0$grupp <- d0$födelseregion
      urval <- urval_vektor(input$bas_alder, input$bas_kon)
    }
    d <- senaste_datum(bas_bred(d0), "andel_utanfor")
    req(!is.na(d))
    df <- dplyr::bind_rows(lapply(unique(d0$grupp), \(g) bas_fordelning_df(bas_bred(d0[d0$grupp == g, ]), d) |> mutate(grupp = g)))
    bas_fordelning(df, d, urval, omrade_namn())
  })

  output$bas_tid <- renderGirafe({
    w <- bas_val()
    df <- w |>
      filter(if_all(all_of(BAS_FORDELNING), is.finite)) |>
      select(datum, totalt, all_of(BAS_FORDELNING)) |>
      tidyr::pivot_longer(all_of(BAS_FORDELNING), names_to = "status", values_to = "antal") |>
      mutate(andel = antal / totalt)
    bas_tid(df, bas_urval_text(), omrade_namn())
  })

  indikator_namn <- reactive({ req(input$bas_indikator); names(BAS_INDIKATORER)[match(input$bas_indikator, BAS_INDIKATORER)] })

  output$bas_sasong <- renderGirafe({
    w <- bas_val()
    req(input$bas_indikator)
    kvot <- input$bas_indikator == BAS_KVOT
    bas_sasong(tibble::tibble(datum = w$datum, varde = w[[input$bas_indikator]]),
               paste0(indikator_namn(), ", ", omrade_namn()),
               fmt = if (kvot) kvot_text else procent, axel = if (kvot) axel_tal else axel_procent, urval = bas_urval_text())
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
    kvot <- kol == BAS_KVOT
    bas_jamforelse(v, omrade_kod(), indikator_namn(), d,
                   if (input$bas_jamfor_niva == "lan") "Övriga län" else "Övriga kommuner",
                   fmt = if (kvot) kvot_text else procent, axel = if (kvot) axel_tal else axel_procent, urval = bas_urval_text())
  })

  output$bas_ladda <- downloadHandler(
    filename = function() paste0("arbetsmarknadsstatus_", omrade_kod(), ".xlsx"),
    content = function(file) {
      procentkol <- c("sysselsattningsgrad", "arbetsloshet", "arbetskraftsdeltagande", "andel_studerande", "andel_pensionarer",
                      "andel_sjuka", "andel_ovriga", "andel_utanfor")
      writexl::write_xlsx(list(
        Data = bas_val() |>
          mutate(region = omrade_namn(), kön = input$bas_kon, födelseregion = input$bas_fodelse, ålder = input$bas_alder,
                 månad = format(datum, "%Y-%m"), .before = 1) |>
          select(-datum) |>
          relocate(region_kod, region, kön, födelseregion, ålder, månad) |>
          mutate(across(all_of(procentkol), ~ 100 * .x)) |>
          rename_with(~ paste0(.x, "_procent"), all_of(procentkol)),
        Källa = tibble::tibble(uppgift = c("Område", "Källa", "Anmärkning"),
                               text = c(omrade_namn(), "SCB, Befolkningens arbetsmarknadsstatus (BAS), preliminär statistik per månad (TAB6260)",
                                        "Andelar och kvoter är beräknade från antalen. ekonomisk_forsorjningskvot = ej sysselsatta per 100 sysselsatta (inte samma sak som den demografiska försörjningskvoten)."))
      ), file)
    }
  )

  # ======================= Startsida =======================
  # Visar alltid 20–64 år, kön totalt och alla födelseregioner, för valt område. Fördjupning finns i flikarna.

  start_bas <- reactive({
    w <- bas_bred(bas |> filter(region_kod == omrade_kod(), ålder == "20–64 år"))
    d <- senaste_datum(w, "andel_utanfor")
    if (is.na(d)) return(NULL)
    list(datum = d, rad = w[w$datum == d, ][1, ])
  })
  start_sjalvf <- reactive({
    w <- sjalvf_bred(sjalvf |> filter(region_kod == omrade_kod(), ålder == "20–64 år", kön == "totalt", födelseregion == "alla"))
    w <- w[is.finite(w$andel_ej), ]
    if (nrow(w) == 0) return(NULL)
    w[which.max(w$ar), ]
  })
  start_plats <- reactive(if (omrade_kod() == "00") "riket" else omrade_namn())

  output$start_rubrik <- renderUI(h3(paste0("Vilka står utanför arbetsmarknaden i ", start_plats(), "?")))

  output$start_ingress <- renderUI({
    div(class = "rd-start__lead",
        "Rapporten följer personer som står utanför arbetsmarknaden: de som är arbetslösa, de som inte ingår i arbetskraften ",
        "och de som saknar en egen försörjning. Bandet visar hur befolkningen 20\u201364 år fördelas just nu.")
  })

  output$start_band <- renderGirafe({
    b <- start_bas()
    req(b)
    r <- b$rad
    df <- tibble::tibble(status = BAS_FORDELNING, antal = unlist(r[1, BAS_FORDELNING]), andel = unlist(r[1, BAS_FORDELNING]) / r$totalt)
    start_band(df, b$datum, omrade_namn(), "20–64 år")
  })

  output$start_kort <- renderUI({
    b <- start_bas(); s <- start_sjalvf()
    req(b)
    r <- b$rad
    utanfor <- r$totalt - r$sysselsatta - r$arbetslösa
    mnd <- paste0(manad_text(b$datum), " · 20–64 år")
    div(class = "rd-nyckeltal__rad",
      start_kort_html("start_till_bas_arbetslosa", "Arbetslösa", tal(r$arbetslösa),
                      paste0(procent(r$arbetsloshet, 1), " av arbetskraften"),
                      "Personer som saknar arbete, söker arbete och kan börja arbeta. De tillhör arbetskraften.",
                      mnd, "Arbetslösa i procent av arbetskraften (sysselsatta och arbetslösa).", "#178571", "Se arbetsmarknadsstatus"),
      start_kort_html("start_till_bas_utanfor", "Utanför arbetskraften", tal(utanfor),
                      paste0(procent(r$andel_utanfor, 1), " av befolkningen"),
                      "Studerande, pensionärer, sjuka och övriga som varken arbetar eller söker arbete.",
                      mnd, "Personer som varken är sysselsatta eller arbetslösa.", "#158daf", "Se arbetsmarknadsstatus"),
      if (!is.null(s)) start_kort_html("start_till_sjalvf", "Ej självförsörjande", tal(s$ej_sjalvforsorjande),
                      paste0(procent(s$andel_ej, 1), " av befolkningen"),
                      "Personer vars inkomst under året var lägre än tre inkomstbasbelopp. Heltidsstuderande ingår inte.",
                      paste0(s$ar, " · 20–64 år"), "Andel av befolkningen med en självförsörjningsgrundande inkomst under tre inkomstbasbelopp.", "#00577b", "Se självförsörjning")
    )
  })

  observeEvent(input$start_till_bas_arbetslosa, updateTabsetPanel(session, "flikval", selected = "Arbetsmarknadsstatus"))
  observeEvent(input$start_till_bas_utanfor, updateTabsetPanel(session, "flikval", selected = "Arbetsmarknadsstatus"))
  observeEvent(input$start_till_sjalvf, updateTabsetPanel(session, "flikval", selected = "Självförsörjning"))

  # ======================= Självförsörjning (årsdata) =======================

  sjalvf_urval <- function(koder, kon = input$sjalvf_kon, fodelse = input$sjalvf_fodelse) {
    req(kon, fodelse, input$sjalvf_alder)
    sjalvf |> filter(region_kod %in% koder, ålder == input$sjalvf_alder, kön == kon, födelseregion == fodelse)
  }
  sjalvf_urval_text <- reactive(urval_vektor(input$sjalvf_alder, input$sjalvf_kon, input$sjalvf_fodelse))
  sjalvf_roller <- reactive(sjalvf_bred(sjalvf_urval(roller_for(omrade_kod()))))

  # Kort för årsdata: samma uppbyggnad som kort_fran_serie, men med år i stället för månader
  kort_fran_ar <- function(df, kol, rubrik, info, vald_kod, period_extra = NULL, hogre_bra = NA, antal_kol = NULL) {
    vald <- df[df$region_kod == vald_kod & is.finite(df[[kol]]), ]
    if (nrow(vald) == 0) return(kort_html(rubrik, "", "–", "Data saknas för valt urval", info))
    ar <- max(vald$ar)
    varde_vid <- function(k, kod, a) { x <- df[[k]][df$region_kod == kod & df$ar == a]; if (length(x)) x[1] else NA_real_ }
    nu <- varde_vid(kol, vald_kod, ar)
    delta <- delta_text(nu, varde_vid(kol, vald_kod, ar - 1L), "pp", ar - 1L, hogre_bra)
    roller <- roller_for(vald_kod)
    roll_roll <- roll_av_region(roller, vald_kod)
    jmf <- tibble::tibble(roll = roll_roll, namn = unname(OMRADEN$namn[roller]),
                          text = vapply(roller, \(k) { v <- varde_vid(kol, k, ar); if (is.na(v)) "–" else procent(v) }, character(1)))
    ars <- sort(unique(df$ar[is.finite(df[[kol]])]))
    serier <- stats::setNames(lapply(roller, \(k) vapply(ars, \(a) varde_vid(kol, k, a), numeric(1))), roll_roll)
    spark <- list(serier = serier, start = as.character(min(ars)), slut = as.character(max(ars)))
    underrad <- if (!is.null(antal_kol)) paste(tal(varde_vid(antal_kol, vald_kod, ar)), "personer")
    kort_html(rubrik, paste(c(ar, period_extra), collapse = " · "), procent(nu), delta, info, jmf, spark, underrad)
  }

  output$sjalvf_nyckeltal <- renderUI({
    w <- sjalvf_roller()
    req(nrow(w) > 0)
    div(class = "rd-nyckeltal__rad",
      kort_fran_ar(w, "andel_sjalvf", "Självförsörjande",
                   "Andel av befolkningen som har en självförsörjningsgrundande inkomst på minst tre inkomstbasbelopp under året.",
                   omrade_kod(), sjalvf_urval_text(), hogre_bra = TRUE, antal_kol = "sjalvforsorjande"),
      kort_fran_ar(w, "andel_ej", "Ej självförsörjande",
                   "Andel av befolkningen vars självförsörjningsgrundande inkomst understiger tre inkomstbasbelopp, utom heltidsstuderande och värnpliktiga.",
                   omrade_kod(), sjalvf_urval_text(), hogre_bra = FALSE, antal_kol = "ej_sjalvforsorjande"),
      kort_fran_ar(w, "andel_studerande", "Studerande och värnpliktiga",
                   "Heltidsstuderande och värnpliktiga med en inkomst under tre inkomstbasbelopp. De räknas inte som ej självförsörjande.",
                   omrade_kod(), sjalvf_urval_text(), hogre_bra = NA, antal_kol = "studerande")
    )
  })

  output$sjalvf_utveckling <- renderGirafe({
    sjalvf_utveckling(sjalvf_roller(), omrade_kod(), sjalvf_urval_text())
  })

  output$sjalvf_fordelning <- renderGirafe({
    w <- sjalvf_roller() |> filter(region_kod == omrade_kod(), is.finite(totalt))
    df <- w |> transmute(ar, `Självförsörjande` = sjalvforsorjande, `Studerande/värnpliktiga` = studerande,
                         `Ej självförsörjande` = ej_sjalvforsorjande, totalt) |>
      tidyr::pivot_longer(all_of(SJALVF_STATUS), names_to = "status", values_to = "antal") |>
      mutate(andel = antal / totalt) |> filter(is.finite(andel))
    sjalvf_fordelning(df, omrade_namn(), sjalvf_urval_text())
  })

  output$sjalvf_grupper <- renderGirafe({
    req(input$sjalvf_grupp, input$sjalvf_alder, input$sjalvf_kon, input$sjalvf_fodelse)
    kon <- input$sjalvf_grupp == "kon"
    d <- sjalvf |> filter(region_kod == omrade_kod(), ålder == input$sjalvf_alder)
    if (kon) {
      d <- d |> filter(kön %in% c("kvinnor", "män"), födelseregion == input$sjalvf_fodelse) |> mutate(grupp = kön)
      urval <- urval_vektor(input$sjalvf_alder, "totalt", input$sjalvf_fodelse)
    } else {
      d <- d |> filter(födelseregion %in% c("inrikes född", "utrikes född"), kön == input$sjalvf_kon) |> mutate(grupp = födelseregion)
      urval <- urval_vektor(input$sjalvf_alder, input$sjalvf_kon)
    }
    w <- d |> group_by(grupp) |> group_modify(\(x, ...) sjalvf_bred(x)) |> ungroup()
    sjalvf_grupper(w, omrade_namn(), urval, if (kon) "Kvinnor och män" else "Inrikes och utrikes födda")
  })

  output$sjalvf_jamforelse <- renderGirafe({
    req(input$sjalvf_jamfor_niva)
    koder <- if (input$sjalvf_jamfor_niva == "lan") {
      unique(c("00", unlist(OMRADEN$val[["Län"]], use.names = FALSE)))
    } else {
      unique(c("00", "20", unlist(OMRADEN$val[["Dalarnas kommuner"]], use.names = FALSE)))
    }
    w <- sjalvf_bred(sjalvf_urval(koder))
    senaste_ar <- max(w$ar[is.finite(w$andel_sjalvf)])
    v <- w |> filter(ar == senaste_ar) |> mutate(varde = andel_sjalvf)
    bas_jamforelse(v, omrade_kod(), "Självförsörjande", NULL,
                   if (input$sjalvf_jamfor_niva == "lan") "Övriga län" else "Övriga kommuner",
                   urval = sjalvf_urval_text(), period = as.character(senaste_ar))
  })

  output$sjalvf_ladda <- downloadHandler(
    filename = function() paste0("sjalvforsorjning_", omrade_kod(), ".xlsx"),
    content = function(file) {
      andelskol <- c("andel_sjalvf", "andel_ej", "andel_studerande")
      writexl::write_xlsx(list(
        Data = sjalvf |> filter(region_kod == omrade_kod()) |>
          tidyr::pivot_wider(names_from = innehall, values_from = value) |>
          mutate(region = omrade_namn(), andel_sjalvf = sjalvforsorjande / totalt, andel_ej = ej_sjalvforsorjande / totalt,
                 andel_studerande = studerande / totalt, across(all_of(andelskol), ~ 100 * .x)) |>
          rename_with(~ paste0(.x, "_procent"), all_of(andelskol)) |>
          select(-datum) |> relocate(region_kod, region, kön, födelseregion, ålder, år = ar) |>
          arrange(kön, födelseregion, ålder, år),
        Källa = tibble::tibble(uppgift = c("Område", "Källa", "Definition", "Anmärkning"),
                               text = c(omrade_namn(), "SCB, Självförsörjning efter region (inkl. RegSO), kön, ålder och födelseregion (TAB6766)",
                                        "Självförsörjande: självförsörjningsgrundande inkomst på minst tre inkomstbasbelopp under året. Heltidsstuderande och värnpliktiga under gränsen redovisas separat.",
                                        "Andelar är beräknade från antalen. SCB slumpar små tal, så delarna summerar inte alltid exakt till totalen."))
      ), file)
    }
  )
})
