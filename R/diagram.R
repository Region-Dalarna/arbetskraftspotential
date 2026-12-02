# Diagram (ggplot2 + ggiraph). Varje funktion tar färdigberedd data och returnerar ett girafe-objekt.

RD_FARGER <- c("#178571", "#93cec1", "#0e5a4c", "#8edded", "#158daf", "#00577b", "#969696", "#db3747")
RD_MARKERING <- "#158daf"
RD_GRA <- "#c9d1d6"

tema_rd <- function() {
  theme_minimal(base_size = 12) +
    theme(legend.position = "bottom", legend.title = element_blank(),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          axis.title = element_blank(), plot.title = element_text(face = "bold", size = 13), plot.title.position = "plot",
          plot.subtitle = element_text(colour = "#6c757d"))
}

# bredd: diagrammets bredd i svg-enheter. Välj ungefär kolumnbredden (7 för en bred, 5 för en smal kolumn) så att
# texten får samma storlek i alla diagram.
girafe_rd <- function(p, hojd = 4.2, bredd = 7) {
  # Långa rubriker bryts efter diagrammets bredd, så att de inte klipps i smala kolumner
  bryt <- function(x, tecken) if (is.null(x) || length(x) == 0 || is.na(x)) x else paste(strwrap(x, tecken), collapse = "\n")
  l <- ggplot2::get_labs(p)
  if (!is.null(l$title)) p <- p + labs(title = bryt(l$title, floor(bredd * 7.5)))
  if (!is.null(l$subtitle)) p <- p + labs(subtitle = bryt(l$subtitle, floor(bredd * 9)))
  girafe(
    ggobj = p, width_svg = bredd, height_svg = hojd, bg = "transparent",
    options = list(
      opts_sizing(rescale = TRUE, width = 1),
      opts_hover(css = "stroke-width:1.5;stroke:black;cursor:pointer;"),
      opts_hover_inv(css = "opacity:0.55;"),
      opts_toolbar(hidden = c("lasso_select", "lasso_deselect", "zoom_onoff", "zoom_rect", "zoom_reset")),
      opts_selection(type = "none")
    )
  )
}

tom_diagram <- function(text = "Data saknas för valt urval") {
  girafe_rd(ggplot() + annotate("text", x = 0, y = 0, label = text, colour = "#6c757d", size = 5) + theme_void(), hojd = 2)
}

# Första bokstaven versal (undviker stringr/forcats så att appen bara behöver paket som finns i renv.lock)
versal <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Procentaxel med så många decimaler som behövs för att etiketterna ska skilja sig åt
axel_procent <- scales::label_percent(accuracy = NULL, decimal.mark = ",", suffix = "\u00a0%")
axel_tal <- scales::label_number(accuracy = NULL, decimal.mark = ",")

# Årtal på axeln, månad och år när serien är kortare än två år
datumaxel <- function(datum) {
  kort <- as.numeric(diff(range(datum))) < 730
  scale_x_date(date_labels = if (kort) "%b %Y" else "%Y", date_breaks = if (kort) "2 months" else waiver(),
               expand = expansion(mult = c(0.01, 0.02)))
}

# ---- Färger för jämförelser: samma roll får alltid samma färg ----
# vald = det valda området, lan = länet för vald kommun, riket = riket, ovriga = allt annat
ROLL_FARGER <- c(vald = "#158daf", lan = "#178571", riket = "#424242", ovriga = "#c9d1d6")

roll_av_region <- function(kod, vald_kod) {
  lan_kod <- if (nchar(vald_kod) == 4) substr(vald_kod, 1, 2) else NA_character_
  ifelse(kod == vald_kod, "vald",
         ifelse(!is.na(lan_kod) & kod == lan_kod, "lan",
                ifelse(kod == "00", "riket", "ovriga")))
}

# Färgskala efter roll, med regionens eget namn i teckenförklaringen
roll_skala <- function(df, vald_kod, ovriga_text = "Övriga", typ = c("fill", "colour")) {
  typ <- match.arg(typ)
  namn_for <- function(kod, reserv) { n <- df$region[df$region_kod == kod]; if (length(n)) as.character(n[1]) else reserv }
  etiketter <- c(vald = namn_for(vald_kod, "Valt område"),
                 lan = namn_for(substr(vald_kod, 1, 2), "Länet"),
                 riket = "Riket", ovriga = ovriga_text)
  finns <- intersect(c("vald", "lan", "riket", "ovriga"), unique(df$roll))
  args <- list(values = ROLL_FARGER, breaks = finns, labels = etiketter[finns])
  do.call(if (typ == "fill") scale_fill_manual else scale_colour_manual, args)
}

# ---- Helårsekvivalenter ----

# Färger för de tre huvudgrupperna (väljs så att de inte krockar med rollfärgerna ovan)
GRUPP_FARGER <- c("Ohälsa" = "#8e5a9b", "Arbetslöshet" = "#e9a23b", "Ekonomiskt bistånd" = "#d9776a")
KON_FARGER   <- c("kvinnor" = "#e2a855", "män" = "#459079")

# Lägger valt urval (t.ex. "20–64 år", "kvinnor") sist i en underrubrik
med_urval <- function(text, urval = NULL) paste(c(text, urval), collapse = " \u00b7 ")

# Tre små linjediagram (en per huvudgrupp): valt område, länet och riket (df: region_kod, region, datum, grupp, andel)
hae_grupper_tid <- function(df, vald_kod, urval = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(roll = roll_av_region(region_kod, vald_kod),
                     grupp = factor(grupp, levels = HAE_GRUPPER),
                     tooltip = paste0(region, "\n", manad_text(datum), ": ", procent(andel)))
  p <- ggplot(df, aes(datum, andel, colour = roll, group = region_kod)) +
    geom_line(linewidth = 0.8) +
    geom_point_interactive(aes(tooltip = tooltip, data_id = paste(region_kod, datum, grupp)), size = 1.2, alpha = 0.01) +
    facet_wrap(~grupp, nrow = 1, scales = "free_y") +
    roll_skala(df, vald_kod, typ = "colour") +
    scale_y_continuous(labels = axel_procent, limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
    scale_x_date(date_labels = "%Y", breaks = scales::breaks_pretty(n = 3), expand = expansion(mult = c(0.01, 0.02))) +
    labs(subtitle = med_urval("Andel av befolkningen som försörjs med ersättning", urval)) + tema_rd() +
    theme(strip.text = element_text(face = "bold", size = 12, hjust = 0), panel.spacing.x = grid::unit(1.2, "lines"))
  girafe_rd(p, 3.4, 12)
}

# Staplat område: helårsekvivalenter över tid (df: datum, grupp, kategori, antal). Standard är de tre huvudgrupperna;
# med detaljerad = TRUE visas varje ersättning för sig, i nyanser av sin huvudgrupps färg.
hae_sammansattning <- function(df, titel, urval = NULL, detaljerad = FALSE) {
  if (nrow(df) == 0) return(tom_diagram())
  if (!detaljerad) df <- df |> mutate(kategori = grupp)
  df <- df |> group_by(datum, grupp, kategori) |> summarise(antal = sum(antal), .groups = "drop")
  ordning <- df |> group_by(grupp, kategori) |> summarise(snitt = mean(antal), .groups = "drop") |>
    mutate(g = match(grupp, c(HAE_GRUPPER, "Övrigt"))) |> arrange(g, desc(snitt))
  farger <- unlist(lapply(unique(ordning$grupp), function(g) {
    k <- ordning$kategori[ordning$grupp == g]
    bas <- if (g %in% names(GRUPP_FARGER)) GRUPP_FARGER[[g]] else "#8a97a1"
    ljus <- grDevices::colorRampPalette(c(bas, "white"))(5)[3]
    stats::setNames(grDevices::colorRampPalette(c(bas, ljus))(length(k)), k)
  }))
  df <- df |> mutate(kategori = factor(kategori, levels = rev(ordning$kategori)))
  p <- ggplot(df, aes(datum, antal, fill = kategori)) +
    geom_area_interactive(aes(tooltip = kategori, data_id = kategori), colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = farger, breaks = ordning$kategori) +
    scale_y_continuous(labels = \(x) tal(x), expand = expansion(mult = c(0, 0.05))) +
    datumaxel(df$datum) + labs(title = titel, subtitle = med_urval("Helårsekvivalenter per månad", urval)) + tema_rd()
  if (detaljerad) p <- p + guides(fill = guide_legend(ncol = 2)) + theme(legend.text = element_text(size = 9))
  girafe_rd(p, if (detaljerad) 5.6 else 4.2, 7.5)
}

# Kvinnor och män per huvudgrupp, senaste månad (df: kön, grupp, andel)
hae_kon <- function(df, datum, alder = NULL, omrade = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(grupp = factor(grupp, levels = HAE_GRUPPER), kön = factor(kön, levels = c("kvinnor", "män")),
                     tooltip = paste0(versal(kön), ", ", tolower(grupp), ": ", procent(andel)))
  p <- ggplot(df, aes(grupp, andel, fill = kön)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = paste(grupp, kön)), position = position_dodge(width = 0.75), width = 0.7) +
    geom_text(aes(label = procent(andel)), position = position_dodge(width = 0.75), vjust = -0.4, size = 3.4) +
    scale_fill_manual(values = KON_FARGER, labels = versal) +
    scale_y_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.12))) +
    labs(title = paste(c("Kvinnor och män", omrade), collapse = ", "), subtitle = med_urval(paste("Andel av befolkningen,", manad_text(datum)), alder)) + tema_rd()
  girafe_rd(p, 4.2, 5.2)
}

# Rankning av Dalarnas kommuner (df: region, region_kod, andel). Vald region markeras.
hae_rankning <- function(df, vald_kod, datum, titel = "Jämförelse mellan kommuner", urval = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |>
    mutate(roll = roll_av_region(region_kod, vald_kod),
           region = factor(region, levels = region[order(andel)]),
           tooltip = paste0(region, ": ", procent(andel)))
  p <- ggplot(df, aes(andel, region, fill = roll)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = region_kod), width = 0.75) +
    roll_skala(df |> mutate(region = as.character(region)), vald_kod, "Övriga kommuner") +
    scale_x_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.05))) +
    labs(title = titel, subtitle = med_urval(paste("Andel av befolkningen,", manad_text(datum)), urval)) +
    tema_rd() + theme(panel.grid.major.x = element_line(colour = "#e6e6e6"), panel.grid.major.y = element_blank())
  girafe_rd(p, 5.2, 12)
}

# ---- BAS ----

# Fördelning av befolkningen på status, senaste månad (df: status, andel, foregaende, antal)
bas_fordelning <- function(df, datum, urval = NULL, omrade = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  delad <- "grupp" %in% names(df)   # kön eller inrikes/utrikes: en stapel per grupp och status
  df <- df |> mutate(status = versal(status))
  ordning <- df |> group_by(status) |> summarise(m = mean(andel, na.rm = TRUE)) |> arrange(m) |> pull(status)
  df <- df |> mutate(status = factor(status, levels = ordning),
                     tooltip = paste0(if (delad) paste0(versal(as.character(grupp)), "\n") else "", status, "\n", procent(andel), " (", tal(antal), " personer)",
                                      ifelse(is.na(foregaende), "", paste0("\nFöregående år: ", procent(foregaende)))))
  if (!delad) {
    p <- ggplot(df, aes(andel, status)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = status), fill = RD_FARGER[1], width = 0.7) +
      geom_text(aes(label = procent(andel)), hjust = -0.1, size = 3.6)
  } else {
    niva <- intersect(c("kvinnor", "män", "inrikes född", "utrikes född"), unique(as.character(df$grupp)))
    farger <- if (all(niva %in% names(KON_FARGER))) KON_FARGER else c("inrikes född" = "#00577b", "utrikes född" = "#8edded")
    df <- df |> mutate(grupp = factor(grupp, levels = niva))
    pos <- position_dodge(width = 0.8, reverse = TRUE)
    p <- ggplot(df, aes(andel, status, fill = grupp)) +
      geom_col_interactive(aes(tooltip = tooltip, data_id = paste(status, grupp)), position = pos, width = 0.75) +
      geom_text(aes(label = procent(andel)), position = pos, hjust = -0.1, size = 3.2) +
      scale_fill_manual(values = farger, labels = versal, breaks = niva)
  }
  p <- p +
    scale_x_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.18))) +
    labs(title = paste(c("Befolkningen efter huvudsaklig sysselsättning", omrade), collapse = ", "), subtitle = med_urval(manad_text(datum), urval)) +
    tema_rd() + theme(panel.grid.major.y = element_blank())
  girafe_rd(p, if (delad) 5.6 else 3.6, 5.2)
}

# Andelar över tid, staplat till 100 % (df: datum, status, andel)
bas_tid <- function(df, urval = NULL, omrade = NULL) {
  if (nrow(df) < 2) return(tom_diagram("För kort tidsserie för valt urval"))
  df <- df |> mutate(status = factor(versal(status),
                                     levels = versal(rev(BAS_FORDELNING))))
  p <- ggplot(df, aes(datum, andel, fill = status)) +
    geom_area_interactive(aes(tooltip = status, data_id = status), colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = RD_FARGER, breaks = versal(BAS_FORDELNING)) +
    scale_y_continuous(labels = \(x) procent(x, 0), expand = expansion(mult = c(0, 0))) +
    datumaxel(df$datum) + labs(title = paste(c("Utveckling över tid", omrade), collapse = ", "), subtitle = med_urval("Andel av befolkningen per månad", urval)) + tema_rd() +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
  girafe_rd(p, 4.2, 7.5)
}

# Månadsserie per år (jämför samma månad olika år). df: datum, varde
bas_sasong <- function(df, namn, fmt = procent, axel = axel_procent, urval = NULL) {
  df <- df |> filter(is.finite(varde))
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(ar = format(datum, "%Y"), man = as.integer(format(datum, "%m")),
                     tooltip = paste0(manad_text(datum), ": ", fmt(varde)))
  senaste_ar <- max(df$ar)
  df <- df |> mutate(fokus = ar == senaste_ar)
  ar_farg <- stats::setNames(c(rep(RD_GRA, length(unique(df$ar)) - 1), RD_MARKERING), sort(unique(df$ar)))
  forra <- as.character(as.integer(senaste_ar) - 1)
  if (forra %in% names(ar_farg)) ar_farg[forra] <- "#0e5a4c"
  p <- ggplot(df, aes(man, varde, colour = ar, group = ar)) +
    geom_line(aes(linewidth = fokus)) +
    geom_point_interactive(aes(tooltip = tooltip, data_id = paste(ar, man)), size = 1.6, alpha = 0.01) +
    scale_linewidth_manual(values = c(`TRUE` = 1.3, `FALSE` = 0.6), guide = "none") +
    scale_colour_manual(values = ar_farg) +
    scale_x_continuous(breaks = 1:12, labels = c("jan","feb","mar","apr","maj","jun","jul","aug","sep","okt","nov","dec")) +
    scale_y_continuous(labels = axel) +
    labs(title = namn, subtitle = med_urval("Per månad, ett år per linje", urval)) + tema_rd()
  girafe_rd(p, 4.2, 7.5)
}

# Jämförelse mellan regioner senaste månad (df: region, region_kod, varde)
bas_jamforelse <- function(df, vald_kod, namn, datum, ovriga_text = "Övriga", fmt = procent, axel = axel_procent, urval = NULL,
                           period = manad_text(datum)) {
  df <- df |> filter(is.finite(varde))
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |>
    mutate(roll = roll_av_region(region_kod, vald_kod),
           region = factor(region, levels = region[order(varde)]), tooltip = paste0(region, ": ", fmt(varde)))
  p <- ggplot(df, aes(varde, region, fill = roll)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = region_kod), width = 0.75) +
    roll_skala(df |> mutate(region = as.character(region)), vald_kod, ovriga_text) +
    scale_x_continuous(labels = axel, expand = expansion(mult = c(0, 0.05))) +
    labs(title = paste(namn, "– jämförelse"), subtitle = med_urval(period, urval)) +
    tema_rd() + theme(panel.grid.major.x = element_line(colour = "#e6e6e6"), panel.grid.major.y = element_blank())
  girafe_rd(p, max(3.2, 0.2 * nrow(df) + 1.4), 5.2)
}

# ---- Självförsörjning (årsdata) ----

# Andel självförsörjande över tid för valt område, länet och riket (df: region_kod, region, ar, andel_sjalvf)
sjalvf_utveckling <- function(df, vald_kod, urval = NULL) {
  df <- df |> filter(is.finite(andel_sjalvf))
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(roll = roll_av_region(region_kod, vald_kod),
                     tooltip = paste0(region, "\n", ar, ": ", procent(andel_sjalvf)))
  p <- ggplot(df, aes(ar, andel_sjalvf, colour = roll, group = region_kod)) +
    geom_line(aes(linewidth = roll == "vald")) +
    geom_point_interactive(aes(tooltip = tooltip, data_id = paste(region_kod, ar)), size = 1.8) +
    scale_linewidth_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.7), guide = "none") +
    roll_skala(df, vald_kod, typ = "colour") +
    scale_x_continuous(breaks = scales::breaks_width(2)) +
    scale_y_continuous(labels = axel_procent) +
    labs(title = "Utveckling jämfört med länet och riket", subtitle = med_urval("Andel självförsörjande", urval)) + tema_rd()
  girafe_rd(p, 3.6, 7)
}

# Jämförelse mellan grupper (kvinnor/män eller inrikes/utrikes födda) för valt område (df: ar, grupp, andel_sjalvf)
sjalvf_grupper <- function(df, omrade, urval = NULL, titel = "Kvinnor och män") {
  df <- df |> filter(is.finite(andel_sjalvf))
  if (nrow(df) == 0) return(tom_diagram())
  niva <- unique(df$grupp)
  farger <- if (all(niva %in% names(KON_FARGER))) KON_FARGER else stats::setNames(c("#00577b", "#8edded")[seq_along(niva)], niva)
  df <- df |> mutate(grupp = factor(grupp, levels = niva), tooltip = paste0(versal(as.character(grupp)), "\n", ar, ": ", procent(andel_sjalvf)))
  p <- ggplot(df, aes(ar, andel_sjalvf, colour = grupp, group = grupp)) +
    geom_line(linewidth = 1) +
    geom_point_interactive(aes(tooltip = tooltip, data_id = paste(grupp, ar)), size = 1.8) +
    scale_colour_manual(values = farger, labels = versal) +
    scale_x_continuous(breaks = scales::breaks_width(2)) +
    scale_y_continuous(labels = axel_procent) +
    labs(title = paste(titel, omrade, sep = ", "), subtitle = med_urval("Andel självförsörjande", urval)) + tema_rd()
  girafe_rd(p, 4.2, 7)
}

# Befolkningen fördelad på självförsörjande, studerande/värnpliktiga och ej självförsörjande per år (df: ar, status, andel, antal)
SJALVF_STATUS <- c("Självförsörjande", "Studerande/värnpliktiga", "Ej självförsörjande")
SJALVF_FARGER <- c("Självförsörjande" = "#178571", "Studerande/värnpliktiga" = "#93cec1", "Ej självförsörjande" = "#d9776a")
sjalvf_fordelning <- function(df, omrade, urval = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(status = factor(status, levels = rev(SJALVF_STATUS)),
                     tooltip = paste0(status, "\n", ar, ": ", procent(andel), " (", tal(antal), " personer)"))
  p <- ggplot(df, aes(ar, andel, fill = status)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = paste(status, ar)), width = 0.8, colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = SJALVF_FARGER, breaks = SJALVF_STATUS) +
    scale_x_continuous(breaks = scales::breaks_width(2)) +
    scale_y_continuous(labels = \(x) procent(x, 0), expand = expansion(mult = c(0, 0))) +
    labs(title = paste("Befolkningen efter självförsörjning", omrade, sep = ", "), subtitle = med_urval("Andel av befolkningen per år", urval)) + tema_rd()
  girafe_rd(p, 3.6, 7)
}

# ---- Startsidan ----

# Ett enda staplat band: hela befolkningen i vald ålder uppdelad efter huvudsaklig sysselsättning, med en ram som visar
# vad som är arbetskraften och vad som är utanför den. df: status, antal, andel (andel av totalt).
start_band <- function(df, datum, omrade = NULL, urval = NULL) {
  if (nrow(df) == 0) return(tom_diagram())
  nivaer <- BAS_FORDELNING
  df <- df |> mutate(status = factor(status, levels = nivaer),
                     etikett = versal(as.character(status)),
                     tooltip = paste0(etikett, "\n", procent(andel), " (", tal(antal), " personer)"))
  df <- df[order(df$status), ]
  df$slut <- cumsum(df$andel); df$start <- df$slut - df$andel; df$mitt <- (df$start + df$slut) / 2
  arb <- sum(df$andel[df$status %in% c("sysselsatta", "arbetslösa")])
  # Profilfärger: gröna nyanser för arbetskraften, blå för dem som står utanför, så att gränsen syns på färgen
  farger <- c(sysselsatta = "#178571", arbetslösa = "#93cec1", studerande = "#8edded", pensionärer = "#158daf",
              sjuka = "#00577b", övriga = "#969696")
  ljus <- c("arbetslösa", "studerande")
  ram <- data.frame(x0 = c(0, arb), x1 = c(arb, 1), txt = c("Arbetskraften", "Utanför\narbetskraften"), hj = c(0.5, 1))
  ram$x <- ifelse(ram$hj == 1, ram$x1, (ram$x0 + ram$x1) / 2)
  p <- ggplot(df) +
    geom_rect_interactive(aes(xmin = start, xmax = slut, ymin = 0, ymax = 1, fill = status, tooltip = tooltip, data_id = etikett),
                          colour = "white", linewidth = 0.8) +
    geom_text(aes(x = mitt, y = 0.5, label = ifelse(andel >= 0.04, procent(andel, 0), ""),
                  colour = ifelse(status %in% ljus, "dark", "light")), fontface = "bold", size = 3.8) +
    scale_colour_manual(values = c(dark = "#424242", light = "white"), guide = "none") +
    # Tydlig gräns: en lodrät linje genom bandet och upp mellan de två rubrikerna
    geom_segment(aes(x = arb, xend = arb, y = -0.08, yend = 1.75), colour = "#424242", linewidth = 0.9, linetype = "22", inherit.aes = FALSE) +
    geom_segment(data = ram, aes(x = x0 + 0.003, xend = x1 - 0.003, y = 1.12, yend = 1.12), colour = "#424242", linewidth = 0.8, inherit.aes = FALSE) +
    geom_text(data = ram, aes(x = x, hjust = hj, y = 1.2, label = txt), colour = "#424242", fontface = "bold", size = 3.8, vjust = 0, lineheight = 0.9, inherit.aes = FALSE) +
    scale_fill_manual(values = farger, breaks = nivaer, labels = versal(nivaer)) +
    scale_x_continuous(expand = expansion(mult = c(0.005, 0.005))) +
    scale_y_continuous(limits = c(-0.1, 1.75)) +
    labs(title = paste(c("Befolkningen efter huvudsaklig sysselsättning", omrade), collapse = ", "),
         subtitle = med_urval(manad_text(datum), urval)) +
    tema_rd() + theme(axis.text = element_blank(), panel.grid = element_blank(), legend.position = "bottom") +
    guides(fill = guide_legend(nrow = 1))
  girafe_rd(p, 2.5, 10)
}
