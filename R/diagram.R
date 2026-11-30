# Diagram (ggplot2 + ggiraph). Varje funktion tar färdigberedd data och returnerar ett girafe-objekt.

RD_FARGER <- c("#178571", "#93cec1", "#0e5a4c", "#8edded", "#158daf", "#00577b", "#969696", "#db3747")
RD_MARKERING <- "#158daf"
RD_GRA <- "#c9d1d6"

tema_rd <- function() {
  theme_minimal(base_size = 12) +
    theme(legend.position = "bottom", legend.title = element_blank(),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          axis.title = element_blank(), plot.title = element_text(face = "bold", size = 13),
          plot.subtitle = element_text(colour = "#6c757d"))
}

# bredd: diagrammets bredd i svg-enheter. Välj ungefär kolumnbredden (7 för en bred, 5 för en smal kolumn) så att
# texten får samma storlek i alla diagram.
girafe_rd <- function(p, hojd = 4.2, bredd = 7) {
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

# Årtal på axeln, månad och år när serien är kortare än två år
datumaxel <- function(datum) {
  kort <- as.numeric(diff(range(datum))) < 730
  scale_x_date(date_labels = if (kort) "%b %Y" else "%Y", date_breaks = if (kort) "2 months" else waiver(),
               expand = expansion(mult = c(0.01, 0.02)))
}

# ---- Helårsekvivalenter ----

# Staplat område: helårsekvivalenter per ersättningstyp över tid (df: datum, tabellinnehåll, value)
hae_utveckling <- function(df, titel) {
  if (nrow(df) == 0) return(tom_diagram())
  senaste <- df |> filter(datum == max(datum)) |> arrange(desc(value))
  df <- df |> mutate(tabellinnehåll = factor(tabellinnehåll, levels = rev(senaste$tabellinnehåll)))
  p <- ggplot(df, aes(datum, value, fill = tabellinnehåll)) +
    geom_area_interactive(aes(tooltip = tabellinnehåll, data_id = tabellinnehåll), colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = RD_FARGER, breaks = levels(df$tabellinnehåll) |> rev()) +
    scale_y_continuous(labels = \(x) tal(x), expand = expansion(mult = c(0, 0.05))) +
    datumaxel(df$datum) + labs(title = titel, subtitle = "Helårsekvivalenter per månad") + tema_rd() +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
  girafe_rd(p, 4.6, 7.5)
}

# Andel av befolkningen över tid, vald region jämfört med Dalarna och riket (df: region, datum, andel)
hae_andel_tid <- function(df, vald_region) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(tooltip = paste0(region, "\n", manad_text(datum), ": ", procent(andel)))
  ordning <- unique(c(vald_region, "Dalarnas län", "Riket"))
  df <- df |> mutate(region = factor(region, levels = ordning))
  p <- ggplot(df, aes(datum, andel, colour = region, group = region)) +
    geom_line(linewidth = 0.9) +
    geom_point_interactive(aes(tooltip = tooltip, data_id = paste(region, datum)), size = 1.4, alpha = 0.01) +
    scale_colour_manual(values = stats::setNames(RD_FARGER[seq_along(ordning)], ordning)) +
    scale_y_continuous(labels = axel_procent, limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
    datumaxel(df$datum) + labs(title = "Andel av befolkningen", subtitle = "Helårsekvivalenter i procent av befolkningen") + tema_rd()
  girafe_rd(p, 4.6, 5.2)
}

# Rankning av Dalarnas kommuner (df: region, region_kod, andel). Vald region markeras.
hae_rankning <- function(df, vald_kod, datum) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |>
    mutate(typ = ifelse(region_kod == vald_kod, "Vald", ifelse(region_kod %in% c("00", "20"), "Referens", "Övriga")),
           region = factor(region, levels = region[order(andel)]),
           tooltip = paste0(region, ": ", procent(andel)))
  p <- ggplot(df, aes(andel, region, fill = typ)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = region_kod), width = 0.75) +
    scale_fill_manual(values = c("Vald" = RD_MARKERING, "Referens" = "#0e5a4c", "Övriga" = RD_GRA), guide = "none") +
    scale_x_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.05))) +
    labs(title = "Jämförelse mellan kommuner", subtitle = paste("Andel av befolkningen,", manad_text(datum))) +
    tema_rd() + theme(panel.grid.major.x = element_line(colour = "#e6e6e6"), panel.grid.major.y = element_blank())
  girafe_rd(p, 5.2, 12)
}

# ---- BAS ----

# Fördelning av befolkningen på status, senaste månad (df: status, andel, foregaende, antal)
bas_fordelning <- function(df, datum) {
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(status = versal(status), status = factor(status, levels = status[order(andel)]),
                     tooltip = paste0(status, "\n", procent(andel), " (", tal(antal), " personer)",
                                      ifelse(is.na(foregaende), "", paste0("\nFöregående år: ", procent(foregaende)))))
  p <- ggplot(df, aes(andel, status)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = status), fill = RD_FARGER[1], width = 0.7) +
    geom_text(aes(label = procent(andel)), hjust = -0.1, size = 3.6) +
    scale_x_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Befolkningen efter huvudsaklig sysselsättning", subtitle = manad_text(datum)) +
    tema_rd() + theme(panel.grid.major.y = element_blank())
  girafe_rd(p, 3.6, 5.2)
}

# Andelar över tid, staplat till 100 % (df: datum, status, andel)
bas_tid <- function(df) {
  if (nrow(df) < 2) return(tom_diagram("För kort tidsserie för valt urval"))
  df <- df |> mutate(status = factor(versal(status),
                                     levels = versal(rev(BAS_FORDELNING))))
  p <- ggplot(df, aes(datum, andel, fill = status)) +
    geom_area_interactive(aes(tooltip = status, data_id = status), colour = "white", linewidth = 0.2) +
    scale_fill_manual(values = RD_FARGER, breaks = versal(BAS_FORDELNING)) +
    scale_y_continuous(labels = \(x) procent(x, 0), expand = expansion(mult = c(0, 0))) +
    datumaxel(df$datum) + labs(title = "Utveckling över tid", subtitle = "Andel av befolkningen per månad") + tema_rd() +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
  girafe_rd(p, 4.2, 7.5)
}

# Månadsserie per år (jämför samma månad olika år). df: datum, varde
bas_sasong <- function(df, namn) {
  df <- df |> filter(is.finite(varde))
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |> mutate(ar = format(datum, "%Y"), man = as.integer(format(datum, "%m")),
                     tooltip = paste0(manad_text(datum), ": ", procent(varde)))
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
    scale_y_continuous(labels = axel_procent) +
    labs(title = namn, subtitle = "Per månad, ett år per linje") + tema_rd()
  girafe_rd(p, 4.2, 7.5)
}

# Jämförelse mellan regioner senaste månad (df: region, region_kod, varde)
bas_jamforelse <- function(df, vald_kod, namn, datum) {
  df <- df |> filter(is.finite(varde))
  if (nrow(df) == 0) return(tom_diagram())
  df <- df |>
    mutate(typ = ifelse(region_kod == vald_kod, "Vald", ifelse(region_kod %in% c("00", "20"), "Referens", "Övriga")),
           region = factor(region, levels = region[order(varde)]), tooltip = paste0(region, ": ", procent(varde)))
  p <- ggplot(df, aes(varde, region, fill = typ)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = region_kod), width = 0.75) +
    scale_fill_manual(values = c("Vald" = RD_MARKERING, "Referens" = "#0e5a4c", "Övriga" = RD_GRA), guide = "none") +
    scale_x_continuous(labels = axel_procent, expand = expansion(mult = c(0, 0.05))) +
    labs(title = paste(namn, "– jämförelse"), subtitle = manad_text(datum)) +
    tema_rd() + theme(panel.grid.major.x = element_line(colour = "#e6e6e6"), panel.grid.major.y = element_blank())
  girafe_rd(p, max(3.2, 0.2 * nrow(df) + 1.4), 5.2)
}
