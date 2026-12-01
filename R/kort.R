# Nyckeltalskort med jämförelse (valt område, länet, riket) och en liten linje (sparkline) över de senaste månaderna.

# Liten SVG-linje. serier: namngiven lista (vald, lan, riket) med numeriska vektorer av samma längd (NA tillåtet).
# Alla serier delar y-skala, så att nivåskillnaden mellan områdena syns.
sparkline_svg <- function(serier, bredd = 240, hojd = 46, marg = 4) {
  serier <- serier[vapply(serier, \(x) any(is.finite(x)), logical(1))]
  if (length(serier) == 0) return(NULL)
  alla <- unlist(serier); alla <- alla[is.finite(alla)]
  lo <- min(alla); hi <- max(alla); if (hi == lo) { lo <- lo - 1; hi <- hi + 1 }
  n <- max(lengths(serier))
  x <- marg + (seq_len(n) - 1) / max(n - 1, 1) * (bredd - 2 * marg)
  y <- function(v) hojd - marg - (v - lo) / (hi - lo) * (hojd - 2 * marg)
  linje <- function(v, roll, bredd_linje) {
    ok <- is.finite(v)
    if (sum(ok) < 2) return("")
    pts <- paste0(round(x[ok], 1), ",", round(y(v[ok]), 1), collapse = " ")
    paste0('<polyline points="', pts, '" fill="none" stroke="', ROLL_FARGER[[roll]], '" stroke-width="', bredd_linje,
           '" stroke-linejoin="round" stroke-linecap="round"/>')
  }
  ordning <- intersect(c("riket", "lan", "vald"), names(serier))   # valt område ritas överst
  delar <- vapply(ordning, \(r) linje(serier[[r]], r, if (r == "vald") 2 else 1.3), character(1))
  v <- serier[["vald"]]
  prick <- ""
  if (!is.null(v) && any(is.finite(v))) {
    i <- max(which(is.finite(v)))
    prick <- paste0('<circle cx="', round(x[i], 1), '" cy="', round(y(v[i]), 1), '" r="3" fill="', ROLL_FARGER[["vald"]], '"/>')
  }
  HTML(paste0('<svg class="rd-spark" viewBox="0 0 ', bredd, ' ', hojd, '" preserveAspectRatio="none" role="img">',
              paste(delar, collapse = ""), prick, '</svg>'))
}

# jamforelse: data.frame med roll, namn, text. spark: lista med serier, start, slut.
kort_html <- function(rubrik, period, varde, delta = NULL, info = NULL, jamforelse = NULL, spark = NULL, underrad = NULL) {
  div(class = "rd-kort",
    div(class = "rd-kort__topp",
        span(class = "rd-kort__rubrik", rubrik),
        if (!is.null(info)) span(class = "rd-kort__info", title = info, "ⓘ")),
    div(class = "rd-kort__period", period),
    div(class = "rd-kort__varde", varde),
    if (!is.null(underrad)) div(class = "rd-kort__under", underrad),
    if (!is.null(delta)) div(class = "rd-kort__delta", delta),
    if (!is.null(jamforelse) && nrow(jamforelse) > 0)
      div(class = "rd-kort__jmf",
          lapply(seq_len(nrow(jamforelse)), \(i)
            div(class = "rd-kort__jmf-rad",
                span(class = "rd-kort__prick", style = paste0("background:", ROLL_FARGER[[jamforelse$roll[i]]])),
                span(class = "rd-kort__jmf-namn", jamforelse$namn[i]),
                span(class = "rd-kort__jmf-varde", jamforelse$text[i])))),
    if (!is.null(spark)) {
      s <- sparkline_svg(spark$serier)
      if (!is.null(s)) div(class = "rd-kort__spark", s,
                           div(class = "rd-kort__spark-axel", span(spark$start), span(spark$slut)))
    }
  )
}

# Klickbart kort på startsidan. Hela kortet är en länk (action-button) som byter flik. farg = kortets vänsterkant.
start_kort_html <- function(id, rubrik, varde, andel, forklaring, period, info = NULL, farg = "#158daf", lank = "Se mer") {
  tags$a(id = id, href = "#", class = "action-button rd-startkort", style = paste0("border-left-color:", farg, ";"),
    div(class = "rd-kort__topp",
        span(class = "rd-kort__rubrik", rubrik),
        if (!is.null(info)) span(class = "rd-kort__info", title = info, "ⓘ")),
    div(class = "rd-kort__period", period),
    div(class = "rd-kort__varde", varde),
    div(class = "rd-kort__under", andel),
    div(class = "rd-startkort__forklaring", forklaring),
    div(class = "rd-startkort__lank", paste(lank, "→"))
  )
}
