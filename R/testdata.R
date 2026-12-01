# Syntetisk testdata (endast för lokal utveckling: starta med ARBETSKRAFT_TESTDATA=1).
# Samma kolumner som tabellerna scb.helarsekvivalenter och scb.bas_manad. Värdena är påhittade.

testdata_regioner <- function() {
  kom <- c("2021"="Vansbro","2023"="Malung-Sälen","2026"="Gagnef","2029"="Leksand","2031"="Rättvik","2034"="Orsa",
           "2039"="Älvdalen","2061"="Smedjebacken","2062"="Mora","2080"="Falun","2081"="Borlänge","2082"="Säter",
           "2083"="Hedemora","2084"="Avesta","2085"="Ludvika")
  lan <- c("01"="Stockholms län","03"="Uppsala län","04"="Södermanlands län","05"="Östergötlands län","06"="Jönköpings län",
           "07"="Kronobergs län","08"="Kalmar län","09"="Gotlands län","10"="Blekinge län","12"="Skåne län","13"="Hallands län",
           "14"="Västra Götalands län","17"="Värmlands län","18"="Örebro län","19"="Västmanlands län","20"="Dalarnas län",
           "21"="Gävleborgs län","22"="Västernorrlands län","23"="Jämtlands län","24"="Västerbottens län","25"="Norrbottens län")
  list(kom = kom, lan = lan)
}

testdata_bas <- function() {
  set.seed(1)
  r <- testdata_regioner()
  regioner <- tibble::tibble(region_kod = c("00", names(r$lan), names(r$kom)), region = c("Riket", unname(r$lan), unname(r$kom)))
  manader <- sprintf("%dM%02d", rep(2020:2026, each = 12), rep(1:12, 7))
  manader <- manader[manader <= "2026M09"]
  grid <- tidyr::expand_grid(regioner, kön = c("män","kvinnor"), födelseregion = c("inrikes född","utrikes född"),
                             ålder = c("20–64 år","20–66 år"), månad = manader)
  andelar <- c(sysselsatta = .74, arbetslösa = .05, studerande = .06, pensionärer = .04, sjuka = .04, övriga = .07)
  rader <- purrr::imap(andelar, \(a, nm) {
    grid |> mutate(
      pop = ifelse(region_kod == "00", 3e6, ifelse(nchar(region_kod) == 2, 1e5, 2e4)) / 4 * ifelse(födelseregion == "utrikes född", .3, 1),
      tabellinnehåll = names(BAS_INNEHALL)[BAS_INNEHALL == nm] ,
      value = round(pop * a * (1 + .05 * sin(as.integer(substr(månad, 6, 7)) / 2) + runif(dplyr::n(), -.02, .02))))
  }) |> dplyr::bind_rows()
  # arbetskraften, totalt
  w <- rader |> dplyr::select(-tabellinnehåll, -pop) |> mutate(k = rep(names(andelar), each = nrow(grid)))
  ark <- rader |> mutate(g = rep(names(andelar), each = nrow(grid))) |>
    filter(g %in% c("sysselsatta", "arbetslösa")) |>
    group_by(region_kod, region, kön, födelseregion, ålder, månad) |> summarise(value = sum(value), .groups = "drop") |>
    mutate(tabellinnehåll = "antal sysselsatta och arbetslösa (arbetskraften)")
  tot <- rader |> group_by(region_kod, region, kön, födelseregion, ålder, månad) |> summarise(value = sum(value), .groups = "drop") |>
    mutate(tabellinnehåll = "antal totalt")
  out <- dplyr::bind_rows(rader |> select(-pop), ark, tot)
  # 20–66: bara sysselsatta/totalt före 2026M01, som i SCB:s tabell
  out |> filter(!(ålder == "20–66 år" & månad < "2026M01" & !tabellinnehåll %in% c("antal sysselsatta", "antal totalt"))) |>
    select(region_kod, region, kön, ålder, födelseregion, tabellinnehåll, månad, value)
}

testdata_hae <- function() {
  set.seed(2)
  r <- testdata_regioner()
  regioner <- tibble::tibble(region_kod = c("00", names(r$kom)), region = c("Riket", unname(r$kom)))
  manader <- sprintf("%dM%02d", rep(2014:2026, each = 12), rep(1:12, 13)); manader <- manader[manader <= "2026M06"]
  inn <- c("Sjukpenning" = .012, "Sjuk- och aktivitetsersättning" = .045, "Arbetslöshetsersättning" = .008,
           "Arbetsmarknadsåtgärder" = .014, "Ekonomiskt bistånd" = .015, "Etableringsersättning" = .004)
  grid <- tidyr::expand_grid(regioner, kön = c("män","kvinnor"), åldersgrupp = "20–64 år", månad = manader)
  grid <- bind_rows(grid, grid |> filter(månad >= "2023M01") |> mutate(åldersgrupp = "20–65 år"),
                    grid |> filter(månad >= "2026M01") |> mutate(åldersgrupp = "20–66 år"))
  grid <- grid |> mutate(pop = ifelse(region_kod == "00", 3e6, 1.5e4) / 2)
  rader <- purrr::imap(inn, \(a, nm) grid |> mutate(tabellinnehåll = nm,
    value = round(pop * a * (1 + runif(dplyr::n(), -.05, .05))))) |> dplyr::bind_rows()
  summa <- rader |> group_by(region_kod, region, kön, åldersgrupp, månad) |> summarise(value = sum(value), .groups = "drop") |>
    mutate(tabellinnehåll = HAE_SUMMA)
  fm <- grid |> transmute(region_kod, region, kön, åldersgrupp, månad, tabellinnehåll = HAE_FOLKMANGD, value = round(pop))
  an <- summa |> mutate(tabellinnehåll = HAE_ANDEL_SCB, value = 100 * value / fm$value[match(paste(region_kod, kön, åldersgrupp, månad), paste(fm$region_kod, fm$kön, fm$åldersgrupp, fm$månad))])
  dplyr::bind_rows(rader |> select(-pop), summa, fm, an)
}

testdata_sjalvf <- function() {
  set.seed(3)
  r <- testdata_regioner()
  regioner <- tibble::tibble(region_kod = c("00", names(r$lan), names(r$kom)), region = c("Riket", unname(r$lan), unname(r$kom)))
  grid <- tidyr::expand_grid(regioner, kön = names(SJALVF_KON), ålder = c("20–64 år", "20–65 år"),
                             födelseregion = names(SJALVF_FODELSE), år = as.character(2013:2024))
  grid <- grid |> mutate(
    pop = ifelse(region_kod == "00", 5e6, ifelse(nchar(region_kod) == 2, 1.5e5, 2.5e4)) *
      ifelse(kön == "män och kvinnor totalt", 1, .5) * ifelse(födelseregion == "utrikes född", .25, ifelse(födelseregion == "inrikes född", .75, 1)),
    sj = .80 - .03 * (födelseregion == "utrikes född") - .02 * (kön == "kvinnor") + .002 * (as.integer(år) - 2013) + runif(dplyr::n(), -.01, .01),
    stud = .07 + runif(dplyr::n(), -.005, .005))
  mk <- function(nm, v) grid |> transmute(region_kod, region, kön, ålder, födelseregion, tabellinnehåll = nm, år, value = round(v))
  dplyr::bind_rows(mk("Antal personer totalt", grid$pop), mk("Antal självförsörjande", grid$pop * grid$sj),
                   mk("Antal ej självförsörjande", grid$pop * (1 - grid$sj - grid$stud)),
                   mk("Antal studerande/värnpliktiga", grid$pop * grid$stud),
                   mk("Andel självförsörjande personer", 100 * grid$sj))
}
