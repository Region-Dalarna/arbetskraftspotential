# Dataläsning och beredning. All data hämtas från vår interna databas (oppna_data, schemat scb).
# Tabellerna fylls av dataförsörjningsskripten scb.helarsekvivalenter (TAB1386), scb.bas_manad (TAB6260) och
# scb.sjalvforsorjning (TAB6766).

manad_till_datum <- function(x) as.Date(paste0(substr(x, 1, 4), "-", substr(x, 6, 7), "-01"))

lasa_tabell <- function(tabell) {
  tbl(shiny_uppkoppling_las("oppna_data"), dbplyr::in_schema("scb", tabell)) |> collect()
}

# Ersättningar som ingår i Summa helårsekvivalenter. Folkmängd och Summa används för nyckeltal och andelar.
HAE_SUMMA    <- "Summa helårsekvivalenter"
HAE_FOLKMANGD <- "Folkmängd"
HAE_ANDEL_SCB <- "Andel av befolkningen"   # beräknas om i appen, så att andelen stämmer även när län summeras

# De sex ersättningarna grupperas i tre huvudgrupper (Finsam Dalarna använder samma indelning). Grupperingen görs på namnet,
# så att den fungerar även om SCB stavar om en ersättning något. Ersättningar som inte hör hemma i någon grupp blir "Övrigt".
HAE_GRUPPER <- c("Ohälsa", "Arbetslöshet", "Ekonomiskt bistånd")

hae_grupp <- function(x) {
  l <- tolower(x)
  g <- ifelse(grepl("sjuk", l), "Ohälsa",
       ifelse(grepl("arbetslöshet|arbetsmarknads|etablering", l), "Arbetslöshet",
       ifelse(grepl("bistånd", l), "Ekonomiskt bistånd", "Övrigt")))
  ifelse(l %in% tolower(c(HAE_SUMMA, HAE_FOLKMANGD)), NA_character_, g)
}

# Helårsekvivalenter: lägg till datum, Dalarnas län (summerat från kommunerna, SCB har inga län i tabellen)
# och kön "totalt" (män + kvinnor).
bered_hae <- function(df) {
  df <- df |>
    filter(kön %in% c("män", "kvinnor"), tabellinnehåll != HAE_ANDEL_SCB) |>
    mutate(datum = manad_till_datum(månad))

  dalarna_lan <- df |>
    filter(nchar(region_kod) == 4, startsWith(region_kod, "20")) |>
    group_by(kön, åldersgrupp, tabellinnehåll, månad, datum) |>
    summarise(value = sum(value), .groups = "drop") |>
    mutate(region_kod = "20", region = "Dalarnas län")

  df <- bind_rows(df, dalarna_lan)

  totalt <- df |>
    group_by(region_kod, region, åldersgrupp, tabellinnehåll, månad, datum) |>
    summarise(value = sum(value), .groups = "drop") |>
    mutate(kön = "totalt")

  bind_rows(df, totalt) |> mutate(grupp = hae_grupp(tabellinnehåll))
}

# BAS: korta namn på innehållen (antalen), datum. Kön och födelseregion summeras i appen efter val.
BAS_INNEHALL <- c(
  "antal sysselsatta"                                = "sysselsatta",
  "antal arbetslösa"                                 = "arbetslösa",
  "antal sysselsatta och arbetslösa (arbetskraften)" = "arbetskraften",
  "antal studerande"                                 = "studerande",
  "antal pensionärer"                                = "pensionärer",
  "antal sjuka"                                      = "sjuka",
  "antal övriga"                                     = "övriga",
  "antal totalt"                                     = "totalt"
)

bered_bas <- function(df) {
  df |>
    mutate(innehall = unname(BAS_INNEHALL[tabellinnehåll]), datum = manad_till_datum(månad)) |>
    filter(!is.na(innehall)) |>
    select(region_kod, region, kön, ålder, födelseregion, innehall, datum, value)
}

# Områdesväljaren: riket, län och Dalarnas kommuner. Bygger på regionerna i BAS (som har flest).
bygg_omraden <- function(bas, hae) {
  reg <- bas |> distinct(region_kod, region)
  reg_hae <- unique(c("00", hae$region_kod))
  val <- function(x) stats::setNames(x$region_kod, x$region)
  lan <- reg |> filter(nchar(region_kod) == 2, region_kod != "00") |> arrange(region)
  kom <- reg |> filter(nchar(region_kod) == 4, startsWith(region_kod, "20")) |> arrange(region)
  list(
    val = c(list("Riket" = c("Riket" = "00"),
                 "Län" = val(lan),
                 "Dalarnas kommuner" = val(kom))),
    namn = stats::setNames(c(reg$region), reg$region_kod),
    hae_koder = reg_hae
  )
}

# ---- BAS: antal -> andelar ----

BAS_INDIKATORER <- c(
  "Sysselsättningsgrad"         = "sysselsattningsgrad",
  "Arbetslöshet"                = "arbetsloshet",
  "Arbetskraftsdeltagande"      = "arbetskraftsdeltagande",
  "Andel studerande"            = "andel_studerande",
  "Andel pensionärer"           = "andel_pensionarer",
  "Andel sjuka"                 = "andel_sjuka",
  "Andel övriga"                = "andel_ovriga",
  "Andel utanför arbetskraften" = "andel_utanfor",
  "Ej sysselsatta per 100 sysselsatta" = "ekonomisk_forsorjningskvot"
)

# Kvoten (tidigare kallad ekonomisk försörjningskvot) är antal ej sysselsatta per 100 sysselsatta, alltså inte en procentandel
BAS_KVOT <- "ekonomisk_forsorjningskvot"

# Fördelningen av befolkningen (andelar av totalt) som visas i staplar och i tidsserien
BAS_FORDELNING <- c("sysselsatta", "arbetslösa", "studerande", "pensionärer", "sjuka", "övriga")

# Summerar antalen över valda rader (kön/födelseregion) och beräknar kvoter från antalen.
# Kvoterna kan inte summeras, därför beräknas de alltid här.
bas_bred <- function(df) {
  df |>
    group_by(across(any_of(c("region_kod", "region", "datum", "innehall")))) |>
    summarise(value = sum(value), .groups = "drop") |>
    tidyr::pivot_wider(names_from = innehall, values_from = value) |>
    (\(w) { for (k in setdiff(unname(BAS_INNEHALL), names(w))) w[[k]] <- NA_real_; w })() |>
    mutate(
      sysselsattningsgrad    = sysselsatta / totalt,
      arbetsloshet           = arbetslösa / arbetskraften,
      arbetskraftsdeltagande = arbetskraften / totalt,
      andel_studerande       = studerande / totalt,
      andel_pensionarer      = pensionärer / totalt,
      andel_sjuka            = sjuka / totalt,
      andel_ovriga           = övriga / totalt,
      andel_utanfor          = (studerande + pensionärer + sjuka + övriga) / totalt,
      ekonomisk_forsorjningskvot = 100 * (totalt - sysselsatta) / sysselsatta
    ) |>
    arrange(datum)
}

# Senaste månad där indikatorn finns
senaste_datum <- function(df, kol) {
  d <- df$datum[is.finite(df[[kol]])]
  if (length(d) == 0) NA else max(d)
}

kvot_text <- function(x) formatC(x, format = "f", digits = 1, decimal.mark = ",")
procent <- function(x, dec = 1) paste0(formatC(100 * x, format = "f", digits = dec, decimal.mark = ",", big.mark = " "), " %")
tal     <- function(x) formatC(round(x), format = "d", big.mark = " ")
manad_text <- function(d) paste(c("januari","februari","mars","april","maj","juni","juli","augusti","september","oktober","november","december")[as.integer(format(d, "%m"))], format(d, "%Y"))

# ---- Självförsörjning (årsdata, TAB6766) ----

SJALVF_INNEHALL <- c(
  "Antal personer totalt"          = "totalt",
  "Antal självförsörjande"         = "sjalvforsorjande",
  "Antal ej självförsörjande"      = "ej_sjalvforsorjande",
  "Antal studerande/värnpliktiga"  = "studerande"
)
SJALVF_KON <- c("män och kvinnor totalt" = "totalt", "män" = "män", "kvinnor" = "kvinnor")
SJALVF_FODELSE <- c("samtliga födelseregioner" = "alla", "inrikes född" = "inrikes född", "utrikes född" = "utrikes född")

# Antal per år. Andelarna beräknas om i appen från antalen (SCB:s andelar används inte). datum = 1 januari det året.
bered_sjalvf <- function(df) {
  df |>
    mutate(innehall = unname(SJALVF_INNEHALL[tabellinnehåll]), kön = unname(SJALVF_KON[kön]),
           födelseregion = unname(SJALVF_FODELSE[födelseregion]), ar = as.integer(år),
           datum = as.Date(paste0(år, "-01-01"))) |>
    filter(!is.na(innehall), !is.na(kön), !is.na(födelseregion)) |>
    select(region_kod, region, kön, ålder, födelseregion, innehall, ar, datum, value)
}

# Bred form med andelar. SCB döljer/slumpar små tal, så delarna summerar inte alltid exakt till totalen.
sjalvf_bred <- function(df) {
  w <- df |>
    group_by(across(any_of(c("region_kod", "region", "ar", "datum", "innehall")))) |>
    summarise(value = sum(value), .groups = "drop") |>
    tidyr::pivot_wider(names_from = innehall, values_from = value)
  for (k in setdiff(unname(SJALVF_INNEHALL), names(w))) w[[k]] <- NA_real_
  w |>
    mutate(andel_sjalvf = sjalvforsorjande / totalt, andel_ej = ej_sjalvforsorjande / totalt,
           andel_studerande = studerande / totalt) |>
    arrange(datum)
}
