## Globala inställningar för Shinyappen: arbetskraftspotential

# Ladda nödvändiga paket
library(shiny)
library(shinyjs)
library(shinyWidgets)
library(DT)
library(ggiraph)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(rdshinyappar)

telemetry <- skapa_telemetry("arbetskraftspotential")

# Felmeddelanden: på servern visas inga R-fel för användaren (sanitize = TRUE); felet skrivs ändå till appens logg
# (se Adminportalen, Driftstatus - Loggar). Lokalt i RStudio visas felen i klartext för att underlätta felsökning.
options(shiny.sanitize.errors = !interactive())

options(dplyr.summarise.inform = FALSE)

source("R/data.R", encoding = "UTF-8")
source("R/diagram.R", encoding = "UTF-8")
source("R/kort.R", encoding = "UTF-8")

# ---- Data ----
# All data hämtas från vår interna databas (oppna_data, schemat scb), se R/data.R för vilka tabeller.
# Lokal utveckling utan databasåtkomst: starta med miljövariabeln ARBETSKRAFT_TESTDATA=1 (syntetisk data).
if (identical(Sys.getenv("ARBETSKRAFT_TESTDATA"), "1")) {
  source("R/testdata.R", encoding = "UTF-8")
  hae_rad <- testdata_hae()
  bas_rad <- testdata_bas()
  sjalvf_rad <- testdata_sjalvf()
} else {
  hae_rad <- lasa_tabell("helarsekvivalenter")
  bas_rad <- lasa_tabell("bas_manad")
  sjalvf_rad <- lasa_tabell("sjalvforsorjning")
}

hae <- bered_hae(hae_rad)
bas <- bered_bas(bas_rad)
sjalvf <- bered_sjalvf(sjalvf_rad)
rm(hae_rad, bas_rad, sjalvf_rad)

OMRADEN <- bygg_omraden(bas, hae)
OMRADE_STANDARD <- "20"
