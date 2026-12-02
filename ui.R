source('global.R')

# Versionsstämpla css-filerna (ändringstid) så att webbläsaren inte visar en gammal cachad fil efter en uppdatering
css_med_version <- function(fil) {
  v <- tryCatch(as.integer(file.mtime(file.path('www', fil))), error = function(e) NA_integer_)
  if (is.na(v)) fil else paste0(fil, '?v=', v)
}

APP_BESKRIVNING <- 'En rapport med fokus på individer som står utanför arbetsmarknaden i Dalarna, vare sig de tillhör arbetskraften eller står utanför även denna.'

APP_TITEL <- 'Arbetskraftspotential'

# Filterfält ovanför innehållet på en flik: ett smalt fält med knappgrupper (en rad på bred skärm)
kontrollrad <- function(...) div(class = "rd-filterfalt", ...)
filtergrupp <- function(id, rubrik, val) {
  div(class = "rd-filtergrupp",
      span(class = "rd-filterrubrik", rubrik),
      shinyWidgets::radioGroupButtons(id, label = NULL, choices = val, selected = unname(val[1]), size = "sm"))
}

# Nedladdningsknapp, högerställd i filterfältet
nedladdning <- function(id) div(class = "rd-filtergrupp rd-filtergrupp--hoger", downloadButton(id, "Ladda ner data (Excel)", class = "btn-sm"))

# Nyckeltalskort
nyckeltal <- function(id) uiOutput(id, class = "rd-nyckeltal")

shinyUI(
  fluidPage(
    title = APP_TITEL,  # webbläsarflikens rubrik
    tags$head(
      tags$link(rel = 'icon', type = 'image/x-icon', href = 'favicon.ico'),
      tags$link(rel = 'stylesheet', type = 'text/css', href = css_med_version('regiondalarna_ruf.css')),
      tags$link(rel = 'stylesheet', type = 'text/css', href = css_med_version('app.css')),
      rdshinyappar::telemetri_ui(telemetry),

      # Kom ihåg senast valda område i webbläsaren (localStorage, ingen cookie). Det sparade värdet läses innan
      # Shiny startar och skickas till servern som input$omrade_sparat när sessionen kopplats upp.
      tags$script(HTML(
        "(function() {",
        "  var NYCKEL = 'arbetskraftspotential_valt_omrade', sparat = null;",
        "  try { sparat = window.localStorage.getItem(NYCKEL); } catch (e) {}",
        "  $(document).on('shiny:connected', function() {",
        "    var sel = document.getElementById('omrade');",
        "    if (sparat && sel && sel.selectize) sel.selectize.setValue(sparat);",
        "    Shiny.setInputValue('omrade_sparat', sparat || '');",
        "  });",
        "  $(document).on('shiny:inputchanged', function(ev) {",
        "    if (ev.name === 'omrade' && ev.value) { try { window.localStorage.setItem(NYCKEL, ev.value); } catch (e) {} }",
        "  });",
        "})();"
      ))
    ),

    # ---- Header (matchar .rd-header i regiondalarna_ruf.css) --------------
    tags$div(
      class = 'rd-header',
      tags$div(class = 'rd-header__title', APP_TITEL),
      div(
        class = "rd-header__lan",
        tags$label(`for` = "omrade", "Område:"),
        selectInput("omrade", label = NULL, choices = OMRADEN$val, selected = OMRADE_STANDARD, width = "230px")
      ),
      tags$a(
        class  = 'rd-header__right',
        href   = 'https://www.regiondalarna.se',
        target = '_blank',
        tags$img(src = 'logo_liggande_fri_vit.png', alt = 'Region Dalarna')
      )
    ),

    # ---- Innehåll ---------------------------------------------------------
    tabsetPanel(
      id = 'flikval',
      selected = 'Översikt',

      tabPanel('Översikt',
        uiOutput("start_rubrik"),
        uiOutput("start_ingress"),
        div(class = "rd-start__band", girafeOutput("start_band")),
        h4("Vilka grupper vill du veta mer om?"),
        uiOutput("start_kort"),
        p(class = "rd-saknas rd-saknas--info",
          "Tre flikar går på djupet: ", tags$strong("Arbetsmarknadsstatus"), " (vilka som arbetar, är arbetslösa eller står utanför), ",
          tags$strong("Självförsörjning"), " (vilka som klarar sin egen försörjning) och ", tags$strong("Ersättningar och bidrag"),
          " (vilka som försörjs av sociala ersättningar och bidrag). Välj område uppe till höger.")
      ),

      tabPanel('Ersättningar och bidrag',
        uiOutput("hae_meddelande"),
        conditionalPanel("output.hae_finns",
          kontrollrad(
            filtergrupp("hae_kon", "Kön", c("Totalt" = "totalt", "Kvinnor" = "kvinnor", "Män" = "män")),
            filtergrupp("hae_alder", "Ålder", c("20–64 år" = "20–64 år", "20–65 år" = "20–65 år", "20–66 år" = "20–66 år")),
            nedladdning("hae_ladda")
          ),
          nyckeltal("hae_nyckeltal"),
          h4("Utveckling jämfört med länet och riket"),
          girafeOutput("hae_grupper_tid"),
          fluidRow(
            column(7,
                   kontrollrad(filtergrupp("hae_detalj", "Visa", c("Huvudgrupper" = "grupper", "Alla ersättningar" = "alla"))),
                   girafeOutput("hae_sammansattning")),
            column(5, girafeOutput("hae_kon_diagram"))
          ),
          h4("Jämförelse mellan kommuner"),
          kontrollrad(
            filtergrupp("hae_rank_grupp", "Visa", c("Totalt" = "Totalt", "Ohälsa" = "Ohälsa", "Arbetslöshet" = "Arbetslöshet", "Ekonomiskt bistånd" = "Ekonomiskt bistånd"))
          ),
          girafeOutput("hae_rankning")
        )
      ),

      tabPanel('Arbetsmarknadsstatus',
        kontrollrad(
          filtergrupp("bas_kon", "Kön", c("Totalt" = "totalt", "Kvinnor" = "kvinnor", "Män" = "män")),
          filtergrupp("bas_fodelse", "Födelseregion", c("Alla" = "alla", "Inrikes född" = "inrikes född", "Utrikes född" = "utrikes född")),
          filtergrupp("bas_alder", "Ålder", c("20–64 år" = "20–64 år", "20–66 år" = "20–66 år")),
          nedladdning("bas_ladda")
        ),
        uiOutput("bas_alder_info"),
        nyckeltal("bas_nyckeltal"),
        fluidRow(
          column(5,
                 kontrollrad(filtergrupp("bas_fordelning_vy", "Visa", c("Totalt" = "totalt", "Könsuppdelat" = "kon", "Inrikes/utrikes födda" = "fodelse"))),
                 girafeOutput("bas_fordelning")),
          column(7, girafeOutput("bas_tid"))
        ),
        h4("Jämför mellan månader och områden"),
        kontrollrad(
          div(class = "rd-filtergrupp",
              span(class = "rd-filterrubrik", "Mått"),
              selectInput("bas_indikator", label = NULL, choices = BAS_INDIKATORER, selected = "sysselsattningsgrad", width = "250px")),
          filtergrupp("bas_jamfor_niva", "Jämför", c("Län" = "lan", "Dalarnas kommuner" = "kommun"))
        ),
        uiOutput("bas_indikator_info"),
        fluidRow(
          column(7, girafeOutput("bas_sasong")),
          column(5, girafeOutput("bas_jamforelse"))
        )
      ),

      tabPanel('Självförsörjning',
        kontrollrad(
          filtergrupp("sjalvf_kon", "Kön", c("Totalt" = "totalt", "Kvinnor" = "kvinnor", "Män" = "män")),
          filtergrupp("sjalvf_fodelse", "Födelseregion", c("Alla" = "alla", "Inrikes född" = "inrikes född", "Utrikes född" = "utrikes född")),
          filtergrupp("sjalvf_alder", "Ålder", c("20–64 år" = "20–64 år", "20–65 år" = "20–65 år")),
          nedladdning("sjalvf_ladda")
        ),
        nyckeltal("sjalvf_nyckeltal"),
        fluidRow(
          column(6, girafeOutput("sjalvf_utveckling")),
          column(6, girafeOutput("sjalvf_fordelning"))
        ),
        h4("Jämför grupper och områden"),
        fluidRow(
          column(6,
                 kontrollrad(filtergrupp("sjalvf_grupp", "Jämför", c("Kvinnor och män" = "kon", "Inrikes och utrikes födda" = "fodelse"))),
                 girafeOutput("sjalvf_grupper")),
          column(6,
                 kontrollrad(filtergrupp("sjalvf_jamfor_niva", "Jämför", c("Län" = "lan", "Dalarnas kommuner" = "kommun"))),
                 girafeOutput("sjalvf_jamforelse"))
        )
      ),

      tabPanel('Om statistiken',
        h3('Om statistiken'),
        h4('Helårsekvivalenter'),
        p('Källa: SCB, ',
          tags$em('Helårsekvivalenter, personer 20–66 år, som försörjs med sociala ersättningar och bidrag'),
          '. En helårsekvivalent motsvarar en person som under ett helt år försörjs av ersättningen på heltid. ',
          'Ersättningarna är sjukpenning, sjuk- och aktivitetsersättning, arbetslöshetsersättning, arbetsmarknadsåtgärder, ',
          'ekonomiskt bistånd och etableringsersättning. Andel av befolkningen beräknas som summan av helårsekvivalenterna delat med folkmängden.'),
        p('SCB redovisar inte län i tabellen. Dalarnas län är därför summerat från kommunerna. ',
          'Åldersgruppen 20–64 år finns från 2014, 20–65 år från 2023 och 20–66 år från 2026, eftersom pensionsåldern har höjts. Siffror för 20–65 år kan därför avvika från publiceringar som använder den åldersgruppen. Ersättningarna är sammanförda i tre grupper: ohälsa (sjukpenning, sjuk- och aktivitetsersättning), arbetslöshet (arbetslöshetsersättning, arbetsmarknadsåtgärder och etableringsersättning) och ekonomiskt bistånd.'),
        h4('Befolkningens arbetsmarknadsstatus (BAS)'),
        p('Källa: SCB, ', tags$em('Befolkningens arbetsmarknadsstatus (BAS), preliminär statistik per månad'),
          '. Varje person i åldern 20–66 år placeras i en grupp: sysselsatta, arbetslösa, studerande, pensionärer, sjuka eller övriga. ',
          'Arbetskraften är sysselsatta och arbetslösa. Sysselsättningsgrad, arbetslöshet och arbetskraftsdeltagande ',
          'beräknas i rapporten från antalen, så att de stämmer även när kön eller födelseregion läggs ihop.'),
        p('För åldersgruppen 20–66 år finns historik före 2026 bara för sysselsatta och totalt. Övriga grupper finns för den åldersgruppen från januari 2026. ',
          'Välj 20–64 år för att följa alla grupper över hela perioden.'),
        h4('Självförsörjning'),
        p('Källa: SCB, ', tags$em('Självförsörjning efter region (inkl. RegSO), kön, ålder och födelseregion'),
          '. Personer som var folkbokförda hela året och som är 20–64 eller 20–65 år delas in efter om de försörjer sig själva. ',
          'Som självförsörjande räknas den som har en självförsörjningsgrundande inkomst på minst tre inkomstbasbelopp under året. ',
          'Heltidsstuderande och värnpliktiga med lägre inkomst redovisas som en egen grupp och räknas inte som ej självförsörjande.'),
        p('Statistiken är årsdata och släpar efter månadsstatistiken i flikarna Ersättningar och bidrag och Arbetsmarknadsstatus. ',
          'SCB slumpar små tal för att skydda enskilda personer, så delarna summerar inte alltid exakt till totalen. ',
          'Andelarna är beräknade i rapporten från antalen.'),
        h4('Uppdatering'),
        p('Data hämtas från Region Dalarnas databas, som uppdateras från SCB.')
      )
    ),

    # ---- Footer (matchar .rd-footer i regiondalarna_ruf.css) --------------
    tags$div(
      class = 'rd-footer',
      'Samhällsanalys, Region Dalarna · ',
      tags$a(
        href = 'mailto:samhallsanalys@regiondalarna.se',
        'samhallsanalys@regiondalarna.se'
      )
    )
  )
)
