source('global.R')

APP_BESKRIVNING <- 'En rapport med fokus på individer som står utanför arbetsmarknaden i Dalarna, vare sig de tillhör arbetskraften eller står utanför även denna.'

APP_TITEL <- 'Arbetskraftspotential'

# Kontroller ovanför diagrammen på en flik
kontrollrad <- function(...) div(class = "rd-kontroller", ...)

# Nyckeltalskort
nyckeltal <- function(id) uiOutput(id, class = "rd-nyckeltal")

shinyUI(
  fluidPage(
    title = APP_TITEL,  # webbläsarflikens rubrik
    tags$head(
      tags$link(rel = 'icon', type = 'image/x-icon', href = 'favicon.ico'),
      tags$link(rel = 'stylesheet', type = 'text/css', href = 'regiondalarna_ruf.css'),
      tags$link(rel = 'stylesheet', type = 'text/css', href = 'app.css'),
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

      tabPanel('Försörjning',
        h3('Försörjning med sociala ersättningar och bidrag'),
        p(class = "rd-ingress",
          'Helårsekvivalenter: antalet personer 20–66 år som försörjs med sociala ersättningar och bidrag, omräknat till heltidsmotsvarigheter. ',
          'Dalarnas län är summerat från kommunerna.'),
        uiOutput("hae_meddelande"),
        conditionalPanel("output.hae_finns",
          kontrollrad(
            radioButtons("hae_kon", "Kön", c("Totalt" = "totalt", "Kvinnor" = "kvinnor", "Män" = "män"), inline = TRUE),
            radioButtons("hae_alder", "Ålder", c("20–64 år" = "20–64 år", "20–65 år" = "20–65 år", "20–66 år" = "20–66 år"), inline = TRUE)
          ),
          nyckeltal("hae_nyckeltal"),
          fluidRow(
            column(7, girafeOutput("hae_utveckling")),
            column(5, girafeOutput("hae_andel_tid"))
          ),
          fluidRow(column(12, girafeOutput("hae_rankning")))
        )
      ),

      tabPanel('Arbetsmarknadsstatus',
        h3('Befolkningens arbetsmarknadsstatus (BAS)'),
        p(class = "rd-ingress",
          'Befolkningen 20–66 år efter huvudsaklig sysselsättning. Statistiken är preliminär. ',
          'Den visar hur stor del som är sysselsatta, arbetslösa eller står utanför arbetskraften (studerande, pensionärer, sjuka och övriga).'),
        kontrollrad(
          radioButtons("bas_kon", "Kön", c("Totalt" = "totalt", "Kvinnor" = "kvinnor", "Män" = "män"), inline = TRUE),
          radioButtons("bas_fodelse", "Födelseregion", c("Alla" = "alla", "Inrikes född" = "inrikes född", "Utrikes född" = "utrikes född"), inline = TRUE),
          radioButtons("bas_alder", "Ålder", c("20–64 år" = "20–64 år", "20–66 år" = "20–66 år"), inline = TRUE)
        ),
        uiOutput("bas_alder_info"),
        nyckeltal("bas_nyckeltal"),
        fluidRow(
          column(5, girafeOutput("bas_fordelning")),
          column(7, girafeOutput("bas_tid"))
        ),
        h4("Jämför mellan månader och områden"),
        kontrollrad(
          selectInput("bas_indikator", "Mått", choices = BAS_INDIKATORER, selected = "sysselsattningsgrad", width = "260px"),
          radioButtons("bas_jamfor_niva", "Jämför", c("Län" = "lan", "Dalarnas kommuner" = "kommun"), inline = TRUE)
        ),
        fluidRow(
          column(7, girafeOutput("bas_sasong")),
          column(5, girafeOutput("bas_jamforelse"))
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
          'Åldersgruppen 20–64 år finns från 2014, 20–65 år från 2023 och 20–66 år från 2026, eftersom pensionsåldern har höjts.'),
        h4('Befolkningens arbetsmarknadsstatus (BAS)'),
        p('Källa: SCB, ', tags$em('Befolkningens arbetsmarknadsstatus (BAS), preliminär statistik per månad'),
          '. Varje person i åldern 20–66 år placeras i en grupp: sysselsatta, arbetslösa, studerande, pensionärer, sjuka eller övriga. ',
          'Arbetskraften är sysselsatta och arbetslösa. Sysselsättningsgrad, arbetslöshet och arbetskraftsdeltagande ',
          'beräknas i appen från antalen, så att de stämmer även när kön eller födelseregion läggs ihop.'),
        p('För åldersgruppen 20–66 år finns historik före 2026 bara för sysselsatta och totalt. Övriga grupper finns för den åldersgruppen från januari 2026. ',
          'Välj 20–64 år för att följa alla grupper över hela perioden.'),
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
