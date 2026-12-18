#' Utforska och sök bland datahämtningsfunktionerna (RStudio-addin)
#'
#' Öppnar ett eget, större fönster ovanpå RStudio där man kan söka bland paketets `hamta_*()`-
#' funktioner, läsa hjälptexten för en vald funktion, fylla i parametrar, hämta data och
#' förhandsgranska resultatet i en tabell, skriva det till fil (Excel eller CSV), eller kopiera
#' motsvarande R-kod till urklipp. Nås enklast via RStudios Addins-meny ("Utforska datakatalog").
#'
#' Bygger på samma generiska sök- och parameterformulärslogik som
#' `rddiagramkatalog::diagramkatalog_utforska()` (delad via `rdverktyg::utforska_*()`-funktionerna) -
#' se dess hjälptext för hur parameterformuläret, listrutorna och hjälptextvisningen fungerar.
#' Skillnaden mot diagramgadgeten: förhandsvisningen är en datatabell (funktionerna returnerar
#' tibbles, inte diagram), och "Skriv till fil" skriver den hämtade datan direkt i stället för att
#' köra om funktionsanropet med en skriv-parameter.
#'
#' "Hämta data" kör det valda anropet och visar resultatet i tabellen. Ger funktionen inte en
#' data.frame/tibble visas ett felmeddelande i stället - gadgeten kan bara förhandsgranska och
#' skriva tabelldata.
#'
#' "Skriv till fil" skriver det senast hämtade resultatet (måste vara oförändrat sedan "Hämta data"
#' - annars visas ett felmeddelande) till `Mapp`, som **Excel (.xlsx)** eller **CSV** (valet
#' `Filformat`). Excel klarar bara 1 048 576 rader per blad - är resultatet större, eller saknas
#' paketet `writexl`, skrivs CSV i stället automatiskt, med en förklarande notis.
#'
#' Kräver `shiny`, `miniUI` och `DT` (`install.packages(c("shiny", "miniUI", "DT"))`), som bara är
#' valfria beroenden till paketet eftersom de bara behövs för den här interaktiva funktionen.
#'
#' @return Ingenting (anropas interaktivt).
#' @export
hamtadata_utforska <- function() {
  if (!requireNamespace("shiny", quietly = TRUE) ||
      !requireNamespace("miniUI", quietly = TRUE) ||
      !requireNamespace("DT", quietly = TRUE)) {
    stop(
      "Paketen 'shiny', 'miniUI' och 'DT' krävs för hamtadata_utforska().\n",
      "Installera med: install.packages(c(\"shiny\", \"miniUI\", \"DT\"))",
      call. = FALSE
    )
  }

  index <- rdverktyg::utforska_index_cached("rdhamtadata", "^hamta_")

  # Knappstorlek - miniTitleBarButton() ger bara "btn-sm" (Bootstrap har ingen mindre
  # standardstorlek), så en liten extra stil krymper dem ytterligare utan att texten blir oläsbar.
  knappstil <- "padding: 3px 10px; font-size: 12px;"
  litenknapp <- function(input_id, etikett, farg) {
    shiny::tagAppendAttributes(
      miniUI::miniTitleBarButton(input_id, etikett, primary = farg),
      style = knappstil
    )
  }

  ui <- miniUI::miniPage(
    # Scrollar automatiskt ner till tabellen när den är klar - annars kan den hamna utom synhåll
    # under ett långt parameterformulär i den scrollbara högerrutan.
    shiny::tags$script(shiny::HTML(
      "Shiny.addCustomMessageHandler('rdhamtadata_scrolla_till_tabell', function(id) {
         var el = document.getElementById(id);
         if (el) { el.scrollIntoView({behavior: 'smooth', block: 'start'}); }
       });"
    )),
    miniUI::gadgetTitleBar(
      "Datakatalog",
      right = shiny::div(
        litenknapp("hjalp", "Visa hjälp", "info"),
        litenknapp("hamta", "Hämta data", TRUE),
        litenknapp("skriv_fil", "Skriv till fil", "success"),
        litenknapp("kopiera", "Kopiera kod", TRUE)
      )
    ),
    miniUI::miniContentPanel(
      shiny::fillRow(
        flex = c(2, 3),
        shiny::div(
          style = "padding: 10px; overflow-y: auto; height: 100%; border-right: 1px solid #ddd;",
          shiny::textInput("sok", "Sök", placeholder = "t.ex. pendling"),
          shiny::uiOutput("funktionslista")
        ),
        shiny::div(
          style = "padding: 10px; overflow-y: auto; height: 100%;",
          shiny::uiOutput("parameterformular"),
          shiny::hr(),
          shiny::fluidRow(
            shiny::column(7, shiny::radioButtons(
              "filformat", "Filformat vid \"Skriv till fil\"",
              choices = c("Excel (.xlsx)" = "xlsx", "CSV" = "csv"), selected = "xlsx", inline = TRUE
            )),
            shiny::column(5, shiny::textInput("utmapp", "Mapp"))
          ),
          DT::DTOutput("forhandsvisning")
        )
      )
    )
  )

  server <- function(input, output, session) {
    traffar <- shiny::reactive({
      if (is.null(input$sok) || nchar(input$sok) == 0) return(index$funktion)
      index$funktion[grepl(input$sok, index$sokbar_text, ignore.case = TRUE)]
    })

    output$funktionslista <- shiny::renderUI({
      val <- traffar()
      if (length(val) == 0) {
        return(shiny::em("Ingen träff."))
      }
      shiny::radioButtons("vald_funktion", NULL, choices = val, selected = val[1])
    })

    vald_fn <- shiny::reactive({
      shiny::req(input$vald_funktion)
      input$vald_funktion
    })

    vald_args <- shiny::reactive({
      args <- formals(get(vald_fn(), envir = asNamespace("rdhamtadata")))
      args[!names(args) %in% "..."]
    })

    # Listrutornas värden (match.arg, regioner och SCB-värden). Slås upp när funktionen väljs; ett
    # fel här ger bara textrutor som tidigare.
    listrutor <- shiny::reactive({
      fn <- vald_fn()
      shiny::withProgress(
        message = "Hämtar värden till listrutorna...", value = 0.5,
        tryCatch(rdverktyg::utforska_listrutor("rdhamtadata", fn), error = function(e) list())
      )
    })

    output$parameterformular <- shiny::renderUI({
      args <- vald_args()
      spec <- listrutor()
      shiny::tagList(
        shiny::h4(vald_fn()),
        lapply(names(args), function(namn) rdverktyg::utforska_inputfalt(namn, args[[namn]], spec[[namn]]))
      )
    })

    bygg_anrop <- function() {
      args <- vald_args()
      spec <- listrutor()
      if (length(args) == 0) return(paste0(vald_fn(), "()"))
      argument_text <- vapply(names(args), function(namn) {
        varde <- input[[paste0("param_", namn)]]
        paste0(namn, " = ", rdverktyg::utforska_kodtext(args[[namn]], varde, spec[[namn]]))
      }, character(1))
      paste0(vald_fn(), "(\n  ", paste(argument_text, collapse = ",\n  "), "\n)")
    }

    # Det senast hämtade resultatet (kod + data), så "Skriv till fil" kan skriva exakt det som
    # förhandsgranskas i stället för att hämta om det - och vägra skriva om parametrarna ändrats
    # sedan dess.
    senaste <- NULL

    shiny::observeEvent(input$hamta, {
      kod <- bygg_anrop()
      output$forhandsvisning <- DT::renderDT({
        notis_id <- shiny::showNotification("Hämtar data...", duration = NULL, type = "message")
        on.exit({
          shiny::removeNotification(notis_id)
          session$sendCustomMessage("rdhamtadata_scrolla_till_tabell", "forhandsvisning")
        }, add = TRUE)

        resultat <- tryCatch(eval(parse(text = kod)), error = function(e) {
          shiny::showNotification(paste("Fel:", conditionMessage(e)), type = "error", duration = NULL)
          NULL
        })
        if (is.null(resultat)) {
          senaste <<- NULL
          return(NULL)
        }
        if (!is.data.frame(resultat)) {
          shiny::showNotification(
            "Funktionen gav inte en data.frame/tibble - kan inte förhandsgranskas eller skrivas till fil.",
            type = "error", duration = NULL
          )
          senaste <<- NULL
          return(NULL)
        }
        senaste <<- list(kod = kod, resultat = resultat)
        DT::datatable(
          resultat,
          caption = paste0(nrow(resultat), " rader, ", ncol(resultat), " kolumner"),
          options = list(pageLength = 10, scrollX = TRUE),
          rownames = FALSE
        )
      })
    })

    shiny::observeEvent(input$skriv_fil, {
      if (is.null(senaste) || !identical(senaste$kod, bygg_anrop())) {
        shiny::showNotification(
          "Hämta data (knappen \"Hämta data\") innan du skriver till fil - annars vet jag inte vad som ska skrivas.",
          type = "error", duration = NULL
        )
        return()
      }
      if (!nzchar(input$utmapp) || !dir.exists(input$utmapp)) {
        shiny::showNotification("Ange en mapp som finns, i fältet Mapp.", type = "error", duration = NULL)
        return()
      }

      resultat <- senaste$resultat
      filformat_vald <- input$filformat
      max_excelrader <- 1048575L  # 1 048 576 rader per blad i xlsx, minus rubrikraden

      if (identical(filformat_vald, "xlsx") && nrow(resultat) > max_excelrader) {
        shiny::showNotification(
          paste0("Resultatet har ", nrow(resultat), " rader - fler än Excel klarar per blad (",
                 max_excelrader, "). Skriver CSV i stället."),
          type = "warning", duration = 10
        )
        filformat_vald <- "csv"
      }
      if (identical(filformat_vald, "xlsx") && !requireNamespace("writexl", quietly = TRUE)) {
        shiny::showNotification(
          "Paketet 'writexl' saknas - skriver CSV i stället. Installera med install.packages(\"writexl\") för Excel.",
          type = "warning", duration = 10
        )
        filformat_vald <- "csv"
      }

      filnamn <- paste0(vald_fn(), "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", filformat_vald)
      fil <- file.path(input$utmapp, filnamn)

      ok <- tryCatch({
        if (identical(filformat_vald, "xlsx")) {
          writexl::write_xlsx(resultat, fil)
        } else {
          readr::write_csv(resultat, fil)
        }
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Fel vid skrivning:", conditionMessage(e)), type = "error", duration = NULL)
        FALSE
      })
      if (ok) {
        shiny::showNotification(paste0("Skrivet: ", fil), type = "message", duration = 7)
      }
    })

    shiny::observeEvent(input$hjalp, {
      # Visas i en egen modal i stället för RStudios Hjälp-ruta - den ligger i RStudios huvudfönster,
      # som hamnar bakom gadgetens eget dialogfönster (dialogViewer()) och syns då inte.
      shiny::showModal(shiny::modalDialog(
        title = vald_fn(),
        shiny::tags$pre(
          style = "white-space: pre-wrap; font-family: monospace; font-size: 12px;",
          shiny::HTML(rdverktyg::utforska_funktion_hjalptext_html("rdhamtadata", vald_fn()))
        ),
        size = "l",
        easyClose = TRUE,
        footer = shiny::modalButton("Cancel")
      ))
    })

    shiny::observeEvent(input$kopiera, rdverktyg::utforska_kopiera_kod(bygg_anrop()))
    shiny::observeEvent(input$done, shiny::stopApp())
  }

  # dialogViewer() (ett separat fönster) - samma som rddiagramkatalog::diagramkatalog_utforska(),
  # så att gadgetens titelrad/knapprad och Cancel-knapp ligger i ett eget fönster i stället för att
  # klämmas in i RStudios Viewer-flik.
  shiny::runGadget(ui, server, viewer = shiny::dialogViewer("Datakatalog", width = 1100, height = 750))
}
