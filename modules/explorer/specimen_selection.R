################################################################################
### Specimen selection features

# Codes used in targetClass / backgroundClass (order = legend order)
SURFACE_CODES    <- c("AD", "AB", "LF")
BACKGROUND_CODES <- c("B", "P")

# UI
specimen_selection_ui <- function(id) {
  ns <- NS(id)
  bslib::accordion(
    id = ns("collapse"),
    open = NULL,
    multiple = FALSE,
    bslib::accordion_panel(title = "Specimen metadata",
                           id = "specimen_info",
                           uiOutput(ns("specimen_table"))
                           ),
    
    bslib::accordion_panel(title = "Spectra profile",
                           id = "spectra_profile",
                           uiOutput(ns("spectra_legend")),
                           plotlyOutput(ns("spectra_plot"))
                           ),
    bslib::accordion_panel(title = "Specimen image",
                           id = "specimen_image",
                           uiOutput(ns("specimen_image"))
                           )
  )
}

# Server
specimen_selection_server <- function(id, click_id, metadata, spectra_compiled) {
  moduleServer(id, function(input, output, session) {
    
    # Normalize metadata to a reactive data.frame
    md <- reactive({
      if (shiny::is.reactive(metadata)) metadata() else metadata
    })
    
    # Rows for the clicked specimen(s)
    clicked_points <- reactive({
      req(click_id())
      dplyr::filter(md(), specimenKey %in% click_id())
    })
    
    # Table
    output$specimen_table <- renderUI({
      rows <- clicked_points()
      req(nrow(rows) > 0)
      row <- dplyr::slice(dplyr::arrange(rows, coordinateDisplay), 1)

      get_val <- function(x) {
        if (is.null(x) || length(x) == 0) NA_character_ else as.character(x[[1]])
      }

      gbif_id <- get_val(row$gbifID)
      gbif_cell <- if (!is.na(gbif_id)) {
        tags$a(href = paste0("https://www.gbif.org/occurrence/", gbif_id),
               target = "_blank", style = "color: #0d6efd;", gbif_id)
      } else {
        NA_character_
      }

      fields <- list(
        gbifID          = gbif_cell,
        institutionName = get_val(row$institutionName),
        institutionCode = get_val(row$institutionCode),
        class           = get_val(row$class),
        order           = get_val(row$order),
        family          = get_val(row$family),
        genus           = get_val(row$genus),
        species         = get_val(row$species),
        year            = get_val(row$year),
        recordedBy      = get_val(row$recordedBy)
      )

      # Red points without GBIF record: information from the IHerbSpec metadata
      if (row$coordinateDisplay == "herbarium" && is.na(gbif_id)) {
        fields <- list(
          specimenId      = get_val(row$specimenId),
          scientificName  = get_val(row$scientificName),
          herbariumCode   = get_val(row$institutionCode),
          institutionName = get_val(row$institutionName)
        )
      }

      table_rows <- lapply(names(fields), function(nm) {
        tags$tr(tags$td(tags$strong(nm)), tags$td(fields[[nm]]))
      })

      tags$table(
        class = "table table-striped table-bordered table-sm",
        style = "width: 100%; font-size: 0.85em;",
        tags$tbody(table_rows)
      )
    })
    
    # Spectra legend: only the surfaces/backgrounds present in the selection
    output$spectra_legend <- renderUI({
      rows <- clicked_points()
      req(nrow(rows) > 0)

      legend_item <- function(label, border) {
        tags$span(
          style = "display: inline-flex; align-items: center; gap: 5px;",
          tags$span(style = paste0("display: inline-block; width: 26px; border-top: ", border, ";")),
          label
        )
      }
      legend_group <- function(title, values, codes, labels, borders) {
        present <- codes[codes %in% values]
        if (length(present) == 0) return(NULL)
        c(list(tags$span(style = "font-weight: 600;", paste0(title, ":"))),
          unname(Map(legend_item, labels[present], borders[present])))
      }

      surface <- legend_group("Surface", rows$targetClass, SURFACE_CODES,
                              c(AD = "Adaxial", AB = "Abaxial", LF = "Leaf surface"),
                              c(AD = "2px solid #666", AB = "2px dotted #666", LF = "2px dashed #666"))
      background <- legend_group("Background", rows$backgroundClass, BACKGROUND_CODES,
                                 c(B = "Black", P = "Paper"),
                                 c(B = "2px solid #000", P = "2px solid #7f7f7f"))
      req(length(surface) > 0 || length(background) > 0)

      separator <- if (length(surface) > 0 && length(background) > 0) {
        list(tags$span(style = "color: #ccc; padding: 0 2px;", "|"))
      }

      tags$div(
        style = "display: flex; flex-wrap: wrap; gap: 14px; font-size: 0.78em; color: #444; margin-bottom: 6px; align-items: center;",
        c(surface, separator, background)
      )
    })

    # Spectra
    output$spectra_plot <- plotly::renderPlotly({
      rows <- clicked_points()
      shiny::validate(shiny::need(nrow(rows) > 0, "Select a specimen to view spectra."))
      filename_selection <- rows$filename
      
      meta_small <- rows %>%
        dplyr::select(filename, targetClass, backgroundClass) %>%
        dplyr::mutate(
          ttc = factor(targetClass, levels = SURFACE_CODES),
          bg  = factor(backgroundClass, levels = BACKGROUND_CODES)
        )
      
      # Subset spectra and pivot to long
      spectra <- dplyr::filter(spectra_compiled, filename %in% filename_selection)
      
      spectra_long <- tidyr::pivot_longer(
        data = spectra,
        cols = -filename,
        names_to = "wavelength",
        values_to = "reflectance",
        names_transform = list(wavelength = as.numeric)
      ) %>%
        dplyr::left_join(meta_small, by = "filename")
      
      ymax <- suppressWarnings(max(spectra_long$reflectance, na.rm = TRUE))
      yaxis_opts <- if (is.finite(ymax) && ymax <= 1) {
        list(title = "Reflectance",
             range = c(0, 1),
             showgrid = TRUE,
             zeroline = FALSE,
             linecolor = "grey30",
             linewidth = 0.5,
             ticks = "outside",
             mirror = T)
      } else {
        list(title = "Reflectance",
             autorange = TRUE,
             showgrid = TRUE,
             zeroline = FALSE,
             linecolor = "grey30",
             linewidth = 0.5,
             ticks = "outside",
             mirror = T)
      }

      plotly::plot_ly(data = spectra_long,
                      x = ~wavelength,
                      y = ~reflectance,
                      split = ~filename,
                      color = ~bg, colors = c(B = "black", P = "grey50"),
                      linetype = ~ttc,
                      linetypes = c(AD = "solid", AB = "dot", LF = "dash"),
                      type = "scatter",
                      mode = "lines",
                      text = ~paste0("File: ", filename,
                                     "<br>Tissue: ", targetClass,
                                     "<br>Background: ", backgroundClass
                                     ),
                      hoverinfo = "text+x+y") %>%
        plotly::layout(showlegend = FALSE,
                       xaxis = list(title = 'Wavelength (nm)',
                                    showgrid = TRUE,
                                    linecolor = "grey30",
                                    linewidth = 0.5,
                                    mirror = T,
                                    ticks = "outside"),
                       yaxis = yaxis_opts,
                       hovermode = "closest",
                       autosize = TRUE,
                       margin = list(l = 60, r = 10, b = 50, t = 40, pad = 4)
                       ) %>%
        plotly::config(displayModeBar = TRUE, displaylogo = FALSE)
    })
    
    # Image
    output$specimen_image <- shiny::renderUI({
      rows <- clicked_points()
      shiny::validate(shiny::need(nrow(rows) > 0, "Select a specimen to view the image."))
      
      ref <- rows$references[[1]]
      if (is.null(ref) || is.na(ref) || !nzchar(ref)) {
        return(shiny::div("No image available."))
      }
      
      m <- regexpr("https?://[^\\s,;|]+", ref, perl = TRUE)
      url <- if (m[1] != -1) regmatches(ref, m)[[1]] else NA_character_
      if (is.na(url)) return(shiny::div("No image URL found."))
      
      shiny::tags$div(
        style = "text-align:center;",
        shiny::tags$a(
          href = url, target = "_blank", rel = "noopener",
          shiny::tags$img(
            src = url, alt = "Specimen image (thumbnail)",
            style = paste(
              "max-width: 200%; max-height: 480px; object-fit: contain;",
              "border: 1px solid #ddd; border-radius: 4px; padding: 2px;"
            )
          )
        ),
        shiny::tags$div(
          style = "font-size: 0.85em; margin-top: 6px;",
          "Click the image to open full-size in a new tab."
        )
      )
    })
  })
}