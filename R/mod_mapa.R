# R/mod_mapa.R --------------------------------------------------------------
library(shiny)
library(htmltools)
library(DT)
library(sf)
library(dplyr)
library(leaflet)

mapa_ui <- function(id, show_hero = TRUE) {
  ns <- NS(id)
  
  css <- "
  .grow-map-scope{
    --map-accent: var(--grow-red, #ED2327);
    --map-navy:   var(--grow-navy, #17243e);
    --map-text:   #0f172a;
    --map-muted:  #64748b;

    /* Base responsiva: evita textos pequenos em Bootstrap 3 */
    font-size: clamp(14px, 0.25vw + 12px, 17px);;
    line-height: 1.45;
  }
  .grow-map-scope, .grow-map-scope *{ box-sizing: border-box; }
  .grow-map-scope .form-group{ margin-bottom: 0 !important; }
  .grow-map-scope .shiny-input-container{ width: 100%; }

  .grow-map-scope .map-hero{
    background: linear-gradient(120deg, var(--map-navy) 0%, #0a1b32 55%, #111827 100%);
    color: #fff;
    padding: 24px 28px;
    border-radius: 18px;
    box-shadow: 0 10px 26px rgba(0,0,0,0.15);
    margin-bottom: 18px;
  }
  .grow-map-scope .map-hero h2{
    margin: 0 0 8px 0;
    font-weight: 900;
    letter-spacing: .02em;
    font-size: 1.35em; /* era rem -> em (respeita font-size do container) */
  }
  .grow-map-scope .map-hero p{
    margin: 0;
    opacity: .95;
    font-size: 1.05em; /* era rem */
  }

  .grow-map-scope .map-filter-card{
    border-radius: 18px;
    background: #fff;
    padding: 18px 20px;
    box-shadow: 0 12px 30px rgba(15,23,42,0.08);
    border: 1px solid rgba(148,163,184,0.20);
    margin-bottom: 12px;

    display: grid;
    grid-template-columns: 320px 1fr;
    gap: 18px 24px;
    align-items: end;
  }

  .grow-map-scope .map-field-label{
    font-size: 0.86em; /* era rem */
    text-transform: uppercase;
    letter-spacing: .12em;
    color: #7b8690;
    margin-bottom: 10px;
    font-weight: 800;
  }

  .grow-map-scope .map-field{
    display:flex;
    flex-direction: column;
    min-width: 0;
  }

  .grow-map-scope .map-indicator-row{
    display:flex;
    align-items: center;
    gap: 12px;
    min-width: 0;
  }
  .grow-map-scope .map-indicator-row .map-select-wrap{
    flex: 1 1 auto;
    min-width: 0;
  }

  .grow-map-scope .map-select-wrap .selectize-control.single .selectize-input{
    min-height: 50px;
    padding: 13px 16px;
    border-radius: 14px;
    border: 1px solid rgba(148,163,184,0.45);
    box-shadow: 0 10px 18px rgba(15,23,42,0.06);
    font-size: 1.08em; /* era rem */
    color: var(--map-text);
  }
  .grow-map-scope .map-select-wrap .selectize-control.single .selectize-input input{
    font-size: 1.08em; /* era rem */
  }
  .grow-map-scope .map-select-wrap .selectize-dropdown .option{
    padding: 11px 12px;
    font-size: 1.05em; /* era rem */
  }

  .grow-map-scope .map-toggle-group .shiny-options-group{
    display: inline-flex;
    gap: 12px;
    align-items: center;
    min-height: 50px;
  }
  .grow-map-scope .map-toggle-group .radio{ margin: 0 !important; }
  .grow-map-scope .map-toggle-group label{ margin-bottom: 0; cursor:pointer; }
  .grow-map-scope .map-toggle-group input[type='radio']{ display:none; }

  .grow-map-scope .map-toggle-group label span{
    display:inline-block;
    border-radius: 999px;
    padding: 12px 20px;
    border: 1px solid rgba(148,163,184,0.55);
    background: #fff;
    font-size: 1.02em; /* era rem */
    color: #334155;
    box-shadow: 0 6px 14px rgba(0,0,0,0.10);
    line-height: 1;
    user-select: none;
  }
  .grow-map-scope .map-toggle-group label:hover span{ border-color: var(--map-accent); }
  .grow-map-scope .map-toggle-group input[type='radio']:checked + span{
    background: var(--map-accent);
    border-color: var(--map-accent);
    color: #fff;
    font-weight: 900;
  }

  .grow-map-scope .map-indicator-help{
    flex: 0 0 auto;
    display:inline-flex;
    align-items:center;
    justify-content:center;
    width: 38px;
    height: 38px;
    border-radius: 999px;
    border: 1px solid rgba(148,163,184,0.85);
    font-size: 18px;
    font-weight: 900;
    cursor: help;
    color: #0f172a;
    background: #fff;
    box-shadow: 0 10px 20px rgba(15,23,42,0.10);
    position: relative;
  }
  .grow-map-scope .map-indicator-help:hover{ background:#f3f4f6; }

  .grow-map-scope .map-indicator-help::after{
    content: attr(data-tooltip);
    position: absolute;
    bottom: 135%;
    right: 0;
    min-width: 280px;
    max-width: 420px;
    background: #fff;
    color: #111827;
    padding: 12px 14px;
    border-radius: 14px;
    box-shadow: 0 18px 44px rgba(15,23,42,0.22);
    border: 1px solid rgba(15,23,42,0.08);
    font-size: 0.98em; /* era rem */
    line-height: 1.45;
    opacity: 0;
    pointer-events: none;
    white-space: normal;
    z-index: 9999;
    transition: opacity .18s ease, transform .18s ease;
    transform: translateY(0);
  }
  .grow-map-scope .map-indicator-help::before{
    content:'';
    position:absolute;
    bottom:125%;
    right: 14px;
    border-width: 8px;
    border-style: solid;
    border-color: #fff transparent transparent transparent;
    opacity: 0;
    transition: opacity .18s ease;
  }
  .grow-map-scope .map-indicator-help:hover::after,
  .grow-map-scope .map-indicator-help:focus::after{
    opacity: 1;
    transform: translateY(-4px);
  }
  .grow-map-scope .map-indicator-help:hover::before,
  .grow-map-scope .map-indicator-help:focus::before{
    opacity: 1;
  }

  .grow-map-scope .map-card{
    border-radius: 20px;
    background: #fff;
    padding: 20px 24px;
    box-shadow: 0 18px 40px rgba(15,23,42,0.12);
    border: 1px solid rgba(148,163,184,0.18);
  }
  .grow-map-scope .map-card + .map-card{ margin-top: 16px; }

  .grow-map-scope .map-card-header{
    display:flex;
    align-items:flex-start;
    justify-content: space-between;
    gap: 12px;
    margin-bottom: 14px;
  }
  .grow-map-scope .map-card-title{
    display:flex;
    align-items:center;
    gap: 10px;
    font-size: 1.22em; /* era rem */
    font-weight: 900;
    color: var(--map-text);
    margin: 0;
  }
  .grow-map-scope .map-card-title i{
    font-size: 1em; /* era rem */
    padding: 8px;
    border-radius: 999px;
    background: linear-gradient(135deg, var(--map-accent), #f97316);
    color: #111827;
  }
  .grow-map-scope .map-card-subtitle{
    margin: 6px 0 0 0;
    font-size: 1.05em; /* era rem */
    color: var(--map-muted);
    line-height: 1.4;
  }

  /* botão de colapso/expansão */
  .grow-map-scope .map-card-collapse-btn{
    border: none;
    background: transparent;
    cursor: pointer;
    padding: 8px 12px;
    border-radius: 999px;
    color: #475569;
    align-self: flex-start;
    display:inline-flex;
    gap: 8px;
    align-items:center;
  }
  .grow-map-scope .map-card-collapse-btn:hover{
    background: rgba(148,163,184,0.16);
    color: #0f172a;
  }
  .grow-map-scope .map-card-collapse-btn i{
    transition: transform .18s ease;
  }
  /* quando colapsado, o Bootstrap adiciona .collapsed no botão */
  .grow-map-scope .map-card-collapse-btn.collapsed i{
    transform: rotate(180deg);
  }

  .grow-map-scope .map-panel{
    position: relative;
    min-height: 520px;
    border-radius: 16px;
    overflow: hidden;
  }
  .grow-map-scope .map-panel .leaflet-container{ background: #f8f9f7; }

  .grow-map-scope .map-toggle-floating{
    position:absolute;
    top: 12px;
    right: 16px;
    z-index: 500;
  }
  .grow-map-scope .map-pill-toggle{ cursor:pointer; display:inline-flex; align-items:center; }
  .grow-map-scope .map-pill-toggle input[type='checkbox']{ display:none; }
  .grow-map-scope .map-pill-toggle span{
    border-radius: 999px;
    padding: 12px 18px;
    border: 1px solid rgba(148,163,184,0.55);
    background: #fff;
    font-size: 1em; /* era rem */
    color: #334155;
    box-shadow: 0 6px 14px rgba(0,0,0,0.10);
    line-height: 1;
  }
  .grow-map-scope .map-pill-toggle input[type='checkbox']:checked + span{
    background: var(--map-accent);
    border-color: var(--map-accent);
    color: #fff;
    font-weight: 900;
  }

  .grow-map-scope .map-caption{
    margin-top: 12px;
    font-size: 1em; /* era rem */
    color: var(--map-muted);
  }
  .grow-map-scope .map-caption a{
    color: var(--map-text) !important;
    font-weight: 800;
    text-decoration: underline;
  }

  .grow-map-scope .map-table-title{
    font-size: 1.12em; /* era rem */
    font-weight: 900;
    color: #111827;
    margin-bottom: 8px;
  }
  .grow-map-scope .map-table-caption{
    font-size: 1.02em; /* era rem */
    color: var(--map-muted);
    margin-bottom: 14px;
    line-height: 1.45;
  }
  .grow-map-scope .map-table-wrapper{ width: 100%; }

  .grow-map-scope .dataTables_wrapper .dataTables_filter input{
    border-radius: 12px !important;
    border: 1px solid rgba(148,163,184,0.45) !important;
    padding: 10px 12px !important;
    font-size: 1em !important; /* era rem */
  }
  .grow-map-scope .dataTables_wrapper .dt-buttons .btn{
    border-radius: 12px !important;
    padding: 8px 12px !important;
    font-size: 0.98em !important; /* era rem */
  }

  @media (max-width: 991.98px){
    .grow-map-scope .map-filter-card{
      grid-template-columns: 1fr;
      align-items: stretch;
    }
  }
  @media (max-width: 767.98px){
    .grow-map-scope .map-panel{ min-height: 360px; }
    .grow-map-scope .map-panel .leaflet-container{ min-height: 360px; height: 360px !important; }
    .grow-map-scope .map-toggle-floating{ top: auto; bottom: 12px; right: 12px; }
    .grow-map-scope .map-table-wrapper{ overflow-x: auto; }
    .grow-map-scope .map-indicator-help::after{ min-width: 240px; max-width: 340px; }
  }
  @media (max-width: 575.98px){
    .grow-map-scope .map-panel{ min-height: 280px; }
    .grow-map-scope .map-panel .leaflet-container{ min-height: 280px; height: 280px !important; }
  }
  "
  
  js <- sprintf("
(function(){
  var collapseId = '%s';
  var tableId = '%s';

  // quando expandir a tabela, ajustar colunas do DataTables
  $(document).on('shown.bs.collapse', '#' + collapseId, function(){
    try{
      if($.fn.dataTable && $.fn.dataTable.isDataTable('#' + tableId)){
        $('#' + tableId).DataTable().columns.adjust();
      }
    }catch(e){}
  });
})();
", ns("tabela_collapse"), ns("tabela_mapa"))
  
  tagList(
    singleton(tags$head(tags$style(HTML(css)), tags$script(HTML(js)))),
    
    tags$div(
      class = "grow-map-scope",
      
      if (isTRUE(show_hero)) {
        tags$div(
          class = "map-hero",
          tags$h2("Mapa demográfico de la República Dominicana"),
          tags$p("Visualiza la división territorial por Región o Provincia. Selecciona indicadores y explora la tabla con highlights en el mapa.")
        )
      },
      
      # FILTROS
      tags$div(
        class = "map-filter-card",
        
        tags$div(
          class = "map-field map-toggle-group",
          tags$div(class = "map-field-label", "NIVEL TERRITORIAL"),
          radioButtons(
            inputId  = ns("nivel"),
            label    = NULL,
            choices  = list("Región" = "region", "Provincia" = "provincia"),
            selected = "region",
            inline   = TRUE
          )
        ),
        
        tags$div(
          class = "map-field map-indicator-group",
          uiOutput(ns("indicador_ui"))
        )
      ),
      
      # MAPA
      tags$div(
        class = "map-card",
        tags$div(
          class = "map-card-header",
          tags$div(
            tags$h2(class = "map-card-title", icon("map"), tags$span("Mapa estático por nivel territorial")),
            tags$p(class = "map-card-subtitle", "Usa los controles superiores para alternar el nivel territorial y el indicador.")
          )
        ),
        tags$div(
          class = "map-panel",
          leafletOutput(ns("mapa_estatico"), height = "520px"),
          tags$div(
            class = "map-toggle-floating",
            tags$label(
              class = "map-pill-toggle",
              tags$input(id = ns("mostrar_base"), type = "checkbox", checked = "checked"),
              tags$span("Mapa de fondo")
            )
          )
        ),
        tags$div(
          class = "map-caption",
          HTML("Fuente de los datos demográficos: <a href='https://redatam.one.gob.do/bindom/RpWebEngine.exe/Portal?BASE=ENH2024&amp;lang=esp' target='_blank' rel='noopener noreferrer'>redatam | ONE</a>.")
        )
      ),
      
      tags$div(style = "height: 16px;"),
      
      # TABELA (colapsável)
      tags$div(
        class = "map-card",
        tags$div(
          class = "map-card-header",
          tags$div(
            tags$h3(class = "map-card-title", icon("table"), tags$span("Tabla de indicadores por territorio")),
            tags$p(class = "map-card-subtitle", "Haz clic en uno o más territorios para resaltarlos en el mapa. Exporta si es necesario.")
          ),
          tags$button(
            type = "button",
            class = "map-card-collapse-btn",
            title = "Colapsar / Expandir tabla",
            `data-toggle` = "collapse",
            `data-target` = paste0("#", ns("tabela_collapse")),
            `aria-expanded` = "true",
            `aria-controls` = ns("tabela_collapse"),
            tags$span("Tabla"),
            icon("chevron-up")
          )
        ),
        
        # conteúdo colapsável
        tags$div(
          id = ns("tabela_collapse"),
          class = "collapse in",
          tags$div(
            id    = ns("tabela_body"),
            class = "map-table-wrapper",
            uiOutput(ns("tabela_title_ui")),
           # uiOutput(ns("tabela_caption_ui")),
            DTOutput(ns("tabela_mapa"))
          )
        )
      )
    )
  )
}

mapa_server <- function(id, adm1, adm2) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # wrappers: aceita sf direto ou reactive(sf)
    adm1_r <- if (inherits(adm1, "reactive")) adm1 else reactive(adm1)
    adm2_r <- if (inherits(adm2, "reactive")) adm2 else reactive(adm2)
    
    indicadores <- c(
      "Clasificación demográfica (tipología)" = "classificacao",
      "Población 50+ (%)"                    = "pct_pop_50m",
      "Población 60+ (%)"                    = "pct_pop_60m",
      "Población 50–64 años (%)"             = "pct_pop_50_64",
      "Población 65–74 años (%)"             = "pct_pop_65_74",
      "Razón de dependencia (total)"         = "razao_dependencia_geral",
      "Razón de dependencia joven"           = "razao_dependencia_jovem",
      "Razón de dependencia senil"           = "razao_dependencia_senil"
    )
    
    indicador_tipo <- c(
      classificacao           = "categ",
      pct_pop_50m             = "pct",
      pct_pop_60m             = "pct",
      pct_pop_50_64           = "pct",
      pct_pop_65_74           = "pct",
      razao_dependencia_geral = "taxa",
      razao_dependencia_jovem = "taxa",
      razao_dependencia_senil = "taxa"
    )
    
    indicador_desc <- c(
      classificacao = "Tipología demográfica del territorio según el grado de envejecimiento poblacional.",
      pct_pop_50m   = "Porcentaje de la población residente con 50 años o más (sobre el total).",
      pct_pop_60m   = "Porcentaje de la población residente con 60 años o más (sobre el total).",
      pct_pop_50_64 = "Porcentaje de la población residente de 50 a 64 años.",
      pct_pop_65_74 = "Porcentaje de la población residente de 65 a 74 años.",
      razao_dependencia_geral = "Razón de dependencia total (0–14 y 65+ / 15–64) * 100.",
      razao_dependencia_jovem = "Razón de dependencia joven (0–14 / 15–64) * 100.",
      razao_dependencia_senil = "Razón de dependencia senil (65+ / 15–64) * 100."
    )
    
    indicador_label <- function(cod) {
      nm <- names(indicadores)[indicadores == cod]
      if (length(nm) == 0) return(cod)
      nm[1]
    }
    
    # ---- shape reativo ----
    get_shape <- reactive({
      req(input$nivel)
      
      shp <- if (identical(input$nivel, "region")) adm1_r() else adm2_r()
      validate(need(!is.null(shp), "Shapes do mapa não encontrados. Forneça `adm1` e `adm2` (sf) ao chamar mapa_server()."))
      
      if (!inherits(shp, "sf")) shp <- sf::st_as_sf(shp)
      
      if (is.null(sf::st_geometry(shp))) {
        if ("geom" %in% names(shp)) {
          sf::st_geometry(shp) <- "geom"
        } else {
          geom_cols <- names(shp)[sapply(shp, function(x) inherits(x, "sfc"))]
          validate(need(length(geom_cols) > 0, "Objeto sf sem coluna de geometria definida."))
          sf::st_geometry(shp) <- geom_cols[1]
        }
      }
      shp
    })
    
    # ---- UI indicador (select + ?) ----
    output$indicador_ui <- renderUI({
      req(input$nivel)
      
      shp <- get_shape()
      valid_cols <- indicadores[indicadores %in% names(shp)]
      if (length(valid_cols) == 0) return(NULL)
      
      nivel_label <- if (identical(input$nivel, "region")) "Indicador (Región)" else "Indicador (Provincia)"
      
      tags$div(
        class = "map-field",
        tags$div(class = "map-field-label", nivel_label),
        tags$div(
          class = "map-indicator-row",
          tags$div(
            class = "map-select-wrap",
            selectInput(
              inputId  = ns("indicador"),
              label    = NULL,
              choices  = valid_cols,
              selected = if ("classificacao" %in% valid_cols) "classificacao" else valid_cols[1],
              width    = "100%"
            )
          ),
          uiOutput(ns("indicador_help"))
        )
      )
    })
    
    output$indicador_help <- renderUI({
      indicador <- input$indicador
      if (is.null(indicador)) return(NULL)
      
      desc <- indicador_desc[[indicador]]
      if (is.null(desc) || is.na(desc) || desc == "") return(NULL)
      
      tags$span(class = "map-indicator-help", `data-tooltip` = desc, "?")
    })
    
    # ---- tabela: df base do mapa (mesma ordenação do mapa/tabela) ----
    .map_df_for_table <- reactive({
      shp <- get_shape()
      validate(need(nrow(shp) > 0, "Sem dados para tabela."))
      
      id_cols <- intersect(c("region", "adm1_es", "provincia"), names(shp))
      ind_cols <- c(
        "classificacao",
        "pct_pop_50m", "pct_pop_60m", "pct_pop_50_64", "pct_pop_65_74",
        "razao_dependencia_geral", "razao_dependencia_jovem", "razao_dependencia_senil"
      )
      ind_cols <- intersect(ind_cols, names(shp))
      
      df <- shp |>
        st_drop_geometry() |>
        dplyr::select(dplyr::all_of(c(id_cols, ind_cols)))
      
      indicador_atual <- input$indicador
      if (!is.null(indicador_atual) &&
          indicador_atual %in% names(df) &&
          is.numeric(df[[indicador_atual]])) {
        df <- df[order(df[[indicador_atual]], decreasing = TRUE), ]
      }
      
      list(df = df, id_cols = id_cols, ind_cols = ind_cols)
    })
    
    output$tabela_title_ui <- renderUI({
      x <- .map_df_for_table()
      df <- x$df
      
      nivel_txt <- if (identical(input$nivel, "region")) "Región" else "Provincia"
      tags$div(
        class = "map-table-title",
        sprintf("Dados por %s (%s)", nivel_txt, format(nrow(df), big.mark = "."))
      )
    })
    
    output$tabela_caption_ui <- renderUI({
      x <- .map_df_for_table()
      df <- x$df
      id_cols <- x$id_cols
      ind_cols <- x$ind_cols
      
      labels <- names(indicadores)[match(ind_cols, indicadores)]
      labels <- labels[!is.na(labels)]
      
      msg <- sprintf(
        "A tabela abaixo é a mesma base usada para pintar o mapa: %s colunas (%s identificadores + %s indicadores).",
        ncol(df),
        length(id_cols),
        length(ind_cols)
      )
      
      if (length(labels) > 0) {
        mostrados <- paste(utils::head(labels, 6), collapse = " • ")
        if (length(labels) > 6) mostrados <- paste0(mostrados, " • …")
        msg <- paste0(msg, "<br/><strong>Indicadores:</strong> ", mostrados)
      }
      
      tags$div(class = "map-table-caption", HTML(msg))
    })
    
    # ---- mapa ----
    output$mapa_estatico <- renderLeaflet({
      shp <- get_shape()
      validate(need(nrow(shp) > 0, "Sem dados para plotar."))
      
      nivel_atual <- input$nivel
      indicador   <- input$indicador
      
      if ("adm1_es" %in% names(shp)) {
        shp$region_label <- tools::toTitleCase(tolower(shp$adm1_es))
      } else if ("region" %in% names(shp)) {
        shp$region_label <- shp$region
      } else {
        shp$region_label <- NA_character_
      }
      
      if (identical(nivel_atual, "provincia") && "provincia" %in% names(shp)) {
        nome_territorio <- shp$provincia
        prefix_name     <- "Provincia"
        second_line     <- if (!all(is.na(shp$region_label))) sprintf("<br/><strong>Región: </strong>%s", shp$region_label) else ""
      } else {
        nome_territorio <- if ("region" %in% names(shp)) shp$region else if ("adm1_es" %in% names(shp)) shp$region_label else seq_len(nrow(shp))
        prefix_name <- "Región"
        second_line <- ""
      }
      
      extra <- rep("", nrow(shp))
      if (!is.null(indicador) && indicador %in% names(shp)) {
        tipo <- indicador_tipo[[indicador]]
        vals <- shp[[indicador]]
        if (is.numeric(vals)) {
          vals_fmt <- if (!is.null(tipo) && tipo == "pct") {
            ifelse(is.na(vals), NA_character_, sprintf("%.1f%%", vals))
          } else {
            ifelse(is.na(vals), NA_character_, sprintf("%.2f", vals))
          }
          extra <- sprintf("<br/><strong>%s: </strong>%s", indicador_label(indicador), vals_fmt)
          extra[is.na(vals_fmt)] <- ""
        }
      }
      
      label_txt <- sprintf(
        "<div style='font-size:15px; line-height:1.25;'>
           <strong>%s: </strong>%s%s%s
         </div>",
        prefix_name, nome_territorio, second_line, extra
      )
      
      label <- lapply(label_txt, HTML)
      popup <- lapply(label_txt, HTML)
      
      label_opts <- leaflet::labelOptions(
        style = list(
          'background-color' = 'white',
          'padding'          = '8px 10px',
          'border-radius'    = '10px',
          'box-shadow'       = '0 0 12px rgba(0,0,0,0.18)',
          'border'           = '1px solid rgba(0,0,0,0.12)'
        ),
        textsize  = "15px",
        direction = "auto"
      )
      
      map <- leaflet(
        data = shp,
        options = leafletOptions(
          zoomControl      = FALSE,
          dragging         = FALSE,
          scrollWheelZoom  = FALSE,
          doubleClickZoom  = FALSE,
          boxZoom          = FALSE,
          keyboard         = FALSE
        )
      )
      
      mostrar_base <- is.null(input$mostrar_base) || isTRUE(input$mostrar_base)
      if (mostrar_base) map <- map |> addProviderTiles("CartoDB.Positron")
      
      usar_classificacao <- (!is.null(indicador) && indicador == "classificacao" && "classificacao" %in% names(shp))
      
      if (usar_classificacao) {
        pal <- colorFactor(
          palette = c("Aging Society" = "#f6c446", "Aged Society" = "#E21B23"),
          domain  = shp$classificacao
        )
        
        map <- map |>
          addPolygons(
            color        = "#ffffff",
            weight       = 1.3,
            opacity      = 1,
            fillColor    = ~pal(classificacao),
            fillOpacity  = 0.85,
            smoothFactor = 0.2,
            label        = label,
            labelOptions = label_opts,
            popup        = popup,
            group        = "areas"
          ) |>
          addLegend(
            position = "bottomright",
            pal      = pal,
            values   = ~classificacao,
            title    = "Clasificación demográfica",
            opacity  = 0.95
          )
        
      } else if (!is.null(indicador) && indicador %in% names(shp) && is.numeric(shp[[indicador]])) {
        
        vals <- shp[[indicador]]
        tipo <- indicador_tipo[[indicador]]
        
        if (!is.null(tipo) && tipo == "pct") {
          pal <- colorNumeric(
            palette  = c("#FFF1F2", "#FECACA", "#FB7185", "#ED2327"),
            domain   = vals,
            na.color = "transparent"
          )
          lab_format <- labelFormat(suffix = "%")
        } else {
          pal <- colorNumeric(
            palette  = c("#e2e8f0", "#94a3b8", "#334155", "#17243e"),
            domain   = vals,
            na.color = "transparent"
          )
          lab_format <- labelFormat()
        }
        
        map <- map |>
          addPolygons(
            color        = "#ffffff",
            weight       = 1.3,
            opacity      = 1,
            fillColor    = ~pal(vals),
            fillOpacity  = 0.85,
            smoothFactor = 0.2,
            label        = label,
            labelOptions = label_opts,
            popup        = popup,
            group        = "areas"
          ) |>
          addLegend(
            position  = "bottomright",
            pal       = pal,
            values    = vals,
            title     = indicador_label(indicador),
            labFormat = lab_format,
            opacity   = 0.95
          )
        
      } else {
        map <- map |>
          addPolygons(
            color        = "#ffffff",
            weight       = 1.3,
            opacity      = 1,
            fillColor    = "#17243e",
            fillOpacity  = 0.75,
            smoothFactor = 0.2,
            label        = label,
            labelOptions = label_opts,
            popup        = popup,
            group        = "areas"
          )
      }
      
      map
    })
    
    # ---- tabela ----
    output$tabela_mapa <- renderDT({
      x <- .map_df_for_table()
      df <- x$df
      ind_cols <- x$ind_cols
      
      dt <- datatable(
        df,
        rownames   = FALSE,
        selection  = list(mode = "multiple", target = "row"),
        extensions = "Buttons",
        options    = list(
          dom        = "Bfrtip",
          buttons    = c("excel"),
          pageLength = 32,
          scrollX    = TRUE
        )
      )
      
      num_cols <- intersect(ind_cols, names(df)[sapply(df, is.numeric)])
      if (length(num_cols) > 0) dt <- formatRound(dt, columns = num_cols, digits = 2)
      
      dt
    })
    
    # ---- ao trocar de indicador: limpar seleção da tabela e highlight ----
    observeEvent(input$indicador, {
      dt_proxy <- dataTableProxy("tabela_mapa", session = session)
      selectRows(dt_proxy, NULL)
      
      leafletProxy("mapa_estatico", session = session) |>
        clearGroup("highlight")
    })
    
    # ---- destacar múltiplos territórios ao clicar na tabela ----
    observeEvent(input$tabela_mapa_rows_selected, ignoreNULL = FALSE, {
      shp <- get_shape()
      req(nrow(shp) > 0)
      
      sel <- input$tabela_mapa_rows_selected
      
      proxy_map <- leafletProxy("mapa_estatico", session = session) |>
        clearGroup("highlight")
      
      if (is.null(sel) || length(sel) == 0) return()
      
      x <- .map_df_for_table()
      df <- x$df
      
      nome_col <- if ("provincia" %in% names(df)) "provincia" else if ("adm1_es" %in% names(df)) "adm1_es" else "region"
      req(nome_col)
      
      nomes_sel <- unique(df[[nome_col]][sel])
      nomes_sel <- nomes_sel[!is.na(nomes_sel)]
      req(length(nomes_sel) > 0)
      
      shp_sel <- shp[shp[[nome_col]] %in% nomes_sel, ]
      req(nrow(shp_sel) > 0)
      
      proxy_map |>
        addPolylines(
          data         = shp_sel,
          group        = "highlight",
          color        = "#111827",
          weight       = 2.0,
          opacity      = 1,
          smoothFactor = 0
        )
    })
    
    # ---- (opcional) após o app montar: ajuste de colunas DT ----
    session$onFlushed(function() {
      proxy <- dataTableProxy("tabela_mapa", session = session)
      try(DT::selectRows(proxy, NULL), silent = TRUE)
    }, once = TRUE)
  })
}
