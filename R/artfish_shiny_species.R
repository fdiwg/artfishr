#' @name artfish_shiny_species_server
#' @title ARTFISH Species - Shiny Server Module
#' @description
#' Server-side logic for the ARTFISH Species dashboard.
#'
#' The *"Catch and effort - Detailed by species"* module provides a species-oriented workspace for exploring key output metrics derived from \code{artfish_compute_report}, with a focus on individual species caught.
#'
#' The initial view displays a selector inviting the user to choose a species. 
#' The dropdown lists all species for which entries are available in the database. 
#' Users can then analyse the evolution of fishing activity over time, with filtering options for species, fishing units, and time range.
#'
#' The module is composed of:
#' \itemize{
#'   \item A selector panel to choose the species to display
#'   \item A selector panel to adjust the time range and fishing units to display
#'   \item Two boxed plots powered by \code{fdishinyr::generic_chart} allowing users to analyse, at species level:
#'   \itemize{
#'     \item (1) Fishing unit composition (by quantity)
#'     \item (2) Target species ranking (by quantity)
#'   }
#'   \item A set of KPIs presenting aggregated metrics for the selected period
#'   \item Five boxed plots powered by \code{fdishinyr::generic_chart} allowing users to analyse key Artfish metrics:
#'   \itemize{
#'     \item (1) Total catch estimation
#'     \item (2) Catch per unit effort (CPUE)
#'     \item (3) Total value estimation
#'     \item (4) Average price
#'     \item (5) Total nominal effort
#'   }
#' }
#'
#' @param id Character string. Module namespace identifier.
#' 
#' @param lang Optional language parameter.
#' Can be either:
#' \itemize{
#'   \item a character string (static language), or
#'   \item a reactive returning a character string (dynamic language)
#' }
#' If \code{NULL}, the current global language is used.
#' Default is \code{NULL}
#'
#' @param estimate A reactive data frame aggregating the output of \code{artfish_compute}, enriched with human-readable labels.
#'
#' @param effort_source Reactive character string indicating the type of effort source.
#' Must be either \code{"fisher_interview"} or \code{"boat_counting"}.
#' Not activated
#'
#' @param minor_strata Reactive character string targeting a column name considered as minor strata.
#' Not activated
#' 
#' @param opts a named list of options. 
#' For now limited to:
#' - \code{refresh_ui} that gives the capacity to inject a refresh UI button (for dynamic computation)
#'
#' @export

artfish_shiny_species_server <- function(id, lang = NULL, estimate, effort_source = NULL, minor_strata = NULL, opts = list()){
  
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # -------------------------------------------------------------------------
    # i18n handling
    # - Supports static language (lang = "en")
    # - Supports reactive language (lang = reactive)
    # -------------------------------------------------------------------------
    i18n_translator <- reactive({
      if(is.reactive(lang)){
        set_translation_language(lang())
      }else{
        if(!is.null(lang)) set_translation_language(lang)
      }
      translator()
    })
    
    # Simple wrapper around translator$t()
    i18n <- function(key){
      i18n_translator()$t(key)
    }
    
    # -------------------------------------------------------------------------
    # Reactives
    # -------------------------------------------------------------------------
    data_sp<-reactiveVal(NULL)
    data_sp_bg<-reactiveVal(NULL)
    values_ui <- reactive({
      req(estimate())
      sum(estimate()$total_value, na.rm = TRUE) > 0
    })  
    
    observe({
      req(nrow(estimate())>0)
    })
    # -------------------------------------------------------------------------
    # UI Selectors
    # -------------------------------------------------------------------------
    
    #species selector UI
    output$species_selector <- renderUI({
      
      ref_sp <- estimate() |> 
        dplyr::select("species","species_label","species_scientific") |>
        dplyr::distinct() |>
        dplyr::rowwise() |>
        dplyr::mutate(
          label_name_scientific = sprintf("%s [%s]",.data$species_label, .data$species_scientific)
        ) |> 
        dplyr::ungroup()
      choices <- setNames(ref_sp$species, ref_sp$label_name_scientific)
      choices <- choices[order(names(choices))]
      
      selectizeInput(ns("species"),paste0(i18n("SPECIES_SPECIES_SELECTOR_LABEL")," :"),choices = choices,multiple = F,selected = NULL,
                     options = list(
                       placeholder = i18n("SPECIES_SPECIES_SELECTOR_PLACEHOLDER"),
                       onInitialize = I('function() { this.setValue(""); }')
                     )
      )
    })
    
    #display main selectors UI (time, fishing_unit) on species reactive set
    observeEvent(data_sp(),{
      if(!is.null(data_sp())){ 
        
        #data selector
        output$data_selector <- renderUI({
          selection <- data_sp()
          
          # Extract unique sorted years
          dates <- selection$date
          avail_years <- sort(unique(year(dates)), decreasing = T)
          avail_years_sel <- if(length(avail_years)>5) avail_years[1:5] else avail_years
          avail_months <- setNames(1:12, sapply(1:12, function(i){ i18n(sprintf("DATA_SELECTION_MONTH_%s",i)) })) 
          
          # Fishing unit
          ref_bg_sp <- selection |>
            dplyr::select("fishing_unit","fishing_unit_label") |>
            dplyr::distinct()
          choices <- setNames(ref_bg_sp$fishing_unit, ref_bg_sp$fishing_unit_label)
          
          tagList(
            #year
            fluidRow(
              shinyWidgets::pickerInput(
                inputId = ns("selected_years"),
                label = i18n("DATA_SELECTION_YEAR"),
                choices = avail_years,
                selected = avail_years_sel,
                multiple = TRUE,
                options = shinyWidgets::pickerOptions(
                  actionsBox = TRUE,
                  liveSearch = TRUE,
                  selectedTextFormat = "count > 3"
                )
              )
            ),
            #month
            fluidRow(
              shinyWidgets::pickerInput(
                inputId = ns("selected_months"),
                label = i18n("DATA_SELECTION_MONTH"),
                choices = avail_months,
                selected = 1:12,
                multiple = TRUE,
                options = shinyWidgets::pickerOptions(
                  actionsBox = TRUE,
                  selectedTextFormat = "count > 3"
                )
              )
            ),
            #fishing_unit
            fluidRow(
              shinyWidgets::pickerInput(
                inputId = ns("fishing_unit"),
                label   = i18n("SPECIES_FISHING_UNIT_SELECTOR_LABEL"),
                choices = choices,
                selected = ref_bg_sp$fishing_unit,
                multiple = TRUE,
                options = list(
                  `actions-box` = TRUE,
                  `select-all-text` = i18n("SPECIES_FISHING_UNIT_SELECTOR_SELECT_ALL"),
                  `deselect-all-text` = i18n("SPECIES_FISHING_UNIT_SELECTOR_DESELECT_ALL"),
                  `selected-text-format` = "count > 3",
                  `count-selected-text` = paste0("{0} ",i18n("SPECIES_FISHING_UNIT_SELECTOR_SELECTED")),
                  `none-selected-text` = i18n("SPECIES_FISHING_UNIT_SELECTOR_NO_SELECTION"),
                  `live-search` = TRUE
                )
              )
            ),
            fluidRow(
              actionButton(ns("apply_selection"), label = i18n("DATA_SELECTION_FILTER"), icon = icon("fas fa-filter"))
            )
          )
        })
        
      }
    })
    
    # -------------------------------------------------------------------------
    # Data filtering
    # -------------------------------------------------------------------------
    
    #Subset data with species
    observeEvent(input$species,{
      if(input$species!=""){
        INFO("Select species '%s'", input$species)
        selection <- estimate()[estimate()$species == input$species,]
        data_sp(selection)
        
        dates <- selection$date
        avail_years <- sort(unique(year(dates)), decreasing = T)
        avail_years_sel <- if(length(avail_years)>5) avail_years[1:5] else avail_years
        data_sp_bg(
          selection |>
            dplyr::filter(
              lubridate::year(date) %in% as.numeric(avail_years_sel)
            )
        )
      }
    })
    
    #Process data and based on fishing_unit/time selection
    observeEvent(input$apply_selection, {
      
      req(data_sp(), input$selected_years, input$selected_months)
      req(!is.null(input$fishing_unit))
      req(!is.null(data_sp()))
      selection <- data_sp()
      
      selection <- selection |>
        dplyr::filter(
          lubridate::year(date) %in% as.numeric(input$selected_years),
          lubridate::month(date) %in% as.numeric(input$selected_months)
        )
      
      if (length(input$fishing_unit) == 0) {
        selection <- selection[0, ]
      } else {
        selection <- selection[selection$fishing_unit %in% input$fishing_unit,]
      }
      
      data_sp_bg(selection)
      
    })
    
    
    # -------------------------------------------------------------------------
    # UI Outputs and Rendering
    # -------------------------------------------------------------------------
    
    #Indicators and timeline
    observeEvent(data_sp_bg(),{
      
      req(!is.null(data_sp_bg()))
      data <- data_sp_bg()
      data_effort <- data |>
        dplyr::select("date","fishing_unit","fishing_unit_label","species","species_label","effort_nominal","catch_species_ratio") |>
        dplyr::distinct() |>
        dplyr::ungroup()
      
      total_effort <- data_effort |>
        dplyr::summarise(
          effort_nominal = sum(.data$effort_nominal,na.rm=T),
          catch_species_ratio = mean(.data$catch_species_ratio,na.rm=T)
        )
      
      total_catch <- data |>
        dplyr::summarise(
          catch_nominal_landed = sum(.data$catch_nominal_landed,na.rm=T),
          trade_value = sum(.data$trade_value,na.rm=T),
          trade_price = mean(.data$trade_price,na.rm=T)
        )
      
      # ===== UI Indicators (KPI) =====
      output$indicators <- renderUI({
        fluidRow(
          bs4InfoBox(
            title = i18n("SPECIES_INFOBOX_CATCH_TITLE"),
            value = sprintf("%s (%s)",formatC(total_catch$catch_nominal_landed, format = "f", digits = 0, big.mark = "\u202F"),i18n("SPECIES_INFOBOX_CATCH_UNIT")),
            icon = icon("fish"),
            color = "primary",
            width = if(values_ui()) 2 else 3
          ),
          if(values_ui()){
            bs4InfoBox(
              title = i18n("SPECIES_INFOBOX_VALUE_TITLE"),
              value = sprintf("%s (%s)",formatC(total_catch$trade_value, format = "f", digits = 0, big.mark = "\u202F"),i18n("SPECIES_INFOBOX_VALUE_UNIT")),
              icon = icon("dollar-sign"),
              color = "primary",
              width = 2
            )
          },
          bs4InfoBox(
            title = i18n("SPECIES_INFOBOX_PRICE_TITLE"),
            value = sprintf("%s (%s)",formatC(total_catch$trade_price, format = "f", digits = 2, big.mark = "\u202F"),i18n("SPECIES_INFOBOX_PRICE_UNIT")),
            icon = icon("dollar-sign"),
            color = "primary",
            width = if(values_ui()) 2 else 3
          ),
          bs4InfoBox(
            title = i18n("SPECIES_INFOBOX_EFFORT_TITLE"),
            value = sprintf("%s (%s)",formatC(total_effort$effort_nominal, format = "f", digits = 0, big.mark = "\u202F"),i18n("SPECIES_INFOBOX_EFFORT_UNIT")),
            icon = icon("ship"),
            color = "primary",
            width = if(values_ui()) 2 else 3
          ),
          bs4InfoBox(
            title = i18n("SPECIES_INFOBOX_SP_RATE_TITLE"),
            value = formatC(total_effort$catch_species_ratio, format = "f", digits = 2, big.mark = "\u202F"),
            icon = icon("fish"),
            color = "primary",
            width = if(values_ui()) 2 else 3
          )
        )
      })
      
      #donuts and rank chart (no fishing unit selection) 
      #donut chart with all fishing units
      fdishinyr::generic_chart_server(
        id = "donut",
        lang = lang,
        df = data,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "catch_nominal_landed",
        stat = "sum",
        time_label = "",
        value_label = "",
        group_label = "",
        plot_types = c("donut","pie"),
        plot_type_default = "donut"
      )
      
      #ranked species chart with selected species highlighted
      #filter all estimates with filters except the species
      sp_ranking <- NULL
      if(!is.null(input$selected_years)){
        sp_ranking <- estimate() |>
          dplyr::filter(
            lubridate::year(date) %in% as.numeric(input$selected_years),
            lubridate::month(date) %in% as.numeric(input$selected_months)
          )
        
        if (length(input$fishing_unit) == 0) {
          sp_ranking <- sp_ranking[0, ]
        } else {
          sp_ranking <- sp_ranking[sp_ranking$fishing_unit %in% input$fishing_unit,]
        }
      }else{
        dates <- estimate()$date
        avail_years <- sort(unique(year(dates)), decreasing = T)
        avail_years_sel <- if(length(avail_years)>5) avail_years[1:5] else avail_years
        sp_ranking <- estimate() |>
          dplyr::filter(
            lubridate::year(date) %in% as.numeric(avail_years_sel),
          )
      }
      
      fdishinyr::generic_chart_server(
        id = "rank",
        lang = lang,
        df = sp_ranking,
        col_date = "date",
        col_group = "species_label",
        col_value = "catch_nominal_landed",
        stat = "sum",
        time_label = "",
        value_label = "",
        group_label = "",
        plot_types = c("rank_sum"),
        rank_target_id = data$species_label[1]
      )
      
      # ===== UI Chart box =====
      
      #Catches plot
      fdishinyr::generic_chart_server(
        id = "catch",
        lang = lang,
        df = data,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "catch_nominal_landed",
        stat = "sum",
        plot_type_default = 'bar_stack',
        time_label = "",
        value_label = i18n("SPECIES_PLOT_CATCH_VALUE_LABEL"),
        group_label = i18n("SPECIES_PLOT_CATCH_GROUP_LABEL")
      )
      
      #CPUE plot
      fdishinyr::generic_chart_server(
        id = "cpue",
        lang = lang,
        df = data,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "catch_cpue",
        time_label = "",
        value_label = i18n("SPECIES_PLOT_CPUE_VALUE_LABEL"),
        group_label = i18n("SPECIES_PLOT_CPUE_GROUP_LABEL"),
        stat = "mean",
        time_choices = "month"
      )
      
      #Effort plot
      fdishinyr::generic_chart_server(
        id = "effort",
        lang = lang,
        df = data_effort,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "effort_nominal",
        time_label = "",
        value_label = i18n("SPECIES_PLOT_EFFORT_VALUE_LABEL"),
        group_label = i18n("SPECIES_PLOT_EFFORT_GROUP_LABEL"),
        stat = "sum",
        plot_type_default = 'bar_stack'
      )
      
      #Value plot
      if(values_ui()) fdishinyr::generic_chart_server(
        id = "value",
        lang = lang,
        df = data,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "trade_value",
        time_label = "",
        value_label = i18n("SPECIES_PLOT_VALUE_VALUE_LABEL"),
        group_label = i18n("SPECIES_PLOT_VALUE_GROUP_LABEL"),
        stat = "sum",
        plot_type_default = 'bar_stack'
      )
      
      #Prices plot
      if(values_ui()) fdishinyr::generic_chart_server(
        id = "price",
        lang = lang,
        df = data,
        col_date = "date",
        col_group = "fishing_unit_label",
        col_value = "trade_price",
        time_label = "",
        value_label = i18n("SPECIES_PLOT_PRICE_VALUE_LABEL"),
        group_label = i18n("SPECIES_PLOT_PRICE_GROUP_LABEL"),
        stat = "mean",
        time_choices = "month"
      )
      
      #UI for generic charts
      output$results<-renderUI({
        tagList(
          fluidRow(fdishinyr::generic_chart_ui(ns("catch"),title=i18n("SPECIES_PLOT_CATCH_TITLE"),sliderWidth =25)),
          fluidRow(fdishinyr::generic_chart_ui(ns("cpue"),title=i18n("SPECIES_PLOT_CPUE_TITLE"),sliderWidth =25)),
          if(values_ui()) fluidRow(fdishinyr::generic_chart_ui(ns("value"),title=i18n("SPECIES_PLOT_VALUE_TITLE"),sliderWidth =25)),
          if(values_ui()) fluidRow(fdishinyr::generic_chart_ui(ns("price"),title=i18n("SPECIES_PLOT_PRICE_TITLE"),sliderWidth =25)),
          fluidRow(fdishinyr::generic_chart_ui(ns("effort"),title=i18n("SPECIES_PLOT_EFFORT_TITLE"),sliderWidth =25))
        )
      })
      
    })
    
    #donut chart wrapper
    output$donut_wrapper<-renderUI({
      if(!is.null(data_sp())){
        fluidRow(fdishinyr::generic_chart_ui(ns("donut"),title=i18n("SPECIES_PLOT_DONUT_TITLE"),sliderWidth =25))
      }else{
        NULL
      }
    })
    
    #ranked chart wrapper
    output$rank_wrapper<-renderUI({
      if(!is.null(data_sp())){
        fluidRow(fdishinyr::generic_chart_ui(ns("rank"),title=i18n("SPECIES_PLOT_RANK_TITLE"),sliderWidth =25))
      }else{
        NULL
      }
    })
    
    #main UI
    output$main <- renderUI({
      
      if(!is.null(estimate())){
        tagList(
          fluidRow(
            column(
              width = 12, style = "margin:12px;",
              if(!is.null(opts$refresh_ui)){ tags$div(opts$refresh_ui, style = "float:right;") },
              tags$h2(i18n("SPECIES_TITLE")),
              tags$h3(class = "text-muted", i18n("SPECIES_SUBTITLE"))
            )
          ),            
          div(class="row",
              column(3,
                     uiOutput(ns("species_selector")),
                     uiOutput(ns("data_selector"))
              ),
              column(5,
                     uiOutput(ns("donut_wrapper"))
                     
              ),
              column(4,
                     uiOutput(ns("rank_wrapper"))        
                     
              )
              ,height=200),
          uiOutput(ns("indicators")),
          uiOutput(ns("results"))
        )
      }else{
        tags$span(i18n("NO_RESULTS"))
      }
    })
    
  })
  
}

#' @name artfish_shiny_species_ui
#' @title ARTFISH Species - Shiny UI Module
#' @description User interface for the ARTFISH Species Dashboard
#' @param id Character string. Module namespace identifier.
#' @export

artfish_shiny_species_ui <- function(id) {
  ns <- NS(id)
  
  uiOutput(ns("main"))

  
}
