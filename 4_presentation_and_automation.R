#### Libraries ####
library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(ggplot2)
library(scales)
library(purrr)

########################################################

#### Produkt: handlingsorienteret Shiny-dashboard ####

########################################################

#### TDC farver ####


tdc_dark  <- "#19285f"
tdc_blue  <- "#3855d7"
tdc_light <- "#bed7f6"
tdc_sand  <- "#f0dcc9"

########################################################

#### Sikkerhedstjek ####

stopifnot(nrow(test_data) == nrow(test_data_id))
stopifnot(length(xgb_pred_prob) == nrow(test_data))

########################################################

#### Score ordrer + handlingslogik ####

scored_orders <- test_data %>%
  mutate(
    Ordrenr = as.character(test_data_id$Ordrenr),
    risk_score = as.numeric(xgb_pred_prob),
    predicted_cancelled = if_else(risk_score >= xgb_cutoff_youden, 1L, 0L),
    actual_cancelled = as.integer(Cancelled),
    
    # Risikoniveau koblet til model-cutoff
    risk_level = case_when(
      risk_score >= 0.50 ~ "Høj",
      risk_score >= xgb_cutoff_youden ~ "Middel",
      TRUE ~ "Lav"
    ),
    
    # Primær risikofaktor (forenklet og regelbaseret)
    primary_risk_factor = case_when(
      Technician_needed == "Yes" ~ "Teknikerbesøg nødvendigt",
      Technician_needed == "Unknown" ~ "Manglende info om teknikerbehov",
      OrderedThrough == "Unknown" ~ "Ukendt ordrekanal",
      GDS_GIG == "GIG" ~ "GIG-installation",
      LeadTime > 60 ~ "Lang leveringstid",
      NOmbookning_KundeInit_Ialt >= 2 ~ "Gentagne kundeombookninger",
      NOmbookning_TDCNetInit_Ialt >= 2 ~ "Gentagne TDC NET-ombookninger",
      SnarestOrdre_flag == 1 ~ "Hurtigst mulig levering",
      TRUE ~ "Ingen dominerende risikofaktor"
    ),
    
    # Flere samtidige risikofaktorer
    risk_factors = pmap_chr(
      list(
        Technician_needed,
        OrderedThrough,
        GDS_GIG,
        LeadTime,
        NOmbookning_KundeInit_Ialt,
        NOmbookning_TDCNetInit_Ialt,
        SnarestOrdre_flag
      ),
      function(technician_needed, ordered_through, gds_gig,
               lead_time, n_customer, n_tdc, snarest_flag) {
        
        flags <- c()
        
        if (!is.na(technician_needed) && technician_needed == "Yes") {
          flags <- c(flags, "Teknikerbesøg")
        }
        if (!is.na(technician_needed) && technician_needed == "Unknown") {
          flags <- c(flags, "Teknikerbehov ukendt")
        }
        if (!is.na(ordered_through) && ordered_through == "Unknown") {
          flags <- c(flags, "Ordrekanal ukendt")
        }
        if (!is.na(gds_gig) && gds_gig == "GIG") {
          flags <- c(flags, "GIG-installation")
        }
        if (!is.na(lead_time) && lead_time > 60) {
          flags <- c(flags, "Lang lead time")
        }
        if (!is.na(n_customer) && n_customer >= 2) {
          flags <- c(flags, "Gentagne kundeombookninger")
        }
        if (!is.na(n_tdc) && n_tdc >= 2) {
          flags <- c(flags, "Gentagne TDC NET-ombookninger")
        }
        if (!is.na(snarest_flag) && snarest_flag == 1) {
          flags <- c(flags, "Hurtigst mulig levering")
        }
        
        if (length(flags) == 0) {
          "Ingen dominerende risikofaktor"
        } else {
          paste(flags, collapse = ", ")
        }
      }
    ),
    
    # Ansvarlig funktion
    action_owner = case_when(
      Technician_needed %in% c("Yes", "Unknown") ~ "Planlægning",
      OrderedThrough == "Unknown" ~ "Ordreadministration",
      GDS_GIG == "GIG" ~ "Installation / drift",
      LeadTime > 60 ~ "Kundeservice",
      NOmbookning_KundeInit_Ialt >= 2 ~ "Kundeservice",
      NOmbookning_TDCNetInit_Ialt >= 2 ~ "Planlægning",
      SnarestOrdre_flag == 1 ~ "Prioritering / koordinering",
      TRUE ~ "Standardopfølgning"
    ),
    
    # Handlingsprioritet
    action_priority = case_when(
      risk_score >= 0.50 & primary_risk_factor != "Ingen dominerende risikofaktor" ~ "A",
      risk_score >= xgb_cutoff_youden ~ "B",
      TRUE ~ "C"
    ),
    
    # Anbefalet handling
    recommended_action = case_when(
      Technician_needed == "Yes" ~ "Prioritér booking og kontakt kunden om næste skridt",
      Technician_needed == "Unknown" ~ "Afklar teknikerbehov hurtigst muligt",
      OrderedThrough == "Unknown" ~ "Kontrollér ordredata og ordrekanal",
      GDS_GIG == "GIG" ~ "Følg tæt op på installationsforløbet",
      LeadTime > 60 ~ "Forventningsafstem og undersøg mulighed for kortere ventetid",
      NOmbookning_KundeInit_Ialt >= 2 ~ "Kontakt kunden og afklar realistisk tidsvindue",
      NOmbookning_TDCNetInit_Ialt >= 2 ~ "Gennemgå intern planlægning og ressourcebooking",
      SnarestOrdre_flag == 1 ~ "Prioritér hurtig afklaring og tydelig kommunikation",
      TRUE ~ "Normal opfølgning"
    ),
    
    # Kort forklaring
    explanation_short = case_when(
      primary_risk_factor == "Teknikerbesøg nødvendigt" ~ "Ordren kræver tekniker, hvilket ofte øger kompleksiteten.",
      primary_risk_factor == "Manglende info om teknikerbehov" ~ "Manglende afklaring øger usikkerhed i forløbet.",
      primary_risk_factor == "Ukendt ordrekanal" ~ "Mangelfulde ordreoplysninger øger risiko for fejl og forsinkelser.",
      primary_risk_factor == "GIG-installation" ~ "Denne installationstype er forbundet med højere risiko.",
      primary_risk_factor == "Lang leveringstid" ~ "Lang ventetid øger risikoen for annullering.",
      primary_risk_factor == "Gentagne kundeombookninger" ~ "Gentagne ændringer fra kunden peger på ustabil plan.",
      primary_risk_factor == "Gentagne TDC NET-ombookninger" ~ "Gentagne interne ombookninger peger på planlægningsproblemer.",
      primary_risk_factor == "Hurtigst mulig levering" ~ "Høj hastighedsforventning kan skabe mismatch mellem forventning og levering.",
      TRUE ~ "Der ses ikke én enkelt dominerende risikofaktor, men modellen vurderer stadig ordren ud fra det samlede mønster."
    ),
    
    predicted_cancelled = factor(predicted_cancelled, levels = c(0, 1), labels = c("Nej", "Ja")),
    actual_cancelled = factor(actual_cancelled, levels = c(0, 1), labels = c("Nej", "Ja")),
    risk_level = factor(risk_level, levels = c("Lav", "Middel", "Høj")),
    action_priority = factor(action_priority, levels = c("A", "B", "C")),
    primary_risk_factor = factor(
      primary_risk_factor,
      levels = c(
        "Teknikerbesøg nødvendigt",
        "Manglende info om teknikerbehov",
        "Ukendt ordrekanal",
        "GIG-installation",
        "Lang leveringstid",
        "Gentagne kundeombookninger",
        "Gentagne TDC NET-ombookninger",
        "Hurtigst mulig levering",
        "Ingen dominerende risikofaktor"
      )
    )
  )

########################################################

#### Pænere labels til importance-plot ####

importance_plot_data <- xgb_imp_df %>%
  slice_max(order_by = Gain, n = 10) %>%
  mutate(
    Feature_label = case_when(
      Feature == "Technician_needed.Yes" ~ "Teknikerbesøg: Ja",
      Feature == "Technician_needed.Unknown" ~ "Teknikerbehov: Ukendt",
      Feature == "OrderedThrough.Unknown" ~ "Ordrekanal: Ukendt",
      Feature == "OrderedThrough.Nuuday" ~ "Ordrekanal: Nuuday",
      Feature == "GDS_GIG.GIG" ~ "Installationstype: GIG",
      Feature == "LeadTime" ~ "Lead time",
      Feature == "Fiber_RGU_Tot_group.1" ~ "Eksisterende fiber: 1",
      Feature == "Fiber_RGU_Tot_group.2+" ~ "Eksisterende fiber: 2+",
      Feature == "NOmbookning_KundeInit_Ialt" ~ "Kundeombookninger",
      Feature == "NOmbookning_TDCNetInit_Ialt" ~ "TDC NET-ombookninger",
      Feature == "SnarestOrdre_flag" ~ "Hurtigst mulig levering",
      Feature == "InstallCode_num" ~ "Installationskode",
      Feature == "HasFPP" ~ "Har FPP",
      TRUE ~ Feature
    )
  )

########################################################

#### Hjælpeværdier til filtre ####


lead_min <- floor(min(scored_orders$LeadTime, na.rm = TRUE))
lead_max <- ceiling(max(scored_orders$LeadTime, na.rm = TRUE))

########################################################

#### UI ####


ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Annulleringsrisiko – Fiberordrer"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Ledelsesoverblik", tabName = "overview", icon = icon("gauge-high")),
      menuItem("Prioritering og handling", tabName = "priority", icon = icon("list-check")),
      menuItem("Mønstre og drivere", tabName = "patterns", icon = icon("chart-column")),
      menuItem("Model og metode", tabName = "model_info", icon = icon("circle-info"))
    ),
    
    br(),
    
    selectInput(
      "risk_filter",
      "Risikoniveau",
      choices = c("Alle", "Høj", "Middel", "Lav"),
      selected = "Alle"
    ),
    
    selectInput(
      "driver_filter",
      "Primær risikofaktor (forenklet)",
      choices = c("Alle", levels(scored_orders$primary_risk_factor)),
      selected = "Alle"
    ),
    
    selectInput(
      "owner_filter",
      "Ansvarlig funktion",
      choices = c("Alle", sort(unique(scored_orders$action_owner))),
      selected = "Alle"
    ),
    
    sliderInput(
      "lead_filter",
      "Lead time (dage)",
      min = lead_min,
      max = lead_max,
      value = c(lead_min, lead_max)
    ),
    
    checkboxInput("high_only", "Kun handlingskrævende højrisiko", value = FALSE),
    
    br(),
    
    actionButton("reset_filters", "Nulstil filtre")
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML(paste0("
        .small-box h3 {font-size: 28px;}
        .content {background-color: #f7f7f7;}
        .metric-note {font-size: 12px; color: #666;}
        .box-title {font-weight: 600;}

        .skin-blue .main-header .logo {
          background-color: ", tdc_dark, " !important;
          color: white !important;
        }

        .skin-blue .main-header .navbar {
          background-color: ", tdc_blue, " !important;
        }

        .skin-blue .main-sidebar {
          background-color: ", tdc_dark, " !important;
        }

        .skin-blue .main-sidebar .sidebar .sidebar-menu .active a {
          background-color: ", tdc_blue, " !important;
        }

        .skin-blue .main-sidebar .sidebar a {
          color: #ffffff !important;
        }

        .box.box-warning {
          border-top-color: ", tdc_sand, " !important;
        }

        .box.box-info {
          border-top-color: ", tdc_light, " !important;
        }

        .box.box-primary {
          border-top-color: ", tdc_blue, " !important;
        }
      ")))
    ),
    
    tabItems(
      ####################################################
      #### 1) Ledelsesoverblik ####
      ####################################################
      tabItem(
        tabName = "overview",
        
        fluidRow(
          box(
            width = 12,
            title = "Formål og fortolkning",
            status = "warning",
            solidHeader = TRUE,
            p("Dashboardet er demonstreret på historiske testdata, hvor udfaldet allerede er kendt. I en reel implementering vil modellen blive anvendt på åbne ordrer, hvor udfaldet endnu ikke er observeret, og dermed fungere som beslutningsstøtte i den løbende opfølgning."),
            p("Risikoscoren er en modelbaseret sandsynlighed estimeret med en XGBoost-model og skal fortolkes som et udtryk for relativ risiko – ikke som en sikker forudsigelse. Risikoniveauerne i dashboardet er operationelle segmenter til prioritering, mens klassifikation i modellen er baseret på Youden-cutoff. Primær risikofaktor, risikofaktorer, ansvarlig funktion og anbefalet handling er regelbaserede, handlingsorienterede fortolkninger, som kombinerer modeloutput med udvalgte operationelle oplysninger fra ordren.")
          )
        ),
        
        fluidRow(
          valueBoxOutput("n_orders", width = 3),
          valueBoxOutput("n_high_risk", width = 3),
          valueBoxOutput("share_high_risk", width = 3),
          valueBoxOutput("avg_risk", width = 3)
        ),
        
        fluidRow(
          valueBoxOutput("expected_cancels", width = 3)
        ),
        
        fluidRow(
          box(
            width = 6,
            title = "Fordeling af risikoscore",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("risk_hist", height = 300)
          ),
          box(
            width = 6,
            title = "Antal højrisikoordrer efter primær risikofaktor",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("driver_plot", height = 300)
          )
        ),
        
        fluidRow(
          box(
            width = 6,
            title = "Antal højrisikoordrer efter ansvarlig funktion",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("owner_plot", height = 300)
          ),
          box(
            width = 6,
            title = "Gennemsnitlig lead time efter risikoniveau",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("risk_level_plot", height = 300)
          )
        )
      ),
      
      ####################################################
      #### 2) Prioritering og handling ####
      ####################################################
      tabItem(
        tabName = "priority",
        fluidRow(
          box(
            width = 12,
            title = "Prioriteringsliste (sorteret efter handlingsprioritet og risikoscore)",
            status = "primary",
            solidHeader = TRUE,
            DTOutput("orders_table")
          )
        ),
        fluidRow(
          box(
            width = 12,
            title = "Valgt ordre – handlingskort",
            status = "info",
            solidHeader = TRUE,
            uiOutput("selected_order_card")
          )
        )
      ),
      
      ####################################################
      
      #### 3) Mønstre og drivere ####
   
      tabItem(
        tabName = "patterns",
        
        fluidRow(
          box(
            width = 12,
            title = "Fortolkning af drivere",
            status = "info",
            solidHeader = TRUE,
            p("Figurerne nedenfor kombinerer modelindsigt og simple deskriptive mønstre."),
            p("XGBoost-figuren viser, hvilke variable der bidrager mest til modellens vurderinger, mens de øvrige figurer viser, hvordan centrale risikoforhold hænger sammen med høje risikoscorer."),
            p("Det gør det muligt både at forstå, hvad modellen vægter, og hvorfor bestemte typer ordrer prioriteres højere.")
          )
        ),
        
        fluidRow(
          box(
            width = 6,
            title = "Top 10 vigtigste variable i XGBoost-modellen",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("importance_plot", height = 350)
          ),
          box(
            width = 6,
            title = "Lead time fordelt på risikoniveau",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("lead_boxplot", height = 350)
          )
        ),
        fluidRow(
          box(
            width = 6,
            title = "Andel højrisiko efter teknikerbehov",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("tech_risk_plot", height = 320)
          ),
          box(
            width = 6,
            title = "Andel højrisiko efter ordrekanal",
            status = "primary",
            solidHeader = TRUE,
            plotOutput("channel_risk_plot", height = 320)
          )
        )
      ),
      
      ####################################################
      
      #### 4) Model og metode ####

      tabItem(
        tabName = "model_info",
        fluidRow(
          box(
            width = 12,
            title = "Modeloplysninger",
            status = "primary",
            solidHeader = TRUE,
            htmlOutput("model_info_text")
          )
        )
      )
    )
  )
)

########################################################

#### Server ####


server <- function(input, output, session) {
  
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "risk_filter", selected = "Alle")
    updateSelectInput(session, "driver_filter", selected = "Alle")
    updateSelectInput(session, "owner_filter", selected = "Alle")
    updateSliderInput(session, "lead_filter", value = c(lead_min, lead_max))
    updateCheckboxInput(session, "high_only", value = FALSE)
  })
  
  filtered_data <- reactive({
    df <- scored_orders
    
    if (input$risk_filter != "Alle") {
      df <- df %>% filter(as.character(risk_level) == input$risk_filter)
    }
    
    if (input$driver_filter != "Alle") {
      df <- df %>% filter(as.character(primary_risk_factor) == input$driver_filter)
    }
    
    if (input$owner_filter != "Alle") {
      df <- df %>% filter(action_owner == input$owner_filter)
    }
    
    df <- df %>%
      filter(
        LeadTime >= input$lead_filter[1],
        LeadTime <= input$lead_filter[2]
      )
    
    if (isTRUE(input$high_only)) {
      df <- df %>% filter(risk_level == "Høj", action_priority == "A")
    }
    
    df
  })
  
  ####################################################
  
  #### Value boxes ####

  output$n_orders <- renderValueBox({
    valueBox(
      value = format(nrow(filtered_data()), big.mark = ".", decimal.mark = ","),
      subtitle = "Antal ordrer i visning",
      icon = icon("list"),
      color = "blue"
    )
  })
  
  output$n_high_risk <- renderValueBox({
    df <- filtered_data()
    n_high <- if (nrow(df) == 0) 0 else sum(df$risk_level == "Høj", na.rm = TRUE)
    
    valueBox(
      value = format(n_high, big.mark = ".", decimal.mark = ","),
      subtitle = "Antal højrisiko i valgt udsnit",
      icon = icon("fire"),
      color = "red"
    )
  })
  
  output$share_high_risk <- renderValueBox({
    df <- filtered_data()
    share_high <- if (nrow(df) == 0) NA else mean(df$risk_level == "Høj", na.rm = TRUE)
    
    valueBox(
      value = ifelse(is.na(share_high), "-", percent(share_high, accuracy = 0.1)),
      subtitle = "Andel højrisiko i valgt udsnit",
      icon = icon("triangle-exclamation"),
      color = "yellow"
    )
  })
  
  output$avg_risk <- renderValueBox({
    df <- filtered_data()
    avg_risk <- if (nrow(df) == 0) NA else mean(df$risk_score, na.rm = TRUE)
    
    valueBox(
      value = ifelse(is.na(avg_risk), "-", percent(avg_risk, accuracy = 0.1)),
      subtitle = "Gennemsnitlig risikoscore",
      icon = icon("chart-line"),
      color = "yellow"
    )
  })
  
  output$expected_cancels <- renderValueBox({
    df <- filtered_data()
    exp_cancels <- if (nrow(df) == 0) NA else sum(df$risk_score, na.rm = TRUE)
    
    valueBox(
      value = ifelse(
        is.na(exp_cancels),
        "-",
        format(round(exp_cancels, 0), big.mark = ".", decimal.mark = ",")
      ),
      subtitle = "Modelestimeret antal annulleringer",
      icon = icon("calculator"),
      color = "teal"
    )
  })
  
  ####################################################
  
  #### Overblik ####
  
  output$risk_hist <- renderPlot({
    df <- filtered_data()
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen ordrer matcher de valgte filtre.\nPrøv at løsne filtrene.",
        cex = 1.1
      )
    } else {
      ggplot(df, aes(x = risk_score)) +
        geom_histogram(bins = 30, fill = tdc_dark, color = "white") +
        scale_x_continuous(labels = percent_format(accuracy = 1)) +
        labs(x = "Risikoscore", y = "Antal ordrer") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  output$driver_plot <- renderPlot({
    df <- filtered_data() %>%
      filter(risk_level == "Høj")
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen højrisikoordrer i dette filter.\nDet valgte udsnit indeholder kun lave eller middel risikoscorer.",
        cex = 1.1
      )
    } else {
      df %>%
        count(primary_risk_factor, sort = TRUE) %>%
        ggplot(aes(x = reorder(as.character(primary_risk_factor), n), y = n)) +
        geom_col(fill = tdc_dark) +
        coord_flip() +
        labs(x = NULL, y = "Antal højrisikoordrer") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  output$owner_plot <- renderPlot({
    df <- filtered_data() %>%
      filter(risk_level == "Høj")
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen højrisikoordrer i dette filter.\nDet valgte udsnit indeholder kun lave eller middel risikoscorer.",
        cex = 1.1
      )
    } else {
      df %>%
        count(action_owner, sort = TRUE) %>%
        ggplot(aes(x = reorder(action_owner, n), y = n)) +
        geom_col(fill = tdc_blue) +
        coord_flip() +
        labs(x = NULL, y = "Antal højrisikoordrer") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  output$risk_level_plot <- renderPlot({
    df <- filtered_data()
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen ordrer matcher de valgte filtre.\nPrøv at løsne filtrene.",
        cex = 1.1
      )
    } else {
      df %>%
        group_by(risk_level) %>%
        summarise(avg_lead = mean(LeadTime, na.rm = TRUE), .groups = "drop") %>%
        ggplot(aes(x = risk_level, y = avg_lead)) +
        geom_col(fill = tdc_blue, width = 0.65) +
        geom_text(aes(label = round(avg_lead, 1)), vjust = -0.4, size = 4) +
        labs(x = NULL, y = "Gennemsnitlig lead time") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  ####################################################
  
  #### Prioritering ####
  
  priority_table_data <- reactive({
    filtered_data() %>%
      arrange(action_priority, desc(risk_score)) %>%
      transmute(
        Ordrenr,
        Prioritet = action_priority,
        Risikoscore = percent(risk_score, accuracy = 0.1),
        Risikoniveau = risk_level,
        `Primær risikofaktor` = primary_risk_factor,
        Ejer = action_owner,
        `Anbefalet handling` = recommended_action,
        `Lead time` = LeadTime
      )
  })
  
  output$orders_table <- renderDT({
    datatable(
      priority_table_data(),
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  output$selected_order_card <- renderUI({
    s <- input$orders_table_rows_selected
    
    if (length(s) != 1) {
      return(tags$p("Vælg en ordre i prioriteringslisten for at se detaljer."))
    }
    
    df <- filtered_data() %>%
      arrange(action_priority, desc(risk_score)) %>%
      slice(s)
    
    tagList(
      fluidRow(
        column(
          width = 4,
          strong("Ordrenr:"), br(), df$Ordrenr, br(), br(),
          strong("Risikoscore:"), br(), percent(df$risk_score, accuracy = 0.1), br(), br(),
          strong("Risikoniveau:"), br(), as.character(df$risk_level), br(), br(),
          strong("Prioritet:"), br(), as.character(df$action_priority)
        ),
        column(
          width = 4,
          strong("Primær risikofaktor:"), br(), as.character(df$primary_risk_factor), br(), br(),
          strong("Ansvarlig funktion:"), br(), df$action_owner, br(), br(),
          strong("Lead time:"), br(), df$LeadTime
        ),
        column(
          width = 4,
          strong("Anbefalet handling:"), br(), df$recommended_action, br(), br(),
          strong("Kort forklaring:"), br(), df$explanation_short
        )
      ),
      tags$hr(),
      fluidRow(
        column(12, strong("Risikofaktorer:"), br(), df$risk_factors)
      ),
      tags$hr(),
      fluidRow(
        column(4, strong("Teknikerbehov:"), br(), as.character(df$Technician_needed)),
        column(4, strong("Ordrekanal:"), br(), as.character(df$OrderedThrough)),
        column(4, strong("Installationstype:"), br(), as.character(df$GDS_GIG))
      ),
      tags$hr(),
      fluidRow(
        column(6, strong("Forudsagt annullering:"), br(), as.character(df$predicted_cancelled)),
        column(6, strong("Historisk udfald:"), br(), as.character(df$actual_cancelled))
      )
    )
  })
  
  ####################################################
  
  #### Mønstre og drivere ####
  
  output$importance_plot <- renderPlot({
    ggplot(
      importance_plot_data,
      aes(x = reorder(Feature_label, Gain), y = Gain)
    ) +
      geom_col(fill = tdc_dark) +
      coord_flip() +
      labs(x = NULL, y = "Relativ modelbetydning (Gain)") +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank())
  })
  
  output$lead_boxplot <- renderPlot({
    df <- filtered_data()
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen ordrer matcher de valgte filtre.\nPrøv at løsne filtrene.",
        cex = 1.1
      )
    } else {
      ggplot(df, aes(x = risk_level, y = LeadTime)) +
        geom_boxplot(fill = tdc_light, outlier.alpha = 0.1) +
        labs(x = NULL, y = "Lead time") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  output$tech_risk_plot <- renderPlot({
    df <- filtered_data()
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen ordrer matcher de valgte filtre.\nPrøv at løsne filtrene.",
        cex = 1.1
      )
    } else {
      df %>%
        mutate(
          Technician_label = case_when(
            Technician_needed == "Yes" ~ "Ja",
            Technician_needed == "No" ~ "Nej",
            Technician_needed == "Unknown" ~ "Ukendt",
            TRUE ~ as.character(Technician_needed)
          )
        ) %>%
        group_by(Technician_label) %>%
        summarise(high_risk_share = mean(risk_level == "Høj"), .groups = "drop") %>%
        ggplot(
          aes(
            x = factor(Technician_label, levels = c("Nej", "Ukendt", "Ja")),
            y = high_risk_share
          )
        ) +
        geom_col(fill = tdc_dark, width = 0.65) +
        scale_y_continuous(labels = percent_format(accuracy = 1)) +
        labs(x = NULL, y = "Andel højrisiko") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  output$channel_risk_plot <- renderPlot({
    df <- filtered_data()
    
    if (nrow(df) == 0) {
      plot.new()
      text(
        0.5, 0.5,
        "Ingen ordrer matcher de valgte filtre.\nPrøv at løsne filtrene.",
        cex = 1.1
      )
    } else {
      df %>%
        mutate(
          OrderedThrough_label = case_when(
            OrderedThrough == "TDCNet" ~ "TDCNet",
            OrderedThrough == "Nuuday" ~ "Nuuday",
            OrderedThrough == "Unknown" ~ "Ukendt",
            TRUE ~ "Andet"
          )
        ) %>%
        group_by(OrderedThrough_label) %>%
        summarise(high_risk_share = mean(risk_level == "Høj"), .groups = "drop") %>%
        ggplot(
          aes(
            x = factor(OrderedThrough_label, levels = c("TDCNet", "Nuuday", "Andet", "Ukendt")),
            y = high_risk_share
          )
        ) +
        geom_col(fill = tdc_blue, width = 0.65) +
        scale_y_continuous(labels = percent_format(accuracy = 1)) +
        labs(x = NULL, y = "Andel højrisiko") +
        theme_minimal(base_size = 13) +
        theme(panel.grid.minor = element_blank())
    }
  })
  
  ####################################################
  
  #### Model og metode ####
  
  output$model_info_text <- renderUI({
    HTML(paste0(
      "<p><b>Model:</b> XGBoost anvendes som primær scoringsmodel.</p>",
      "<p><b>Cutoff:</b> Klassifikation i modellen er baseret på et Youden-cutoff estimeret på træningsdata (",
      round(xgb_cutoff_youden, 3), ").</p>",
      "<p><b>Risikoniveauer i dashboardet:</b> Lav risiko ligger under model-cutoff, middel risiko ligger mellem cutoff og 0,50, og høj risiko ligger fra 0,50 og opefter. Disse niveauer er operationelle segmenter til prioritering og ikke separate modelestimater.</p>",
      "<p><b>Formål:</b> Dashboardet bruges til at prioritere ordrer efter risiko og støtte opfølgning på de mest kritiske sager.</p>",
      "<p><b>Vigtigt:</b> Risikoscoren er en sandsynlighed, ikke en sikker forudsigelse. Primær risikofaktor er en forenklet, regelbaseret klassifikation, der fremhæver udvalgte forhold med særlig handlingsværdi. Risikofaktorer, ansvarlig funktion og anbefalet handling er tilsvarende handlingsorienterede fortolkninger og ikke individuelle model-forklaringer.</p>",
      "<p><b>Variable importance:</b> Figuren for XGBoost viser variablenes relative modelbetydning målt ved gain, dvs. hvor meget de enkelte variable bidrager til modellens opdeling og risikovurdering.</p>",
      "<p><b>Modelestimeret antal annulleringer:</b> Dette tal er summen af de estimerede annulleringssandsynligheder i det valgte udsnit og skal fortolkes som et modelbaseret forventningstal.</p>",
      "<p><b>Sammenhæng til analysen:</b> Dashboardet bygger på de samme centrale risikofaktorer, der blev identificeret i EDA og modellerne, herunder lead time, teknikerbehov, manglende afklaring, installationstype og ombookninger.</p>"
    ))
  })
}

########################################################
#### Kør app ####

shinyApp(ui, server)
