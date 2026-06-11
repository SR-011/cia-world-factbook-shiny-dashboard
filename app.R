library(shiny)
library(jsonlite)
library(ggplot2)
library(plotly)
library(dplyr)
library(countrycode)

raw <- readLines("data_cia2.json", encoding = "UTF-8", warn = FALSE)
raw[1] <- gsub("^\xef\xbb\xbf", "", raw[1])
data_cia <- fromJSON(paste(raw, collapse = "\n"))

world_map <- map_data("world")
world_map$ISO3 <- countrycode::countrycode(
  sourcevar = world_map$region,
  origin = "country.name",
  destination = "iso3c",
  nomatch = NA
)
map_data_full <- left_join(world_map, data_cia, by = "ISO3")

var_choices <- c(
  "Expenditure on education"  = "expenditure",
  "Youth unemployment rate"   = "youth_unempl_rate",
  "Net migration rate"        = "net_migr_rate",
  "Population growth rate"    = "pop_growth_rate",
  "Electricity from fossil fuels" = "electricity_fossil_fuel",
  "Life expectancy"           = "life_expectancy"
)

size_choices <- c("Population" = "population", "Area" = "area")

cb_palette <- c(
  Africa   = "#E69F00",
  Americas = "#56B4E9",
  Asia     = "#009E73",
  Europe   = "#CC79A7",
  Oceania  = "#0072B2"
)

ui <- fluidPage(
  titlePanel("CIA World Factbook 2020"),
  p(em("This app allows interactive exploration of selected variables from the CIA World Factbook 2020 dataset.")),

  tabsetPanel(

    tabPanel("Univariate analysis",
      sidebarLayout(
        sidebarPanel(
          selectInput("uni_var", "Select a variable:", choices = var_choices),
          actionButton("show_table", "View raw data"),
          DT::DTOutput("raw_table")
        ),
        mainPanel(
          tabsetPanel(
            tabPanel("Map",
              p(em("The map contains values of the selected variable. Countries with gray areas have a missing value.")),
              plotlyOutput("map_plot", height = "500px")
            ),
            tabPanel("Global analysis",
              plotlyOutput("global_hist_density", height = "350px"),
              plotlyOutput("global_boxplot", height = "350px")
            ),
            tabPanel("Analysis per continent",
              plotlyOutput("cont_density", height = "350px"),
              plotlyOutput("cont_boxplot", height = "350px")
            )
          )
        )
      )
    ),

    tabPanel("Multivariate analysis",
      sidebarLayout(
        sidebarPanel(
          selectInput("mv_var1", "Select variable 1:", choices = var_choices),
          selectInput("mv_var2", "Select variable 2:", choices = var_choices,
                      selected = "youth_unempl_rate"),
          selectInput("mv_size", "Scale points by:", choices = size_choices)
        ),
        mainPanel(
          plotlyOutput("scatter_plot", height = "550px")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  uni_var <- reactive(input$uni_var)
  mv_var1 <- reactive(input$mv_var1)
  mv_var2 <- reactive(input$mv_var2)
  mv_size <- reactive(input$mv_size)

  uni_label <- reactive(names(var_choices)[var_choices == uni_var()])
  mv_label1 <- reactive(names(var_choices)[var_choices == mv_var1()])
  mv_label2 <- reactive(names(var_choices)[var_choices == mv_var2()])
  mv_size_label <- reactive(names(size_choices)[size_choices == mv_size()])

  table_visible <- reactiveVal(FALSE)
  observeEvent(input$show_table, {
    table_visible(!table_visible())
  })

  output$raw_table <- DT::renderDT({
    req(table_visible())
    df <- data_cia %>%
      select(Country = country, Continent = continent, !!uni_label() := !!sym(uni_var())) %>%
      arrange(Country)
    DT::datatable(df, options = list(pageLength = 15), rownames = FALSE)
  })

  output$map_plot <- renderPlotly({
    var  <- uni_var()
    lbl  <- uni_label()
    df   <- map_data_full
    df$tooltip_val <- df[[var]]
    p <- ggplot(df, aes(x = long, y = lat, group = group,
                        fill = .data[[var]],
                        text = paste0("Country: ", country, "<br>", lbl, ": ", round(tooltip_val, 2)))) +
      geom_polygon(colour = "white", linewidth = 0.1) +
      scale_fill_viridis_c(name = lbl, na.value = "grey70") +
      labs(x = "long", y = "lat") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  output$global_hist_density <- renderPlotly({
    var <- uni_var()
    lbl <- uni_label()
    df  <- data_cia %>% filter(!is.na(.data[[var]]))
    p <- ggplot(df, aes(x = .data[[var]])) +
      geom_histogram(aes(y = after_stat(density)), fill = "steelblue", alpha = 0.5, bins = 30) +
      geom_density(colour = "#E69F00", linewidth = 1) +
      labs(x = lbl, y = "Density") +
      theme_minimal()
    ggplotly(p)
  })

  output$global_boxplot <- renderPlotly({
    var <- uni_var()
    lbl <- uni_label()
    df  <- data_cia %>% filter(!is.na(.data[[var]]))
    p <- ggplot(df, aes(y = .data[[var]])) +
      geom_boxplot(fill = "steelblue", alpha = 0.6) +
      labs(y = lbl) +
      theme_minimal() +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
    ggplotly(p)
  })

  output$cont_density <- renderPlotly({
    var <- uni_var()
    lbl <- uni_label()
    df  <- data_cia %>% filter(!is.na(.data[[var]]), !is.na(continent))
    p <- ggplot(df, aes(x = .data[[var]], fill = continent, colour = continent)) +
      geom_density(alpha = 0.3) +
      scale_fill_manual(values = cb_palette) +
      scale_colour_manual(values = cb_palette) +
      labs(x = lbl, y = "Density", fill = "Continent", colour = "Continent") +
      theme_minimal()
    ggplotly(p)
  })

  output$cont_boxplot <- renderPlotly({
    var <- uni_var()
    lbl <- uni_label()
    df  <- data_cia %>% filter(!is.na(.data[[var]]), !is.na(continent))
    p <- ggplot(df, aes(x = continent, y = .data[[var]], fill = continent)) +
      geom_boxplot(alpha = 0.7) +
      scale_fill_manual(values = cb_palette) +
      labs(x = "Continent", y = lbl) +
      theme_minimal() +
      theme(legend.position = "none")
    ggplotly(p)
  })

  output$scatter_plot <- renderPlotly({
    v1   <- mv_var1()
    v2   <- mv_var2()
    sz   <- mv_size()
    l1   <- mv_label1()
    l2   <- mv_label2()
    szl  <- mv_size_label()
    df   <- data_cia %>% filter(!is.na(.data[[v1]]), !is.na(.data[[v2]]),
                                !is.na(.data[[sz]]), !is.na(continent))
    p <- ggplot(df, aes(x = .data[[v1]], y = .data[[v2]], colour = continent)) +
      geom_point(aes(size = .data[[sz]], text = country), alpha = 0.7) +
      geom_smooth(aes(group = continent), method = "loess", se = FALSE, linewidth = 0.8) +
      scale_colour_manual(values = cb_palette) +
      scale_size_continuous(name = szl) +
      labs(x = l1, y = l2, colour = "Continent", title = "Scatterplot") +
      theme_minimal()
    ggplotly(p, tooltip = c("text", "x", "y"))
  })
}

shinyApp(ui, server)
