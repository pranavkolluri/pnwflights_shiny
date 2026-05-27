library(shiny)
library(tidyverse)
library(gt)

# Load csv data (instead of pnwflights14 for shinylive)
flights <- read_csv("data/flights.csv", show_col_types = FALSE)
airlines <- read_csv("data/airlines.csv", show_col_types = FALSE)
weather <- read_csv("data/weather.csv", show_col_types = FALSE)

# (made these by selecting the airlines, the weather data, and the flight data in R and writing them each to a CSV so that it all runs in browser)

# sort out the dropdowns 
carrier_choices <- flights %>%
  distinct(carrier) %>%
  left_join(airlines, by = "carrier") %>%
  arrange(name) %>%
  {setNames(.$carrier, .$name)}

month_choices <- setNames(1:12, month.name)


# Tab 1: Carrier delays
# Pick an origin airport, server returns bar chart and table

makePlot1 <- function(origin_val) {
  flights %>%
    filter(origin == origin_val, !is.na(dep_delay)) %>%
    left_join(airlines, by = "carrier") %>%
    group_by(name) %>%
    summarise(avg_delay = mean(dep_delay), .groups = "drop") %>%
    arrange(avg_delay) %>%
    mutate(name = fct_inorder(name), over = avg_delay > 0) %>%
    ggplot(aes(x = avg_delay, y = name, fill = over)) +
    geom_col(show.legend = FALSE) +
    geom_vline(xintercept = 0, linewidth = 0.4, color = "grey40") +
    scale_fill_manual(values = c("TRUE" = "#e15759", "FALSE" = "#4e79a7")) +
    labs(title = paste0("Average Departure Delay by Carrier: ", origin_val),
      x = "Avg Delay (minutes)", y = NULL) +
    theme_minimal(base_size = 14)
}

makeTable1 <- function(origin_val) {
  flights %>%
    filter(origin == origin_val, !is.na(dep_delay)) %>%
    left_join(airlines, by = "carrier") %>%
    group_by(Airline = name) %>%
    summarise(
      Flights = n(), `Avg Delay` = round(mean(dep_delay), 1),
      `On-Time %` = round(mean(dep_delay <= 15) * 100, 1),
      .groups = "drop") %>%
    arrange(`Avg Delay`) %>%
    gt() %>%
    tab_header(
      title = paste0("Carrier Performance: ", origin_val),
      subtitle = "Sorted by average departure delay"
    ) %>%
    cols_label(`Avg Delay` = "Avg Delay (min)") %>%
    fmt_number(columns = Flights, use_seps = TRUE, decimals = 0) %>%
    tab_source_note(md("From `pnwflights14`, 2014 flights"))
}


# Tab 2: Monthly Performance
# Pick a carrier, return line chart and table of avg delay & on-time by month

makePlot2 <- function(carrier_val) {
  cname <- airlines %>% filter(carrier == carrier_val) %>% pull(name)

  flights %>%
    filter(carrier == carrier_val, !is.na(dep_delay)) %>%
    group_by(month) %>%
    summarise(
      avg_delay = mean(dep_delay),
      on_time_pct = mean(dep_delay <= 15) * 100,
      .groups = "drop"
    ) %>%
    ggplot(aes(x = month)) +
    geom_line(aes(y = avg_delay, color = "Avg Delay (min)"), linewidth = 1.2) +
    geom_point(aes(y = avg_delay, color = "Avg Delay (min)"), size = 3) +
    geom_line(aes(y = on_time_pct, color = "On-Time % (<=15 min)"), linewidth = 1.2, linetype = "dashed") +
    geom_point(aes(y = on_time_pct, color = "On-Time % (<=15 min)"), size = 3) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    scale_color_manual(values = c("Avg Delay (min)" = "#e15759", "On-Time % (<=15 min)" = "#4e79a7")) +
    labs(title = paste0("Monthly Performance — ", cname), x = NULL, y = "Value", color = NULL) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
}

makeTable2 <- function(carrier_val) {
  cname <- airlines %>% filter(carrier == carrier_val) %>% pull(name)
  flights %>%
    filter(carrier == carrier_val, !is.na(dep_delay)) %>%
    group_by(month) %>%
    summarise(
      Flights = n(),
      `Avg Delay` = round(mean(dep_delay), 1),
      `On-Time %` = round(mean(dep_delay <= 15) * 100, 1),
      .groups = "drop"
    ) %>%
    mutate(Month = month.name[month]) %>%
    select(Month, Flights, `Avg Delay`, `On-Time %`) %>%
    gt() %>%
    tab_header(title = paste0("Monthly Performance: ", cname),
      subtitle = "On-time = departed <= 15 min late") %>%
    cols_label(`Avg Delay` = "Avg Delay (min)") %>%
    fmt_number(columns = Flights, use_seps = TRUE, decimals = 0) %>%
    tab_source_note(md("From `pnwflights14`, 2014 flights"))
}


# Tab3: Weather v delays
# Pick origin + month, then server will scatter (visibility vs. delay) with worst-days table

makePlot3 <- function(origin_val, month_val) {
  flight_daily <- flights %>%
    filter(origin == origin_val, month == month_val, !is.na(dep_delay)) %>%
    group_by(day) %>%
    summarise(avg_delay = mean(dep_delay), .groups = "drop")

  weather_daily <- weather %>%
    filter(origin == origin_val, month == month_val) %>%
    group_by(day) %>%
    summarise(
      avg_visib = mean(visib,  na.rm = TRUE),
      avg_precip = sum(precip,  na.rm = TRUE),
      .groups = "drop"
    )

  joined <- inner_join(flight_daily, weather_daily, by = "day")

  ggplot(joined, aes(x = avg_visib, y = avg_delay)) +
    geom_point(aes(size = avg_precip), color = "#4e79a7", alpha = 0.75) +
    geom_smooth(method = "lm", se = FALSE, color = "#e15759", linetype = "dashed", linewidth = 1) +
    labs(
      title = paste0("Visibility vs. Departure Delays:  ",
                     origin_val, " (", month.name[month_val], ")"),
      x = "Avg Visibility (miles)",
      y = "Avg Departure Delay (min)",
      size = "Precip (inches)"
    ) +
    theme_minimal(base_size = 14)
}

makeTable3 <- function(origin_val, month_val) {
  flight_daily <- flights %>%
    filter(origin == origin_val, month == month_val, !is.na(dep_delay)) %>%
    group_by(day) %>%
    summarise(
      avg_delay = round(mean(dep_delay), 1),
      n_flights = n(),
      .groups = "drop"
    )

  weather_daily <- weather %>%
    filter(origin == origin_val, month == month_val) %>%
    group_by(day) %>%
    summarise(
      `Visibility (mi)` = round(mean(visib, na.rm = TRUE), 1),
      `Precip (inches)` = round(sum(precip, na.rm = TRUE), 3),
      `Wind (mph)` = round(mean(wind_speed, na.rm = TRUE), 1),
      .groups = "drop"
    )

  inner_join(flight_daily, weather_daily, by = "day") %>%
    arrange(desc(avg_delay)) %>%
    slice_head(n = 10) %>%
    mutate(Date = paste0(month.abb[month_val], " ", day)) %>%
    select(
      Date,
      Flights = n_flights,
      `Avg Delay (min)` = avg_delay,
      `Visibility (mi)`,
      `Precip (inches)`,
      `Wind (mph)`
    ) %>%
    gt() %>%
    tab_header(title = paste0("Top 10 Highest-Delay Days: ", origin_val),
      subtitle = paste0(month.name[month_val], " 2014")) %>%
    fmt_number(columns = Flights, use_seps = TRUE, decimals = 0) %>%
    tab_source_note(md("From `pnwflights14`, weather joined by day"))
}

# UI gubbins

ui <- fluidPage(
  titlePanel("PNWFlights14 Data Explorer!"),

  tabsetPanel(
    # tab 1 (the carrier delay bit)
    tabPanel("Carrier Delays",
      sidebarLayout(
        sidebarPanel(
          selectInput("origin_A", "Origin Airport",
                      choices = c("Portland (PDX)" = "PDX",
                                  "Seattle (SEA)" = "SEA"))
        ),
        mainPanel(
          plotOutput("plot1"), gt_output("table1"))
      )
    ),

    # Tab 2 (Monthly Performance)
    tabPanel("Monthly Performance",
      sidebarLayout(
        sidebarPanel(
          selectInput("carrier_B", "Airline", choices = carrier_choices)),
        mainPanel(plotOutput("plot2"), gt_output("table2"))
      )
    ),

    # Tab 3 (Weather v Delays)
    tabPanel("Weather vs. Delays",
      sidebarLayout(
        sidebarPanel(
          selectInput("origin_C", "Origin Airport",
                      choices  = c("Portland (PDX)" = "PDX",
                                   "Seattle  (SEA)" = "SEA")),
          selectInput("month_C", "Month", choices = month_choices, selected = 1)
        ),
        mainPanel(plotOutput("plot3"), gt_output("table3"))
      )
    )
  )
)


# Server

server <- function(input, output, session) {

  # Carrier delays tab
  output$plot1  <- renderPlot(makePlot1(input$origin_A))
  output$table1 <- render_gt(makeTable1(input$origin_A))

  # Monthly performance tab
  output$plot2  <- renderPlot(makePlot2(input$carrier_B))
  output$table2 <- render_gt(makeTable2(input$carrier_B))

  # Weather v delays tab
  output$plot3  <- renderPlot(makePlot3(input$origin_C, as.integer(input$month_C)))
  output$table3 <- render_gt(makeTable3(input$origin_C, as.integer(input$month_C)))

}

shinyApp(ui = ui, server = server)
