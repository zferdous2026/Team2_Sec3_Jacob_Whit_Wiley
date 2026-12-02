# =============================================================================
# Mining and Markets: Shiny app
# Compares economic indicators in U.S. counties with an active coal mine,
# counties with coal but no active mine, and counties with no coal.
#
# Data files (made by the data cleaning script):
#   app_data/panel_2023.csv  one row per county, 2023
#   app_data/panel.csv       one row per county per year, 2001-2023
# =============================================================================


# ---------- PACKAGES ----------
library(shiny)
library(bslib)      # page theme (installed automatically with shiny)
library(dplyr)
library(ggplot2)
library(leaflet)
library(sf)
library(tigris)

options(tigris_use_cache = TRUE)


# ---------- DATA ----------
panel_2023 <- read.csv("app_data/panel_2023.csv", colClasses = c(fips = "character"))
panel_all  <- read.csv("app_data/panel.csv", colClasses = c(fips = "character"))

# Order of the three groups, used in every graph
group_levels <- c("Active coal mine", "Coal, no active mine", "No coal")

# Colorblind-safe colors (Okabe-Ito), used everywhere so the groups always match
coal_colors <- c("Active coal mine"     = "#0072B2",
                 "Coal, no active mine" = "#D55E00",
                 "No coal"              = "grey60")

# Colors for the county-vs-county tab (different from the group colors on purpose)
compare_colors <- c("County A" = "#009E73", "County B" = "#CC79A7", "All counties (median)" = "grey60")

# Graph data: drop Puerto Rico (no income/GDP data), set group order,
# and turn mining share into a percent
graph_2023 <- panel_2023 %>%
  filter(state != "PR") %>%
  mutate(coal_status = factor(coal_status, levels = group_levels),
         mining_share_pct = mining_share_gdp * 100)

graph_all <- panel_all %>%
  filter(state != "PR") %>%
  mutate(coal_status = factor(coal_status, levels = group_levels),
         mining_share_pct = mining_share_gdp * 100)

# Dropdown choices: "label people see" = "column name"
indicator_choices <- c("Unemployment rate (%)"       = "unemployment_rate",
                       "Per-capita income ($)"       = "per_capita_income",
                       "Median household income ($)" = "median_household_income_2022",
                       "GDP per person ($)"          = "gdp_per_capita")

# Line graph choices (median household income is only for 2022, so it is left out)
trend_choices <- c("Unemployment rate (%)"   = "unemployment_rate",
                   "Per-capita income ($)"   = "per_capita_income",
                   "GDP per person ($)"      = "gdp_per_capita",
                   "Mining share of GDP (%)" = "mining_share_pct")

# County dropdown for the compare tab: "Pike County, KY" = "21195"
county_list <- graph_2023 %>% arrange(state, county_name)
county_choices <- setNames(county_list$fips, paste0(county_list$county_name, ", ", county_list$state))

# Text formatting helpers
money <- function(x) ifelse(is.na(x), "No data", paste0("$", formatC(x, format = "f", digits = 0, big.mark = ",")))
pct   <- function(x) ifelse(is.na(x), "No data", paste0(round(x, 1), "%"))
num   <- function(x) ifelse(is.na(x), "No data", formatC(x, format = "f", digits = 0, big.mark = ","))

# Same look for every ggplot
app_theme <- theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())


# ---------- PAGE STYLE ----------
app_bs_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#0072B2",
  base_font = font_collection("Helvetica Neue", "Arial", "sans-serif")
)

app_css <- "
  body { background-color: #f4f6f9; }
  .navbar-brand { font-weight: 700; letter-spacing: 0.5px; }
  .hero {
    background: linear-gradient(120deg, #1f2d3d 0%, #0072B2 100%);
    color: white; padding: 48px 40px; border-radius: 14px; margin: 20px 0 24px 0;
  }
  .hero h1 { font-weight: 700; margin-bottom: 8px; }
  .hero p  { font-size: 1.15rem; opacity: 0.9; margin: 0; }
  .content-card {
    background: white; border-radius: 14px; padding: 28px;
    box-shadow: 0 2px 10px rgba(0,0,0,0.06); margin: 20px 0;
  }
  .content-card h3 { font-weight: 700; margin-bottom: 12px; }
  .description { color: #555; font-size: 1.02rem; margin-bottom: 20px; }
  .stat-box {
    background: white; border-radius: 12px; padding: 20px 22px; margin-bottom: 16px;
    box-shadow: 0 2px 10px rgba(0,0,0,0.06); border-left: 8px solid;
  }
  .stat-label  { font-size: 0.95rem; color: #666; text-transform: uppercase; letter-spacing: 0.5px; }
  .stat-number { font-size: 2.1rem; font-weight: 700; color: #1f2d3d; }
  .stat-sub    { font-size: 0.95rem; color: #666; }
  .footer { text-align: center; color: #888; font-size: 0.9rem; padding: 24px 0 32px 0; }
"

# Wraps each tab's content in a white card with a heading and description
page_card <- function(title, description, ...) {
  div(class = "container-fluid",
      div(class = "content-card",
          h3(title),
          p(class = "description", description),
          ...))
}

# One summary box for the home page
stat_box <- function(group) {
  d <- graph_2023 %>% filter(coal_status == group)
  div(class = "stat-box", style = paste0("border-left-color:", coal_colors[[group]], ";"),
      div(class = "stat-label", group),
      div(class = "stat-number", num(nrow(d)), " counties"),
      div(class = "stat-sub",
          "Median unemployment: ", pct(median(d$unemployment_rate, na.rm = TRUE)), br(),
          "Median household income: ", money(median(d$median_household_income_2022, na.rm = TRUE))))
}


# ---------- MAP PREP (runs once when the app starts) ----------
shapes <- counties(cb = TRUE, resolution = "20m", year = 2023) %>%
  filter(as.integer(STATEFP) < 60) %>%
  st_transform(4326)

map_data <- shapes %>%
  left_join(panel_2023, by = c("GEOID" = "fips")) %>%
  mutate(county_name = ifelse(is.na(county_name), NAMELSAD, county_name),
         state = ifelse(is.na(state), STUSPS, state),
         coal_status = ifelse(is.na(coal_status), "No data", coal_status),
         popup = paste0(
           "<b>", county_name, ", ", state, "</b><br>",
           "Coal status: ", coal_status, "<br><br>",
           "Unemployment rate: ", pct(unemployment_rate), "<br>",
           "Per-capita income: ", money(per_capita_income), "<br>",
           "Median household income (2022): ", money(median_household_income_2022), "<br>",
           "GDP per person: ", money(gdp_per_capita), "<br>",
           "Mining share of GDP: ", pct(mining_share_gdp * 100), "<br>",
           "Population: ", num(population), "<br><br>",
           "Active coal mines (2024): ", num(coal_mines_2024), "<br>",
           "Coal production (2024, thousand tons): ", num(coal_production_2024)))

map_pal <- colorFactor(c(unname(coal_colors), "white"),
                       levels = c(group_levels, "No data"))


# ---------- GRAPH 2 & 3 PREP: medians for each group ----------
summ <- graph_2023 %>%
  group_by(coal_status) %>%
  summarise(unemployment = median(unemployment_rate, na.rm = TRUE),
            pc_income = median(per_capita_income, na.rm = TRUE),
            hh_income = median(median_household_income_2022, na.rm = TRUE),
            gdp_pc = median(gdp_per_capita, na.rm = TRUE))

all_indicators <- rbind(
  data.frame(coal_status = summ$coal_status, indicator = "Unemployment rate (%)", value = summ$unemployment),
  data.frame(coal_status = summ$coal_status, indicator = "Per-capita income ($)", value = summ$pc_income),
  data.frame(coal_status = summ$coal_status, indicator = "Median household income ($)", value = summ$hh_income),
  data.frame(coal_status = summ$coal_status, indicator = "GDP per person ($)", value = summ$gdp_pc)
)

base <- summ %>% filter(coal_status == "No coal")
coal_groups <- summ %>% filter(coal_status != "No coal")

pct_diff <- function(x, b) (x / b - 1) * 100

diffs <- rbind(
  data.frame(coal_status = coal_groups$coal_status, indicator = "Unemployment rate",
             diff = pct_diff(coal_groups$unemployment, base$unemployment)),
  data.frame(coal_status = coal_groups$coal_status, indicator = "Per-capita income",
             diff = pct_diff(coal_groups$pc_income, base$pc_income)),
  data.frame(coal_status = coal_groups$coal_status, indicator = "Median household income",
             diff = pct_diff(coal_groups$hh_income, base$hh_income)),
  data.frame(coal_status = coal_groups$coal_status, indicator = "GDP per person",
             diff = pct_diff(coal_groups$gdp_pc, base$gdp_pc))
)

# Median of every county, used as the reference bar on the compare tab
all_medians <- c(unemployment_rate = median(graph_2023$unemployment_rate, na.rm = TRUE),
                 per_capita_income = median(graph_2023$per_capita_income, na.rm = TRUE),
                 median_household_income_2022 = median(graph_2023$median_household_income_2022, na.rm = TRUE),
                 gdp_per_capita = median(graph_2023$gdp_per_capita, na.rm = TRUE))


# ---------- UI ----------
ui <- navbarPage(
  title = "Mining and Markets",
  theme = app_bs_theme,
  header = tags$head(tags$style(HTML(app_css))),
  footer = div(class = "footer",
               "Data: U.S. Bureau of Economic Analysis, USDA Economic Research Service, ",
               "U.S. Geological Survey, U.S. Energy Information Administration"),
  
  # Home / About tab
  tabPanel("About",
           div(class = "container-fluid",
               div(class = "hero",
                   h1("Mining and Markets"),
                   p("How do counties with coal mines compare economically to the rest of the country?")),
               fluidRow(
                 column(4, stat_box("Active coal mine")),
                 column(4, stat_box("Coal, no active mine")),
                 column(4, stat_box("No coal"))
               ),
               div(class = "content-card",
                   h3("About This Project"),
                   p(strong("Project question:"), "Write the question your team is investigating here."),
                   p(strong("Data source:"), "Describe where the data comes from and the year."),
                   p(strong("Team members:"), "List all team members' names here.")))
  ),
  
  # Graph 1: map
  tabPanel("Map",
           page_card("Coal Status and Economic Conditions by County (2023)",
                     "Description: what the map shows, the main pattern you see, and why it matters.
                      Click a county to see its details.",
                     leafletOutput("county_map", height = 650))
  ),
  
  # Graphs 2 and 3 grouped under one menu
  navbarMenu("Group Comparisons",
             tabPanel("Indicators",
                      page_card("Economic Indicators by Coal Status, 2023",
                                "Description: what the graph shows, the main pattern (with numbers), and why it matters.",
                                plotOutput("indicators_graph", height = "450px"))
             ),
             tabPanel("Difference",
                      page_card("Coal Counties vs. Counties Without Coal, 2023",
                                "Description: what the graph shows, the main pattern (with numbers), and why it matters.",
                                plotOutput("difference_graph", height = "450px"))
             ),
             tabPanel("Spread",
                      page_card("How Much Do Counties Vary Within Each Group? (2023)",
                                "Description: what the graph shows, the main pattern (with numbers), and why it matters.",
                                sidebarLayout(
                                  sidebarPanel(
                                    selectInput("box_var", "Indicator", choices = indicator_choices),
                                    checkboxInput("box_zoom", "Zoom in (hide the most extreme counties)", value = TRUE),
                                    width = 3),
                                  mainPanel(plotOutput("box_graph", height = "450px"), width = 9)))
             )
  ),
  
  # Graph 5: scatter plot
  tabPanel("Relationship",
           page_card("Unemployment vs. Household Income by Coal Status (2023)",
                     "Description: what the graph shows, the main pattern (with numbers), and why it matters.",
                     sidebarLayout(
                       sidebarPanel(
                         checkboxGroupInput("scatter_groups", "Show groups",
                                            choices = group_levels, selected = group_levels),
                         checkboxInput("scatter_lines", "Show trend lines", value = TRUE),
                         width = 3),
                       mainPanel(plotOutput("scatter_graph", height = "450px"), width = 9)))
  ),
  
  # Graph 6: line graph over time
  tabPanel("Over Time",
           page_card("How Have Coal Counties Changed Since 2001?",
                     "Description: what the graph shows, the main pattern (with numbers), and why it matters.",
                     sidebarLayout(
                       sidebarPanel(
                         selectInput("trend_var", "Indicator", choices = trend_choices),
                         sliderInput("trend_years", "Years", min = 2001, max = 2023,
                                     value = c(2001, 2023), step = 1, sep = ""),
                         width = 3),
                       mainPanel(plotOutput("trend_graph", height = "450px"), width = 9)))
  ),
  
  # Graph 7: county vs. county
  tabPanel("Compare Counties",
           page_card("Compare Two Counties (2023)",
                     "Description: pick any two counties to compare them side by side with the median U.S. county.",
                     fluidRow(
                       column(6, selectizeInput("county_a", "County A", choices = county_choices,
                                                selected = "21195")),   # Pike County, KY
                       column(6, selectizeInput("county_b", "County B", choices = county_choices,
                                                selected = "56005"))    # Campbell County, WY
                     ),
                     fluidRow(
                       column(5, tableOutput("compare_table")),
                       column(7, plotOutput("compare_graph", height = "450px"))
                     ))
  ),
  
  # Data table
  tabPanel("Data",
           page_card("Dataset",
                     "The first 20 rows of the 2023 dataset. Use the menu to show one coal group.",
                     selectInput("table_group", "Show counties with coal status",
                                 choices = c("All", group_levels)),
                     div(style = "overflow-x: auto;", tableOutput("data_table")))
  )
)


# ---------- SERVER ----------
server <- function(input, output, session) {
  
  # Graph 1: map of coal status, click a county for details
  output$county_map <- renderLeaflet({
    leaflet(map_data) %>%
      addProviderTiles(providers$OpenStreetMap) %>%
      setView(lng = -96, lat = 38, zoom = 4) %>%
      addPolygons(fillColor = ~map_pal(coal_status),
                  fillOpacity = 0.75,
                  color = "white",
                  weight = 0.3,
                  label = ~paste0(county_name, ", ", state),
                  popup = ~popup,
                  highlightOptions = highlightOptions(weight = 2, color = "black", bringToFront = TRUE)) %>%
      addLegend("bottomright", pal = map_pal, values = ~coal_status, title = "Coal status")
  })
  
  # Graph 2: median of each indicator, one panel per indicator
  output$indicators_graph <- renderPlot({
    ggplot(all_indicators, aes(coal_status, value, fill = coal_status)) +
      geom_col() +
      facet_wrap(~indicator, scales = "free_y", nrow = 1) +
      scale_fill_manual(values = coal_colors) +
      labs(title = "Economic indicators by coal status, 2023 (median county)",
           x = "", y = "", fill = "") +
      app_theme +
      theme(axis.text.x = element_blank())
  })
  
  # Graph 3: % difference from the median no-coal county
  output$difference_graph <- renderPlot({
    ggplot(diffs, aes(indicator, diff, fill = coal_status)) +
      geom_col(position = "dodge") +
      geom_hline(yintercept = 0) +
      coord_flip() +
      scale_fill_manual(values = coal_colors) +
      labs(title = "Coal counties vs. counties without coal, 2023",
           x = "", y = "% difference from the median no-coal county", fill = "") +
      app_theme
  })
  
  # Graph 4: box plot of the chosen indicator
  output$box_graph <- renderPlot({
    box_data <- graph_2023
    box_data$value <- box_data[[input$box_var]]
    var_label <- names(indicator_choices)[indicator_choices == input$box_var]
    
    g <- ggplot(box_data, aes(coal_status, value, fill = coal_status)) +
      geom_boxplot() +
      scale_fill_manual(values = coal_colors) +
      labs(title = paste(var_label, "by coal status, 2023"),
           x = "", y = var_label) +
      app_theme +
      theme(legend.position = "none")
    
    # zoom the y-axis to the middle 98% of counties (no data is removed)
    if (input$box_zoom) {
      g <- g + coord_cartesian(ylim = quantile(box_data$value, c(0.01, 0.99), na.rm = TRUE))
    }
    g
  })
  
  # Graph 5: scatter plot of unemployment vs. household income
  output$scatter_graph <- renderPlot({
    req(input$scatter_groups)
    scatter_data <- graph_2023 %>%
      filter(coal_status %in% input$scatter_groups) %>%
      arrange(desc(coal_status))   # draw "No coal" first so the coal groups sit on top
    
    g <- ggplot(scatter_data, aes(unemployment_rate, median_household_income_2022,
                                  color = coal_status)) +
      geom_point(alpha = 0.5) +
      scale_color_manual(values = coal_colors) +
      labs(title = "Unemployment vs. household income, 2023",
           x = "Unemployment rate (%)", y = "Median household income, 2022 ($)",
           color = "") +
      app_theme
    
    if (input$scatter_lines) {
      g <- g + geom_smooth(method = "lm", se = FALSE, linewidth = 1.2)
    }
    g
  })
  
  # Graph 6: median of the chosen indicator each year
  output$trend_graph <- renderPlot({
    var_label <- names(trend_choices)[trend_choices == input$trend_var]
    
    graph_all %>%
      filter(year >= input$trend_years[1], year <= input$trend_years[2]) %>%
      group_by(year, coal_status) %>%
      summarise(value = median(.data[[input$trend_var]], na.rm = TRUE), .groups = "drop") %>%
      ggplot(aes(year, value, color = coal_status)) +
      geom_line(linewidth = 1.2) +
      geom_point() +
      scale_color_manual(values = coal_colors) +
      labs(title = paste(var_label, "over time (median county)"),
           x = "Year", y = var_label, color = "") +
      app_theme
  })
  
  # Compare tab: the two chosen counties
  county_a <- reactive({ graph_2023 %>% filter(fips == input$county_a) })
  county_b <- reactive({ graph_2023 %>% filter(fips == input$county_b) })
  
  # Compare tab: side-by-side table
  output$compare_table <- renderTable({
    req(nrow(county_a()) == 1, nrow(county_b()) == 1)
    a <- county_a()
    b <- county_b()
    
    compare <- data.frame(
      Indicator = c("Coal status", "Population", "Unemployment rate", "Per-capita income",
                    "Median household income (2022)", "GDP per person", "Mining share of GDP",
                    "Active coal mines (2024)", "Coal production (2024, thousand tons)"),
      A = c(as.character(a$coal_status), num(a$population), pct(a$unemployment_rate),
            money(a$per_capita_income), money(a$median_household_income_2022),
            money(a$gdp_per_capita), pct(a$mining_share_pct),
            num(a$coal_mines_2024), num(a$coal_production_2024)),
      B = c(as.character(b$coal_status), num(b$population), pct(b$unemployment_rate),
            money(b$per_capita_income), money(b$median_household_income_2022),
            money(b$gdp_per_capita), pct(b$mining_share_pct),
            num(b$coal_mines_2024), num(b$coal_production_2024))
    )
    names(compare)[2] <- paste0(a$county_name, ", ", a$state)
    names(compare)[3] <- paste0(b$county_name, ", ", b$state)
    compare
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  # Compare tab: bar chart of the two counties vs. the median county
  output$compare_graph <- renderPlot({
    req(nrow(county_a()) == 1, nrow(county_b()) == 1)
    a <- county_a()
    b <- county_b()
    
    compare_long <- rbind(
      data.frame(who = "County A", indicator = names(indicator_choices),
                 value = c(a$unemployment_rate, a$per_capita_income,
                           a$median_household_income_2022, a$gdp_per_capita)),
      data.frame(who = "County B", indicator = names(indicator_choices),
                 value = c(b$unemployment_rate, b$per_capita_income,
                           b$median_household_income_2022, b$gdp_per_capita)),
      data.frame(who = "All counties (median)", indicator = names(indicator_choices),
                 value = unname(all_medians))
    )
    compare_long$who <- factor(compare_long$who, levels = names(compare_colors))
    
    ggplot(compare_long, aes(who, value, fill = who)) +
      geom_col() +
      facet_wrap(~indicator, scales = "free_y", nrow = 2) +
      scale_fill_manual(values = compare_colors,
                        labels = c(paste0(a$county_name, ", ", a$state),
                                   paste0(b$county_name, ", ", b$state),
                                   "All counties (median)")) +
      labs(title = "County A vs. County B", x = "", y = "", fill = "") +
      app_theme +
      theme(axis.text.x = element_blank())
  })
  
  # Data table: first 20 rows, filtered by coal status
  output$data_table <- renderTable({
    table_data <- panel_2023
    if (input$table_group != "All") {
      table_data <- table_data %>% filter(coal_status == input$table_group)
    }
    head(table_data, 20)
  }, striped = TRUE, hover = TRUE)
}

shinyApp(ui = ui, server = server)