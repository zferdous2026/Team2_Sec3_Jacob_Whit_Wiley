# =============================================================================
# Mining Metrics: Shiny app
# Compares economic indicators in U.S. counties with an active coal mine,
# counties with coal but no active mine, and counties with no coal.
#
# Data files (made by the data cleaning script):
#   app_data/panel_2023.csv  one row per county, 2023
#   app_data/panel.csv       one row per county per year, 2001-2023
#
# Team photos (optional): put joseph.jpg, whit.jpg and wiley.jpg in a folder
# called www/ next to this file. Until then, the app shows a letter circle.
# =============================================================================


# ---------- PACKAGES ----------
library(shiny)
library(dplyr)
library(ggplot2)
library(leaflet)
library(sf)
library(tigris)

options(tigris_use_cache = TRUE)

# Lets the app show photos from the www/ folder
if (dir.exists("www")) addResourcePath("team", "www")


# ---------- DATA ----------
panel_2023 <- read.csv("app_data/panel_2023.csv", colClasses = c(fips = "character"))
panel_all  <- read.csv("app_data/panel.csv", colClasses = c(fips = "character"))

# Order of the three groups, used in every graph
group_levels <- c("Active coal mine", "Coal, no active mine", "No coal")

# Colorblind-safe colors (Okabe-Ito), used everywhere so the groups always match
coal_colors <- c("Active coal mine"     = "#0072B2",
                 "Coal, no active mine" = "#D55E00",
                 "No coal"              = "grey60")

# Colors for the county-vs-county tab (gold and charcoal match the app's style)
compare_colors <- c("County A" = "#f2a900", "County B" = "#1a222c", "All counties (median)" = "grey70")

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

# County search list: "Pike County, KY" = "21195"
county_list <- graph_2023 %>% arrange(state, county_name)
county_choices <- setNames(county_list$fips, paste0(county_list$county_name, ", ", county_list$state))

# Settings that make a search box start empty with a hint
search_options <- list(placeholder = "Type a county name...",
                       onInitialize = I('function() { this.setValue(""); }'))

# Text formatting helpers
money <- function(x) ifelse(is.na(x), "No data", paste0("$", formatC(x, format = "f", digits = 0, big.mark = ",")))
pct   <- function(x) ifelse(is.na(x), "No data", paste0(round(x, 1), "%"))
num   <- function(x) ifelse(is.na(x), "No data", formatC(x, format = "f", digits = 0, big.mark = ","))

# Same look for every ggplot
app_theme <- theme_minimal(base_size = 16) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 20, color = "#0b0f14"),
        strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank())


# ---------- HOME PAGE STATS (live from the data) ----------
n_counties <- nrow(graph_2023)
n_coal     <- sum(graph_2023$coal_status != "No coal", na.rm = TRUE)
n_active   <- sum(graph_2023$coal_status == "Active coal mine", na.rm = TRUE)

stat_box <- function(value, label) {
  div(class = "stat", div(class = "stat-num", value), div(class = "stat-label", label))
}

# Team member card: photo from www/ if it exists, otherwise a letter circle
headshot <- function(file, name, delay = "d1") {
  has_img <- file.exists(file.path("www", file))
  div(class = paste("member reveal", delay),
      if (has_img) img(src = paste0("team/", file), class = "headshot")
      else div(class = "headshot placeholder", substr(name, 1, 1)),
      div(class = "member-name", name))
}

# Data sources (APA style), shown on the Data tab
source_link <- function(url) tags$a(href = url, target = "_blank", url)

source_links <- tags$ul(class = "sources",
                        tags$li("U.S. Bureau of Economic Analysis. (2025). ",
                                em("CAINC1: Personal income summary: Personal income, population, per capita personal income, by county, 1969-2024"),
                                " [Data set]. ", source_link("https://apps.bea.gov/regional/downloadzip.htm")),
                        tags$li("U.S. Bureau of Economic Analysis. (2025). ",
                                em("CAGDP2: Gross domestic product (GDP) by county and metropolitan area, by industry, 2001-2024"),
                                " [Data set]. ", source_link("https://apps.bea.gov/regional/downloadzip.htm")),
                        tags$li("U.S. Department of Agriculture, Economic Research Service. (2024). ",
                                em("Unemployment and median household income for the U.S., states, and counties, 2000-23"),
                                " [Data set]. ", source_link("https://www.ers.usda.gov/data-products/county-level-data-sets/")),
                        tags$li("U.S. Energy Information Administration. (2025). ",
                                em("Annual coal report 2024, Table 2: Coal production and number of mines by state, county, and mine type"),
                                " [Data set]. ", source_link("https://www.eia.gov/coal/annual/")),
                        tags$li("U.S. Geological Survey. (n.d.). ",
                                em("Coal resource estimates by county"),
                                " [Data set]."),
                        tags$li("U.S. Census Bureau. (2023). ",
                                em("Cartographic boundary files: Counties, 1:20,000,000"),
                                " [Data set]. Accessed through the tigris R package. ",
                                source_link("https://www.census.gov/geographies/mapping-files/time-series/geo/cartographic-boundary.html"))
)

# Research on coal mining and local economies (APA style), shown on the Data tab
research_links <- tags$ul(class = "sources",
                          tags$li("Betz, M. R., Partridge, M. D., Farren, M., & Lobao, L. (2015). Coal mining, economic development, and the
           natural resources curse. ", em("Energy Economics, 50"), ", 105-116. ",
                                  source_link("https://doi.org/10.1016/j.eneco.2015.04.005")),
                          tags$li("Black, D., McKinnish, T., & Sanders, S. (2005). The economic impact of the coal boom and bust. ",
                                  em("The Economic Journal, 115"), "(503), 449-476. ",
                                  source_link("https://doi.org/10.1111/j.1468-0297.2005.00996.x")),
                          tags$li("Sachs, J. D., & Warner, A. M. (2001). The curse of natural resources. ",
                                  em("European Economic Review, 45"), "(4-6), 827-838. ",
                                  source_link("https://doi.org/10.1016/S0014-2921(01)00125-8"))
)

# Content page layout: description panel on the left, output on the right
content_page <- function(title, finding, controls = NULL, output) {
  div(class = "page-pad",
      fluidRow(
        column(3,
               div(class = "desc",
                   h3(title),
                   h4("Key finding"),
                   p(finding),
                   if (!is.null(controls)) tagList(h4("Explore"), controls))),
        column(9, output)))
}


# ---------- STYLE ----------
app_css <- "
  body { background: #0b0f14; }
  .container-fluid { padding-left: 0; padding-right: 0; }
  .navbar { border-radius: 0; margin-bottom: 0; }
  .navbar-inverse { background-color: #0b0f14; border-color: #0b0f14; }
  .navbar-inverse .navbar-brand { letter-spacing: 3px; font-weight: 700; color: #f2a900; }
  .navbar-inverse .navbar-nav > li > a { color: #cfd6dd; letter-spacing: 1px; transition: color .25s; }
  .navbar-inverse .navbar-nav > li > a:hover { color: #f2a900; }
  .navbar-inverse .navbar-nav > .active > a,
  .navbar-inverse .navbar-nav > .active > a:hover,
  .navbar-inverse .navbar-nav > .active > a:focus { background-color: #1a222c; color: #f2a900; }

  /* smooth fade when switching tabs */
  .tab-content > .tab-pane.active { animation: fadeUp .5s ease; }
  @keyframes fadeUp { from { opacity: 0; transform: translateY(12px); } to { opacity: 1; transform: none; } }

  /* ===== HOME: full-screen snap slides ===== */
  .home-wrap { position: relative; }
  .snap { height: calc(100vh - 52px); overflow-y: scroll; scroll-snap-type: y mandatory;
          scroll-behavior: smooth; scrollbar-width: none; }
  .snap::-webkit-scrollbar { display: none; }
  .slide { height: calc(100vh - 52px); scroll-snap-align: start; scroll-snap-stop: always;
           position: relative; display: flex; flex-direction: column;
           justify-content: center; align-items: center; overflow: hidden;
           padding: 30px 20px; color: #dfe5ea; }

  /* Slide 1: hero */
  .slide-hero { text-align: center; background: #070a0e; }
  .slide-hero::before { content: ''; position: absolute; inset: 0;
    background-image: linear-gradient(rgba(242,169,0,0.06) 1px, transparent 1px),
                      linear-gradient(90deg, rgba(242,169,0,0.06) 1px, transparent 1px);
    background-size: 60px 60px;
    -webkit-mask-image: radial-gradient(ellipse at center, #000 20%, transparent 75%);
    mask-image: radial-gradient(ellipse at center, #000 20%, transparent 75%); }
  .orb { position: absolute; border-radius: 50%; filter: blur(90px); opacity: 0.5;
         animation: float 12s ease-in-out infinite; }
  .orb.o1 { width: 420px; height: 420px; background: #f2a900; top: -120px; left: 8%; opacity: 0.28; }
  .orb.o2 { width: 480px; height: 480px; background: #0072B2; bottom: -180px; right: 6%;
            opacity: 0.30; animation-delay: -5s; }
  .orb.o3 { width: 300px; height: 300px; background: #D55E00; top: 40%; left: 55%;
            opacity: 0.18; animation-delay: -8s; }
  @keyframes float { 0%,100% { transform: translate(0,0) scale(1); }
                     50% { transform: translate(40px,-30px) scale(1.12); } }
  .hero-inner { position: relative; z-index: 2; }
  .eyebrow { font-size: 14px; letter-spacing: 10px; text-transform: uppercase; color: #f2a900;
             margin-bottom: 18px; }
  .hero-title { font-size: clamp(48px, 9vw, 130px); font-weight: 900; letter-spacing: 8px;
                margin: 0; line-height: 1.05; text-transform: uppercase; color: #fff;
                text-shadow: 0 0 60px rgba(242,169,0,0.25); }
  .hero-title span { background: linear-gradient(90deg, #f2a900, #ff7a18, #f2a900);
                     background-size: 200% auto; -webkit-background-clip: text;
                     background-clip: text; -webkit-text-fill-color: transparent;
                     animation: shine 5s linear infinite; }
  @keyframes shine { to { background-position: 200% center; } }
  .tagline { font-size: 18px; letter-spacing: 6px; text-transform: uppercase; color: #9aa7b4;
             margin-top: 22px; }
  .rule { width: 90px; height: 3px; background: #f2a900; margin: 30px auto 0 auto;
          box-shadow: 0 0 18px #f2a900; }
  .stats { display: flex; gap: 50px; justify-content: center; flex-wrap: wrap; margin-top: 50px; }
  .stat-num { font-size: 40px; font-weight: 800; color: #fff; }
  .stat-label { font-size: 12px; letter-spacing: 3px; text-transform: uppercase; color: #9aa7b4; }
  .btn-start { margin-top: 44px; padding: 12px 34px; border-radius: 999px;
               background: transparent; border: 2px solid #f2a900; color: #f2a900;
               letter-spacing: 3px; text-transform: uppercase; font-weight: 700;
               transition: background .3s, color .3s, box-shadow .3s; }
  .btn-start:hover, .btn-start:focus { background: #f2a900; color: #0b0f14;
                                       box-shadow: 0 0 30px rgba(242,169,0,0.45); }

  /* Slide 2: about */
  .slide-about { background: linear-gradient(135deg, #0b0f14 0%, #121a24 100%); }
  .slide-about::after { content: 'ABOUT'; position: absolute; right: -20px; bottom: -40px;
    font-size: 260px; font-weight: 900; color: rgba(255,255,255,0.025); letter-spacing: 10px;
    pointer-events: none; }
  .slide-title { font-size: 14px; letter-spacing: 8px; text-transform: uppercase; color: #f2a900;
                 text-align: center; margin: 0 0 12px 0; }
  .slide-big { font-size: clamp(30px, 4.5vw, 54px); font-weight: 800; color: #fff; text-align: center;
               margin: 0 0 26px 0; line-height: 1.15; }
  .about-card { position: relative; z-index: 2; width: 90%; max-width: 980px; min-height: 260px; padding: 30px 40px;
                background: rgba(255,255,255,0.04); border: 1px solid rgba(242,169,0,0.25);
                border-radius: 18px; backdrop-filter: blur(6px); box-shadow: 0 20px 60px rgba(0,0,0,0.45);
                font-size: 17px; line-height: 1.7; }
  .about-card { max-height: calc(100vh - 220px); overflow-y: auto; }
  .about-card p { margin-bottom: 16px; }
  .about-card p:last-child { margin-bottom: 0; }
  .about-card a { color: #f2a900; }
  .about-card ul { margin-bottom: 6px; }
  .about-card .guide { columns: 2; column-gap: 40px; }
  .legend-row { display: flex; gap: 34px; justify-content: center; flex-wrap: wrap; margin-top: 26px;
                position: relative; z-index: 2; }
  .pill { font-size: 13px; letter-spacing: 2px; text-transform: uppercase; color: #cfd6dd; text-align: center; }
  .pill i { display: inline-block; width: 12px; height: 12px; border-radius: 50%;
            margin-right: 8px; vertical-align: middle; }
  .pill-sub { font-size: 12px; letter-spacing: 0.5px; text-transform: none; color: #9aa7b4; margin-top: 4px; }

  /* Slide 3: team */
  .slide-team { background: radial-gradient(ellipse at 50% 100%, rgba(242,169,0,0.16), transparent 60%),
                            #0b0f14; }
  .team { display: flex; flex-wrap: wrap; justify-content: center; gap: 36px; position: relative; z-index: 2; }
  .member { text-align: center; width: 230px; padding: 30px 20px;
            background: rgba(255,255,255,0.04); border: 1px solid rgba(255,255,255,0.08);
            border-radius: 18px; transition: transform .35s, border-color .35s, box-shadow .35s; }
  .member:hover { transform: translateY(-10px) !important; border-color: #f2a900;
                  box-shadow: 0 18px 50px rgba(242,169,0,0.22); }
  .headshot { width: 150px; height: 150px; border-radius: 50%; object-fit: cover;
              border: 3px solid #f2a900; display: block; margin: 0 auto 18px auto;
              box-shadow: 0 0 30px rgba(242,169,0,0.35); }
  .headshot.placeholder { background: #1f2a36; color: #f2a900; font-size: 60px;
                          line-height: 144px; text-align: center; }
  .member-name { font-size: 19px; font-weight: 700; color: #fff; }

  /* scroll reveal */
  .reveal { opacity: 0; transform: translateY(45px);
            transition: opacity .9s ease, transform .9s ease; }
  .reveal.in { opacity: 1; transform: none; }
  .d1 { transition-delay: .1s; } .d2 { transition-delay: .3s; } .d3 { transition-delay: .5s; }
  .d4 { transition-delay: .7s; }

  /* side dots */
  .dots { position: absolute; right: 22px; top: 50%; transform: translateY(-50%);
          z-index: 10; display: flex; flex-direction: column; gap: 14px; }
  .dot { width: 11px; height: 11px; border-radius: 50%; border: 2px solid #f2a900;
         cursor: pointer; transition: all .3s; }
  .dot.active { background: #f2a900; box-shadow: 0 0 12px #f2a900; transform: scale(1.3); }

  /* ===== CONTENT PAGES ===== */
  .page-pad { background: #fff; padding: 15px 20px; min-height: calc(100vh - 52px); }
  .desc { background: #f4f6f8; border-left: 5px solid #f2a900; padding: 18px 20px;
          height: calc(100vh - 100px); overflow-y: auto; }
  .desc h3 { margin-top: 0; font-weight: 700; }
  .desc h4 { margin-top: 18px; font-weight: 700; color: #b37a00; text-transform: uppercase;
             letter-spacing: 1px; font-size: 14px; }
  .desc p { font-size: 15px; line-height: 1.6; }
  .page-pad h3 { font-weight: 700; }
  .page-pad a { color: #b37a00; }
  .page-pad h4 { font-weight: 700; color: #b37a00; text-transform: uppercase; letter-spacing: 1px; font-size: 14px; }
  .sources { list-style: none; padding-left: 0; max-width: 1100px; }
  .sources li { padding-left: 2em; text-indent: -2em; margin-bottom: 8px; line-height: 1.5;
                overflow-wrap: anywhere; }   /* APA hanging indent; long links wrap */
  .table > thead > tr > th { border-bottom: 2px solid #f2a900; }
"

app_js <- "
  document.addEventListener('DOMContentLoaded', function() {
    var snap = document.querySelector('.snap');
    if (!snap) return;
    var dots = document.querySelectorAll('.dot');
    var io = new IntersectionObserver(function(entries) {
      entries.forEach(function(e) { e.target.classList.toggle('in', e.isIntersecting); });
    }, { root: snap, threshold: 0.3 });
    snap.querySelectorAll('.reveal').forEach(function(el) { io.observe(el); });
    snap.addEventListener('scroll', function() {
      var i = Math.round(snap.scrollTop / snap.clientHeight);
      dots.forEach(function(d, k) { d.classList.toggle('active', k === i); });
    });
    dots.forEach(function(d, k) {
      d.addEventListener('click', function() {
        snap.scrollTo({ top: k * snap.clientHeight, behavior: 'smooth' });
      });
    });
  });
"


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


# ---------- GROUP GRAPHS PREP: medians for each group ----------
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
  title = "Mining Metrics",
  id = "nav",
  inverse = TRUE,
  collapsible = TRUE,
  header = tags$head(tags$style(HTML(app_css)), tags$script(HTML(app_js))),
  
  # ---- Home: three full-screen slides ----
  tabPanel("Home",
           div(class = "home-wrap",
               # side dots (click to jump to a slide)
               div(class = "dots",
                   div(class = "dot active"), div(class = "dot"), div(class = "dot")),
               
               div(class = "snap",
                   # ----- SLIDE 1: HERO -----
                   div(class = "slide slide-hero",
                       div(class = "orb o1"), div(class = "orb o2"), div(class = "orb o3"),
                       div(class = "hero-inner",
                           div(class = "eyebrow reveal d1", "Data story"),
                           h1(class = "hero-title reveal d2", "Mining", br(), span("Metrics")),
                           div(class = "tagline reveal d3", "Coal, counties, and the economy"),
                           div(class = "rule reveal d3"),
                           div(class = "stats reveal d4",
                               stat_box(format(n_counties, big.mark = ","), "Counties"),
                               stat_box(format(n_coal, big.mark = ","), "With coal"),
                               stat_box(format(n_active, big.mark = ","), "With an active mine")),
                           div(class = "reveal d4",
                               actionButton("start", "Start exploring", class = "btn-start")))),
                   
                   # ----- SLIDE 2: ABOUT -----
                   div(class = "slide slide-about",
                       div(class = "slide-big reveal d1", "About"),
                       div(class = "about-card reveal d2",
                           p("Mining Metrics explores the relationship between coal mining activity and county-level
                       economic conditions throughout the United States. Our app is designed to support the
                       analysis of regional economic indicators in counties with and without coal mines.
                       Beyond visualizing economic data, Mining Metrics aims to provide a foundation for further
                       research into the factors influencing economic conditions in coal-producing communities.
                       By highlighting differences in economic performance across counties, our platform
                       encourages users to investigate potential explanations for these disparities, including
                       the relationship between natural resource extraction and regional economic development.
                       Rather than drawing definitive conclusions or establishing causation, our goal is to
                       generate meaningful research questions, support data-driven analysis, and contribute to a
                       broader understanding of why economic outcomes may differ between resource-rich
                       communities and other regions."),
                           p(strong("Limitations:")),
                           tags$ul(
                             tags$li(strong("Correlation, not causation:"), " Because many coal-producing counties are
                              rural, factors such as education, population age, and distance from urban centers
                              may contribute to the economic differences shown."),
                             tags$li(strong("Fixed mine status:"), " Trends from 2001 to 2023 treat today's
                              coal-producing counties as consistent over time, so they do not capture the effects
                              of mines opening or closing during that period.")))),
                   
                   # ----- SLIDE 3: TEAM -----
                   div(class = "slide slide-team",
                       div(class = "slide-big reveal d2", "The people behind it"),
                       div(class = "team",
                           headshot("joseph.jpg", "Joseph", "d2"),
                           headshot("whit.jpg",   "Whit",   "d3"),
                           headshot("wiley.jpg",  "Wiley",  "d4")))
               )
           )
  ),
  
  # ---- Graph 1: map ----
  tabPanel("Map",
           content_page(
             "Coal Status and Economic Conditions by County (2023)",
             "Blue counties had an active coal mine in 2024, orange counties have coal resources but no active
       mine, and gray counties have no recorded coal. Active mines cluster in Appalachia, the Illinois
       Basin, and the Powder River Basin; search for or click any county to see its numbers.",
             controls = selectizeInput("map_search", "Search for a county", choices = county_choices,
                                       options = search_options),
             output = leafletOutput("county_map", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 2: indicators side by side ----
  tabPanel("Indicators",
           content_page(
             "Economic Indicators by Coal Status, 2023",
             "The median county with an active coal mine has the highest unemployment (4.0% vs. 3.4% in
       counties without coal) and the lowest household income ($55,394 vs. $61,636). GDP per person
       is about the same in every group, so coal output does not seem to raise local incomes.",
             output = plotOutput("indicators_graph", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 3: percent difference from no-coal counties ----
  tabPanel("Difference",
           content_page(
             "Coal Counties vs. Counties Without Coal, 2023",
             "Compared with the median county without coal, active-mine counties have 17.6% higher
       unemployment and 8-10% lower incomes. Counties with coal but no active mine fall in between,
       with gaps about half as large.",
             output = plotOutput("difference_graph", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 4: spread within each group (box plot) ----
  tabPanel("Spread",
           content_page(
             "How Much Do Counties Vary Within Each Group? (2023)",
             "The middle half of active-mine counties have unemployment between 3.3% and 4.8%, compared
       with 2.8% to 4.1% for counties without coal. The boxes overlap a lot, so many coal-mining
       counties still do better than a typical county without coal.",
             controls = tagList(
               selectInput("box_var", "Indicator", choices = indicator_choices),
               checkboxInput("box_zoom", "Zoom in (hide the most extreme counties)", value = TRUE)),
             output = plotOutput("box_graph", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 5: scatter plot ----
  tabPanel("Relationship",
           content_page(
             "Unemployment vs. Household Income by Coal Status (2023)",
             "Across all counties, higher unemployment goes with lower household income. Active-mine
       counties sit toward the high-unemployment, lower-income side of the cloud.",
             controls = tagList(
               checkboxGroupInput("scatter_groups", "Show groups",
                                  choices = group_levels, selected = group_levels),
               checkboxInput("scatter_lines", "Show trend lines", value = TRUE)),
             output = plotOutput("scatter_graph", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 6: line graph over time ----
  tabPanel("Over Time",
           content_page(
             "How Have Coal Counties Changed Since 2001?",
             "Active-mine counties had higher median unemployment than counties without coal in every year
       except 2011, with the widest gaps in 2016 and 2020, and their per-capita income gap grew from
       about $1,400 in 2001 to $4,300 in 2023. Mine status is from 2024, so earlier years show
       counties that have active mines today.",
             controls = tagList(
               selectInput("trend_var", "Indicator", choices = trend_choices),
               sliderInput("trend_years", "Years", min = 2001, max = 2023,
                           value = c(2001, 2023), step = 1, sep = "")),
             output = plotOutput("trend_graph", width = "100%", height = "calc(100vh - 100px)"))
  ),
  
  # ---- Graph 7: county vs. county ----
  tabPanel("Compare Counties",
           content_page(
             "Compare Two Counties (2023)",
             "Search for any two counties to compare them side by side with the median U.S. county. It
       starts with Pike County, KY, a small Appalachian coal county, and Campbell County, WY, the
       largest coal producer in the country.",
             controls = tagList(
               selectizeInput("county_a", "County A (type to search)", choices = county_choices, selected = "21195"),
               selectizeInput("county_b", "County B (type to search)", choices = county_choices, selected = "56005")),
             output = tagList(
               tableOutput("compare_table"),
               plotOutput("compare_graph", width = "100%", height = "460px")))
  ),
  
  # ---- Data ----
  tabPanel("Data",
           div(class = "page-pad",
               h3("Datasets"),
               p("Browse the two datasets used in this app, search for a county, or download the full files."),
               p(strong("Download: "),
                 downloadLink("download_2023", "2023 dataset (one row per county)"), " | ",
                 downloadLink("download_all", "2001-2023 dataset (one row per county per year)")),
               h4("Sources"),
               source_links,
               h4("Research on Coal and Local Economies"),
               research_links,
               hr(),
               fluidRow(
                 column(4, radioButtons("table_dataset", "Dataset",
                                        choices = c("2023 snapshot" = "2023",
                                                    "Over time, 2001-2023" = "all"))),
                 column(4, textInput("table_search", "Search for a county",
                                     placeholder = "e.g. Pike or Pike County, KY")),
                 column(4, selectInput("table_group", "Coal status",
                                       choices = c("All", group_levels)))
               ),
               textOutput("table_count"),
               div(style = "overflow-x: auto;", tableOutput("data_table")))
  )
)


# ---------- SERVER ----------
server <- function(input, output, session) {
  
  # ---- Home: "Start exploring" button opens the map ----
  observeEvent(input$start, {
    updateNavbarPage(session, "nav", selected = "Map")
  })
  
  # ---- Graph 1: map of coal status, click a county for details ----
  output$county_map <- renderLeaflet({
    leaflet(map_data) %>%
      addTiles() %>%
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
  
  # Map search: zoom to the county, outline it, and open its pop-up
  observeEvent(input$map_search, {
    req(input$map_search != "")
    county <- map_data %>% filter(GEOID == input$map_search)
    req(nrow(county) == 1)
    box <- st_bbox(county)
    
    leafletProxy("county_map") %>%
      clearPopups() %>%
      clearGroup("search") %>%
      fitBounds(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]]) %>%
      addPolygons(data = county, group = "search", fill = FALSE, color = "#f2a900", weight = 4) %>%
      addPopups(lng = (box[["xmin"]] + box[["xmax"]]) / 2,
                lat = (box[["ymin"]] + box[["ymax"]]) / 2,
                popup = county$popup)
  })
  
  # ---- Graph 2: median of each indicator, one panel per indicator ----
  output$indicators_graph <- renderPlot({
    ggplot(all_indicators, aes(coal_status, value, fill = coal_status)) +
      geom_col() +
      facet_wrap(~indicator, scales = "free_y", nrow = 2,
                 labeller = label_wrap_gen(width = 22)) +   # 2x2 grid and wrapped panel titles so none get cut off
      scale_fill_manual(values = coal_colors) +
      labs(title = "Economic indicators by coal status, 2023",
           subtitle = "Median county in each group",
           x = "", y = "", fill = "") +
      app_theme +
      theme(axis.text.x = element_blank())
  })
  
  # ---- Graph 3: % difference from the median no-coal county ----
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
  
  # ---- Graph 4: box plot of the chosen indicator ----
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
  
  # ---- Graph 5: scatter plot of unemployment vs. household income ----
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
  
  # ---- Graph 6: median of the chosen indicator each year ----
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
  
  # ---- Graph 7: county vs. county ----
  county_a <- reactive({ graph_2023 %>% filter(fips == input$county_a) })
  county_b <- reactive({ graph_2023 %>% filter(fips == input$county_b) })
  
  # Side-by-side table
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
  }, striped = TRUE, hover = TRUE, width = "100%")
  
  # Bar chart of the two counties vs. the median county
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
      facet_wrap(~indicator, scales = "free_y", nrow = 2,
                 labeller = label_wrap_gen(width = 22)) +
      scale_fill_manual(values = compare_colors,
                        labels = c(paste0(a$county_name, ", ", a$state),
                                   paste0(b$county_name, ", ", b$state),
                                   "All counties (median)")) +
      labs(title = "County A vs. County B", x = "", y = "", fill = "") +
      app_theme +
      theme(axis.text.x = element_blank())
  })
  
  # ---- Data tab ----
  # The rows that match the dataset, search box and coal status menu
  table_rows <- reactive({
    table_data <- if (input$table_dataset == "2023") panel_2023 else panel_all
    
    if (input$table_group != "All") {
      table_data <- table_data %>% filter(coal_status == input$table_group)
    }
    if (input$table_search != "") {
      full_name <- paste0(table_data$county_name, ", ", table_data$state)
      table_data <- table_data[grepl(tolower(input$table_search), tolower(full_name), fixed = TRUE), ]
    }
    table_data
  })
  
  output$table_count <- renderText({
    paste0("Showing ", min(50, nrow(table_rows())), " of ", num(nrow(table_rows())), " matching rows.")
  })
  
  output$data_table <- renderTable({
    head(table_rows(), 50)
  }, striped = TRUE, hover = TRUE)
  
  # Download links for the full datasets
  output$download_2023 <- downloadHandler(
    filename = "coal_counties_2023.csv",
    content = function(file) write.csv(panel_2023, file, row.names = FALSE)
  )
  output$download_all <- downloadHandler(
    filename = "coal_counties_2001_2023.csv",
    content = function(file) write.csv(panel_all, file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)