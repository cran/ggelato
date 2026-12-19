## -----------------------------------------------------------------------------
#| label: setup
#| message: false
library(ggelato)
library(fabletools)
library(feasts)
library(tsibble)


## -----------------------------------------------------------------------------
#| label: data
south_east <- aus_tourism[aus_tourism$State %in% c("Victoria", "Tasmania"), ]

tourism_hts <- south_east |>
  aggregate_key((State / Region) * Purpose, Trips = sum(Trips))
tourism_hts


## -----------------------------------------------------------------------------
#| label: structure
#| eval: false
# gig(data, structure = (State / Region) * Purpose) + geom_features()
# 
# gig(data) + geom_features() + hierarchy((State / Region) * Purpose)


## -----------------------------------------------------------------------------
#| label: hierarchy-object
tourism_structure <- hierarchy((State / Region) * Purpose)
tourism_structure


## -----------------------------------------------------------------------------
#| label: features
tourism_features <- tourism_hts |>
  features(Trips, feat_stl)

gig(
  tourism_features,
  gig_aes(x = trend_strength, y = seasonal_strength_year)
) +
  geom_features() +
  tourism_structure


## -----------------------------------------------------------------------------
#| label: stl
tourism_stl <- tourism_hts |>
  model(stl = STL(Trips)) |>
  components()

gig(
  tourism_stl,
  gig_aes(
    x = Quarter, y = Trips, trend = trend,
    seasonality = season_year, remainder = remainder
  )
) +
  geom_stl() +
  tourism_structure


## -----------------------------------------------------------------------------
#| label: stl-scaled
#| eval: false
# tourism_stl_scaled <- tourism_hts |>
#   group_by_key() |>
#   dplyr::mutate(Trips = as.numeric(scale(Trips))) |>
#   dplyr::ungroup() |>
#   model(stl = STL(Trips)) |>
#   components()
# 
# gig(
#   tourism_stl,
#   gig_aes(
#     x = Quarter, y = Trips, trend = trend,
#     seasonality = season_year, remainder = remainder
#   )
# ) +
#   geom_stl(scaled = tourism_stl_scaled) +
#   tourism_structure


## -----------------------------------------------------------------------------
#| label: sunburst
gig(tourism_features) +
  geom_sunburst() +
  tourism_structure


## -----------------------------------------------------------------------------
#| label: highcharter
library(highcharter)

tourism_lines <- data.frame(
  Quarter = as.numeric(as.Date(tourism_hts$Quarter)),
  State = as.character(tourism_hts$State),
  Region = as.character(tourism_hts$Region),
  Purpose = as.character(tourism_hts$Purpose),
  Trips = tourism_hts$Trips
)

highchart() |>
  hc_add_series(
    tourism_lines,
    type = "line",
    hcaes(x = Quarter, y = Trips, group = interaction(State, Region, Purpose))
  ) |>
  add_hierarchy_hc("(State/Region)*Purpose")


## -----------------------------------------------------------------------------
#| label: shiny
#| eval: false
# library(shiny)
# 
# ui <- fluidPage(geom_featuresOutput("features", height = "600px"))
# 
# server <- function(input, output, session) {
#   output$features <- renderGeomFeatures(
#     gig(
#       tourism_features,
#       gig_aes(x = trend_strength, y = seasonal_strength_year)
#     ) +
#       geom_features() +
#       tourism_structure
#   )
# }
# 
# shinyApp(ui, server)

