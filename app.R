# STAT 302 Visualization Project


# Read libraries

library(shiny)
library(bslib)
library(tidyverse)
library(gt)
library(gtExtras)
library(sf)
library(gganimate)
library(gifski)
library(scales)

# Read data

ghg <- read_csv("data/greenhouse-gas-emissions-per-kilogram-of-food-product.csv") |>
  rename(ghg = `Greenhouse gas emissions per kilogram`) |> filter(Year == max(Year))
land <- read_csv("data/land-use-per-kilogram-of-food-product.csv") |>
  rename(land = `Land use per kilogram`) |> filter(Year == max(Year))
water <- read_csv("data/freshwater-withdrawals-per-kilogram-of-food-product.csv") |>
  rename(water = `Freshwater withdrawals per kilogram`) |> filter(Year == max(Year))

milks <- read_csv("data/environmental-footprint-milks.csv") |>
  rename(land_use = `Land use`, ghg_emissions = `Greenhouse gas emissions`,
         freshwater = `Freshwater use`, eutro = Eutrophication)

prod_type <- read_csv("data/global-meat-projections-to-2050.csv") |>
  rename(beef = `Beef and Buffalo`, pork = Pigmeat, sheep = `Sheep and goat`,
         eggs = Eggs, poultry = Poultry) |>
  filter(Entity == "World", Year <= 2023)

aqua_world <- read_csv("data/aquaculture-farmed-fish-production.csv") |>
  rename(aquaculture = `Aquaculture production (metric tons)`) |>
  filter(Entity == "World", !is.na(aquaculture))

meat_type <- read_csv("data/per-capita-meat-type.csv") |>
  rename(poultry = Poultry, beef = `Beef and buffalo`, sheep = `Sheep and goat`,
         pork = Pork, other = `Other meats`, seafood = `Fish and seafood`)

feed <- read_csv("data/feed-required-to-produce-one-kilogram-of-meat-or-dairy-product.csv") |>
  rename(feed_ratio = `Feed conversion ratio (Alexander et al. (2016))`)
survey <- read_csv("data/survey-dietary-choices-sentience.csv")
world_map <- read_sf("data/world.shp")

# Variables for later use

animal_foods <- c("Cheese", "Fish (farmed)", "Prawns (farmed)", "Beef (dairy herd)",
                  "Lamb & Mutton", "Pig Meat", "Beef (beef herd)", "Poultry Meat",
                  "Milk", "Eggs")
classify_food <- function(e) {dplyr::case_when(
  e %in% animal_foods ~ "Animal-based", TRUE ~ "Plant-based")}

anim_gif_path <- tempfile(fileext = ".gif")

prod_long <- prod_type |>
  left_join(aqua_world |> select(Year, aquaculture), by = "Year") |>
  pivot_longer(cols = c(beef, pork, poultry, sheep, eggs, aquaculture),
               names_to = "type", values_to = "tonnes") |>
  mutate(
    million_tonnes = tonnes / 1e6,
    type = recode(type,
                  beef = "Beef & Buffalo",
                  pork = "Pork",
                  poultry = "Poultry",
                  sheep = "Sheep & Goat",
                  eggs = "Eggs",
                  aquaculture = "Aquaculture"
    )
  ) |>
  filter(!is.na(million_tonnes))

animate(
  ggplot(prod_long, aes(x = Year, y = million_tonnes, color = type)) +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    scale_color_brewer(palette = "Set2") +
    labs(title = "Global Meat Production from 1961-2023",
         subtitle = "In million metric tonnes of food produced",
         x = NULL, y = "Million metric tonnes", caption = "Source: Our World in Data / FAO") +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", legend.title = element_blank(),
          plot.title = element_text()) +
    transition_reveal(Year),
  fps = 24, duration = 10, width = 1500, height = 1000,
  renderer = gifski_renderer(anim_gif_path)
)


# UI

ui <- page_navbar(
  title = "Impacts of Food Production",
  theme = bs_theme(bootswatch = "flatly",
           base_font    = font_google("Inter"),
           heading_font = font_google("Playfair Display")),
  
  nav_panel("Global Meat Consumption",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("map_type", "Meat type:",
                     choices  = c("Poultry" = "poultry", "Beef & Buffalo" = "beef",
                                  "Pork" = "pork", "Sheep & Goat" = "sheep",
                                  "Fish & Seafood" = "seafood", "Other Meats" = "other"),
                     selected = "beef"),
        sliderInput("map_year", "Year:", min = 1961, max = 2023,
                    value = 2023, step = 1, sep = ""),
        tags$p(style = "font-size: 11px; color: gray;",
               "Table tab shows top 20 countries by consumption per capita.")
      ),
      card(
        tabsetPanel(
          tabPanel("Map", plotOutput("world_map", height = "520px")),
          tabPanel("Table", gt_output("map_table"))
        )
      )
    )
  ),
  
  nav_panel("Meat Production Over Time",
    card(
      tabsetPanel(
        tabPanel("Plot",  imageOutput("anim_lines", height = "1000")),
        tabPanel("Table", gt_output("line_table"))
      )
    )
  ),
  
  nav_panel("Environmental Footprint",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("footprint_metric", "Metric:",
                     choices  = c("Greenhouse gas (kg CO₂eq)" = "ghg",
                                  "Land use (m²)" = "land",
                                  "Freshwater (liters)" = "water"),
                     selected = "ghg"),
        tags$p(style = "font-size: 11px; color: gray;",
               'Note: "Nuts" = tree nuts. "Groundnuts" = peanuts (which are technically a legume).')
      ),
      card(
        tabsetPanel(
          tabPanel("Plot",  plotOutput("footprint_plot", height = "580px")),
          tabPanel("Table", gt_output("footprint_table"))
        )
      )
    )
  ),
  
  nav_panel("Milk Comparison",
    layout_columns(col_widths = c(10, 2),
                   card(
                     tabsetPanel(
                       tabPanel("Plot",  plotOutput("milks_plot", height = "380px")),
                       tabPanel("Table", gt_output("milks_table"))
                     )
                   ),
                   card(
                     card_header("What eutrophication means"),
                     tags$p(style = "font-size: 13px; line-height: 1.8;",
                              "Eutrophication is excess nutrient runoff that causes algae to decompose. This creates dead zones where aquatic life cannot survive.")
                   )
    )
  ),
  
  nav_panel("Feed Conversion",
    layout_columns(col_widths = c(10, 2),
                   card(
                     tabsetPanel(
                       tabPanel("Plot",  plotOutput("feed_plot", height = "360px")),
                       tabPanel("Table", gt_output("feed_table"))
                     )
                   ),
                   card(
                     card_header("What this means"),
                     tags$p(style = "font-size: 13px; line-height: 1.8;",
                            "The feed conversion ratio is kilograms of crop feed required to produce one kilogram of edible food. Mycoprotein is a fermented fungus (not lab-grown meat) that requires less feed to produce than animal proteins.")
                   )
    )
  ),
  
  nav_panel("Public Attitudes",
    layout_sidebar(
      sidebar = sidebar(
        sliderInput("survey_year", "Year:",
                    min = 2017, max = 2025, value = 2019, step = 1, sep = "",
                    ticks = FALSE)
      ),
      card(
        tabsetPanel(
          tabPanel("Plot", plotOutput("survey_plot", height = "480px")),
          tabPanel("Table", gt_output("survey_table"))
        )
      )
    )
  ),
  
  nav_panel("About",
    tags$div(style = "padding: 20px; max-width: 720px; font-size: 14px; line-height: 1.8;",
             tags$h4("About this project"),
             tags$p("This project visualizes the environmental footprint of food products using data from ",
                    tags$a(href = "https://ourworldindata.org/", target = "_blank", "Our World in Data"), "."),
             tags$h5("Data sources"),
             tags$ul(
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/per-capita-meat-type?tab=table&time=latest",        target = "_blank", "Per capita meat and fish consumption, 2023")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/ghg-per-kg-poore?tab=table",                       target = "_blank", "Greenhouse gas emissions per kilogram of food product")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/land-use-per-kg-poore?tab=table",                  target = "_blank", "Land use per kilogram of food product")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/water-withdrawals-per-kg-poore?tab=table",         target = "_blank", "Freshwater withdrawals per kilogram of food product")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/environmental-footprint-milks?tab=table",          target = "_blank", "Environmental footprints of dairy and plant-based milks")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/feed-required-to-produce-one-kilogram-of-meat-or-dairy-product", target = "_blank", "Feed required to produce one kilogram of meat or dairy product")),
               tags$li(tags$a(href = "https://ourworldindata.org/grapher/survey-dietary-choices-sentience",                 target = "_blank", "Public attitudes to dietary choices and meat-eating in the United States, 2025"))
             ),
             tags$h5("Visualization decisions"),
             tags$p("I chose a Shiny app because my data has many categories that are difficult to visualize at once, and interactive elements allow users to explore them selectively."),
             tags$ul(
               tags$li(tags$strong("Global meat consumption maps:"), " show geographic patterns in meat consumption by country and year, with selection by meat type."),
               tags$li(tags$strong("Global meat production animation:"), " visualizes the increase in production since 1961. Animation helps communicate the rate of change — the types start similarly and diverge over time, which is clearer when watched than read from a completed chart."),
               tags$li(tags$strong("Environmental footprint bar charts:"), " compare foods on GHG, land use, and freshwater. Color-coded by animal- vs. plant-based; buttons select the metric."),
               tags$li(tags$strong("Milk comparison:"), " shows dairy vs. plant-based milks across four impact metrics in one faceted view."),
               tags$li(tags$strong("Feed conversion:"), " ranks foods by crop feed efficiency using an ordered bar chart."),
               tags$li(tags$strong("Public attitudes:"), " stacked bar chart of US survey responses; year slider tracks shifts from 2017–2025."),
               tags$li(tags$strong("Accessibility:"), " all visualizations include a table tab for screen-reader users.")
             )
    )
  )
)



## Server

server <- function(input, output, session) {
  
  # Map
  output$world_map <- renderPlot({
    type_label <- c(poultry = "Poultry", beef = "Beef & Buffalo", pork = "Pork",
                    sheep = "Sheep & Goat", seafood = "Fish & Seafood", other = "Other Meats"
    )[input$map_type]
    
    world_map |>
      left_join(
        meat_type |> filter(Year == input$map_year, !is.na(Code)) |>
          select(Code, value = all_of(input$map_type)),
        by = c("iso_a3" = "Code")
      ) |>
      ggplot() +
      geom_sf(aes(fill = value), color = "white", linewidth = 0.15) +
      scale_fill_distiller(palette = "BuPu", direction = 1, na.value = "gray90",
                           name = "kg / person / year", labels = label_number(accuracy = 1),
                           guide = guide_colorbar(barwidth = unit(10, "cm"), barheight = unit(0.4, "cm"),
                                                  title.position = "top", title.hjust = 0.5)) +
      labs(title = paste0(type_label, " Consumption per Capita: ", input$map_year),
           subtitle = "Kilograms per person per year. Gray = no data.",
           caption = "Source: Our World in Data / FAO") +
      theme_void(base_size = 13) +
      theme(plot.title = element_text(hjust = 0.5),
            plot.subtitle = element_text(hjust = 0.5, color = "gray40"),
            plot.caption  = element_text(hjust = 0.5, color = "gray50"),
            legend.position = "bottom")
  })
  
  output$map_table <- render_gt({
    yr <- meat_type |> filter(!is.na(Code), Entity != "World") |> pull(Year) |> max(na.rm = TRUE)
    meat_type |>
      filter(Year == yr, !is.na(Code), Entity != "World") |>
      mutate(total = rowSums(across(c(poultry, beef, sheep, pork, other, seafood)), na.rm = TRUE)) |>
      slice_max(order_by = total, n = 20) |>
      select(Country = Entity, Poultry = poultry, `Beef & Buffalo` = beef,
             `Sheep & Goat` = sheep, Pork = pork, `Fish & Seafood` = seafood,
             `Other Meats` = other, Total = total) |>
      arrange(desc(Total)) |>
      gt() |>
      tab_header(title = md("Top 20 Countries: Per Capita Meat & Seafood"),
                 subtitle = md(paste0("kg / person / year -", yr))) |>
      fmt_number(decimals = 1) |>
      tab_style(locations = cells_body(columns = Total)) |>
      gt_color_rows(columns = Poultry, palette = c("white", "#5F9E6E")) |>
      gt_color_rows(columns = `Beef & Buffalo`, palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = `Sheep & Goat`,  palette = c("white", "#8B7355")) |>
      gt_color_rows(columns = Pork, palette = c("white", "#CD853F")) |>
      gt_color_rows(columns = `Fish & Seafood`, palette = c("white", "#4A8FA8")) |>
      gt_color_rows(columns = `Other Meats`,  palette = c("white", "#9A9690")) |>
      gt_color_rows(columns = Total,  palette = c("white", "#2C3E50")) |>
      tab_source_note(md("Source: Our World in Data / FAO")) |>
      opt_stylize(style = 1)
  })
  
  # Production timeline
  output$anim_lines <- renderImage({
    list(src = anim_gif_path, contentType = "image/gif", width = "100%", height = "auto")
  }, deleteFile = FALSE)
  
  output$line_table <- render_gt({
    prod_long |>
      select(Year, Type = type, `Million tonnes` = million_tonnes) |>
      pivot_wider(names_from = Type, values_from = `Million tonnes`) |>
      arrange(Year) |>
      gt() |>
      tab_header(title = md("Global Production Over Time from 1961-2023 (Million Metric Tonnes)")) |>
      fmt_number(decimals = 2) |>
      gt_color_rows(columns = `Beef & Buffalo`, palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = Pork,  palette = c("white", "#CD853F")) |>
      gt_color_rows(columns = Poultry, palette = c("white", "#5F9E6E")) |>
      gt_color_rows(columns = `Sheep & Goat`, palette = c("white", "#8B7355")) |>
      gt_color_rows(columns = Eggs, palette = c("white", "#E8C84A")) |>
      gt_color_rows(columns = Aquaculture, palette = c("white", "#4A8FA8")) |>
      tab_source_note(md("Source: Our World in Data / FAO")) |>
      opt_stylize(style = 1)
  })
  
  # Environmental footprint 
  output$footprint_plot <- renderPlot({
    df_list <- list(
      ghg = ghg |> select(Entity, value = ghg),
      land = land |> select(Entity, value = land),
      water = water |> select(Entity, value = water)
    )
    labels <- c(ghg = "(kg CO₂ equivalent)", land = "(m² of land)", water = "(liters of freshwater)")
    titles <- c(ghg = "Greenhouse Gas Emissions per kg of Food Produced",
                land = "Land Use per kg of Food Produced", water = "Freshwater Use per kg of Food Produced")
    
    df_list[[input$footprint_metric]] |> # df from python imported to R
      mutate(origin = classify_food(Entity), Entity = fct_reorder(Entity, value)) |>
      ggplot(aes(x = value, y = Entity, fill = origin)) +
      geom_col(width = 0.7) +
      scale_fill_manual(values = c("Animal-based" = "#4A8FA8", "Plant-based" = "#A0522D")) +
      labs(title = titles[input$footprint_metric],
           subtitle = paste("Per kilogram of food as purchased", labels[input$footprint_metric]),
           x = labels[input$footprint_metric], y = NULL,
           caption = "Source: Our World in Data / Poore & Nemecek (2018)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom", legend.title = element_blank(),
            plot.title = element_text())
  })
  
  output$footprint_table <- render_gt({
    ghg |> select(Entity, `GHG (kg CO₂eq)` = ghg) |>
      left_join(land  |> select(Entity, `Land use (m²)` = land),  by = "Entity") |>
      left_join(water |> select(Entity, `Freshwater (L)` = water), by = "Entity") |>
      arrange(desc(`GHG (kg CO₂eq)`)) |>
      gt() |>
      tab_header(title = md("Environmental Footprint per kg of Food Production"),
                 subtitle = md("GHG, land use, and freshwater — all metrics")) |>
      fmt_number(decimals = 2) |>
      gt_color_rows(columns = `GHG (kg CO₂eq)`, palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = `Land use (m²)`,  palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = `Freshwater (L)`, palette = c("white", "#4A8FA8")) |>
      tab_source_note(md("Source: Our World in Data / Poore & Nemecek (2018)")) |>
      opt_stylize(style = 1)
  })
  
  # Milk impacts 
  output$milks_plot <- renderPlot({
    milks |>
      pivot_longer(cols = c(land_use, ghg_emissions, freshwater, eutro),
                   names_to = "metric", values_to = "value") |>
      mutate(metric = recode(metric, land_use = "Land use (m²)", ghg_emissions = "Greenhouse Gas Emissions (kg CO₂eq)",
                             freshwater = "Freshwater (L)", eutro = "Eutrophication (g PO₄eq)")) |>
      ggplot(aes(x = Entity, y = value, fill = Entity)) +
      geom_col(width = 0.6) +
      facet_wrap(~ metric, scales = "free_y", ncol = 2) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Environmental Footprint of Milks per Liter",
           subtitle = "For almond, dairy, oat, rice, and soy milk",
           x = NULL, y = NULL,
           caption = "Source: Our World in Data / Poore & Nemecek (2018)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none", plot.title = element_text())
  })
  
  output$milks_table <- render_gt({
    milks |>
      select(Entity, land_use, ghg_emissions, freshwater, eutro) |>
      gt() |>
      tab_header(title = md("Environmental Footprint of Milks per Liter"),
                 subtitle = md("For almond, dairy, oat, rice, and soy milk")) |>
      cols_label(Entity = "", land_use = md("Land use<br>(m²)"),
                 ghg_emissions = md("GHG<br>(kg CO₂eq)"),
                 freshwater = md("Freshwater<br>(L)"), eutro = md("Eutrophication<br>(g PO₄eq)")) |>
      fmt_number(decimals = 2) |>
      gt_color_rows(columns = land_use, palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = ghg_emissions, palette = c("white", "#A0522D")) |>
      gt_color_rows(columns = freshwater, palette = c("white", "#4A8FA8")) |>
      gt_color_rows(columns = eutro,  palette = c("white", "#5F9E6E")) |>
      tab_source_note(md("Source: Our World in Data / Poore & Nemecek (2018)")) |>
      opt_stylize(style = 1)
  })
  
  # Feed Conversion
  output$feed_plot <- renderPlot({
    feed |>
      mutate(Entity = fct_reorder(Entity, feed_ratio)) |>
      ggplot(aes(x = feed_ratio, y = Entity, fill = feed_ratio)) +
      geom_col(width = 0.65) +
      scale_fill_distiller(palette = "GnBu", direction = 1, guide = "none") +
      geom_text(aes(label = paste0(feed_ratio, "x")), hjust = -0.15, size = 4, color = "gray30") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
      labs(title = "Feed Conversion Ratios by Food Type",
           subtitle = "kg of crop feed required to produce 1 kg of edible product",
           x = "Feed conversion ratio (kg feed / kg output)", y = NULL,
           caption = "Source: Alexander et al. (2016)") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text())
  })
  
  output$feed_table <- render_gt({
    feed |>
      arrange(desc(feed_ratio)) |>
      select(`Food product` = Entity, `Feed conversion ratio` = feed_ratio) |>
      gt() |>
      tab_header(title = md("Feed Conversion Ratios"),
                 subtitle = md("kg of crop feed per kg of edible output")) |>
      fmt_number(columns = `Feed conversion ratio`, decimals = 2) |>
      gt_color_rows(columns = `Feed conversion ratio`, palette = c("white", "#A0522D")) |>
      tab_source_note(md("Source: Alexander et al. (2016)")) |>
      opt_stylize(style = 1)
  })
  
  # Survey
  output$survey_plot <- renderPlot({
    valid_years <- c(2017, 2019, 2020, 2021, 2023, 2025)
    chosen_year <- valid_years[which.min(abs(valid_years - input$survey_year))]
    survey |>
      filter(Year == chosen_year) |>
      pivot_longer(cols = c(`Strongly agree`, Agree, `Somewhat agree`, `No opinion`,
                            `Somewhat disagree`, Disagree, `Strongly disagree`),
                   names_to = "response", values_to = "pct") |>
      mutate(response = factor(response, levels = c("Strongly agree", "Agree", "Somewhat agree",
                                                    "No opinion", "Somewhat disagree", "Disagree",
                                                    "Strongly disagree")),
             Entity = str_wrap(Entity, width = 50)) |>
      ggplot(aes(x = pct, y = fct_rev(factor(Entity)), fill = response)) +
      geom_col(position = "stack", width = 0.65) +
      scale_fill_brewer(palette = "PuBuGn", direction = -1) +
      scale_x_continuous(labels = label_number(suffix = "%")) +
      labs(title = paste0("Public Attitudes Toward Dietary Choices: ", chosen_year),
           subtitle = "Percent of US respondents per survey question",
           x = "Percent of respondents", y = NULL,
           caption = "Source: Sentience Institute U.S. Factory Farming Awareness Survey") +
      guides(fill = guide_legend(nrow = 1)) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top", legend.title = element_blank(),
            plot.title = element_text())
  })
  
  output$survey_table <- render_gt({
    survey |>
      gt() |>
      tab_header(title = md("Public Attitudes Toward Dietary Choices"),
                 subtitle = md("Percent of US respondents per survey question")) |>
      fmt_number(columns = c(`Strongly agree`, Agree, `Somewhat agree`, `No opinion`,
                             `Somewhat disagree`, Disagree, `Strongly disagree`), decimals = 1) |>
      cols_width(Entity ~ px(300)) |>
      gt_color_rows(columns = `Strongly agree`, palette = c("white", "#5F9E6E")) |>
      gt_color_rows(columns = `Strongly disagree`, palette = c("white", "#A0522D")) |>
      tab_source_note(md("Source: Sentience Institute U.S. Factory Farming Awareness Survey")) |>
      opt_stylize(style = 1)
  })
}

shinyApp(ui, server)