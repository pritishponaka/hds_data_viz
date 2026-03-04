# Libraries
library(shiny)
library(bslib)
library(ggiraph)
library(tidyverse)
library(biscale)
library(cowplot)
library(sf)
library(ggrepel)
library(grid)
library(shinyWidgets)

# partial Theme & Colors (Visual guide) is a separate script. This is the base guide is for dashboard rendering.

#downloaded geojson for the state outlines.
my_sf <- read_sf("./finalproject/shinyapp/data/us_states_hexgrid.geojson") |>
    mutate(google_name = gsub(" \\(United States\\)", "", google_name))

#iso3166_2 translates to NH.
state_abbrev <- my_sf |>
    as.data.frame() |>
    select(google_name, iso3166_2)

# global class colors
nh_colors <- c(
    "All Cancer Types"                       = "#1e88e5",  # blue
    "Brain Cancer"         = "#686868",  # gray
    "Bladder Cancer"  = "#ffa000",  # amber
    "Breast Cancer (Female - Invasive)"                          = "#c2185b")  # pink

# Color palettes for bivariate maps
bi_pal_breast <- c(
    "1-1" = "#fce8f0",  # low income,  low incidence  
    "2-1" = "#f9b8d0",  # mid income,  low incidence
    "3-1" = "#f472a8",  # high income, low incidence
    "1-2" = "#e8a0bc",  # low income,  mid incidence
    "2-2" = "#d4607a",  # mid income,  mid incidence
    "3-2" = "#c2185b",  # high income, mid incidence
    "1-3" = "#a0306a",  # low income,  high incidence
    "2-3" = "#880048",  # mid income,  high incidence
    "3-3" = "#560026"   # high income, high incidence 
)

bi_pal_bladder <- c(
    "1-1" = "#fff8e1",  # low income,  low incidence  
    "2-1" = "#ffe0a0",  # mid income,  low incidence
    "3-1" = "#ffc044",  # high income, low incidence
    "1-2" = "#f0a830",  # low income,  mid incidence
    "2-2" = "#e08000",  # mid income,  mid incidence
    "3-2" = "#c85000",  # high income, mid incidence
    "1-3" = "#a03800",  # low income,  high incidence
    "2-3" = "#7a2800",  # mid income,  high incidence
    "3-3" = "#4e1600"   # high income, high incidence 
)


bi_pal_all <- c(
    "1-1" = "#f7fbff",  
    "2-1" = "#deebf7",
    "3-1" = "#c6dbef",
    "1-2" = "#9ecae1",
    "2-2" = "#6baed6",
    "3-2" = "#4292c6",
    "1-3" = "#2171b5",
    "2-3" = "#08519c",
    "3-3" = "#08306b"   
)


bi_pal_brain <- c(
    "1-1" = "#f5f5f5",  # low income,  low incidence  
    "2-1" = "#d8d8d8",  # mid income,  low incidence
    "3-1" = "#b0b0b0",  # high income, low incidence
    "1-2" = "#8a8a8a",  # low income,  mid incidence
    "2-2" = "#686868",  # mid income,  mid incidence
    "3-2" = "#484848",  # high income, mid incidence
    "1-3" = "#303030",  # low income,  high incidence
    "2-3" = "#1c1c1c",  # mid income,  high incidence
    "3-3" = "#080808"   # high income, high incidence 
)

nh_colors <- c(
    "All Cancer Types"                  = "#6baed6",
    "Brain Cancer"                      = "#686868",
    "Bladder Cancer"                    = "#a03800",
    "Breast Cancer (Female - Invasive)" = "#f472a8"
)
cancer_types <- names(nh_colors)

bi_pal <- switch(cancer_type(),
                 "Breast Cancer (Female - Invasive)" = bi_pal_breast,
                 "Bladder Cancer"                    = bi_pal_bladder,
                 "All Cancer Types"                  = bi_pal_all,
                 "Brain Cancer"                      = bi_pal_brain
)

#######bivariate hex map#########################################
# This is a part base code. There will be some interactive elements in the code. To run this, shiny app structure is required.
# I am including this just for submission to explain the pseudo code.
# My final code is in a frame work with these elemenst and ui elements with a sprinkle of CSS.
# I used the help of Claude Sonnet to establish the framework for the shinyapp and troubleshooting the interactivity.
# However, I wrote the code myself with Claude's help (only for interactive).

map <- ggplot(us_hex) +
    geom_sf_interactive(         #this interactive elemnt creates a hex map based on the geo json file above).
        aes(fill = bi_class, tooltip = tooltip_text, data_id = bi_class),
        color = "black", linewidth = 0.5, show.legend = FALSE
    ) +
    scale_fill_manual(values = bi_pal) +
    geom_sf_text(aes(label = iso3166_2, color = label_color), size = 3) +  #this is NH iso3166_2.
    scale_color_identity() +
    theme_void() +
    labs(
        title    = paste0("Affluence Without Immunity:\nIncome vs. ",  #some interactive elements for text and filter the Year to display in the title.
                          cancer_type(), " Risk \u2014 ", input$Year),
        subtitle = "Incidence per 100k vs. median household income ($)"
    ) +
    theme(
        plot.title    = element_text(face = "bold", size = 12, hjust = 0.5),
        plot.subtitle = element_text(size = 9, color = "gray50", hjust = 0.5),
        plot.margin   = margin(0, 0, 0, 0)
    )

legend_data <- expand.grid(x = 1:3, y = 1:3) |>   #instead of a traditional legend. I created this grid to see all the states for example that fit low-low, high-high, etc.
    mutate(
        bi_class     = paste0(x, "-", y),
        fill_color   = bi_pal[bi_class],
        tooltip_text = paste0(
            "Income: ",    c("Low","Mid","High")[x],
            " | Incidence: ", c("Low","Mid","High")[y]
        )
    )

legend_plot <- ggplot(legend_data, aes(x, y)) +
    geom_tile_interactive(
        aes(fill = bi_class, tooltip = tooltip_text, data_id = bi_class),  #this creates the grid that I tied in the server for interactivity.
        color = "white", linewidth = 1
    ) +
    scale_fill_manual(values = bi_pal) +
    scale_x_continuous(breaks = c(1, 3), labels = c("Low","High"),
                       name = "Median Income") +
    scale_y_continuous(breaks = c(1, 3), labels = c("Low","High"),
                       name = "Cancer Incidence") +
    theme_void() +
    theme(
        legend.position = "none",
        axis.text    = element_text(size = 7, color = "gray40"),
        axis.title   = element_text(size = 8, color = "gray30"),
        axis.title.y = element_text(angle = 90),
        plot.margin  = margin(2, 2, 2, 2)
    )

final_plot <- ggdraw() +
    draw_plot(map,         0,    0,   1,   1) +
    draw_plot(legend_plot, 0.81, 0.0, 0.2, 0.2)



########################bump chart####################################
top_states <- usdata |>                   #bump chart is limited to top20 states with highest incidence ranks.
    filter(Cancer_Type == cancer_type()) |>
    group_by(State) |>
    summarise(med_rate = median(Age_Adjusted_Rate, na.rm = TRUE), .groups = "drop") |>
    slice_max(med_rate, n = 20) |>
    pull(State) |>
    union("New Hampshire")

bump_data <- usdata |>
    filter(Cancer_Type == cancer_type(), State %in% top_states) |>
    group_by(Year) |>
    mutate(
        rank_incidence = rank(-Age_Adjusted_Rate, ties.method = "min"),
        is_nh          = as.character(State == "New Hampshire")
    ) |>
    ungroup() |>
    left_join(state_abbrev, by = c("State" = "google_name")) |>
    mutate(tooltip_text = paste0(                                 #this is for KPI cards (see the screenshots for more).
        "<b>", State, "</b><br>",
        "\U0001f4c5 ", Year, "<br>",
        "\U0001f397\ufe0f Rank: #", rank_incidence, " of 50<br>",
        "\U0001f4c8 Rate: ", round(Age_Adjusted_Rate, 1), " per 100k"
    ))

bump_data <- bump_data |>             #rank the states for each year.
    group_by(Year, rank_incidence) |>
    mutate(
        tied_label = ifelse(
            n() > 1,
            paste0(rank_incidence, " (", paste(iso3166_2, collapse = "/"), ")"),
            paste0(rank_incidence, " ", iso3166_2)
        ),
        tied_label_r = ifelse(
            n() > 1,
            paste0("(", paste(iso3166_2, collapse = "/"), ") ", rank_incidence),
            paste0(iso3166_2, " ", rank_incidence)
        )
    ) |>
    ungroup()

p <- ggplot(bump_data, aes(x = Year, y = rank_incidence, group = State)) +
    geom_bump(aes(color = is_nh), linewidth = 1.5, alpha = 0.6) +   #geom_bump builtin function to create a bump chart with sigmoidal lines.
    geom_point_interactive(
        aes(color = is_nh, tooltip = tooltip_text, data_id = State), size = 5
    ) +
    # LEFT side: rank + abbr before 2013
    # geom_text(
    #     data = filter(bump_data, Year == min(Year)),
    #     aes(label = paste0(rank_incidence, " ", iso3166_2), color = is_nh),
    #     hjust = 1.15, size = 3.5
    # ) +
    # 
    # # RIGHT side: abbr + rank after 2022
    # geom_text(
    #     data = filter(bump_data, Year == max(Year)),
    #     aes(label = paste0(iso3166_2, " ", rank_incidence), color = is_nh),
    #     hjust = -0.15, size = 3.5
    # ) +
    scale_color_manual(values = c("TRUE" = nh_color, "FALSE" = "gray65")) +
    scale_y_reverse(breaks = NULL) +
    scale_x_continuous(
        breaks = 2013:2022,
        limits = c(2012, 2023) # ← manually extend limits, no squish
    ) +
    labs(
        title    = paste0(cancer_type(), " Incidence Rankings: 2013\u20132022"),
        subtitle = "NH highlighted | Top 20 highest-incidence states | Rank 1 = Highest",
        x = NULL, y = NULL
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        panel.grid      = element_blank(),
        axis.line.y     = element_blank(),
        axis.text       = element_text(size = 12),
        plot.title      = element_text(face = "bold", size = 20, hjust = 0.5),
        plot.subtitle   = element_text(size = 13, color = "gray65", hjust = 0.5),
        plot.margin     = margin(20, 60, 20, 60),
        axis.line.x = element_blank()
    ) +
    geom_text(data = filter(bump_data, Year == min(Year)),   #this is for left hand side labels ( for example 1 NH, 2 VT, etc.)
              aes(label = tied_label, color = is_nh),
              nudge_x = -0.3, hjust = 1, size = 3.5) +
    
    # RIGHT  
    geom_text(data = filter(bump_data, Year == max(Year)),
              aes(label = tied_label_r, color = is_nh),
              nudge_x = 0.3, hjust = 0, size = 3.5)