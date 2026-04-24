# install.packages(c("shiny","bslib","dplyr","ggplot2","plotly","ggrepel","DT","scales","tidyr","bsicons"))

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)
library(tidyr)

# ── Palettes ──────────────────────────────────────────────────────────────────
GENRE_COLORS <- c(
  "Action"       = "#E63946",
  "Sports"       = "#457B9D",
  "Shooter"      = "#F4A261",
  "Role-Playing" = "#2A9D8F",
  "Racing"       = "#E9C46A",
  "Platform"     = "#8338EC",
  "Fighting"     = "#FB5607",
  "Misc"         = "#6D6875",
  "Simulation"   = "#3A86FF",
  "Adventure"    = "#06D6A0",
  "Strategy"     = "#FFB703",
  "Puzzle"       = "#FF006E"
)
REGION_COLORS <- c("NA" = "#4361EE", "EU" = "#4CC9F0", "JP" = "#F72585", "Other" = "#7209B7")
ALL_GENRES    <- names(GENRE_COLORS)
ARROW_COLOR   <- "#FFDF80"

PLOT_BG    <- "#12121f"
GRID_COLOR <- "#252538"
TEXT_COLOR <- "#d0d0e8"
CARD_BG    <- "#1a1a2e"

# ── Data preprocessing ────────────────────────────────────────────────────────
raw <- read.csv("Video_Games_Sales_as_at_22_Dec_2016.csv", stringsAsFactors = FALSE)

df <- raw |>
  mutate(
    User_Score      = suppressWarnings(as.numeric(User_Score)),
    Year_of_Release = suppressWarnings(as.numeric(Year_of_Release))
  ) |>
  filter(
    !is.na(NA_Sales), !is.na(EU_Sales), !is.na(JP_Sales), !is.na(Other_Sales),
    Genre != "",
    Global_Sales >= 0.05
  ) |>
  mutate(
    log_NA    = log1p(NA_Sales),
    log_EU    = log1p(EU_Sales),
    log_JP    = log1p(JP_Sales),
    log_Other = log1p(Other_Sales),
    # Regional share from log sales — taste profile, not market size
    log_total   = log_NA + log_EU + log_JP + log_Other,
    share_NA    = log_NA    / log_total,
    share_EU    = log_EU    / log_total,
    share_JP    = log_JP    / log_total,
    share_Other = log_Other / log_total
  ) |>
  filter(log_total > 0) |>
  mutate(
    Platform_Family = case_when(
      Platform %in% c("PS","PS2","PS3","PS4","PSP","PSV")                        ~ "PlayStation",
      Platform %in% c("Wii","WiiU","NES","SNES","N64","GC","DS","GBA","3DS","GB") ~ "Nintendo",
      Platform %in% c("XB","X360","XOne")                                        ~ "Xbox",
      Platform == "PC"                                                            ~ "PC",
      TRUE                                                                        ~ "Other"
    ),
    Era = case_when(
      Year_of_Release < 2000                             ~ "Pre-2000",
      Year_of_Release >= 2000 & Year_of_Release <= 2005 ~ "2000-2005",
      Year_of_Release >= 2006 & Year_of_Release <= 2010 ~ "2006-2010",
      Year_of_Release >= 2011                            ~ "2011-2016",
      TRUE                                               ~ "Unknown"
    ),
    Rating = if_else(Rating %in% c("E","E10+","T","M","AO","EC"), Rating, "Other/NR")
  )

# ── PCA — run once globally ───────────────────────────────────────────────────
pca_input  <- as.matrix(df[, c("share_NA","share_EU","share_JP","share_Other")])
pca_result <- prcomp(pca_input, center = TRUE, scale. = TRUE)

df$PC1 <- pca_result$x[, 1]
df$PC2 <- pca_result$x[, 2]

# Variance explained per component
pct_var <- summary(pca_result)$importance[2, ] * 100
pc1_var <- round(pct_var[1], 1)
pc2_var <- round(pct_var[2], 1)

# ── Loading arrows ─────────────────────────────────────────────────────────────
# Scale arrows to ~50% of the 97th percentile score range so they're visible
# but don't clutter the gene cluster
arrow_scale <- quantile(abs(c(df$PC1, df$PC2)), 0.97) * 0.55

loadings_df <- data.frame(
  region = c("NA", "EU", "JP", "Other"),
  PC1    = pca_result$rotation[, 1] * arrow_scale,
  PC2    = pca_result$rotation[, 2] * arrow_scale
)

# ── Axis direction labels derived from loadings (not hardcoded) ───────────────
jp_l1 <- pca_result$rotation["share_JP", 1]
na_l1 <- pca_result$rotation["share_NA", 1]
PC1_DIRECTION <- if (jp_l1 < na_l1) {
  paste0("← Japan-dominant          PC1 (", pc1_var, "% of variance)          NA/EU-dominant →")
} else {
  paste0("← NA/EU-dominant          PC1 (", pc1_var, "% of variance)          Japan-dominant →")
}

eu_l2 <- pca_result$rotation["share_EU", 2]
na_l2 <- pca_result$rotation["share_NA", 2]
PC2_DIRECTION <- if (eu_l2 > na_l2) {
  paste0("EU-dominant ↑  PC2 (", pc2_var, "%)  NA-dominant ↓")
} else {
  paste0("NA-dominant ↑  PC2 (", pc2_var, "%)  EU-dominant ↓")
}

# ── ggplot theme ──────────────────────────────────────────────────────────────
dark_gg <- theme_minimal(base_size = 12) +
  theme(
    plot.background   = element_rect(fill = PLOT_BG, color = NA),
    panel.background  = element_rect(fill = PLOT_BG, color = NA),
    panel.grid.major  = element_line(color = GRID_COLOR),
    panel.grid.minor  = element_blank(),
    text              = element_text(color = TEXT_COLOR),
    axis.text         = element_text(color = TEXT_COLOR, size = 10),
    axis.title        = element_text(color = TEXT_COLOR, size = 11),
    plot.title        = element_text(color = TEXT_COLOR, size = 14, face = "bold"),
    plot.subtitle     = element_text(color = "#8888aa", size = 10),
    plot.margin       = margin(12, 16, 8, 12),
    legend.background = element_rect(fill = PLOT_BG, color = NA),
    legend.text       = element_text(color = TEXT_COLOR),
    legend.title      = element_text(color = TEXT_COLOR)
  )

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_sidebar(
  theme = bs_theme(
    bootswatch   = "darkly",
    base_font    = font_google("IBM Plex Sans"),
    heading_font = font_google("IBM Plex Mono"),
    bg = "#0f0f1a", fg = TEXT_COLOR,
    primary = "#4361EE"
  ),
  title = tags$span(
    tags$strong("Game Genome"),
    tags$span(
      " — Regional Sales as a Window into Genre Identity",
      style = "font-size:0.72em; color:#6060a0; font-weight:400;"
    )
  ),

  # ── Sidebar ────────────────────────────────────────────────────────────────
  sidebar = sidebar(
    width = 270, bg = CARD_BG,

    accordion(
      open = FALSE,
      accordion_panel(
        "About this visualization",
        icon = bsicons::bs_icon("info-circle"),
        tags$p(
          style = "font-size:0.82em; color:#9090b0; line-height:1.55;",
          tags$strong(style = "color:#c0c0d8;", "Question: "),
          "Do regional sales profiles reveal a video game's genre?"
        ),
        tags$p(
          style = "font-size:0.82em; color:#9090b0; line-height:1.55;",
          "PCA is run on each game's regional sales ",
          tags$em("share"), " (NA / EU / JP / Other, derived from log-sales). ",
          "Genre is not used as an input. Instead, it's used only for colouring AFTER the PCA is run. ",
          "The loading arrows show exactly what each axis captures. ",
          "PC1 is the Japan vs NA/EU taste axis, while PC2 is the secondary variation."
        ),
        tags$p(
          style = "font-size:0.82em; color:#9090b0; line-height:1.55;",
          tags$strong(style = "color:#c0c0d8;", "Why PCA over UMAP? "),
          "PCA axes have real and interpretable meanings. For example, the loading arrows tell you ",
          "precisely what each axis captures. UMAP axes are arbitrary. Thus, they are not as suitable for my portfolio's question."
        )
      )
    ),

    hr(style = "border-color:#252538; margin:8px 0;"),

    sliderInput("min_sales", "Min. global sales (M)",
                min = 0.05, max = 2, value = 0.1, step = 0.05),

    tags$div(
      style = "font-size:0.82em; font-weight:600; color:#9090b0; margin-bottom:4px;",
      "Genres"
    ),
    checkboxGroupInput("genre_filter", label = NULL,
                       choices = ALL_GENRES, selected = ALL_GENRES),
    fluidRow(
      column(6, actionButton("select_all", "All",
                             class = "btn btn-sm btn-outline-light w-100")),
      column(6, actionButton("clear_all",  "Clear",
                             class = "btn btn-sm btn-outline-light w-100"))
    ),

    hr(style = "border-color:#252538; margin:8px 0;"),

    radioButtons("color_by", "Color by",
                 choices  = c("Genre", "Platform Family", "ESRB Rating", "Era"),
                 selected = "Genre"),

    sliderInput("point_opacity", "Point opacity",
                min = 0.1, max = 1.0, value = 0.65, step = 0.05),

    checkboxInput("show_labels", "Label top 30 games by sales", value = FALSE)
  ),

  # ── Main ──────────────────────────────────────────────────────────────────
  navset_tab(

    # ── Tab 1: PCA Biplot ───────────────────────────────────────────────────
    nav_panel(
      "Genre Geography",
      card(
        full_screen = TRUE,
        style = paste0("background:", CARD_BG, "; border:1px solid #252538;"),
        card_header(
          style = paste0("background:", CARD_BG, "; border-bottom:1px solid #252538;"),
          tags$div(
            class = "d-flex justify-content-between align-items-center",
            tags$div(
              tags$span(
                style = "font-size:1.05em; font-weight:700; color:#d0d0e8;",
                "The Genre Geography of Video Games"
              ),
              tags$br(),
              tags$span(
                style = "font-size:0.78em; color:#5555a0;",
                "PCA biplot of regional sales profiles. The arrows show what each axis means"
              )
            ),
            uiOutput("game_count_badge")
          )
        ),
        tags$div(
          style = paste0(
            "display:flex; gap:16px; align-items:center; ",
            "background:#161628; border-left:3px solid #4361EE; ",
            "margin:8px 12px 0; padding:8px 14px; border-radius:3px; ",
            "font-size:0.8em; color:#8888aa; line-height:1.5;"
          ),
          tags$div(
            style = "flex:1;",
            tags$strong(style = "color:#a0a0cc;", "How to read this: "),
            "Each point is a game, positioned by its regional sales profile. ",
            tags$strong(style = "color:#FFD166;", "Gold arrows"),
            " are loading vectors. They show which direction each region pulls. ",
            "Games near the JP arrow tip sell heavily in Japan, while ",
            "games near the NA/EU arrows sell in the West. ",
            "Genre is never used as an input, the color is overlaid on to the PCA afterward."
          ),
          tags$div(
            style = paste0(
              "white-space:nowrap; font-family:'IBM Plex Mono',monospace; ",
              "font-size:0.85em; color:#6060a0; border-left:1px solid #252538; ",
              "padding-left:14px;"
            ),
            tags$div(paste0("PC1: ", pc1_var, "% variance")),
            tags$div(paste0("PC2: ", pc2_var, "% variance")),
            tags$div(paste0("Total: ", round(pc1_var + pc2_var, 1), "%"))
          )
        ),
        plotlyOutput("pca_plot", height = "560px")
      ),
      uiOutput("footer_bar")
    ),

    # ── Tab 2: Why It Works ─────────────────────────────────────────────────
    nav_panel(
      "The Regional Signal",
      layout_columns(
        col_widths = c(6, 6),
        card(
          style = paste0("background:", CARD_BG, "; border:1px solid #252538;"),
          card_header(
            style = paste0("background:", CARD_BG, "; border-bottom:1px solid #252538;"),
            "Regional Sales Mix by Genre"
          ),
          plotOutput("bar_chart", height = "380px")
        ),
        card(
          style = paste0("background:", CARD_BG, "; border:1px solid #252538;"),
          card_header(
            style = paste0("background:", CARD_BG, "; border-bottom:1px solid #252538;"),
            "What PC1 and PC2 Capture — Loadings"
          ),
          plotOutput("loadings_plot", height = "380px")
        )
      ),
      card(
        style = paste0("background:", CARD_BG, "; border:1px solid #252538;"),
        card_header(
          style = paste0("background:", CARD_BG, "; border-bottom:1px solid #252538;"),
          "Genre Summary Statistics"
        ),
        DTOutput("genre_table")
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  observeEvent(input$select_all, {
    updateCheckboxGroupInput(session, "genre_filter", selected = ALL_GENRES)
  })
  observeEvent(input$clear_all, {
    updateCheckboxGroupInput(session, "genre_filter", selected = character(0))
  })

  df_filtered <- reactive({
    req(length(input$genre_filter) > 0)
    df |> filter(Global_Sales >= input$min_sales, Genre %in% input$genre_filter)
  })

  top30 <- reactive({
    df_filtered() |> slice_max(Global_Sales, n = 30)
  })

  color_col <- reactive({
    switch(input$color_by,
      "Genre"           = "Genre",
      "Platform Family" = "Platform_Family",
      "ESRB Rating"     = "Rating",
      "Era"             = "Era"
    )
  })

  output$game_count_badge <- renderUI({
    n <- nrow(df_filtered())
    tags$span(
      style = paste0(
        "background:#1e1e38; color:#6060a0; font-size:0.75em; ",
        "padding:3px 10px; border-radius:10px; ",
        "font-family:'IBM Plex Mono',monospace; border:1px solid #252538;"
      ),
      format(n, big.mark = ","), " games"
    )
  })

  # ── Tab 1: PCA biplot ────────────────────────────────────────────────────
  output$pca_plot <- renderPlotly({
    req(nrow(df_filtered()) > 0)

    d   <- df_filtered()
    col <- color_col()

    # Clip axes to 0.5–99.5 percentile so no outlier inflates whitespace
    x_lo  <- quantile(d$PC1, 0.005); x_hi  <- quantile(d$PC1, 0.995)
    y_lo  <- quantile(d$PC2, 0.005); y_hi  <- quantile(d$PC2, 0.995)
    x_pad <- (x_hi - x_lo) * 0.07;  y_pad <- (y_hi - y_lo) * 0.07

    d <- d |> mutate(
      pt_size = rescale(log1p(Global_Sales), to = c(4, 14)),
      tooltip = paste0(
        "<b>", Name, "</b><br>",
        "<span style='color:#8888bb'>", Genre, " · ", Platform,
        " · ", Year_of_Release, "</span><br>",
        "Global: <b>", sprintf("%.2f", Global_Sales), "M</b>",
        "  ·  Critic: ", ifelse(is.na(Critic_Score), "—", Critic_Score),
        "  ·  User: ",   ifelse(is.na(User_Score),   "—", round(User_Score, 1)),
        "<br>",
        "<span style='color:#4361EE'>NA ",    percent(share_NA,    1), "</span>  ",
        "<span style='color:#4CC9F0'>EU ",    percent(share_EU,    1), "</span>  ",
        "<span style='color:#F72585'>JP ",    percent(share_JP,    1), "</span>  ",
        "<span style='color:#9966cc'>Other ", percent(share_Other, 1), "</span>"
      )
    )

    pal <- if (col == "Genre") {
      GENRE_COLORS[names(GENRE_COLORS) %in% unique(d[[col]])]
    } else {
      NULL
    }

    p <- plot_ly(
      data       = d,
      x          = ~PC1, y = ~PC2,
      type       = "scatter", mode = "markers",
      color      = d[[col]], colors = pal,
      marker     = list(
        size    = ~pt_size,
        opacity = input$point_opacity,
        line    = list(width = 0)
      ),
      text       = ~tooltip,
      hoverinfo  = "text",
      showlegend = TRUE
    )

    # Optional top-30 name labels
    if (input$show_labels) {
      t30 <- top30()
      p <- p |> add_annotations(
        data      = t30,
        x = ~PC1, y = ~PC2,
        text      = ~Name,
        showarrow = FALSE,
        xanchor   = "left", yanchor = "bottom",
        font      = list(size = 7.5, color = "rgba(210,210,230,0.7)",
                         family = "IBM Plex Sans"),
        inherit   = FALSE
      )
    }

    # ── Loading arrows: split into shaft-only + label-only annotations ────────
    # Keeping them separate lets us push labels to 1.6x the tip, well clear of
    # the data cloud, and give each its own anchor alignment to avoid collisions.

    # Shaft + arrowhead only — no text
    arrow_shafts <- lapply(seq_len(nrow(loadings_df)), function(i) {
      row <- loadings_df[i, ]
      list(
        x = row$PC1, y = row$PC2,
        ax = 0, ay = 0,
        xref = "x", yref = "y", axref = "x", ayref = "y",
        arrowhead = 3, arrowsize = 1.1, arrowwidth = 2.8,
        arrowcolor = ARROW_COLOR,
        showarrow  = TRUE,
        text       = ""
      )
    })

    # Per-region anchor hints so labels fan outward and don't stack
    anchor_map <- list(
      "NA"    = list(xanchor = "left",  yanchor = "bottom"),
      "EU"    = list(xanchor = "left",  yanchor = "top"),
      "JP"    = list(xanchor = "right", yanchor = "middle"),
      "Other" = list(xanchor = "left",  yanchor = "bottom")
    )

    # Labels at 1.6x tip — pushed out past the dense part of the cloud
    arrow_labels <- lapply(seq_len(nrow(loadings_df)), function(i) {
      row  <- loadings_df[i, ]
      reg  <- row$region
      anch <- anchor_map[[reg]]
      list(
        x = row$PC1 * 1.6, y = row$PC2 * 1.6,
        xref = "x", yref = "y",
        showarrow   = FALSE,
        text        = paste0("<b> ", reg, " </b>"),
        font        = list(size = 13, color = ARROW_COLOR, family = "IBM Plex Mono"),
        xanchor     = anch$xanchor,
        yanchor     = anch$yanchor,
        bgcolor     = "rgba(12, 12, 26, 0.92)",
        bordercolor = ARROW_COLOR,
        borderwidth = 1,
        borderpad   = 5
      )
    })

    arrow_annots <- c(arrow_shafts, arrow_labels)

    # Direction label at bottom-center + PC2 label at left
    axis_annots <- list(
      list(
        x = 0.5, y = -0.05,
        xref = "paper", yref = "paper",
        text = PC1_DIRECTION,
        showarrow = FALSE, xanchor = "center",
        font = list(size = 10, color = "#55557a", family = "IBM Plex Sans")
      ),
      list(
        x = -0.02, y = 0.5,
        xref = "paper", yref = "paper",
        text = PC2_DIRECTION,
        showarrow = FALSE, xanchor = "right", yanchor = "middle",
        textangle = -90,
        font = list(size = 9, color = "#55557a", family = "IBM Plex Sans")
      )
    )

    p |> layout(
      paper_bgcolor = PLOT_BG,
      plot_bgcolor  = PLOT_BG,
      font          = list(color = TEXT_COLOR, family = "IBM Plex Sans"),
      xaxis = list(
        showticklabels = FALSE, title = "",
        gridcolor = GRID_COLOR, gridwidth = 0.5,
        zeroline = TRUE, zerolinecolor = "#33334a", zerolinewidth = 1,
        showline = FALSE,
        range = c(x_lo - x_pad, x_hi + x_pad)
      ),
      yaxis = list(
        showticklabels = FALSE, title = "",
        gridcolor = GRID_COLOR, gridwidth = 0.5,
        zeroline = TRUE, zerolinecolor = "#33334a", zerolinewidth = 1,
        showline = FALSE,
        range = c(y_lo - y_pad, y_hi + y_pad)
      ),
      legend = list(
        bgcolor     = "rgba(22,22,40,0.9)",
        bordercolor = "#252538",
        borderwidth = 1,
        font        = list(size = 11),
        x = 1.01, xanchor = "left",
        y = 0.5,  yanchor = "middle"
      ),
      hoverlabel = list(
        bgcolor     = "#16162a",
        bordercolor = "#3a3a7a",
        font        = list(size = 12, color = "white", family = "IBM Plex Sans")
      ),
      annotations = c(arrow_annots, axis_annots),
      margin      = list(l = 30, r = 20, t = 8, b = 46),
      uirevision  = "pca_biplot"   # preserves zoom/pan across filter changes
    ) |>
      config(displayModeBar = FALSE)
  })

  # ── Footer ─────────────────────────────────────────────────────────────────
  output$footer_bar <- renderUI({
    n <- nrow(df_filtered())
    tags$div(
      style = paste0(
        "color:#44446a; font-size:0.74em; padding:5px 4px; ",
        "font-family:'IBM Plex Mono',monospace;"
      ),
      paste0(
        "Data: VGChartz + Metacritic via Kaggle (through Dec 2016)",
        " | n = ", format(n, big.mark = ","), " games shown",
        " | PCA: centered + scaled, 4 regional share features"
      )
    )
  })

  # ── Tab 2: stacked bar ─────────────────────────────────────────────────────
  output$bar_chart <- renderPlot({
    req(nrow(df_filtered()) > 0)

    genre_means <- df_filtered() |>
      group_by(Genre) |>
      summarise(
        NA_share    = mean(share_NA)    * 100,
        EU_share    = mean(share_EU)    * 100,
        JP_share    = mean(share_JP)    * 100,
        Other_share = mean(share_Other) * 100,
        .groups = "drop"
      ) |>
      arrange(desc(JP_share)) |>
      mutate(Genre = factor(Genre, levels = Genre))

    pivot_longer(
      genre_means,
      cols = c(NA_share, EU_share, JP_share, Other_share),
      names_to = "Region", values_to = "Share"
    ) |>
      mutate(
        Region = case_match(Region,
          "NA_share"    ~ "NA",
          "EU_share"    ~ "EU",
          "JP_share"    ~ "JP",
          "Other_share" ~ "Other"),
        Region = factor(Region, levels = c("NA","EU","JP","Other"))
      ) |>
      ggplot(aes(Genre, Share, fill = Region)) +
      geom_col(width = 0.75) +
      scale_fill_manual(values = REGION_COLORS) +
      scale_y_continuous(
        labels = scales::percent_format(scale = 1),
        expand = expansion(mult = c(0, 0.03))
      ) +
      labs(
        title    = "Mean Regional Sales Mix by Genre",
        subtitle = "Sorted by JP share — the principal axis of separation",
        x = NULL, y = NULL, fill = NULL
      ) +
      dark_gg +
      theme(
        axis.text.x     = element_text(angle = 35, hjust = 1, size = 10),
        legend.position = "top",
        legend.key.size = unit(0.55, "lines")
      )
  }, bg = PLOT_BG)

  # ── Tab 2: PCA loadings bar chart ──────────────────────────────────────────
  output$loadings_plot <- renderPlot({
    loadings_long <- data.frame(
      Region    = rep(c("NA","EU","JP","Other"), 2),
      Component = rep(c(paste0("PC1 (",pc1_var,"%)"), paste0("PC2 (",pc2_var,"%)")), each = 4),
      Loading   = c(
        pca_result$rotation[, 1],
        pca_result$rotation[, 2]
      )
    ) |>
      mutate(
        Component = factor(Component, levels = c(
          paste0("PC1 (",pc1_var,"%)"),
          paste0("PC2 (",pc2_var,"%)")
        )),
      )

    ggplot(loadings_long, aes(Region, Loading, fill = Region)) +
      geom_col(width = 0.65, show.legend = FALSE) +
      geom_hline(yintercept = 0, color = "#3a3a5a", linewidth = 0.6) +
      geom_text(
        aes(label = round(Loading, 2),
            vjust = if_else(Loading >= 0, -0.4, 1.3)),
        size = 3.2, color = TEXT_COLOR, family = "IBM Plex Mono"
      ) +
      facet_wrap(~Component, ncol = 2) +
      scale_fill_manual(values = REGION_COLORS) +
      scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
      labs(
        title    = "PCA Loadings — What Each Axis Captures",
        subtitle = "Large absolute loading = region strongly defines that axis",
        x = NULL, y = "Loading"
      ) +
      dark_gg +
      theme(
        strip.text       = element_text(
          color = TEXT_COLOR, size = 11, face = "bold",
          family = "IBM Plex Mono"
        ),
        panel.spacing    = unit(1.2, "lines"),
        strip.background = element_rect(fill = "#1e1e38", color = NA)
      )
  }, bg = PLOT_BG)

  # ── Tab 2: summary table ───────────────────────────────────────────────────
  output$genre_table <- renderDT({
    req(nrow(df_filtered()) > 0)

    tbl <- df_filtered() |>
      group_by(Genre) |>
      summarise(
        `N Games`          = n(),
        `Mean JP %`        = round(mean(share_JP)    * 100, 1),
        `Mean NA %`        = round(mean(share_NA)    * 100, 1),
        `Mean EU %`        = round(mean(share_EU)    * 100, 1),
        `Avg Critic Score` = round(mean(Critic_Score, na.rm = TRUE), 1),
        `Avg User Score`   = round(mean(User_Score,   na.rm = TRUE), 1),
        .groups = "drop"
      ) |>
      arrange(desc(`Mean JP %`))

    datatable(
      tbl, rownames = FALSE,
      options = list(
        pageLength = 12, dom = "t", ordering = TRUE,
        columnDefs = list(list(className = "dt-center", targets = 1:6))
      ),
      class = "table table-dark table-hover table-sm"
    ) |>
      formatStyle(names(tbl), color = TEXT_COLOR, backgroundColor = "#13131f") |>
      formatStyle("Mean JP %",
        background = styleColorBar(c(0, 35), "#F72585"),
        backgroundSize = "90% 55%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center") |>
      formatStyle("Mean NA %",
        background = styleColorBar(c(0, 70), "#4361EE"),
        backgroundSize = "90% 55%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center") |>
      formatStyle("Mean EU %",
        background = styleColorBar(c(0, 45), "#4CC9F0"),
        backgroundSize = "90% 55%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center")
  })
}

shinyApp(ui, server)
