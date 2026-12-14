library(shiny)
library(bslib)
library(tidyverse)
library(lubridate)
library(ggrepel)

# load and clean data
  # leading spaces need to be removed - data cleaning step
  # hide column type message data had
news <- read_csv(file = "data/OnlineNewsPopularity.csv", show_col_types = FALSE) |>
  rename_with(str_trim) |>
  mutate(
    # needed the publish date, which appeaers within the actual article url
    date = ymd(str_extract(url, "\\d{4}/\\d{2}/\\d{2}")),
    month = floor_date(date, unit="month"),
    
    # channels are one-hot encoded; give actual name by returning the name of whichever column is 1
      # some articles have NO section, these get placed into other
      # factor just fixes the order channels appear in the checkboxes
    channel = case_when(
      data_channel_is_bus == 1 ~ "Business",
      data_channel_is_entertainment == 1 ~ "Entertainment",
      data_channel_is_lifestyle == 1 ~ "Lifestyle",
      data_channel_is_socmed == 1 ~ "Social Media",
      data_channel_is_tech == 1 ~ "Tech",
      data_channel_is_world == 1 ~ "World",
      TRUE ~ "Other"
    ),
    channel = factor(channel, levels = c("Business", "Entertainment", "Lifestyle", "Social Media", "Tech", "World", "Other")),
    
    # weekdays also one-hot encoded
    weekday = case_when(
      weekday_is_monday == 1 ~ "Mon",
      weekday_is_tuesday == 1 ~ "Tues",
      weekday_is_wednesday == 1 ~ "Wed",
      weekday_is_thursday == 1 ~ "Thurs",
      weekday_is_friday == 1 ~ "Fri",
      weekday_is_saturday == 1 ~ "Sat",
      weekday_is_sunday == 1 ~ "Sun"
    ),
    
    weekday = factor(weekday, levels = c("Mon", "Tues", "Wed", "Thurs", "Fri", "Sat", "Sun")),
    day_type = factor(if_else(is_weekend == 1, "Weekend", "Weekday"), levels = c("Weekday", "Weekend")),
    
    # story features - did binning for them (had created these bins for another ds project)
    # determined the splits by looking at the quartiles and distribution
    img_bin = cut(num_imgs, breaks = c(-Inf, 0,1,4,10,Inf),
                  labels = c("0", "1", "2-4", "5-10", "11+")),
    vid_bin = cut(num_videos, breaks = c(-Inf, 0,1,Inf),
                 labels = c("0", "1", "2+")),
    link_bin = cut(num_hrefs, breaks = c(-Inf, 3,7,15,Inf),
                   labels = c("0-3", "4-7", "8-15", "16+")),
    title_bin = cut(n_tokens_title, breaks = c(-Inf, 6,9,12,15,Inf),
                    labels = c("6 or fewer", "7-9", "10-12", "13-15", "16+")),
    length_bin = cut(n_tokens_content, breaks = c(-Inf, 0,249,499,999,1999,Inf),
                     labels = c("0 (video/photo gallery)", "1-249", "250-499", "500-999", "1,000-1,999", "2,000+")),
    kw_bin = cut(num_keywords, breaks = c(-Inf, 4,6,8,Inf),
                   labels = c("1-4", "5-6", "7-8", "9-10")),
    tone_bin= cut(global_sentiment_polarity, breaks = c(-Inf, 0, 0.1, 0.2, Inf),
                     labels = c("Negative", "Neutral", "Mildly positive", "Positive"), right=FALSE), # right=false flips so each range includes lower break instead
    title_tone_bin = case_when(
      title_sentiment_polarity < 0 ~ "Negative",
      title_sentiment_polarity > 0 ~ "Positive",
      TRUE ~ "Neutral"
    ),
    title_tone_bin = factor(title_tone_bin, levels = c("Negative", "Neutral", "Positive"))
                     
  )

############## Data wrangle finished ############
# TEXT
ink <- "#1F2430"
ink_soft <- "#5B6270"
grid_col <- "#E7E4DD"

# COLORS!
purple <- "#4E3C87"
light_blue <- "#A8D2F3"
pink <- "#F2A5C4"
green <- "#6E973F"
peach <- "#FFB67B"

main_col <- peach
base_col <- green

# assigning colors to channels
channel_colors <- c(
  "Business" = "#FF563E",
  "Entertainment" = pink,
  "Lifestyle" = peach,
  "Social Media" = purple,
  "Tech" = light_blue,
  "World" = green,
  "Other" = "grey"
)

# standardizing plots: custome theme built on theme_minimal
  # wanted to match a newspaperpy aesthetic
theme_news <- function(base_size = 15) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", color = ink, size=rel(1.1)),
      plot.title.position = "plot",
      plot.subtitle = element_text(color = ink_soft, margin = margin(b=10)),
      plot.caption = element_text(color = ink_soft, size = rel(0.7), hjust=0),
      plot.caption.position = "plot",
      axis.title = element_text(color=ink_soft, size=rel(0.85)),
      axis.text = element_text(color = ink_soft),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = grid_col, linewidth=0.4),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(color = ink_soft, size=rel(0.85)),
      strip.text = element_text(face="bold", color=ink),
      plot.background = element_rect(fill="white", color = NA),
      plot.margin = margin(12,16,12,12)
    )
}

# helper functions for formatting; adding commas and giving percent signs
pct <- function(x, acc=1) scales::percent(x, accuracy = acc)
comma <- function(x) scales::comma(x, accuracy=1)
source_note <- "Source: UCI Online News Populairty dataset (Mashable, 2013-2014)"

# Labels for feature drop-down
feature_choice <- c(
  "Number of images" = "img_bin",
  "Number of videos" = "vid_bin",
  "Number of links" = "link_bin",
  "Headline length (words)" = "title_bin",
  "Article length (words)" = "length_bin",
  "Number of keywords" = "kw_bin",
  "Tone of article text" = "tone_bin",
  "Tone of headline" = "title_tone_bin"
)

###### UI ####
  # page_navbar creates top navigation bar; sidebar shared across all tabs
ui <- page_navbar(
  title = tagList("News Story", br(), "Performance Dashboard"),
  window_title = "News Story Performance Dashboard",
  theme = bs_theme(primary = light_blue, bg = "#FAF9F4", fg=ink),
  fillable = FALSE, 
  
  sidebar = sidebar(
    title = "Filter the newsroom",
    width = 300,
    checkboxGroupInput(
      inputId = "channels",
      label = "Content channels:",
      choices = levels(news$channel),
      selected = levels(news$channel)
    ),
    dateRangeInput(
      inputId = "dates",
      label = "Publish date range:",
      start = min(news$date),
      end = max(news$date),
      min = min(news$date),
      max = max(news$date)
    ),
    # allows users to decide how many shares an article needs to count as a hit
      # default is at 1400 (median) 
    sliderInput(
      inputId = "threshold",
      "Define a viral story (shares at or above):",
      min = 500, max = 10000, value = 1400, step = 100
    )
  ), 
  
  # TAB 1:
  nav_panel(
    title = "Homepage",
    card(
      card_header("What makes a news story spread?"),
      p("This dashboard looks at 39,644 Mashable articles (2013-2014) to determine",
        "when to publish, which sections to invest in and how to build each story",
        "so it gets shared more."),
      p(strong("What is a viral story? "),
        "A viral story is one that reaches at least the number of shares set in the sidebar.",
        "The default is 1,400 shares, the median article, so by default a viral story is one",
        "that did at least as well as a typical story. Raise the slider to focus on stories that",
        "stood out."),
      p(em("Data source: K. Fernandes, P. Vinagre, P. Cortez, and P. Sernadela. Online News Popularity",
      "[Dataset], 2015. UCI Machine Learning Repository.",
      href = "https://archive.ics.uci.edu/dataset/332/online+news+popularity"))
    ),
    layout_columns(
      value_box(title = "Articles in view", value=textOutput("kpi_n")),
      value_box(title = "Median shares", value = textOutput("kpi_median")),
      value_box(title = "Viral story rate", value = textOutput("kpi_hit")),
      value_box(title = "Shares needed to reach the top 10%", value = textOutput("kpi_top10"))
    ), 
    card(
      card_header("How are shares distributed?"),
      layout_columns(
        sliderInput("bins", "Number of bins:", min=10, max=80, value=40),
        radioButtons("scale", "Shares axis:",
                     choices = c("Log scale (recommended)", "Linear scale (raw)"))
      ),
      plotOutput("dist_plot")
    )
  ),
  
  # TAB 2 : WHEN
  nav_panel(
    title = "When to Publish",
    card(
      card_header("Does the publish day matter?"),
      radioButtons("day_metric", "Performance measure:",
                   choices = c("Viral rate", "Median shares"), inline=TRUE),
      plotOutput("day_plot", height="450px")
    )
  ),
  
  # TAB 3: WHAT
  nav_panel(
    title = "What to Publish",
    card(
      card_header("How much each channel publishes v. how well its stories perform"),
      selectInput("channel_metric", "Plot performance as:",
                  choices = c("Viral rate", "Median shares")),
      plotOutput("channel_plot", height = "450px")
    )
  ),
  
  # TAB 4: HOW
  nav_panel(
    title = "How to Build a Story",
    card(
      card_header("Which story features go along with more hits?"),
      layout_columns(
        selectInput("feature", "Story feature:", choices = feature_choice),
        radioButtons("split", "Compare by:",
                     choices = c("All articles", "Weekday vs. weekend"))
      ),
      plotOutput("feature_plot", height = "450px")
    )
  ),
  
  # TAB 5
  nav_panel(
    title = "Trends",
    card(
      card_header("More stories, fewer shares each?"),
      layout_columns(
        radioButtons("trend_metric", "Performance measure:",
                     choices = c("Median shares", "Viral rate", "Articles published")),
        checkboxInput("by_channel", "Show each channel in its own panel")
      ),
      plotOutput("trend_plot", height = "450px")
    )
  ),

  # ADDITIONAL INFORMATION
  nav_panel(
    title = "Additional Information",
    card(
      card_header("Key Insights & Design Choices"),
      
      h5("Core Insights"),
      p("Across almost 40,000 articles, the choices a newsroom controls, such as when to publish, which sections to invest in and how to build the features",
      "of each story, are linked to how widely stories are shared. For this dashboard, I wanted to look at news articles the way a product manager at a newsroom",
      "would by asking which decisions news leaders actually control and how much those decisions matter."),
      p("Across 39,644 Mashable articles published in 2013 and 2014, the typical story earns about 1,400 shares, while a story needs at least 6,200 shares to reach",
        "the top 10%, showing that reach is concentrated in a small group of viral stories. For this dashboard, I wanted to show that the choices an editor makes are",
        "linked to which stories join that group. For example, Social Media makes up only about 6% of articles, yet has the highest viral rate at roughly 76%. In terms",
        "of format features, stories with more images, links, words and a positive tone broke out more often."),
      p("Taken one at a time, the differences may seem modest, but because so much of a newsroom's reach comes from its top stories, even a small increase in the number",
        "of stories that corss the bar produces a large gain in total readership. The takeaway for a newsroom is to use timing, section and format choices to improve the",
        "odds for every story, while watching for the ones that truly take off so that more attention and resources can go behind them."),
      
      h5("Data & Choice of Widgets"),
      p("Building this dashboard required a lot of data wrangling because much of the information I needed was not stored in a",
        "ready-to-use form. Many of the dataset's categorical variables were split across several yes/no indicators, so I had",
        "to combine each set into a single variable. I also binned the story features into ranges to allow for more readable",
        "comparisons."),
      p("From there, I designed widgets that would allow users to see the effect of these features. The sidebar filters for",
      "channels and the 'viral story' threshold slider lets users decide what success means and check whether a pattern holds", 
      "for a specific time period or a higher standard to define a breakout story. When interacting with this dashbaord, I",
      "wanted users to be able to experiment with different publishing decisions the way an editor would, such as switching",
      "between viral rate and median shares. Looking at stories' success from multiple angles was key here, such as the feature",
      "drop down and weekday/weekend split.")
    )
  )
)

######## SERVER ######
  # reactive helpedwith only rerunning when the channels, dates or threshold change
  # every KPI and plot below calles filtered so they all use the same filtered articles
server <- function(input, output) {
  
  # filtered data
  filtered <- reactive({
    news |>
      filter(
        channel %in% input$channels,
        date >= input$dates[1],
        date <= input$dates[2]
      ) |> 
      mutate(hit = shares >= input$threshold)
  })
  
  threshold_label <- reactive(str_c("Viral = ", comma(input$threshold), "+ shares"))
  
  ## KPI boxes
    # to display the share count that 90% of articles fall below
  output$kpi_n <- renderText(comma(nrow(filtered())))
  output$kpi_median <- renderText(comma(median(filtered()$shares)))
  output$kpi_hit <-renderText(pct(mean(filtered()$hit)))
  output$kpi_top10 <-renderText(str_c(comma(quantile(filtered()$shares, 0.9)), " shares"))

  # distribution
    # histogram of shares, colored by whether each article passed the viral threshold
  output$dist_plot <- renderPlot({
    df <- filtered() |> 
      mutate(hit_label = if_else(hit, "Viral", "Below threshold"))
    
    p <- ggplot(df, aes(x=shares, fill=hit_label)) +
      geom_histogram(bins = input$bins, color = "white") +
      geom_vline(xintercept = input$threshold, linetype = "dashed") +
      annotate("text", x=input$threshold, y = Inf,
               label = str_c("Viral threshold: ", comma(input$threshold), " shares"),
               hjust = -0.05, vjust = 1.5, color=ink) +
      scale_fill_manual(values = c("Below threshold" = base_col, "Viral" = main_col)) +
      labs(
        title = "Most stories get a modest number of shares; a few go viral",
        subtitle = "Dashed line = viral threshold",
        x = "Shares per article",
        y = "Number of articles",
        fill = NULL,
        caption = source_note
      ) + 
      theme_news()
    
    if (input$scale == "Log scale (recommended)") {
      p + scale_x_log10(labels = comma)
    } else {
      p
    }
  })
  
  # WHEN to publish
  output$day_plot <- renderPlot({
    # data wrangling: one row per day of the week
    day_dat <- filtered() |> 
      group_by(weekday, day_type) |> 
      summarise(
        hit_rate = round(mean(hit) * 100), 
        median_shares = median(shares)
      ) |> 
      ungroup()
    
    # ycol from radio buttons
    y_var <- case_when(
      input$day_metric == "Viral rate" ~ "hit_rate",
      input$day_metric == "Median shares" ~ "median_shares"
    )
    
    y_label <- case_when(
      input$day_metric == "Viral rate" ~ "Viral rate (%)",
      input$day_metric == "Median shares" ~ "Median shares per article"
    )
  
    ggplot(day_dat, aes(x=weekday, y = .data[[y_var]], fill=day_type)) +
      geom_col() +
      geom_text(aes(label = .data[[y_var]]), vjust = -0.5) +
      scale_fill_manual(values = c("Weekday" = base_col, "Weekend" = main_col)) +
      scale_y_continuous(expand = expansion(mult=c(0,0.1))) +
      labs(
        title = str_c(input$day_metric, " by publish day"), 
        subtitle = if (input$day_metric == "Viral rate") threshold_label(),
        x = NULL,
        y = y_label,
        fill = NULL,
        caption = source_note
      ) +
      theme_news()
  })
  
  # what to publish
  output$channel_plot <- renderPlot({
    df <- filtered() |> 
      group_by(channel) |> 
      summarise(
        n = n(), # counts how many rows are in each group
        hit_rate = mean(hit) * 100,
        median_shares = median(shares)
      ) |> 
      mutate(volume_share = n / sum(n) * 100) # convert to percent
    
    # chooisng the y column from drop-down
    y_var <- case_when(
      input$channel_metric == "Viral rate" ~ "hit_rate",
      input$channel_metric == "Median shares" ~ "median_shares")
    
    y_label <- case_when(
      input$channel_metric == "Viral rate" ~ "Viral rate (%)",
      input$channel_metric == "Median shares" ~ "Median shares per article"
    )
    
    ggplot(df, aes(x = volume_share, y= .data[[y_var]], color = channel)) +
      geom_point(size = 6) +
      # labels overlapped, fix with repel
      geom_text_repel(aes(label = channel),
                      color = ink,
                      box.padding = 0.6,
                      min.segment.length = 0,
                      seed = 9876) + # from lab 6
      scale_color_manual(values = channel_colors, guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
      labs(
        title = "Where newsrooms spend effort vs. where stories perform",
        subtitle = if (input$channel_metric == "Viral rate") threshold_label(),
        x = "Share of articles published (%)",
        y = y_label,
        caption = source_note
      ) +
      theme_news()
  })
  
  feature_name <- reactive(names(feature_choice)[feature_choice == input$feature])

  output$feature_plot <- renderPlot({
    # one row per feature group
    if (input$split == "Weekday vs. weekend") {
      feat_dat <- filtered() |> 
        group_by(group = .data[[input$feature]], day_type)
    } else {
      feat_dat <- filtered() |> 
        group_by(group = .data[[input$feature]])
    }
    feat_dat <-feat_dat |> 
      summarise(
        n = n(),
        hit_rate = round(mean(hit) * 100)
      ) |> 
      ungroup()
    
    p <- ggplot(feat_dat, aes(x = group, y = hit_rate)) +
      geom_col(fill = main_col) +
      geom_text(aes(label = str_c(hit_rate,"%")), vjust = -0.5) +
      geom_text(aes(label = str_c("n =", n), y = 4), color = "white", size = 4) +
      ylim(c(0,100)) +
      labs(
        title = str_c("Viral rate by ", str_to_lower(feature_name())),
        subtitle = threshold_label(),
        x = feature_name(),
        y = "Viral rate (%)",
        caption = source_note
      ) +
      theme_news()
    
    # one panel for weekday vs. weekend
    if (input$split == "Weekday vs. weekend") {
      p <- p + facet_grid(~ day_type)
    }
    p
  })
  
  # TRENDS
  output$trend_plot <- renderPlot({
    # data wrangle - one row per month - break up ties with month
    if (input$by_channel) {
      trend_dat <- filtered() |> 
        group_by(month, channel)
    } else {
      trend_dat <-filtered() |> 
        group_by(month)
    }
    trend_dat <- trend_dat |> 
      summarise(
        articles = n(),
        hit_rate = mean(hit) * 100,
        median_shares = median(shares)
      ) |> 
      ungroup()
    
    y_var <- case_when(
      input$trend_metric == "Median shares" ~ "median_shares",
      input$trend_metric == "Viral rate" ~ "hit_rate",
      input$trend_metric == "Articles published" ~ "articles"
    )
    
    p <- ggplot(trend_dat, aes(x = month, y = .data[[y_var]])) +
      ylim(c(0,NA)) +
      labs(
        title=str_c(input$trend_metric, " per month"),
        x = NULL,
        y = input$trend_metric
      ) + 
      theme_news()
    
    if (input$by_channel) {
      # faceting based on channel
      p <- p +
        geom_line(aes(color=channel)) +
        geom_point(aes(color=channel)) +
        scale_color_manual(values=channel_colors, guide="none") +
        facet_wrap(~channel) +
        scale_x_date(date_breaks = "1 year", date_labels = "%y")
    } else {
      p <- p +  # box unchecked, everything displayed together, shown all together
        geom_line(color = main_col) +
        geom_point(color = main_col)
    }
    p
  })
}

shinyApp(ui = ui, server=server)