# ==============================================================================
# C-OCSID Stimulus Explorer
#
# Interactive app for the C-OCSID.
# ==============================================================================

library(shiny)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)
library(DT)

# Image file extension used for the thumbnails in www/
file_extension <- ".jpg"

# Display order for the image categories
category_levels <- c("surfaces", "proximity", "sickness", "grime",
                     "cleaning", "places", "food")

# ------------------------------------------------------------------------------
# Data preparation, executed once when the app starts
# ------------------------------------------------------------------------------

ocd_analysis <- read_csv("data/C-OCSID_App_Data.csv",
                         show_col_types = FALSE) %>%
  mutate(
    category_name = factor(category_name, levels = category_levels),
    sex           = str_to_title(sex),
    # Overall Response Intensity of a single trial, computed once rather than on
    # every reactive update
    overall_rating = rowMeans(
      select(., trial_anxiety, trial_disgust, trial_urge, trial_contam),
      na.rm = TRUE
    )
  )

# Category labels shown in the tables and the plot
category_labels <- str_to_title(category_levels)
names(category_labels) <- category_levels

# The correlations between image ratings and OCI-WS scores are based on the
# full sample and do not depend on the filters, so they are computed once at
# startup rather than on every render.
static_correlations <- ocd_analysis %>%
  group_by(img_id, category_name) %>%
  summarise(
    Correlation_r = cor(overall_rating, oci_ws),
    p_raw         = cor.test(overall_rating, oci_ws)$p.value,
    .groups       = "drop"
  ) %>%
  mutate(p_bonferroni = p.adjust(p_raw, method = "bonferroni")) %>%
  arrange(desc(Correlation_r)) %>%
  mutate(
    Correlation_r = round(Correlation_r, 2),
    P_Value_Str   = if_else(
      p_bonferroni < .001,
      "< .001",
      sub("^0", "", sprintf("%.3f", p_bonferroni))
    ),
    Image_Thumbnail = paste0("<img src='", img_id, file_extension,
                             "' height='80' alt='Image ", img_id, "'>"),
    Category = category_labels[as.character(category_name)]
  ) %>%
  select(Image_Thumbnail, Category, Correlation_r, P_Value_Str,
         Image_ID = img_id)

# Slider ranges derived from the data rather than hard-coded
age_min <- min(ocd_analysis$age)
age_max <- max(ocd_analysis$age)

# ==============================================================================
# 1. USER INTERFACE
# ==============================================================================

# Links to the associated resources
url_prereg <- "https://doi.org/10.17605/OSF.IO/HMXGC"
url_zenodo    <- "[zenodo LINK]"

ui <- fluidPage(
  
  titlePanel("C-OCSID Stimulus Explorer"),
  
  # --- Header: study information ---
  fluidRow(
    column(
      width = 12,
      
      p("An interactive resource for exploring and selecting visual stimuli related to contamination-related obsessive-compulsive symptoms."),
      
      p(strong("Web application developed by:"), "Maria Pätzold"),
      
      p(strong("Associated manuscript:"), br(),
        em("From Real-World Triggers to Visual Stimuli: Development and Norming of C-OCSID, an Image Database for Research on Contamination-Related Obsessive-Compulsive Symptoms")),
      
      p(strong("Study authors:"),
        "Maria Pätzold", tags$sup("1"), ", ",
        "Mengfan Zhang", tags$sup("2"), ", ",
        "Steffi Weidt", tags$sup("3"), ", ",
        "Filip Melinscak", tags$sup("2"), ", ",
        "Dorothée Bentz", tags$sup("1")),
      
      p(strong("Affiliations:"), br(),
        tags$sup("1"), " Clinical Psychology and Translational Psychotherapy Research, Faculty of Psychology, University of Basel, Switzerland", br(),
        tags$sup("2"), " Department of Cognition, Emotion, and Methods in Psychology, Faculty of Psychology, University of Vienna, Austria", br(),
        tags$sup("3"), " Psychiatry St. Gallen, St. Gallen, Switzerland"),
      
      p(strong("Funding:"), "This research was supported by the Research Fund Junior Researchers at the University of Basel (grant awarded to Dorothée Bentz)."),
      
      p(strong("Contact:"), "Dorothée Bentz, University of Basel, ",
        a("dorothee.bentz@unibas.ch", href = "mailto:dorothee.bentz@unibas.ch")),
      
      p(strong("Resources:"),
        a("Pre-registration", href = url_prereg), " | ",
        a("Data and materials (Zenodo)", href = url_zenodo)),
      
      hr(),
      
      # --- Collapsible background information ---
      tags$details(
        open = NA,   # open by default; remove this line to start collapsed
        tags$summary(style = "cursor: pointer; font-weight: bold;",
                     "About"),
        p("The C-OCSID Stimulus Explorer is an interactive web application accompanying the development and norming of the C-OCS Image Database for contamination-related obsessive-compulsive symptoms (C-OCS)."),
        p("The database comprises 300 images representing seven categories of contamination-related triggers encountered in everyday life: Surfaces, Proximity, Sickness, Grime, Cleaning, Places, and Food. Image selection was informed by a large-scale empirical investigation of real-world contamination-related triggers (Bentz & Wulff, 2026), primarily considering their reported frequency while also accounting for their diversity. Images were sourced from Unsplash, Pexels, and Pixabay or photographed specifically for the database."),
        p("In an online norming study, 255 participants each rated a randomly assigned subset of 100 images, yielding an average of 85 ratings per image. Ratings were collected across four symptom-relevant response dimensions: Anxiety, Disgust, Compulsive Urge, and Fear of Contamination, using visual analogue scales ranging from 0 (not at all) to 100 (maximum)."),
        p("Participants were recruited to cover the full range of contamination-related symptom severity, assessed using the washing subscale of the Obsessive-Compulsive Inventory-12 (OCI-12-WS; Abramovitch et al., 2021). Recruitment quotas resulted in approximately equal numbers of participants at each of the 13 possible scores (0–12).")
      ),
      
      tags$details(
        open = NA,
        tags$summary(style = "cursor: pointer; font-weight: bold;",
                     "How to use"),
        p("The C-OCSID Stimulus Explorer allows users to browse the 300 images and explore their normative ratings across the four response dimensions or their average, referred to as Overall Response Intensity."),
        p("Using the sidebar, users can select specific participant profiles based on age, gender, and C-OCS severity (OCI-12-WS) to explore how image ratings vary across different subgroups."),
        p("The application also provides image-specific correlations between response intensity and C-OCS severity and allows users to compare ratings across the seven trigger categories."),
        p("These features enable researchers to select visual stimuli according to their specific research questions, considering:"),
        tags$ul(
          tags$li(strong("Trigger content:"), " Select images representing specific contamination-related triggers or categories."),
          tags$li(strong("Subjective response intensity:"), " Identify images associated with different levels of Anxiety, Disgust, Compulsive Urge, or Fear of Contamination."),
          tags$li(strong("Associations with symptom severity:"), " Explore which images show stronger or weaker relationships between subjective responses and C-OCS severity.")
        ),
        p("The database thus provides a flexible resource for experimental research on contamination-related responses and learning processes.")
      ),
      
      tags$details(
        tags$summary(style = "cursor: pointer; font-weight: bold;",
                     "Important considerations"),
        p("Participants were deliberately recruited to cover the full range of C-OCS severity. Consequently, the normative ratings are not representative of the general population. Symptom severity was assessed using self-report measures rather than clinical diagnostic interviews."),
        p("The database was developed and normed for experimental research. Potential clinical applications, including the use of images in exposure-based interventions, require further validation.")
      ),
      
      tags$details(
        tags$summary(style = "cursor: pointer; font-weight: bold;",
                     "References"),
        p("Abramovitch, A., Abramowitz, J. S., & McKay, D. (2021). The OCI-12: A syndromally valid modification of the obsessive-compulsive inventory-revised. ",
          em("Psychiatry Research, 298"), ", 113808. ",
          a("https://doi.org/10.1016/j.psychres.2021.113808",
            href = "https://doi.org/10.1016/j.psychres.2021.113808")),
        p("Bentz, D., & Wulff, D. U. (2026). Leveraging large language models to map triggers of contamination-related obsessive-compulsive symptoms. ",
          em("Communications Psychology"), ". ",
          a("https://doi.org/10.1038/s44271-026-00503-x",
            href = "https://doi.org/10.1038/s44271-026-00503-x"))
      ),
      
      hr()
    )
  ),
  
  # --- Interactive layout ---
  sidebarLayout(
    
    sidebarPanel(
      h4("Filter participant profile"),
      
      selectInput(
        inputId  = "selected_sex",
        label    = "Gender:",
        choices  = c("All", "Female", "Male"),
        selected = "All"
      ),
      
      sliderInput(
        inputId = "oci_range",
        label   = "OCI-12-WS score range:",
        min     = 0, max = 12,
        value   = c(0, 12), step = 1
      ),
      p(style = "font-size: 12px; color: gray;",
        "The OCI-12-WS measures washing symptoms (0 = low, 12 = high)."),
      
      sliderInput(
        inputId = "age_range",
        label   = "Age range:",
        min     = age_min, max = age_max,
        value   = c(age_min, age_max), step = 1
      ),
      
      radioButtons(
        inputId = "selected_dim",
        label   = "Response dimension:",
        choices = c("Overall Response Intensity" = "overall_rating",
                    "Anxiety"                    = "trial_anxiety",
                    "Disgust"                    = "trial_disgust",
                    "Compulsive Urge"            = "trial_urge",
                    "Fear of Contamination"      = "trial_contam"),
        selected = "overall_rating"
      ),
      
      hr(),
      textOutput("filter_summary")
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Top relevant images",
          br(),
          p("This table adapts to the selected participant profile, ordering the images by their average rating on the selected response dimension within that subgroup. Ratings range from 0 to 100."),
          DTOutput(outputId = "image_table")
        ),
        
        tabPanel(
          "Discriminative utility",
          br(),
          p("This table shows the Pearson correlations between Overall Response Intensity and participants' OCI-12-WS scores across the entire sample (N = 255), indicating how strongly responses to each image are related to symptom severity. p-values are Bonferroni-corrected across the 300 images. This table is based on the full sample and is not affected by the filters in the sidebar."),
          DTOutput(outputId = "static_cor_table")
        ),
        
        tabPanel(
          "Category comparison",
          br(),
          p("These boxplots show the distribution of average ratings across the seven trigger categories for the currently selected participant profile and response dimension. The central line represents the median, the box the interquartile range, and the whiskers extend to the most extreme values within 1.5 times the interquartile range. Each dot represents the average rating of a single image within the category."),
          plotOutput(outputId = "dynamic_plot")
        )
      )
    )
  )
)

# ==============================================================================
# 2. SERVER LOGIC
# ==============================================================================

server <- function(input, output) {

  # Participants matching the selected profile
  filtered_data <- reactive({
    data <- ocd_analysis

    if (input$selected_sex != "All") {
      data <- data %>% filter(sex == input$selected_sex)
    }

    data %>%
      filter(
        between(oci_ws, input$oci_range[1], input$oci_range[2]),
        between(age,    input$age_range[1], input$age_range[2])
      )
  })

  # Number of participants remaining after filtering, shown in the sidebar
  output$filter_summary <- renderText({
    n <- n_distinct(filtered_data()$part_id)
    paste0(n, " of ", n_distinct(ocd_analysis$part_id),
           " participants match this profile.")
  })

  # Image means for the selected profile and response dimension. Returns NULL
  # when no participant matches the filters, which suppresses the outputs
  # instead of producing empty tables and warnings.
  dynamic_means <- reactive({
    data <- filtered_data()
    validate(need(nrow(data) > 0,
                  "No participants match the selected profile. Please widen the filters."))

    data %>%
      group_by(img_id, category_name) %>%
      summarise(
        Mean    = mean(.data[[input$selected_dim]]),
        SD      = sd(.data[[input$selected_dim]]),
        Min     = min(.data[[input$selected_dim]]),
        Max     = max(.data[[input$selected_dim]]),
        N       = n(),
        .groups = "drop"
      ) %>%
      arrange(desc(Mean))
  })

  # ----------------------------------------------------------------------------
  # Dynamic descriptive table
  # ----------------------------------------------------------------------------
  output$image_table <- renderDT({

    table_data <- dynamic_means() %>%
      mutate(
        across(c(Mean, SD, Min, Max), ~ round(.x, 1)),
        Image_Thumbnail = paste0("<img src='", img_id, file_extension,
                                 "' height='80' alt='Image ", img_id, "'>"),
        Category = category_labels[as.character(category_name)]
      ) %>%
      select(Image_Thumbnail, N, Category, Mean, SD, Min, Max, Image_ID = img_id)

    datatable(
      table_data,
      escape   = FALSE,
      rownames = FALSE,
      options  = list(pageLength = 10),
      colnames = c("Thumbnail", "N", "Category", "Mean", "SD", "Min", "Max", "Image ID")
    )
  })

  # ----------------------------------------------------------------------------
  # Static correlation table
  # ----------------------------------------------------------------------------
  output$static_cor_table <- renderDT({
    datatable(
      static_correlations,
      escape   = FALSE,
      rownames = FALSE,
      options  = list(pageLength = 10),
      colnames = c("Thumbnail", "Category", "Correlation (r)",
                   "p (Bonferroni)", "Image ID")
    )
  })

  # ----------------------------------------------------------------------------
  # Dynamic plot
  # ----------------------------------------------------------------------------
  output$dynamic_plot <- renderPlot({

    plot_df <- dynamic_means()

    ggplot(plot_df, aes(x = category_name, y = Mean)) +
      geom_boxplot(fill = "#a3d582", colour = "black",
                   alpha = 0.6, outlier.shape = NA) +
      # Horizontal jitter only, so that the ratings are not displaced
      geom_jitter(width = 0.2, height = 0, size = 1,
                  alpha = 0.5, colour = "grey30") +
      scale_x_discrete(labels = category_labels) +
      coord_cartesian(ylim = c(0, 100)) +
      labs(x = NULL, y = "Average rating") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

# ==============================================================================
# 3. RUN APP
# ==============================================================================

shinyApp(ui = ui, server = server)
