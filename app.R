library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(dplyr)
library(pharmaverseadam)
library(tidyverse)  # loads core tidyverse packages For data wrangling and transformation
library(haven)      # loads haven for importing SPSS, Stata, SAS files
library(arsenal)  #summary tables and compare data
library(knitr) #A General-Purpose Package for Dynamic Report Generation in R
library(pharmaversesdtm) #R loads this package into your session so you can access the test datasets it includes
library(officer)
# Load ADSL dataset from pharmaverse
adsl <- pharmaverseadam::adsl

# Pre-compute a demographics summary table
demo_table <- adsl |>
  group_by(ARM, SEX) |>
  summarise(
    N = n(),
    Mean_Age = round(mean(AGE, na.rm = TRUE), 1),
    SD_Age = round(sd(AGE, na.rm = TRUE), 1),
    Min_Age = min(AGE, na.rm = TRUE),
    Max_Age = max(AGE, na.rm = TRUE),
    .groups = "drop"
  )


#Disposition table



#to use it in your current R session, you must load it with library()



data(package = "pharmaverseadam") #lists all the datasets that are included inside the pharmaverseadam package.
data(package = "pharmaversesdtm")
data("adsl", package = "pharmaverseadam")
data("vs", package = "pharmaversesdtm")


# Define some sample reasons for discontinuation
reasons <- c(
  "Adverse Event",
  "Withdrawal by Subject",
  "Lost to Follow-up",
  "Technical problem",
  "Study terminated by sponsor"
)
adsl_with_reason <- adsl %>%
  mutate(
    # Randomly assign a reason or NA (say 70% chance of having a reason)
    REAS = ifelse(
      EOSSTT == "DISCONTINUED",                   # 70% chance to have a reason
      sample(reasons, n(), replace = TRUE),  # randomly pick one reason
      NA_character_                      # else NA (no discontinuation)
    )
  )

#Create Total row & filter subjects in saftey population
adsl1 <- adsl_with_reason %>%
  mutate(ACTARMCD = "Total") %>%
  union_all(adsl_with_reason)%>%
  filter(SAFFL == "Y")

#Get bigN count for each Treatment Group
bigN <- adsl1 %>%
  group_by(ACTARMCD) %>%
  summarise(N = n_distinct(USUBJID)) %>%
  mutate(BN = paste(ACTARMCD,"(N=",N,")"))

# Completed/Discontinued Category
adsl2 <- adsl1 %>% filter(EOSSTT != "") %>%
  mutate(ORD1 = if_else(EOSSTT == "COMPLETED", 1.1, 1.2)) %>%
  select(USUBJID, EOSSTT, ACTARM, ACTARMCD,ORD1) %>% unique() %>%
  group_by(ACTARMCD,EOSSTT,ORD1) %>% count() %>% ungroup() %>%
  left_join(bigN, by=c("ACTARMCD"))

adsl3 <- adsl2 %>% mutate(per = paste0(n, " (", round((n / N) * 100, digits = 2), "%)")) %>%
  arrange()

fin_1 <- adsl3 %>% pivot_wider(id_cols = c("EOSSTT","ORD1"), names_from = "ACTARMCD", values_from = "per") %>%
  mutate(
    EOSSTT = str_to_title(EOSSTT),                # convert EOSSTT to proper case
    TXT = paste0("Study ", EOSSTT)          # create TXT with proper-cased EOSSTT
  )

adsldis <- adsl1 %>% filter(EOSSTT == "DISCONTINUED") %>%
  #mutate(ORD1 = if_else(EOSSTT == "COMPLETED", 1.1, 1.2)) %>%
  select(USUBJID, EOSSTT, REAS, ACTARM, ACTARMCD) %>% unique() %>%
  group_by(ACTARMCD,EOSSTT,REAS) %>% count() %>% ungroup() %>%
  left_join(bigN, by=c("ACTARMCD"))

adsldis1 <- adsldis %>% mutate(per = paste0(n, " (", round((n / N) * 100, digits = 2), "%)")) %>%
  arrange()

fin_2 <- adsldis1 %>% pivot_wider(id_cols = c("REAS"), names_from = "ACTARMCD", values_from = "per") %>%
  mutate(TXT = paste0("  ", REAS))

# Setting the fin datasets
fin <- bind_rows(fin_1, fin_2)

# Creating Dummy
dummy <- tribble(
  ~TXT, ~ORD1,
  "Primary reason for disontinuation", 1.3
)

# Setting fin and Dummy
final <- bind_rows(fin, dummy) %>% arrange(ORD1)

final_with_spaces <- final %>%
  group_by(ORD1) %>%
  do(bind_rows(., tibble(TXT = "", ORD1 = NA, Pbo = "", Xan_Hi = "", Xan_Lo = "",Total="", REAS=""))) %>%
  ungroup() %>% select(-ORD1,-EOSSTT)

disposition_table<-final_with_spaces|>
  select(TXT, Pbo, Xan_Hi, Xan_Lo, Total)


#####
# --- UI ---
ui <- page_navbar(
  title = "Shiny Basics Demo",
  theme = bs_theme(version = 5, preset = "shiny"),

  # Tab 1: Welcome / About

nav_panel(
    "About",
    icon = icon("info-circle"),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Welcome to the Shiny Basics Demo"),
        card_body(
          tags$h4("What is this app?"),
          tags$p(
            "This is a simple Shiny application designed to help you understand",
            "the fundamentals of building interactive web apps with R Shiny.",
            "It demonstrates three core capabilities:"
          ),
          tags$ol(
            tags$li(
              tags$strong("Summary Table"),
              " — View a pre-computed demographics summary table (an 'output' ",
              "that an analyst might create)."
            ),
            tags$li(
              tags$strong("Disposition Table"),
              " — View a pre-computed demispositionummary table (an 'output' ",
              "that an analyst might create)."
            ),
            tags$li(
              tags$strong("Data Viewer"),
              " — Browse the raw ADSL clinical trial dataset interactively."
            ),
            tags$li(
              tags$strong("Bar Plot"),
              " — Create a simple bar plot by selecting a variable from the dataset."
            ),
          ),
          tags$h4("About the Data"),
          tags$p(
            "The app uses the ",
            tags$code("ADSL"),
            " (Analysis Dataset - Subject Level) from the ",
            tags$a("pharmaverse", href = "https://pharmaverse.org/", target = "_blank"),
            " ecosystem. ADSL is a standard CDISC ADaM dataset containing one",
            " row per subject with demographic and treatment information."
          )
        )
      ),
      card(
        card_header("Key Shiny Concepts"),
        card_body(
          tags$dl(
            tags$dt("UI (User Interface)"),
            tags$dd("Defines the layout and appearance of the app."),
            tags$dt("Server"),
            tags$dd("Contains the logic that processes inputs and generates outputs."),
            tags$dt("Reactive Programming"),
            tags$dd(
              "When a user changes an input (e.g., a dropdown), only the ",
              "outputs that depend on it are automatically re-computed."
            ),
            tags$dt("Reactive Programming"),
            tags$dd(
              "When a user changes an input (e.g., a dropdown), only the ",
              "outputs that depend on it are automatically re-computed."
            ),
            tags$dt("Input Widgets"),
            tags$dd("UI elements like dropdowns, sliders, and buttons that users interact with."),
            tags$dt("Output Renderers"),
            tags$dd(
              "Server functions like ", tags$code("renderPlot()"), " and ",
              tags$code("renderDT()"), " that create content to display."
            )
          )
        )
      )
    )
  ),

  # Tab 2: Summary Table
  nav_panel(
    "Summary Table",
    icon = icon("table"),
    card(
      full_screen = TRUE,
      card_header("Demographics Summary by Treatment Arm"),
      card_body(
        tags$p(
          "This table was pre-computed from the ADSL dataset. It summarises ",
          "age statistics by treatment arm and sex — a typical output an analyst ",
          "might produce."
        ),
        DTOutput("demo_table")
      )
    )
  ),
# Tab 2: Summary Table
nav_panel(
  "Disposition Table",
  icon = icon("table"),
  card(
    full_screen = TRUE,
    card_header("Disposition Summary by Treatment Arm"),
    card_body(
      tags$p(
        "This is a disposition table. It summarises ",
        "disposition data. "
      ),
      DTOutput("disposition_table")
    )
  )
),

  # Tab 3: Data Viewer & Bar Plot
  nav_panel(
    "Data Explorer",
    icon = icon("chart-bar"),
    layout_sidebar(
      sidebar = sidebar(
        title = "Controls",
        selectInput(
          "bar_var",
          "Select variable for bar plot:",
          choices = c(
            "Treatment Arm" = "ARM",
            "Sex" = "SEX",
            "Race" = "RACE",
            "Ethnicity" = "ETHNIC",
            "Country" = "COUNTRY",
            "Age Group" = "AGEGR1"
          ),
          selected = "ARM"
        ),
        tags$hr(),
        tags$p(
          class = "text-muted",
          "Choose a categorical variable to see its distribution as a bar plot. ",
          "The data table below shows the full ADSL dataset."
        )
      ),
      layout_column_wrap(
        width = 1,
        card(
          full_screen = TRUE,
          card_header("Bar Plot"),
          card_body(
            plotOutput("bar_plot", height = "350px")
          )
        ),
        card(
          full_screen = TRUE,
          card_header("ADSL Dataset"),
          card_body(
            DTOutput("data_table")
          )
        )
      )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {

  # Render the pre-computed demographics summary table
output$demo_table <- renderDT({
    datatable(
      demo_table,
      colnames = c(
        "Treatment Arm", "Sex", "N", "Mean Age",
        "SD Age", "Min Age", "Max Age"
      ),
      options = list(pageLength = 15, dom = "tip"),
      rownames = FALSE
    )
  })

# Render disposition summary table
output$disposition_table <- renderDT({
  datatable(
    disposition_table,
    colnames = c(
      "Subject Disposition", "Xanomeline High Dose", "Xanomeline Low Dose", "Placebo",
      "Total"
    ),
    options = list(pageLength = 15, dom = "tip"),
    rownames = FALSE
  )
})

  # Render the full ADSL data table
  output$data_table <- renderDT({
    datatable(
      adsl |> select(USUBJID, ARM, AGE, AGEGR1, SEX, RACE, ETHNIC, COUNTRY),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })

  # Render a bar plot based on the selected variable
  output$bar_plot <- renderPlot({
    var <- input$bar_var

    # Build a label lookup for nicer axis titles
    labels <- c(
      ARM = "Treatment Arm", SEX = "Sex", RACE = "Race",
      ETHNIC = "Ethnicity", COUNTRY = "Country", AGEGR1 = "Age Group"
    )

    ggplot(adsl, aes(y = .data[[var]])) +
      geom_bar(fill = "#2C6FBB") +
      labs(x = "Count", y = labels[[var]], title = paste("Distribution of", labels[[var]])) +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)
