###############################################################


# Installing Packages
install.packages("admiral")
install.packages("tidyverse")
install.packages("pharmaverseadam")
install.packages("haven")
install.packages("officer")
install.packages("flextable")

# Loading the installed packages
library(admiral)
library(tidyverse)
library(pharmaverseadam)
library(haven)
library(officer)
library(flextable)



##################################################################################################################

# Create BigN values and label for BigN
BigN <- adsl %>% filter(SAFFL == "Y") %>%
  select(USUBJID, ACTARM, ACTARMCD) %>%
  group_by(ACTARM, ACTARMCD) %>% count() %>%
  rename(BigN = n) %>%
  mutate(BigN1 = paste0(ACTARM, "\n(N=", BigN, ")")) %>% ungroup()

##################################################################################################################

# Age Category
adsl1 <- adsl %>% filter(SAFFL == "Y") %>%
  mutate(TXT = case_when(
    AGE >= 18 & AGE <= 30 ~ "18 to 30 years",
    AGE >= 31 & AGE <= 40 ~ "31 to 40 years",
    AGE >= 41 & AGE <= 55 ~ "41 to 50 years",
    AGE >= 56 ~ ">55 years"
  )) %>%
  mutate(ORD1 = case_when(
    AGE >= 18 & AGE <= 30 ~ 1.1,
    AGE >= 31 & AGE <= 40 ~ 1.2,
    AGE >= 41 & AGE <= 55 ~ 1.3,
    AGE >= 56 ~ 1.4
  )) %>%
  select(USUBJID, AGE, AGEGR1, TXT, ORD1, ACTARM, ACTARMCD) %>% unique() %>%
  group_by(TXT, ORD1, ACTARM, ACTARMCD) %>% count() %>% ungroup() %>%
  left_join(BigN, by=c("ACTARM", "ACTARMCD"))

adsl2 <- adsl1 %>% mutate(per = paste0(n, " (", round((n / BigN) * 100, digits = 2), "%)")) %>%
  mutate(BigNlbl = paste0(ACTARM, " (N=", BigN, ")")) %>%
  arrange()

fin_1 <- adsl2 %>% pivot_wider(id_cols = c("TXT", "ORD1"), names_from = "ACTARMCD", values_from = "per") %>%
  mutate(TXT = paste0("  ", TXT))

##################################################################################################################

# Sex Category
adsl3 <- adsl %>% filter(SAFFL == "Y") %>%
  mutate(TXT = if_else(SEX == "M", "Male", "Female")) %>%
  mutate(ORD1 = if_else(TXT == "Male", 3.1, 3.2)) %>%
  select(USUBJID, SEX, TXT, ORD1, ACTARM, ACTARMCD) %>% unique() %>%
  group_by(TXT, ORD1, ACTARM, ACTARMCD) %>% count() %>% ungroup() %>%
  left_join(BigN, by=c("ACTARM", "ACTARMCD"))

adsl4 <- adsl3 %>% mutate(per = paste0(n, " (", round((n / BigN) * 100, digits = 2), "%)")) %>%
  mutate(BigNlbl = paste0(ACTARM, " (N=", BigN, ")")) %>%
  arrange()

fin_3 <- adsl4 %>% pivot_wider(id_cols = c("TXT", "ORD1"), names_from = "ACTARMCD", values_from = "per") %>%
  mutate(TXT = paste0("  ", TXT))

##################################################################################################################

# Race Category
adsl5 <- adsl %>% filter(SAFFL == "Y") %>%
  mutate(TXT = case_when(
    RACE == "WHITE" ~ "White",
    RACE == "AMERICAN INDIAN OR ALASKA NATIVE" ~ "American Indian or Alaska Native",
    RACE == "BLACK OR AFRICAN AMERICAN" ~ "Black or African American",
    RACE == "ASIAN" ~ "Asian"
  )) %>%
  mutate(ORD1 = case_when(
    TXT == "White" ~ 4.4,
    TXT == "American Indian or Alaska Native" ~ 4.1,
    TXT == "Black or African American" ~ 4.2,
    TXT == "Asian" ~ 4.5
  )) %>%
  select(USUBJID, RACE, TXT, ORD1, ACTARM, ACTARMCD) %>% unique() %>%
  group_by(TXT, ORD1, ACTARM, ACTARMCD) %>% count() %>% ungroup() %>%
  left_join(BigN, by=c("ACTARM", "ACTARMCD"))

adsl6 <- adsl5 %>% mutate(per = paste0(n, " (", round((n / BigN) * 100, digits = 2), "%)")) %>%
  mutate(BigNlbl = paste0(ACTARM, " (N=", BigN, ")")) %>%
  arrange()

fin_4 <- adsl6 %>% pivot_wider(id_cols = c("TXT", "ORD1"), names_from = "ACTARMCD", values_from = "per") %>%
  mutate(TXT = paste0("  ", TXT))

##################################################################################################################

# Summary STAT for AGE
adsl7 <- adsl %>% filter(SAFFL == "Y") %>%
  group_by(ACTARM, ACTARMCD) %>%
  summarise(n = round(n(), digit = 0), Mean = round(mean(AGE), digits = 1),
            SD = round(sd(AGE), digits = 2), Min = round(min(AGE), digits = 0),
            Median = round(median(AGE), digits = 1), Max = round(max(AGE), digits = 0))

adsl8 <- adsl7 %>% pivot_longer(cols = c("n", "Mean", "SD", "Min", "Median", "Max"), names_to = "TXT", values_to = "AVAL") %>%
  mutate(across(everything(), as.character)) %>%
  mutate(ORD1 = case_when(
    TXT == "n" ~ 2.1,
    TXT == "Mean" ~ 2.2,
    TXT == "SD" ~ 2.3,
    TXT == "Min" ~ 2.4,
    TXT == "Median" ~ 2.5,
    TXT == "Max" ~ 2.6
  ))

fin_2 <- adsl8 %>% pivot_wider(id_cols = c("TXT", "ORD1"), names_from = "ACTARMCD", values_from = "AVAL") %>%
  mutate(TXT = paste0("  ", TXT))

##################################################################################################################

# Setting the fin datasets
fin <- bind_rows(fin_1, fin_2, fin_3, fin_4)

# Creating Dummy
dummy <- tribble(
  ~TXT, ~ORD1,
  "Age group -n(%)", 1,
  "  18 to 30 years", 1.1,
  "  31 to 40 years", 1.2,
  "Age (years)", 2,
  "Sex -n(%)", 3,
  "Race -n(%)", 4,
  "  Native Hawaiian or Other Pacific Islander", 4.3)

##################################################################################################################

# Setting fin and Dummy
final <- bind_rows(fin, dummy) %>% arrange(ORD1) %>%
  mutate_at(vars(Xan_Hi, Xan_Lo, Pbo), ~ if_else(is.na(.) & !(ORD1 %in% c(1.0, 2.0, 3.0, 4.0)), '0', as.character(.))) %>%
  mutate(ORD2 = case_when(
    ORD1 >= 1 & ORD1 < 2 ~ 1,
    ORD1 >= 2 & ORD1 < 3 ~ 2,
    ORD1 >= 3 & ORD1 < 4 ~ 3,
    ORD1 >= 4 ~ 4
  ))

final_with_spaces <- final %>%
  group_by(ORD2) %>%
  do(bind_rows(., tibble(TXT = "", ORD1 = NA, Pbo = "", Xan_Hi = "", Xan_Lo = ""))) %>%
  ungroup() %>% select(-Pbo, -ORD1, -ORD2, Pbo)

##################################################################################################################

# Define the path for the .docx file
wd <- "C:\Users\atienop\Documents\shiny-basics-demo"
temp <- paste0(wd, "/demog.docx")

# Convert your final data to a flextable object
ft <- flextable(final_with_spaces) %>%
  set_header_labels(TXT = "Characteristics",
                    Pbo = BigN %>% filter(ACTARMCD == "Pbo") %>% select(BigN1) %>% pull(),
                    Xan_Hi = BigN %>% filter(ACTARMCD == "Xan_Hi") %>% select(BigN1) %>% pull(),
                    Xan_Lo = BigN %>% filter(ACTARMCD == "Xan_Lo") %>% select(BigN1) %>% pull()) %>%
  set_table_properties(layout = "fixed") %>%
  width(j = "TXT", width = 2.5) %>%
  width(j = "Pbo", width = 2.0) %>%
  width(j = "Xan_Hi", width = 1.5) %>%
  width(j = "Xan_Lo", width = 1.5)

##################################################################################################################

# Create a Word document
doc <- read_docx()

# Add content to the document
doc <- doc %>%
  body_add_par("Table 1.1: Subject Demographics (Safety Set)", style = "Table Caption") %>%
  body_add_fpar(fpar("Page", run_word_field("PAGE"), " of ", run_word_field("NUMPAGES")), style = "centered") %>%
  body_add_flextable(ft) %>%
  body_add_par("Note 1: Demographics table created on Test Data", style = "Normal") %>%
  body_add_par(paste("Confidential", Sys.time()), style = "Normal")

# Define the path for the Word document
temp <- "demog.docx"

# Save the Word report to the file system
print(doc, target = temp)

# Print a message indicating the document was created
cat("Document created successfully at", temp)

################################# END OF CODE #################################
