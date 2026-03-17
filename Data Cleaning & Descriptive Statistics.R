

# Data Cleaning & Descriptive Statistics

df <- read.csv("StarnsMA_Exp6_Rohdaten.csv", fileEncoding = "UTF-16LE", sep = "\t")


# install.packages("psych")
# install.packages("readr")
# install.packages("dplyr")
# install.packages("ez")
# install.packages("purrr")
# install.packages("car")

library(psych)
library(readr)
library(dplyr)
library(ez)
library(purrr)
library(car)
library(effsize)

citation("BayesFactor")


df %>% 
  dplyr::distinct(Subject, Group) %>%
  dplyr::count(Group)

df %>%
  distinct(Subject) %>%
  count()


df <- df[-(1684:1870), ] # eine Person doppelt erhoben, daher diese Zeilen rausgeworfen

df_119 <- df %>%
  filter(Subject == 119)

# Group 1: Explicit Feedback
# Group 2: Implicit Feedback


# alle Spalten entfernen die ich nicht brauche

df_clean <- df[, !(names(df) %in% c("ExperimentName", "Clock.Information", "DataFile.Basename", "Display.RefreshRate", "ExperimentVersion", "RandomSeed", "RuntimeCapabilities", "RuntimeVersion", "RuntimeVersionExpected", 
                                    "SessionDate", "SessionStartDateTimeUtc", "SessionTime", "StudioVersion", "FeedbackDuration", "InstCheckDisplay.ACC", "InstCheckDisplay.CRESP", "InstrCheckDisplay.DurationError", "InstrCheckDisplay.OnsetDely", 
                                    "InstrCheckDisplay.OnsetTime", "InstrCheckDisplay.OnsetToOnsetTime", "InstrCheckDisplay.RESP", "InstrCheckDisplay.RT", "InstrCheckDisplay.RTTime", "InstrCheckList", "InstrCheckList.Cycle",
                                    "InstrCheckList.Sample", "Keyboard", "Language", "LogSourceDisplay.Acc", "LosSOurceDIsplay.CRESP", "LogSourceDIsplay.DurationError", "InstrCheckDisplay.Acc", "InstrCheckDisplay.CRESP", "InstrCheckDisplay.OnsetDelay",
                                    "LogSOurceDisplay.Acc", "LogSourceDisplay.CRESP", "LogSourceDisplay.DurationError", "InstrCheckDisplay.Acc", "LogSourceDisplay.Acc", "LogSourceDisplay.OnsetDelay", "LogSourceDisplay.OnsetTime", "LogSourceDisplay.OnsetToOnsetTime",
                                    "LosSourceDisplay.RESP", "LogSourceDisplay.RT", "LogSourceDisplay.RTTime", "QuestionDisplay.Acc", "QuestionDisplay.CRESP", "QuestionDisplay.DurationError", "QuestionbDisplay.OnsetDelay", "QuestionDisplay.OnsetTime",
                                    "QuestionDisplay.OnsetToOnsetTime", "QuestionDisplay.RESP", "QuestionDisplay.RT", "QuestionDisplay.RTTime", "QuestionList", "QuestionList.Cycle", "QuestionList.Sample"))]


subjects_groups <- df_clean %>% # subjects nach Gruppe 1 und 2 sortiert
  distinct(Subject, Group) %>%
  arrange(Group, Subject)

head(subjects_groups)





####

# EXCLUSION CRITERIA

###

# Post-survey ob Test ernsthaft durchgeführt wurde:
# VP 83 hat nur 2 angegeben -> ausschließen
# VP 100 hat 1 angegeben -> ausschließen
# Ausschluss siehe Präregistrierung 


df_clean <- df_clean %>%
  filter(!Subject %in% c(83, 100))


df <- df %>%
  filter(!Subject %in% c(83, 100))


# 20 in Gruppe 1 (explizit) und 24 in Gruppe 2 (implizit) 






###

## Deskriptive Statistik

###

df_clean %>%
  distinct(Subject) %>%
  count()

df_clean %>% 
  dplyr::distinct(Subject, Group) %>%
  dplyr::count(Group)

#Age

unique(df_clean$Age)
# bei einem Computer (Computer 2) hat die "0" nicht funktioniert, dementsprechend muss das Alter bei zwei Teilnehmenden von "2" auf "20" rückwirkend geändert werden

df_clean$Age[df_clean$Age == 2] <- 20

df_clean$Age[df_clean$Age == ""] <- NA
df_clean$Age <- as.numeric(df_clean$Age)



df_clean %>%
  summarise(
    mean_age = mean(Age, na.rm = TRUE),
    sd_age   = sd(Age, na.rm = TRUE),
    min_age  = min(Age, na.rm = TRUE),
    max_age  = max(Age, na.rm = TRUE)
  )

table(df_clean$Age, useNA = "ifany")

# m = 21.8
# sd = 2.91
# range: 18-31

#sex
df$Sex[df$Sex == ""] <- NA
unique(df$Sex)
table(df$Sex, useNA = "ifany")

df %>%
  select(Subject, Sex) %>%
  distinct() %>%
  count(Sex)

# Female = 32
# Male = 12




# ich möchte nicht die hit rate über alle Trials (weil in der Lernphase keine entsprechende Antwort vorliegt), sondern nur aus der Testphase
# nur über Trials in der Testphase
# vorher Trials aus Lernphase die ohne Antwort sind ausschließen:
df_clean <- df_clean %>%
  mutate(
    GivenRecogResp   = trimws(GivenRecogResp), # entfernt Leerzeichen vor und nach Antwort
    GivenRecogResp    = na_if(GivenRecogResp,  "") # leere Zellen auf NA setzen
  ) %>%
  filter(!is.na(GivenRecogResp)) # Trials ohne Rekognitionsantwort rauswerden















