## Variables



###

## Recognition Memory Performance 

##


hr_far <- df_clean %>%
  group_by(Subject, Group) %>%
  summarise(
    n_old_top   = sum(CorrectRecogResp == "Old" & Position == "Top"), 
    hits_top    = sum(CorrectRecogResp == "Old" & Position == "Top" & GivenRecogResp == "Old"),
    n_old_bot   = sum(CorrectRecogResp == "Old" & Position == "Bottom"), 
    hits_bot    = sum(CorrectRecogResp == "Old" & Position == "Bottom" & GivenRecogResp == "Old"),
    n_new       = sum(CorrectRecogResp == "New"),
    fa_new      = sum(CorrectRecogResp == "New" & GivenRecogResp == "Old"),
    .groups = "drop"
  ) %>%
  mutate(
    # Snodgrass & Corwin Korrektur
    HR_T    = (hits_top + 0.5) / (n_old_top + 1),
    HR_B    = (hits_bot + 0.5) / (n_old_bot + 1),
    HR_all  = (hits_top + hits_bot + 0.5) / (n_old_top + n_old_bot + 1), # direkt aus den Rohdaten
    FAR_R   = (fa_new + 0.5) / (n_new + 1)
  ) %>%
  mutate(
    # z-Transformationen und d'
    zHR_T   = qnorm(HR_T),
    zHR_B   = qnorm(HR_B),
    zHR_all = qnorm(HR_all),
    zFAR    = qnorm(FAR_R),
    
    d_T     = 1.25 * (zHR_T - zFAR),
    d_B     = 1.25 * (zHR_B - zFAR),
    d_all   = 1.25 * (zHR_all - zFAR),
    
    c   = -0.5 * (zHR_all + zFAR),
    
    lambda = qnorm(1 - FAR_R)
  )






# Gruppe 1: Explizites Feedback 
# Gruppe 2: implizites Feedback

summary_table <- hr_far %>%
  group_by(Group) %>%
  summarise(
    M_HR_T   = mean(HR_T, na.rm = TRUE),
    SD_HR_T  = sd(HR_T, na.rm = TRUE),
    M_HR_B   = mean(HR_B, na.rm = TRUE),
    SD_HR_B  = sd(HR_B, na.rm = TRUE),
    M_FAR    = mean(FAR_R, na.rm = TRUE),
    SD_FAR   = sd(FAR_R, na.rm = TRUE),
    M_d_T    = mean(d_T, na.rm = TRUE),
    SD_d_T   = sd(d_T, na.rm = TRUE),
    M_d_B    = mean(d_B, na.rm = TRUE),
    SD_d_B   = sd(d_B, na.rm = TRUE),
    M_lambda = mean(lambda, na.rm = TRUE),
    SD_lambda = sd(lambda, na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

# Ausgabe
summary_table





###

## Source Memory Performance

###


# HR und FAR

hr_s <- df_clean %>%
  filter(CorrectRecogResp == "Old", !is.na(GivenSourceResp)) %>% # nur bei alten Items musste überhaupt die Quelle angegeben qwerden
  group_by(Subject, Group) %>%
  summarise(
    # Anzahl Targets
    n_top_targets    = sum(Position == "Top"),
    n_bottom_targets = sum(Position == "Bottom"),
    # Treffer / False Alarms
    src_hit_top      = sum(Position == "Top"    & GivenSourceResp == "Top"),
    src_FA_top       = sum(Position == "Bottom" & GivenSourceResp == "Top"),
    .groups = "drop"
  ) %>%
  mutate(
    # rohe Raten
    HR_S  = (src_hit_top + 0.5) / (n_top_targets    + 1),
    FAR_S = (src_FA_top  + 0.5) / (n_bottom_targets + 1)
  )







# Source Discrimination Index

hr_s <- hr_s %>%
  mutate(
    zHR_S  = qnorm(HR_S),
    zFAR_S = qnorm(FAR_S),
    d_S    = 1 * (zHR_S - zFAR_S)   # sigma = 1
  )



summary_table <- hr_s %>%
  group_by(Group) %>%
  summarise(
    M_HR_S = mean(HR_S, na.rm = TRUE),
    SD_HR_S = sd(HR_S, na.rm = TRUE),
    M_FAR_S = mean(FAR_S, na.rm = TRUE),
    SD_FAR_S = sd(FAR_S, na.rm = TRUE),
    M_D_s = mean(d_S, ma.rm = TRUE),
    SD_d_s = sd(d_S, na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

# Ausgabe
summary_table





###

## Key Dependent Variable: CSIM

###


# CSIM für unrecognized items
csim_unrec <- df_clean %>%
  filter(CorrectRecogResp == "Old",       # nur alte Items
         !is.na(GivenSourceResp)) %>%    # Quellenantwort vorhanden
  group_by(Subject, Group) %>%
  summarise(
    n_miss    = sum(GivenRecogResp == "New"),               # Anzahl Misses
    n_correct = sum(GivenRecogResp == "New" & GivenSourceResp == CorrectSourceResp),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM_unrec = (n_correct + 0.5) / (n_miss + 1)          # Snodgrass & Corwin-Korrektur
  )




# CSIM (bzw SIM) recognized und unrecoginzed items
csim_all <- df_clean %>%
  filter(CorrectRecogResp == "Old", !is.na(GivenSourceResp)) %>%
  group_by(Subject, Group) %>%
  summarise(
    n_targets  = n(),
    n_correct  = sum(GivenSourceResp == CorrectSourceResp),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM_all = (n_correct + 0.5) / (n_targets + 1)  # Snodgrass & Corwin Korrektur
  )


# CSIM für recognized items
csim_rec <- df_clean %>%
  filter(CorrectRecogResp == "Old", GivenRecogResp == "Old", !is.na(GivenSourceResp)) %>%
  group_by(Subject, Group) %>%
  summarise(
    n_rec     = n(),
    n_correct = sum(GivenSourceResp == CorrectSourceResp),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM_rec = (n_correct + 0.5) / (n_rec + 1)
  )




###

## Exclusion Criteria

###

# gesamte HR, Top und Bottom zusammen

hr_far <- hr_far %>%
  mutate(
    # gesamte HR über alle alten Items
    HR_all = ( (HR_T * n_old_top) + (HR_B * n_old_bot) ) / (n_old_top + n_old_bot)
  )

# IDs markieren, die raus müssen
to_exclude <- hr_far %>%
  filter(FAR_R > HR_all) %>% # bei höherer FAR asls HR wird ausgeschlossen (-> siehe Präregistirerung)
  pull(Subject)

to_exclude

df_clean <- df_clean %>%
  filter(!Subject %in% to_exclude)

hr_far   <- hr_far   %>% filter(!Subject %in% to_exclude)
hr_s     <- hr_s     %>% filter(!Subject %in% to_exclude)
csim_unrec     <- csim_unrec     %>% filter(!Subject %in% to_exclude)

length(to_exclude)   # wie viele ausgeschlossen? keine

# ->keine Person hatte höhere FAR als HR











