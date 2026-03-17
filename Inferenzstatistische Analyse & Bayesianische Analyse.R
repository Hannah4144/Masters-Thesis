
###

## Inferenzstatistische Analyse & Bayesianische Analyse

###






###

## Critical Test

###


# Zweiseitige Tests: CSIM unglich .50 ?
csim_tests_unrec <- csim_unrec %>%
  group_by(Group) %>%
  summarise(
    n = n(),
    mean_csim_unrec = mean(CSIM_unrec, na.rm=TRUE),
    sd_csim_unrec   = sd(CSIM_unrec, na.rm=TRUE),
    t_test    = list(t.test(CSIM_unrec, mu=.50, alternative = "greater")), # gerichtet 
    .groups="drop"
  )



# Ergebnisse auspacken
csim_tests_unrec %>%
  mutate(
    t_stat  = map_dbl(t_test, ~.$statistic),
    df      = map_dbl(t_test, ~.$parameter),
    p_value = map_dbl(t_test, ~.$p.value),
    ci_low  = map(t_test, ~.$conf.int[1]),
    ci_high = map(t_test, ~.$conf.int[2])
  ) %>%
  select(Group, n, mean_csim_unrec, sd_csim_unrec, t_stat, df, p_value, ci_low, ci_high)



# Ergebis ist nicht signifikant:(
# hier kann man sich fragen: Wieviele Misses gab es denn insgesamt und gibt es noch mehr Personen, die sehr wenig Misses haben (=> Sensitivität und Power)


# -> Ergebnisse für CSIM_rec und CSIM_all folgen unten


# sind Daten überhaupt normalverteilt?
# Normalität prüfen pro Gruppe
csim_unrec %>%
  group_by(Group) %>%
  summarise(
    shapiro_p = shapiro.test(CSIM_unrec)$p.value
  )

# Daten in Gruppe 2 nicht normalverteilt!
# warum nicht normalverteilt?:

library(ggplot2)

csim_unrec %>% 
  filter(Group == 2) %>%
  ggplot(aes(x = CSIM_unrec)) +
  geom_histogram(bins = 10) +
  geom_density()

csim_unrec %>% 
  filter(Group == 2) %>%
  summarise(
    n = n(),
    mean = mean(CSIM_unrec),
    sd = sd(CSIM_unrec),
    min = min(CSIM_unrec),
    max = max(CSIM_unrec),
    skew = mean((CSIM_unrec - mean(CSIM_unrec))^3) / sd(CSIM_unrec)^3,
    kurt = mean((CSIM_unrec - mean(CSIM_unrec))^4) / sd(CSIM_unrec)^4 - 3
  )

csim_unrec %>% 
  filter(Group == 2) %>% 
  arrange(CSIM_unrec) %>% 
  pull(CSIM_unrec)







###

## Unterschiede zwischen den Gruppen?

###




# Hit-Rate ANOVA 2(Source Position: top vs. bottom) x 2 (Feedback: explicit vs. implicit)
# HR-Tabelle ins Long-Format bringen
hr_long <- hr_far %>%
  select(Subject, Group, HR_T, HR_B) %>%
  tidyr::pivot_longer(cols = c(HR_T, HR_B),
                      names_to = "Position",
                      values_to = "HR_total") %>%
  mutate(Position = ifelse(Position == "HR_T", "Top", "Bottom")) # wenn Position HR_T ist, dann Top, sonst Bottom

hr_long <- hr_long %>% 
  mutate(
    Position = factor(Position, levels = c("Top", "Bottom")),
    Group    = factor(Group)
  )


# Mixed ANOVA
ez::ezANOVA(
  data    = hr_long,
  dv      = HR_total,
  wid     = Subject,
  within  = .(Position),
  between = .(Group),
  type    = 3,  # Type-III SS
  detailed= TRUE
)


# Intercept signifikant (Hit Rate von 0 verschieden, trivial)
# keine signifikanten Unterschiede zwischen Gruppen oder Position
#keine signifikante Interaktion zwischen top und bottom je nach Feedback Condition




# FAR
# t.test(FAR_R ~ Group, data = hr_far, var.equal = TRUE)

t.test(FAR_R ~ Group, data = hr_far, alternative = "two.sided")
cohens_d(FAR_R ~ Group, data=hr_far)
# kein signifikanter Unterschied zwischen beiden Gruppen

# Annahme gleicher Varianzen gegeben?
hr_far$Group <- factor(hr_far$Group)
leveneTest(FAR_R ~ Group, data = hr_far)
# keine Evidenz für ungleiche Varianzen



# Discrimination Index 2 (Source Position) x 2 (Feedback Condition) ANOVA
d_long <- hr_far %>%
  select(Subject, Group, d_T, d_B) %>%
  tidyr::pivot_longer(cols = c(d_T, d_B),
                      names_to = "Position",
                      values_to = "dR") %>%
  mutate(Position = ifelse(Position == "d_T", "Top", "Bottom"))

ez::ezANOVA(
  data    = d_long,
  dv      = dR,
  wid     = Subject,
  within  = .(Position),
  between = .(Group),
  type    = 3,
  detailed= TRUE
)


# signifikanter Intercept: überzufällige Diskriminationsleistung bei Itemrekognition über beide Gruppen hinweg 
# kein signifikanter Unterschied zwischen Feedbackgruppen
# kein signifikanter Unterschied zwischen oben und unten präsentiert
# keine signifikante Interaktion

# Teilnehmer:innen konnten alte Items insgesamt überzufällig von neuen Items unterscheiden (d′ > 0).
# Weder die Position (oben vs. unten) noch die Feedback-Bedingung (implizit vs. explizit) hatten einen Effekt auf die Rekognitionsleistung
# Auch die Kombination beider Faktoren zeigte keine Interaktion



t.test(lambda ~ Group, data = hr_far, var.equal = TRUE)
cohens_d(lambda ~ Group, data=hr_far)

t.test(lambda ~ Group, data = hr_far, alternative = "two.sided")
# kein signifikanter Unterschied in Lambda zwischen Gruppen

leveneTest(lambda ~ Group, data = hr_far)
# keine Evidenz für ungleiche Varianzen






### 

## Source Memory Performance

###

length(hr_s$HR_S)
length(freq_wide_explicit$HRsource)
length(freq_wide_implicit$HRsource)

sum(is.na(hr_s$HR_S))
sum(is.na(freq_wide_explicit$HRsource))
sum(is.na(freq_wide_implicit$HRsource))





# Hit Rate für Source
#t.test(HR_S ~ Group, data = hr_s, var.equal = TRUE)

# welch-Test 
t.test(HR_S ~ Group, data = hr_s, alternative="two.sided")
cohens_d(HR_S ~ Group, data=hr_s)

hr_s$Group <- factor(hr_s$Group)
leveneTest(HR_S ~ Group, data = hr_s)
# keine Evidenz für ungleiche Varianzen

# kein signifikanter Unterschied zwischen Gruppen





# False Alarm Rate für Source
t.test(FAR_S ~ Group, data = hr_s, var.equal = TRUE)
cohens_d(FAR_S ~ Group, data=hr_s)


t.test(FAR_S ~ Group, data = hr_s, alternative= "two.sided")
# kein signifikanter Unterschied zwischen Gruppen





# Discrimination Index

t.test(d_S ~ Group, data = hr_s, var.equal = TRUE)
cohens_d(dsource ~ Feedback, data=freq_wide)
# nicht signifikant

t.test(d_S ~ Group, data = hr_s, alternative = "two.sided")




###

## CSIM für recognized targets und all targets
# Gruppe 1 explizit, Gruppe 2 implizit 
###



# CSIM für recognized Targets
csim_rec <- df_clean %>%
  filter(CorrectRecogResp == "Old",        # wahres Item alt
         GivenRecogResp == "Old",         # erkannt
         !is.na(GivenSourceResp)) %>%
  group_by(Subject, Group) %>%
  summarise(
    n_rec     = n(),
    n_correct = sum(GivenSourceResp == CorrectSourceResp),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM = (n_correct + 0.5) / (n_rec + 1)   # Snodgrass & Corwin Korrektur
  )

t.test(CSIM ~ Group, data = csim_rec, var.equal = TRUE)
cohens_d(CSIM ~ Group, data=csim_rec)

# kein signifikanter Unterschied


# CSIM für alle targets:
csim_all <- df_clean %>%
  filter(CorrectRecogResp == "Old",        # wahres Item alt
         !is.na(GivenSourceResp)) %>%
  group_by(Subject, Group) %>%
  summarise(
    n_all     = n(),
    n_correct = sum(GivenSourceResp == CorrectSourceResp),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM = (n_correct + 0.5) / (n_all + 1)   # Snodgrass & Corwin Korrektur
  )

t.test(CSIM ~ Group, data = csim_all, var.equal = TRUE)
cohens_d(CSIM ~ Group, data=csim_all)
# kein signifikanter Unterschied


# für unrecognized 

csim_unrec <- df_clean %>%
  filter(CorrectRecogResp == "Old") %>%             # nur alte Items
  group_by(Subject, Group) %>%
  summarise(
    n_rec = sum(GivenRecogResp == "New"),           # Anzahl Misses
    n_correct = sum(GivenRecogResp == "New" & GivenSourceResp == CorrectSourceResp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    CSIM = (n_correct + 0.5) / (n_rec + 1)           # jetzt greift die Korrektur
  )

t.test(CSIM ~ Group, data = csim_unrec, var.equal = TRUE)
cohens_d(CSIM ~ Group, data=csim_unrec)





###

## Bayesian Analysis

###

# install.packages("BayesFactor")
library(BayesFactor)

# einseitiger BF-Test für csim_unrec > 0.5 in jeder Gruppe
set.seed(123)

bf_by_group <- csim_unrec %>%
  group_by(Group) %>%
  reframe(
    BF_plus0 = as.numeric(extractBF(
      ttestBF(x = CSIM, mu = 0.5, nullInterval = c(0, Inf), rscale = "medium"),
      onlybf = TRUE
    )),
    Mean = mean(CSIM),
    SD   = sd(CSIM),
    N    = n()
  )

bf_by_group
# Gruppe 1: Die Daten sind ≈ 1 / 0.29 = 3.45-mal wahrscheinlicher unter H0 als unter H1 → moderate Evidenz für Nullhypothese
# Gruppe 2: Die Daten sind ≈ 1.31-mal wahrscheinlicher unter H1 als unter H0 → kleine Evidenz für  Alternativhypothese?

# -> Ergebnisse identlich zu JASP




# Bayes-Faktor für Unterschied zwischen Gruppen (zweiseitig)
bf_group <- ttestBF(
  formula = CSIM ~ Group,
  data = csim_unrec,
  rscale = "medium"   # Standardprior; "medium" entspricht Cauchy(0, 0.707)
)

bf_group

# gleiche Werte in JASP
# Daten sind etwa 2.2 mal wahrscheinlicher unter Nullhypothese als unter Alternativhypothese
# nach Jeffreys, 1961 / Kass & Raftery, 1995 schwache Evidenz für einen Effekt




###

## Power und Sensitivität

###

# install.packages("pwr")
library(pwr)

# Effektgröße d für Gruppe 1
mean1 <- mean(csim_unrec$CSIM[csim_unrec$Group == 1])
sd1   <- sd(csim_unrec$CSIM[csim_unrec$Group == 1])
n1    <- sum(csim_unrec$Group == 1)

d1 <- (mean1 - 0.5) / sd1 # 0.5 ist Erwartungswert unter Nullhypothese
# d1: wieviele Standardabweichungen ist der Mittelwert von o.5 entfernt?

# Power berechnen, zweiseitig
pwr.t.test(n = n1, d = d1, sig.level = 0.05, type = "one.sample", alternative = "greater")
# Wahrscheinlichkeit mit diesem Effekt signifikanten Unterschied zu entdecken sehr gering (5.79%)


# Effektgröße d für Gruppe 2
mean2 <- mean(csim_unrec$CSIM[csim_unrec$Group == 2])
sd2   <- sd(csim_unrec$CSIM[csim_unrec$Group == 2])
n2    <- sum(csim_unrec$Group == 2)

d2 <- (mean2 - 0.5) / sd2

# Power berechnen, zweiseitig
pwr.t.test(n = n2, d = d2, sig.level = 0.05, type = "one.sample", alternative = "greater")
# Wahrscheinlichkeit mit diesem Effekt signifikanten Unterschied zu entdecken ebenfalls gering (34.84%)





#Sensitivität

pwr.t.test(n = n1, sig.level = 0.05, power = 0.80, type = "one.sample", alternative = "greater")


pwr.t.test(n = n2, sig.level = 0.05, power = 0.80, type = "one.sample", alternative = "greater")




# Response Bias Manipulation
# wie häufig (prozentual) wurde alt bzw neu gesagt?

df_clean %>%
  dplyr::count(GivenRecogResp) %>%
  dplyr::mutate(percent = n / sum(n) * 100)


# 29.05 % als neu eingestuft
# 70.95 % als alt eingestuft





# wieviele Misses gab es durchschnittlich? -> erklärt möglicherweise geringe Power?

misses_per_person <- df %>%
  filter(CorrectRecogResp == "Old") %>%        # alle alten Items
  group_by(Subject, Group) %>%
  summarise(n_misses = sum(GivenRecogResp == "New"), .groups = "drop")

# Überblick: M, SD, Min, Max
misses_per_person %>%
  summarise(
    mean_misses = mean(n_misses),
    sd_misses   = sd(n_misses),
    min_misses  = min(n_misses),
    max_misses  = max(n_misses)
  )
# im Durchschnitt 10.7 Misses


