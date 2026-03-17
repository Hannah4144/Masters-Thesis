

###

## Visualization

###






# install.packages("ggplot2")
# install.packages("vioplot")
# install.packages("ggdist")

library(ggplot2)
library(tidyr)
library(vioplot)
library(ggdist)



# rain cloud plots

## Hit Rate Item Momory


ggplot(hr_far, aes(x = Group, y = HR_all, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +           # dreht den Plot horizontal – typisch für Rainclouds
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: HR nach Gruppe",
    x = "",
    y = "Hit Rate"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )




## FAR item Memory

ggplot(hr_far, aes(x = Group, y = FAR_R, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +          
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: FAR nach Gruppe",
    x = "",
    y = "FA Rate"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )



## d item Memory

ggplot(hr_far, aes(x = Group, y = d_all, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() + 
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: d' nach Gruppe",
    x = "",
    y = "d'"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )


## lambda item Memory

ggplot(hr_far, aes(x = Group, y = lambda, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +    
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: lambda nach Gruppe",
    x = "",
    y = "lambda"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )




# Hit rate Source Memory

ggplot(hr_s, aes(x = Group, y = HR_S, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +   
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: HR Source nach Gruppe",
    x = "",
    y = "HR Source"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )




# FAR Source

ggplot(hr_s, aes(x = Group, y = FAR_S, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +         
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: FAR Source nach Gruppe",
    x = "",
    y = "FAR"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )




# d' Source

ggplot(hr_s, aes(x = Group, y = d_S, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +      
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: d' nach Gruppe",
    x = "",
    y = "d'"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )



# c 
# Feedback umkodieren: explicit = 1, implicit = 2
freq_wide$Feedback_num <- ifelse(freq_wide$Feedback == "explicit", 1, 2)

# Als Faktor mit richtigen Levels
freq_wide$Feedback_num <- factor(
  freq_wide$Feedback,
  levels = c("explicit", "implicit"),
  labels = c("Explicit", "Implicit")
)

ggplot(freq_wide, aes(x = Feedback_num, y = c, fill = Feedback_num)) +
  stat_halfeye(adjust = 0.6, width = 0.5, .width = 0, justification = -0.3, point_colour = NA) +
  geom_boxplot(width = 0.1, outlier.shape = 16, outlier.size = 2, outlier.color = "red", alpha = 0.4) +
  coord_flip() +
  scale_fill_manual(
    name = "Feedback",
    values = c("Explicit" = "coral3", "Implicit" = "deepskyblue4"),  # exakt gleiche Namen
    labels = c("Explizites Feedback", "Implizites Feedback")        # Legende
  ) +
  theme_minimal() +
  labs(title = "c Recognition Memory", x = "", y = "c") +
  theme(
    axis.text = element_text(size = 18),
    axis.title = element_text(size = 20),
    plot.title = element_text(size = 26, face = "bold"),
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )






# CSIM unrecognized Items (misses)

ggplot(csim_unrec, aes(x = Group, y = CSIM_unrec, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  #  Jittered Punkte
  geom_jitter(
    width = 0.05,
    alpha = 0.6,
    size = 1.5,           # kleinere Punkte
    color = "black"
  ) +
  coord_flip() +   
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: SCIM unrecognized items nach Gruppe",
    x = "",
    y = "CSIM unrecognized items"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )


# CSIM recognized items

ggplot(csim_rec, aes(x = Group, y = CSIM_rec, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +        
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: CSIM recognized items nach Gruppe",
    x = "",
    y = "CSIM recognized items"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )


# CSIM alle Items (Misses + Hits)

ggplot(csim_all, aes(x = Group, y = CSIM_all, fill = Group)) +
  # Dichtekurve (die „Wolke“)
  stat_halfeye(
    adjust = 0.6,         # glättet die Dichte
    width = 0.5,          # Breite der Violine
    .width = 0, 
    justification = -0.3, # Position links/rechts versetzen
    point_colour = NA
  ) +
  # Boxplot
  geom_boxplot(
    width = 0.1,
    outlier.shape = 16, 
    outlier.size = 2, 
    outlier.color = "red",
    alpha = 0.4
  ) +
  # Jittered Punkte
  #  geom_jitter(
  #    width = 0.05,
  #   alpha = 0.6,
  #  size = 1.5,           # kleinere Punkte
  # color = "black"
  #  ) +
  coord_flip() +       
  scale_fill_manual(
    name = "Group",   
    values = c("1" = "coral3", "2" = "deepskyblue4"),  # Farben anpassen
    labels = c("Explizites Feedback", "Implizites Feedback")
  ) +
  theme_minimal() +
  labs(
    title = "Raincloud Plot: CSIM für alle Items (Hits + Misses) nach Gruppe",
    x = "",
    y = "CSIM"
  ) +
  theme(
    axis.text = element_text(size = 18),        # Zahlen an den Achsen
    axis.title = element_text(size = 20),       # Achsentitel 
    plot.title = element_text(size = 26, face = "bold"),  # Haupttitel
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20)
  )



