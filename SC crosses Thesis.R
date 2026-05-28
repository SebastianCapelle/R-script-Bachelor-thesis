datapath <- "C:/Users/bahar/OneDrive - Vrije Universiteit Brussel/FacWE-VVW-Ezel project - Documents/Ezel project"
# datapath <- "/Users/pveltsos/Library/CloudStorage/OneDrive-VrijeUniversiteitBrussel/FacWE-VVW-Ezel project - Ezel project" 
# datapath <- "C:/Users/bahar/OneDrive - Vrije Universiteit Brussel/FacWE-VVW-Ezel project - Documents/Ezel project"
# datapath <- "C:\Users\Sebastian Capelle\OneDrive - Vrije Universiteit Brussel/FacWE-VVW-Ezel project - Ezel project"
library(dplyr)
library(ggplot2)
library(tidyverse)
require(gridExtra)
library(gridExtra)
library(grid)
library(patchwork)

library(plyr)
library(tidyr)


#data summary

df <- BR_cross_data


df <- df %>%
  mutate(
    no_eggs = suppressWarnings(as.numeric(no_eggs)),
    no_f1_m = suppressWarnings(as.numeric(no_f1_m)),
    no_f1_f = suppressWarnings(as.numeric(no_f1_f))
  )
df <- df %>%
  filter(scorer == "SC")

df <- df %>%
  mutate(
    status = case_when(
      is.na(no_eggs) | is.na(no_f1_m) | is.na(no_f1_f) ~ "ignore",
      failed == "n" & no_eggs == 0 ~ "fail",
      no_eggs > 0 & (no_f1_m == 0 | no_f1_f == 0) ~ "fail",
      no_eggs > 0 & no_f1_m > 0 & no_f1_f > 0 ~ "success",
      TRUE ~ "ignore"
    )
  )


df_valid <- df %>% filter(status != "ignore")

# summary per plateID
results <- df_valid %>%
  group_by(plateID) %>%
  summarise(
    success_count = sum(status == "success"),
    fail_count = sum(status == "fail"),
    avg_eggs_success = mean(no_eggs[status == "success"], na.rm = TRUE),
    avg_mf_success = mean(
      (no_f1_m + no_f1_f)[status == "success"],
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(results)
#graphs
library(export) 
graph2ppt(file="Eggs_inter_and_intra_all_data", width=7, height=5)

graph2ppt(file="Eggs_by_scorers")
datapath <- "C:/Users/Sebastian Capelle/OneDrive - Vrije Universiteit Brussel/FacWE-VVW-Ezel project - Ezel project"

kdata <- read.table(file.path(datapath, "BR_cross_data.txt"), header = TRUE)

str(kdata)
kdata$temp <- factor(kdata$temp)
kdata$failed <- factor(kdata$failed)
kdata$father <- factor(kdata$father)
kdata$mother <- factor(kdata$mother)
kdata$scorer <- factor(kdata$scorer)
kdata$mother_species <- factor(kdata$mother_species)
#-----SC
clean_data <- subset(kdata, kdata$failed!="y")
#exclude remanei mothers
brenneri_data <- subset(clean_data, clean_data$mother_species!="r")
#exclude remanei mothers & no offspring data
F1_brenneri_data <- subset(brenneri_data, brenneri_data$no_f1_m!= 0 & brenneri_data$no_f1_f!=0)
#remanei mothers & exclude 0 f1 data
F1_remanei_data <- subset(clean_data, clean_data$no_f1_m!= 0 & clean_data$no_f1_f!=0 & clean_data$mother_species=="r")
#exclude 0f1 data
F1_data <- subset(clean_data, clean_data$no_f1_m!= 0 & clean_data$no_f1_f!=0)

clean_data_reformed <- pivot_longer(clean_data,
                                    cols = c(no_f1_m, no_f1_f),
                                    names_to = "f1_sex",
                                    values_to = "value")

#F1 SC
SC_data <- subset(SC_data, !(plateID %in% c("1", "2", "33")))
SC_data_reformed <- pivot_longer(
  SC_data,
  cols = c(no_f1_m, no_f1_f),
  names_to = "f1_sex",
  values_to = "value"
)
library(dplyr)
library(tidyr)
library(ggplot2)

#stat
library(dplyr)
library(MASS)
library(emmeans)
install.packages("dplyr")
install.packages("ggplot2")
install.packages("MASS")
install.packages("emmeans")
install.packages("DHARMa")
#stat eggs difference
qqnorm(SC_stats$no_eggs)
qqline(SC_stats$no_eggs, col = "red")
shapiro.test(SC_stats$no_eggs)




SC_stats <- SC_data %>%
  mutate(
    no_eggs = as.numeric(as.character(no_eggs)),
    no_f1_m = as.numeric(as.character(no_f1_m)),
    no_f1_f = as.numeric(as.character(no_f1_f)),
    
    temp = as.character(temp),
    temp = case_when(
      temp %in% c("l", "18", "18C", "18°C") ~ "18C",
      temp %in% c("h", "24", "24C", "24°C") ~ "24C",
      TRUE ~ temp
    ),
    temp = factor(temp, levels = c("18C", "24C")),
    
    mother_species = factor(mother_species),
    within_line = factor(within_line),
    
    total_f1 = no_f1_m + no_f1_f
  ) %>%
  
  # Remove female C. remanei x male C. brenneri
  filter(!(mother_species == "r" & within_line == "n")) %>%
  
  # Create cross type variable
  mutate(
    cross_type = interaction(mother_species, within_line),
    cross_type = factor(
      cross_type,
      levels = c("b.n", "b.y", "r.y"),
      labels = c(
        "brenneri_female_x_remanei_male",
        "brenneri_intraspecific",
        "remanei_intraspecific"
      )
    )
  ) %>%
  

  filter(!is.na(no_eggs),
         !is.na(temp),
         !is.na(cross_type))


#Normality test
SC_stats %>%
  count(temp, cross_type)


# Histogram
ggplot(SC_stats, aes(x = no_eggs)) +
  geom_histogram(bins = 30, color = "black", fill = "lightblue") +
  theme_minimal() +
  labs(
    title = "Distribution of number of eggs",
    x = "Number of eggs",
    y = "Frequency"
  )

# QQ plot
qqnorm(SC_stats$no_eggs)
qqline(SC_stats$no_eggs, col = "red")

# Shapiro-Wilk test
shapiro.test(SC_stats$no_eggs)
#

SC_stats %>%
  summarise(
    mean_eggs = mean(no_eggs, na.rm = TRUE),
    variance_eggs = var(no_eggs, na.rm = TRUE),
    min_eggs = min(no_eggs, na.rm = TRUE),
    max_eggs = max(no_eggs, na.rm = TRUE)
  )

#Poisson

egg_model_poisson <- glm(
  no_eggs ~ temp * cross_type,
  family = poisson,
  data = SC_stats
)

summary(egg_model_poisson)

#  overdispersion
overdispersion_poisson <- sum(residuals(egg_model_poisson, type = "pearson")^2) /
  df.residual(egg_model_poisson)

overdispersion_poisson



egg_model_nb_full <- MASS::glm.nb(
  no_eggs ~ temp * cross_type,
  data = SC_stats
)

summary(egg_model_nb_full)

drop1(egg_model_nb_full, test = "Chisq")



AIC(egg_model_poisson, egg_model_nb_full)



overdispersion_nb_full <- sum(residuals(egg_model_nb_full, type = "pearson")^2) /
  df.residual(egg_model_nb_full)

overdispersion_nb_full


egg_model_nb_simple <- MASS::glm.nb(
  no_eggs ~ temp + cross_type,
  data = SC_stats
)

summary(egg_model_nb_simple)

# Test main effects: temperature and cross type
drop1(egg_model_nb_simple, test = "Chisq")


AIC(egg_model_nb_full, egg_model_nb_simple)

anova(
  egg_model_nb_simple,
  egg_model_nb_full,
  test = "Chisq"
)


overdispersion_nb_simple <- sum(residuals(egg_model_nb_simple, type = "pearson")^2) /
  df.residual(egg_model_nb_simple)

overdispersion_nb_simple


sim_nb <- simulateResiduals(egg_model_nb_simple)

plot(sim_nb)

testDispersion(sim_nb)
testZeroInflation(sim_nb)


# Compared 18C vs 24C
emmeans(
  egg_model_nb_simple,
  pairwise ~ temp,
  type = "response"
)

# Compared cross types
emmeans(
  egg_model_nb_simple,
  pairwise ~ cross_type,
  type = "response"
)

# Predicted mean egg numbers for each temperature and cross type
emmeans(
  egg_model_nb_simple,
  ~ temp + cross_type,
  type = "response"
)



egg_summary <- summary(egg_model_nb_simple)
egg_main_effects <- drop1(egg_model_nb_simple, test = "Chisq")
egg_temp_comparison <- emmeans(
  egg_model_nb_simple,
  pairwise ~ temp,
  type = "response"
)
egg_cross_comparison <- emmeans(
  egg_model_nb_simple,
  pairwise ~ cross_type,
  type = "response"
)

egg_summary
egg_main_effects
egg_temp_comparison
egg_cross_comparison
#common theme for plots
common_theme <- theme_minimal(base_size = 14) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.4
    ),
    
    axis.title.x = element_text(
      size = 13.5,
      margin = margin(t = 8.5),
      face = "bold"
    ),
    axis.title.y = element_text(
      size = 13.5,
      margin = margin(r = 8.5),
      face = "bold"
    ),
    axis.text.x = element_text(
      size = 11,
      margin = margin(t = 6)
    ),
    axis.text.y = element_text(
      size = 11
    ),
    plot.title = element_text(
      size = 13.5,
      face = "bold"
    )
  )
#plot
library(ggplot2)
library(emmeans)
library(dplyr)

# Estimated marginal means for temperature from the final model
egg_temp_emm <- emmeans(
  egg_model_nb_simple,
  ~ temp,
  type = "response"
)

# Pairwise statistical comparison: 18C vs 24C
egg_temp_pairwise <- pairs(
  egg_temp_emm,
  type = "response"
)

egg_temp_pairwise


egg_temp_plot <- as.data.frame(egg_temp_emm)

#  p-value
temp_p <- as.data.frame(egg_temp_pairwise)$p.value[1]


p_label <- ifelse(
  temp_p < 0.001,
  "p < 0.001",
  paste0("p = ", signif(temp_p, 3))
)


sig_label <- case_when(
  temp_p < 0.001 ~ "***",
  temp_p < 0.01  ~ "**",
  temp_p < 0.05  ~ "*",
  TRUE ~ "ns"
)


# y positions
y_max <- max(c(SC_stats$no_eggs, egg_temp_plot$asymp.UCL), na.rm = TRUE)

y_bar <- y_max * 1.05
y_p <- y_max * 1.17
y_sig <- y_max * 1.29

# Plot
plot_B <- ggplot() +
  geom_jitter(
    data = SC_stats,
    aes(x = temp, y = no_eggs),
    width = 0.12,
    alpha = 0.35,
    size = 2
  ) +
  
  geom_point(
    data = egg_temp_plot,
    aes(x = temp, y = response),
    size = 4
  ) +
  
  geom_errorbar(
    data = egg_temp_plot,
    aes(
      x = temp,
      ymin = asymp.LCL,
      ymax = asymp.UCL
    ),
    width = 0.15,
    linewidth = 0.8
  ) +
  
  # Significance bar
  annotate(
    "segment",
    x = 1,
    xend = 2,
    y = y_bar,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 1,
    xend = 1,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 2,
    xend = 2,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  
  # Put p-value above the line
  annotate(
    "text",
    x = 1.5,
    y = y_p,
    label = p_label,
    size = 5
  ) +
  
  # Put significance label above p-value
  annotate(
    "text",
    x = 1.5,
    y = y_sig,
    label = sig_label,
    size = 5,
    fontface = "bold"
  ) +
  
  scale_x_discrete(
    labels = c(
      "18C" = "Low temperature\n18°C",
      "24C" = "High temperature\n24°C"
    )
  ) +
  
  labs(
    title = "",
    x = "Temperature",
    y = "Number of eggs"
  ) +
  
  coord_cartesian(ylim = c(0, y_max * 1.40), clip = "off") +
  
  common_theme

plot_B
#raw data eggs
#EGGS SC
library(dplyr)
library(ggplot2)

cSC_data_eggs <- SC_data %>%
  filter(!(mother_species == "r" & within_line == "n"))

plot_A <- ggplot(SC_data_eggs, aes(
  x = interaction(mother_species, within_line),
  y = no_eggs,
  fill = temp
)) +
  geom_boxplot(
    position = position_dodge(0.8),
    alpha = 0.7,
    outlier.shape = NA
  ) +
  geom_jitter(
    aes(color = temp),
    shape = 23,
    size = 2,
    alpha = 0.8,
    position = position_jitterdodge(jitter.width = 0.3),
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = c("h" = "orangered4", "l" = "black"),
    name = "Temperature",
    labels = c("h" = "24°C", "l" = "18°C")
  ) +
  scale_fill_manual(
    name = "Temperature",
    labels = c("h" = "24°C", "l" = "18°C"),
    values = c("h" = "orangered3", "l" = "lightblue")
  ) +
  scale_x_discrete(
    limits = c("b.n", "b.y", "r.y"),
    labels = c(
      "b.n" = expression(bolditalic(atop("♀ C. brenneri", "♂ C. remanei"))),
      "b.y" = expression(bolditalic("C. brenneri")),
      "r.y" = expression(bolditalic("C. remanei"))
    )
  ) +
  labs(
    y = "Number of eggs",
    x = NULL,
    title = ""
  ) +
  annotate(
    "text",
    x = 1,
    y = -45,
    label = "interspecific",
    fontface = "bold",
    size = 4.5
  ) +
  annotate(
    "text",
    x = 2.5,
    y = -45,
    label = "intraspecific",
    fontface = "bold",
    size = 4.5
  ) +
  coord_cartesian(ylim = c(0, y_max * 1.40), clip = "off") +
  common_theme +
  theme(
    legend.position = c(0.96, 0.92),
    legend.justification = c("right", "top"),
    
    # Square legend box
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    legend.box.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key = element_rect(fill = "white", colour = NA),
    
    plot.margin = margin(t = 5.5, r = 5.5, b = 45, l = 5.5)
  )

plot_A
combined_plot <- plot_A + plot_B +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(
      face = "bold",
      size = 18,
      family = "Arial"
    )
  )

combined_plot
  )
plot_A
plot_B
combined_plot

#F1 stats
library(dplyr)

SC_f1_stats <- SC_data %>%
  mutate(
    no_f1_m = as.numeric(as.character(no_f1_m)),
    no_f1_f = as.numeric(as.character(no_f1_f)),
    total_f1 = no_f1_m + no_f1_f,
    
    temp = factor(
      temp,
      levels = c("l", "h"),
      labels = c("18C", "24C")
    ),
    
    mother_species = factor(mother_species),
    within_line = factor(within_line),
    cross_type = interaction(mother_species, within_line)
  ) %>%
  filter(!(mother_species == "r" & within_line == "n")) %>%
  mutate(
    cross_type = factor(
      cross_type,
      levels = c("b.n", "b.y", "r.y"),
      labels = c(
        "brenneri_female_x_remanei_male",
        "brenneri_intraspecific",
        "remanei_intraspecific"
      )
    )
  )

shapiro.test(SC_f1_stats$total_f1)

hist(SC_f1_stats$total_f1,
     main = "Distribution of total F1 offspring",
     xlab = "Total F1 offspring")

qqnorm(SC_f1_stats$total_f1)
qqline(SC_f1_stats$total_f1, col = "red")
f1_model_poisson <- glm(
  total_f1 ~ temp * cross_type,
  family = poisson,
  data = SC_f1_stats
)

summary(f1_model_poisson)

overdispersion_f1_poisson <- sum(residuals(f1_model_poisson, type = "pearson")^2) /
  df.residual(f1_model_poisson)

overdispersion_f1_poisson
library(MASS)
library(emmeans)
library(DHARMa)

f1_model_nb_full <- MASS::glm.nb(
  total_f1 ~ temp * cross_type,
  data = SC_f1_stats
)

summary(f1_model_nb_full)
AIC(f1_model_poisson, f1_model_nb_full)
overdispersion_f1_nb <- sum(residuals(f1_model_nb_full, type = "pearson")^2) /
  df.residual(f1_model_nb_full)

overdispersion_f1_nb

# Test whether the interaction is significant
drop1(f1_model_nb_full, test = "Chisq")
f1_model_nb_simple <- MASS::glm.nb(
  total_f1 ~ temp + cross_type,
  data = SC_f1_stats
)

summary(f1_model_nb_simple)

# Test main effects: temperature and cross type
drop1(f1_model_nb_simple, test = "Chisq")
emmeans(
  f1_model_nb_simple,
  pairwise ~ temp,
  type = "response"
)
#Plot F1 stat

f1_temp_emm <- emmeans(
  f1_model_nb_simple,
  ~ temp,
  type = "response"
)

# Pairwise statistical comparison: 18C vs 24C
f1_temp_pairwise <- pairs(
  f1_temp_emm,
  type = "response"
)

f1_temp_pairwise

f1_temp_plot <- as.data.frame(f1_temp_emm)

# Extract p-value
temp_p <- as.data.frame(f1_temp_pairwise)$p.value[1]

# Create p-value label
p_label <- ifelse(
  temp_p < 0.001,
  "p < 0.001",
  paste0("p = ", signif(temp_p, 3))
)


sig_label <- case_when(
  temp_p < 0.001 ~ "***",
  temp_p < 0.01  ~ "**",
  temp_p < 0.05  ~ "*",
  TRUE ~ "ns"
)


y_max <- max(c(SC_f1_stats$total_f1, f1_temp_plot$asymp.UCL), na.rm = TRUE)
y_bar <- y_max * 1.10
y_text <- y_max * 1.18

# Plot
plot_B1 <- ggplot() +
  # Raw data points
  geom_jitter(
    data = SC_f1_stats,
    aes(x = temp, y = total_f1),
    width = 0.12,
    alpha = 0.35,
    size = 2
  ) +
  

  geom_point(
    data = f1_temp_plot,
    aes(x = temp, y = response),
    size = 4
  ) +
  
  # 95% confidence intervals
  geom_errorbar(
    data = f1_temp_plot,
    aes(
      x = temp,
      ymin = asymp.LCL,
      ymax = asymp.UCL
    ),
    width = 0.15,
    linewidth = 0.8
  ) +
  
  # Significance bar
  annotate(
    "segment",
    x = 1,
    xend = 2,
    y = y_bar,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 1,
    xend = 1,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 2,
    xend = 2,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  

  annotate(
    "text",
    x = 1.5,
    y = y_text,
    label = paste(sig_label, "\n", p_label),
    size = 5
  ) +
  
  scale_x_discrete(
    labels = c(
      "18C" = "Low temperature\n18°C",
      "24C" = "High temperature\n24°C"
    )
  ) +
  
  labs(
    title = "",
    x = "Temperature",
    y = "Total F1 offspring"
  ) +
  
  theme_minimal(base_size = 14)
# F1 SC raw data
plot_A1

clean_data <- kdata %>%
  filter(failed != "y")


SC_data <- clean_data %>%
  filter(no_eggs <= 200) %>%
  filter(!(plateID %in% c("1", "2", "33")))


SC_data_reformed <- SC_data %>%
  mutate(
    no_f1_m = as.numeric(no_f1_m),
    no_f1_f = as.numeric(no_f1_f),
    
    # Put 18°C first, then 24°C
    temp = factor(temp, levels = c("l", "h")),
    
    mother_species = factor(mother_species, levels = c("b", "r"))
  ) %>%
  pivot_longer(
    cols = c(no_f1_m, no_f1_f),
    names_to = "f1_sex",
    values_to = "value"
  )


SC_data_reformed_nonzero <- SC_data_reformed %>%
  filter(value > 0)


SC_data_reformed_nonzero %>%
  count(temp, mother_species, f1_sex)

#  Plot non-zero offspring counts
plot_A1 <- ggplot(
  SC_data_reformed_nonzero,
  aes(x = mother_species, y = value, fill = f1_sex)
) +
  geom_boxplot(
    position = position_dodge(0.8),
    alpha = 0.7,
    outlier.shape = NA
  ) +
  geom_jitter(
    shape = 23,
    color = "black",
    size = 2,
    alpha = 0.8,
    position = position_jitterdodge(
      jitter.width = 0.3,
      dodge.width = 0.8
    )
  ) +
  facet_wrap(
    ~temp,
    labeller = labeller(temp = c("l" = "18°C", "h" = "24°C"))
  ) +
  scale_fill_manual(
    values = c(
      "no_f1_f" = "firebrick",
      "no_f1_m" = "slateblue3"
    ),
    name = "F1",
    labels = c(
      "no_f1_f" = "# ♀ ",
      "no_f1_m" = "# ♂ "
    )
  ) +
  scale_x_discrete(
    labels = c(
      "b" = expression(italic("C. brenneri")),
      "r" = expression(italic("C. remanei"))
    )
  ) +
  labs(
    y = "Number of offspring",
    x = "Mother species",
    title = ""
  ) +
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.4
    ),
    
    axis.title.y = element_text(
      size = 13.5,
      margin = margin(r = 8.5),
      face = "bold"
    ),
    axis.text.x = element_text(size = 13.5),
    axis.title.x = element_text(
      size = 12,
      margin = margin(t = 8.5),
      face = "bold"
    ),
    plot.title = element_text(size = 13.5),
    strip.text = element_text(face = "bold",size = 14),
    
    # Legend inside the graph, lower right, with square border
    legend.position = c(0.98, 0.05),
    legend.justification = c("right", "bottom"),
    
    legend.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    legend.box.background = element_rect(
      fill = "white",
      colour = "black",
      linewidth = 0.4
    ),
    legend.key = element_rect(
      fill = "white",
      colour = NA
    ),
    
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    
    legend.margin = margin(4, 4, 4, 4),
    legend.box.margin = margin(0, 0, 0, 0)
  )
plot_A1

# sex ratio
SC_sexratio <- SC_data %>%
  mutate(
    no_f1_m = as.numeric(no_f1_m),
    no_f1_f = as.numeric(no_f1_f),
    total_f1 = no_f1_m + no_f1_f,
    temp = factor(temp, levels = c("h", "l")),
    mother_species = factor(mother_species, levels = c("b", "r"))
  ) %>%
  filter(total_f1 > 0)

# Summary table for female ratio
female_ratio_summary <- SC_sexratio %>%
  group_by(temp) %>%
  summarise(
    total_females = sum(no_f1_f, na.rm = TRUE),
    total_males = sum(no_f1_m, na.rm = TRUE),
    total_offspring = sum(total_f1, na.rm = TRUE),
    proportion_female = total_females / total_offspring,
    n_crosses = n()
  )

print(female_ratio_summary)


female_model <- glm(
  cbind(no_f1_f, no_f1_m) ~ temp,
  family = binomial,
  data = SC_sexratio
)

summary(female_model)


overdispersion_female <- deviance(female_model) / df.residual(female_model)
print(overdispersion_female)


female_model_quasi <- glm(
  cbind(no_f1_f, no_f1_m) ~ temp,
  family = quasibinomial,
  data = SC_sexratio
)

summary(female_model_quasi)


drop1(female_model_quasi, test = "F")

predicted_female_ratio <- data.frame(
  temp = factor(c("h", "l"), levels = c("h", "l"))
)

predicted_female_ratio$predicted_proportion_female <- predict(
  female_model_quasi,
  newdata = predicted_female_ratio,
  type = "response"
)

predicted_female_ratio$temp_label <- c("24°C", "18°C")

print(predicted_female_ratio)

SC_f1_stats <- SC_f1_stats %>%
  mutate(
    temp = factor(temp, levels = c("l", "h"))
  )

f1_temp_plot <- f1_temp_plot %>%
  mutate(
    temp = factor(temp, levels = c("l", "h"))
  )



plot_B1 <- ggplot() +
  geom_jitter(
    data = SC_f1_stats,
    aes(x = temp, y = total_f1),
    width = 0.12,
    alpha = 0.35,
    size = 2
  ) +
  geom_point(
    data = f1_temp_plot,
    aes(x = temp, y = response),
    size = 4
  ) +
  geom_errorbar(
    data = f1_temp_plot,
    aes(
      x = temp,
      ymin = asymp.LCL,
      ymax = asymp.UCL
    ),
    width = 0.15,
    linewidth = 0.8
  ) +
  annotate(
    "segment",
    x = 1,
    xend = 2,
    y = y_bar,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 1,
    xend = 1,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  annotate(
    "segment",
    x = 2,
    xend = 2,
    y = y_bar * 0.98,
    yend = y_bar
  ) +
  annotate(
    "text",
    x = 1.5,
    y = y_text,
    label = paste(sig_label, "\n", p_label),
    size = 5
  ) +
  scale_x_discrete(
    labels = c(
      "l" = "Low temperature\n18°C",
      "h" = "High temperature\n24°C"
    )
  ) +
  labs(
    title = "",
    x = "Temperature",
    y = "Number of F1 offspring"
  ) +
  coord_cartesian(
    ylim = c(0, y_text * 1.1),
    clip = "off"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.4
    ),
    plot.title = element_text(size = 13.5),
    axis.title.y = element_text(face = "bold"),
    axis.title.x = element_text(face = "bold"),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )
combined_plot2 <- plot_A1 + plot_B1 +
  plot_annotation(tag_levels = "A") &
  theme(
    plot.tag = element_text(
      face = "bold",
      size = 18
    )
  )
plot_B1
combined_plot2


library(dplyr)
library(emmeans)
#Sex ratio

SC_sexratio <- SC_data %>%
  mutate(
    no_f1_m = as.numeric(no_f1_m),
    no_f1_f = as.numeric(no_f1_f),
    total_f1 = no_f1_m + no_f1_f,
    
    temp = factor(
      temp,
      levels = c("h", "l"),
      labels = c("24C", "18C")
    ),
    
    mother_species = factor(mother_species, levels = c("b", "r")),
    within_line = factor(within_line),
    
    cross_class = case_when(
      within_line == "n" ~ "interspecific",
      within_line == "y" ~ "intraspecific",
      TRUE ~ NA_character_
    ),
    
    cross_class = factor(
      cross_class,
      levels = c("interspecific", "intraspecific")
    )
  ) %>%
  filter(
    total_f1 > 0,
    !is.na(no_f1_f),
    !is.na(no_f1_m),
    !is.na(temp),
    !is.na(cross_class)
  )
female_ratio_summary <- SC_sexratio %>%
  group_by(temp, cross_class) %>%
  summarise(
    total_females = sum(no_f1_f, na.rm = TRUE),
    total_males = sum(no_f1_m, na.rm = TRUE),
    total_offspring = sum(total_f1, na.rm = TRUE),
    proportion_female = total_females / total_offspring,
    n_crosses = n(),
    .groups = "drop"
  )

print(female_ratio_summary)
female_model_binomial_full <- glm(
  cbind(no_f1_f, no_f1_m) ~ temp * cross_class,
  family = binomial,
  data = SC_sexratio
)

summary(female_model_binomial_full)
dispersion_female <- deviance(female_model_binomial_full) /
  df.residual(female_model_binomial_full)

print(dispersion_female)


drop1(female_model_binomial_full, test = "Chisq")

female_model_binomial_simple <- glm(
  cbind(no_f1_f, no_f1_m) ~ temp + cross_class,
  family = binomial,
  data = SC_sexratio
)

summary(female_model_binomial_simple)



drop1(female_model_binomial_simple, test = "Chisq")
emmeans(
  female_model_binomial_simple,
  pairwise ~ temp,
  type = "response"
)
emmeans(
  female_model_binomial_simple,
  pairwise ~ cross_class,
  type = "response"
)
emmeans(
  female_model_binomial_simple,
  ~ temp + cross_class,
  type = "response"
)
drop1(female_model_binomial_simple, test = "Chisq")
emmeans(
  female_model_binomial_simple,
  pairwise ~ cross_class,
  type = "response"
)


