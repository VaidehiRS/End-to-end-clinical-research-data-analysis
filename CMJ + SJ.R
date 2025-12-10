library(tidyverse)
library(readxl)

EMGCMJ <- read_excel("C:/Users/hp/Desktop/GNDU/Fatigue Analysis/Initial Data.xlsx", sheet = "EMG CMJ")

EMGCMJ_long <- EMGCMJ %>%
  mutate(Sport = case_when(
    grepl("^1", `Athlete ID`) ~ "Football",
    grepl("^2", `Athlete ID`) ~ "Athletics",
    grepl("^3", `Athlete ID`) ~ "Volleyball",
    TRUE ~ NA_character_  # Handle unexpected cases
  )) %>%
  mutate(`Athlete ID` = sub("^\\d\\.", "", `Athlete ID`))  # Remove first digit and dot

EMGCMJ_long <- EMGCMJ_long %>%
  mutate(Time = ifelse(row_number() <= n()/2, "Pre", "Post"))  # Assuming Pre is the first half

# Reshape to long format
data_long <- EMGCMJ_long %>%
  pivot_longer(
    cols = matches("^(CMJ|SJ)"),
    names_to = "Muscle_Side",
    values_to = "Amplitude",
    names_prefix = "Athlete ID"
  )

data_long <- data_long %>%
  separate(Muscle_Side, into = c("InterventionType", "Side", "Muscle"), sep = "/")

data_long$Time <- factor(data_long$Time, levels = c("Pre", "Post"))
data_long$Muscle <- factor(data_long$Muscle)
data_long$Gender <- factor(data_long$Gender)
data_long$Side <- factor(data_long$Side)
data_long$InterventionType <- factor(data_long$InterventionType, levels = c("SJ", "CMJ"))  # SJ as reference
data_long$Athlete_ID <- factor(data_long$`Athlete ID`)
data_long$Sport <- factor(data_long$Sport)
pre_data <- subset(data_long, Time == "Pre")

library(brms)

pre_model <- brm(
  Amplitude ~ Muscle * Side * Gender * InterventionType + InterventionType * Sport + (1 | Athlete_ID),
  data = pre_data,
  family = student(),
  chains = 4, cores = 4, iter = 4000, warmup = 1000,
  control = list(adapt_delta = 0.95)
)
summary(pre_model)
plot(pre_model)
pp_check(pre_model)
library(emmeans)
emm_pre <- emmeans(pre_model, ~ Muscle * Gender * InterventionType * Sport)
pairs(emm_pre, adjust = "bonferroni")
# Assuming emm_pre is your emmeans object
summary(pairs(emm_pre, adjust = "bonferroni"), infer = c(TRUE, TRUE))

# Get estimated marginal means
emm <- emmeans(pre_model, ~ InterventionType | Gender + Muscle + Side + Sport)
emm <- emmeans(pre_model, specs = ~ Muscle * Sport * Gender * InterventionType, type = "response")
emm_df <- as.data.frame(emm)
# View the marginal means
emm
bayestestR::p_direction(pre_model)
library(posterior)
library(dplyr)

# Step 1: Get posterior draws
posterior <- as_draws_df(pre_model)

# Step 2: Check the names of all fixed effects
names(posterior)[grepl("^b_", names(posterior))]
# Define a function to compute p-like value
pseudo_p <- function(x) {
  2 *(min(mean(x > 0), mean(x < 0))) 
}

# Apply to all fixed effects
results <- posterior %>%
  select(starts_with("b_")) %>%
  summarise(across(everything(), ~ pseudo_p(.))) %>%
  pivot_longer(everything(), names_to = "parameter", values_to = "p_like")
 as.data.frame(results$p_like)
print(results)
summary_stats <- posterior %>%
  select(starts_with("b_")) %>%
  summarise(across(everything(), list(
    mean = ~ mean(.),
    lower = ~ quantile(., 0.025),
    upper = ~ quantile(., 0.975),
    p_like = ~ pseudo_p(.)
  ), .names = "{.col}_{.fn}"))

print(summary_stats)
#############Ridge plot
library(ggplot2)
library(ggridges)
pre_data$Gender <- factor(pre_data$Gender, levels = c(0, 1), labels = c("Male", "Female"))
pre_data$Group <- paste(pre_data$Gender, pre_data$Side, pre_data$InterventionType, sep = "_")
ggplot(pre_data, aes(x = Amplitude, y = Muscle, fill = Group)) +
  geom_density_ridges(alpha = 0.6, scale = 1.2, color = "black") +
  labs(
    title = "Ridge Plot of EMG Amplitudes",
    subtitle = "Grouped by Muscle, Gender, Side, and Intervention Type",
    x = "EMG Amplitude (µV)",
    y = "Muscle"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

###################Heat Map
heatmap_data <- pre_data %>%
  group_by(Muscle, Gender, Side, InterventionType) %>%
  summarise(mean_amp = mean(Amplitude))

ggplot(heatmap_data, aes(x = Side, y = Muscle, fill = mean_amp)) +
  geom_tile() +
  facet_grid(Gender ~ InterventionType) +
  scale_fill_viridis_c() +
  labs(title = "Heatmap of Mean EMG Amplitude",
       fill = "µV") +
  theme_minimal()
###############Interaction plot
library(dplyr)

means <- pre_data %>%
  group_by(Muscle, Gender, InterventionType) %>%
  summarise(mean_amp = mean(Amplitude),
            se = sd(Amplitude) / sqrt(n()))

ggplot(emm_df, aes(x = Muscle, y = emmean, color = Gender)) +
  geom_line(aes(group = interaction(Gender, InterventionType), linetype = InterventionType), linewidth = 1) +
  geom_point(aes(shape = Gender), size = 2) +
  geom_errorbar(aes(ymin = lower.HPD, ymax = upper.HPD),
                position = position_dodge(width = 0.3),
                width = 0.2) +
  facet_grid(Muscle ~ Sport) +
  labs(
    title = "Interaction of Gender and Intervention on Muscle Activation",
    y = "Mean EMG Amplitude (µV)",
    x = "Muscle"
  ) +
  theme_minimal()

################################################
emm_df$Gender <- factor(emm_df$Gender, levels = c(0, 1), labels = c("Female", "Male"))
ggplot(emm_df, aes(x = InterventionType, y = emmean,
                   color = Gender, group = Gender)) +
  geom_point(position = position_dodge(width = 0.3)) +
  geom_line(position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin = lower.HPD, ymax = upper.HPD),
                width = 0.2, position = position_dodge(width = 0.3)) +
  facet_grid(Muscle ~ Sport) +
  labs(y = "Estimated Marginal Mean (EMG Amplitude)",
       x = "Intervention Type", color = "Gender") +
  theme_minimal(base_size = 14)
