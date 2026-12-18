# Install packages (run once)
install.packages(c("lme4", "lmerTest", "emmeans",
                   "dplyr", "ggplot2"))

# Load libraries
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(ggplot2)

# Load data
dat <- read.csv("Downloads/maternalbehaviour.csv")

# Check data
head(dat)
str(dat)
unique(dat$treatment)

# Set NB as reference group
dat$treatment <- factor(
  dat$treatment,
  levels = c("NB", "LB")
)

dat$ID <- factor(dat$ID)
dat$time <- factor(dat$time)

# Verify treatment order
levels(dat$treatment)

# Summarize by litter
summary_df <- dat %>%
  group_by(ID, treatment) %>%
  summarise(
    total_sortie = sum(sortie, na.rm = TRUE),
    total_nest_duration = sum(duration, na.rm = TRUE),
    .groups = "drop"
  )

# LMER: Time spent on the nest
duration_mod <- lmer(
  duration ~ treatment + day + time + (1 | ID),
  data = dat
)

anova(duration_mod, type = 3, ddf = "Satterthwaite")
summary(duration_mod)

# LMER: Frequency of nest exits
nest_exits_mod <- lmer(
  sortie ~ treatment + day + time + (1 | ID),
  data = dat
)

anova(nest_exits_mod, type = 3, ddf = "Satterthwaite")
summary(nest_exits_mod)

# Treatment colors
treatment_colors <- c(
  "NB" = "#6aa84f",
  "LB" = "#3d85c6"
)

# Plot: Frequency of nest exits
ggplot(dat,
       aes(x = factor(day),
           y = sortie,
           fill = treatment)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    outlier.shape = NA
  ) +
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.8
    ),
    size = 2,
    alpha = 0.8
  ) +
  scale_fill_manual(values = treatment_colors) +
  facet_wrap(~time) +
  theme_classic(base_size = 16) +
  labs(
    title = "Maternal Behavior: Nest exits",
    x = "Postnatal day",
    y = "Frequency of nest exits",
    fill = "Bedding condition"
  )

# Plot: Time spent on the nest
ggplot(dat,
       aes(x = factor(day),
           y = duration,
           fill = treatment)) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    outlier.shape = NA
  ) +
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.8
    ),
    size = 2,
    alpha = 0.8
  ) +
  scale_fill_manual(values = treatment_colors) +
  facet_wrap(~time) +
  theme_classic(base_size = 16) +
  labs(
    title = "Maternal Behavior: Duration on nest",
    x = "Postnatal day",
    y = "Duration (s)",
    fill = "Bedding condition"
  )
