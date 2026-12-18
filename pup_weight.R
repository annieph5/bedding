library(dplyr)
library(ggplot2)
library(lmerTest)
library(emmeans)

pup_weights <- read.csv("Downloads/pupweight.csv") %>%
  mutate(
    treatment = factor(treatment, levels = c("NB", "LB")),
    sex = factor(
      toupper(trimws(sex)),
      levels = c("F", "M"),
      labels = c("Female", "Male")
    )
  )

plot_days <- sort(unique(pup_weights$day))
treatment_colors <- c("NB" = "#6aa84f", "LB" = "#3D85C6")

# Allow the treatment and day effects to differ by sex
weight_mod_by_sex <- lmer(
  weight ~ treatment * day * sex + (1 | ID),
  data = pup_weights
)

fit_by_sex <- emmeans(
  weight_mod_by_sex,
  ~ treatment | day * sex,
  at = list(day = plot_days)
) %>%
  as.data.frame()

pup_weight_facets <- ggplot() +
  geom_ribbon(
    data = fit_by_sex,
    aes(x = day, ymin = lower.CL, ymax = upper.CL, fill = treatment),
    alpha = 0.25
  ) +
  geom_jitter(
    data = pup_weights,
    aes(x = day, y = weight, color = treatment),
    width = 0.15,
    height = 0,
    alpha = 0.6,
    size = 2
  ) +
  geom_line(
    data = fit_by_sex,
    aes(x = day, y = emmean, color = treatment),
    linewidth = 1.5
  ) +
  facet_wrap(vars(sex), nrow = 1) +
  scale_color_manual(
    name = "Treatment",
    values = treatment_colors,
    aesthetics = c("colour", "fill")
  ) +
  scale_x_continuous(breaks = plot_days) +
  labs(x = "Postnatal Day", y = "Weight (g)") +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    strip.background = element_blank(),
    legend.position = "bottom"
  )

print(pup_weight_facets)



pup_weight_facets <- ggplot() +
  geom_jitter(
    data = pup_weights,
    aes(x = day, y = weight, color = treatment),
    width = 0.15,
    height = 0,
    alpha = 0.4,
    size = 2
  ) +
  geom_ribbon(
    data = fit_by_sex,
    aes(
      x = day,
      ymin = lower.CL,
      ymax = upper.CL,
      fill = treatment,
      group = treatment
    ),
    alpha = 0.45
  ) +
  geom_line(
    data = fit_by_sex,
    aes(x = day, y = emmean, color = treatment, group = treatment),
    linewidth = 0.7
  ) +
  facet_wrap(vars(sex), nrow = 1) +
  scale_color_manual(name = "Treatment", values = treatment_colors) +
  scale_fill_manual(values = treatment_colors, guide = "none") +
  scale_x_continuous(breaks = plot_days) +
  labs(x = "Postnatal Day", y = "Weight (g)") +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    strip.background = element_blank(),
    legend.position = "bottom"
  )

print(pup_weight_facets)


# Treatment predictions averaged across females and males
fit_combined <- emmeans(
  weight_mod_by_sex,
  ~ treatment | day,
  at = list(day = plot_days),
  weights = "equal"
) %>%
  as.data.frame()

pup_weight_combined <- ggplot() +
  geom_jitter(
    data = pup_weights,
    aes(
      x = day,
      y = weight,
      color = treatment,
      shape = sex
    ),
    width = 0.15,
    height = 0,
    alpha = 0.4,
    size = 2
  ) +
  geom_ribbon(
    data = fit_combined,
    aes(
      x = day,
      ymin = lower.CL,
      ymax = upper.CL,
      fill = treatment,
      group = treatment
    ),
    alpha = 0.45
  ) +
  geom_line(
    data = fit_combined,
    aes(
      x = day,
      y = emmean,
      color = treatment,
      group = treatment
    ),
    linewidth = 0.7
  ) +
  scale_color_manual(
    name = "Treatment",
    values = treatment_colors
  ) +
  scale_fill_manual(
    values = treatment_colors,
    guide = "none"
  ) +
  scale_shape_manual(
    name = "Sex",
    values = c("Female" = 17, "Male" = 16)
  ) +
  scale_x_continuous(breaks = plot_days) +
  labs(
    x = "Postnatal Day",
    y = "Weight (g)"
  ) +
  theme_classic(base_size = 16) +
  theme(
    axis.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(pup_weight_combined)
