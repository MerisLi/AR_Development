library(readr)
library(dplyr)
library(tidyverse)
library(ggplot2)

evol<-read_csv("df_2-1_evol.csv")
growth1<-read_csv("df_2-1_growth1.csv")
growth2<-read_csv("df_2-1_growth2.csv")
growth3<-read_csv("df_2-1_growth3.csv")
growth4<-read_csv("df_2-1_growth4.csv")

dfs <- list(evol, growth1, growth2, growth3, growth4)

durations <- c(14.9, 22.8, 22.8, 15.8, 22.8)

start_times <- c(0, head(cumsum(durations), -1))

combined <- purrr::reduce(
  purrr::map2(dfs, start_times, ~
                .x %>% mutate(total_time = .y + Time_h)),
  bind_rows
)

combined$treatment<-factor(combined$treatment)

df_summ<-combined %>%
  group_by(total_time, trial, treatment) %>%
  summarise(
    min=min(OD, na.rm = TRUE),
    max=max(OD, na.rm = TRUE),
    mean = mean(OD, na.rm = TRUE),
    sd = sd(OD, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(
    CV = sd/mean,
    log_mean = log10(mean),
    lower_error = log10(mean) - log10(mean - sd),
    upper_error = log10(mean + sd) - log10(mean))


#plotting
Lp_summary<-df_summ|>
  filter(trial=="Low-p")|>
ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = Low-p, w/ New TECAN",
       x="Time (hours)",
       y="Mean OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
  )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_Lp_AR2-1_summary_121126.png", plot = Lp_summary, width = 9, height = 6, units = "in", dpi = 300)


Lb_summary<-df_summ|>
  filter(trial=="L-bound")|>
  ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = L-bound, w/ New TECAN",
       x="Time (hours)",
       y="Mean OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
  )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_Lb_AR2-1_summary_121126.png", plot = Lb_summary, width = 9, height = 6, units = "in", dpi = 300)


wt_summary<-df_summ|>
  filter(trial=="wt")|>
  ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = wt, w/ New TECAN",
       x="Time (hours)",
       y="Mean OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
       )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_wt_AR2-1_summary_121126.png", plot = wt_summary, width = 9, height = 6, units = "in", dpi = 300)


#########
#Selected wells

target <- unique(grep(
  "^[B-F](1|5|9|2|6|10)$|^[GH]|^A(?!4$|8$|12$)",
  combined$well_ID,
  value = TRUE,
  perl = TRUE
))

target_df_summ<- combined|>
  filter(well_ID %in% target)|>
  group_by(total_time, trial, treatment) %>%
  summarise(
    min=min(OD, na.rm = TRUE),
    max=max(OD, na.rm = TRUE),
    mean = mean(OD, na.rm = TRUE),
    sd = sd(OD, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(
    CV = sd/mean,
    log_mean = log10(mean),
    lower_error = log10(mean) - log10(mean - sd),
    upper_error = log10(mean + sd) - log10(mean))

#plotting
Lp_t_summary<-target_df_summ|>
  filter(trial=="Low-p")|>
  ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = Lp_F2, w/ New TECAN",
       x="Time (hours)",
       y="OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
  )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_Lp_AR2-1_F2_summary_121126.png", plot = Lp_t_summary, width = 9, height = 6, units = "in", dpi = 300)


Lb_t_summary<-target_df_summ|>
  filter(trial=="L-bound")|>
  ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = Lb_F6, w/ New TECAN",
       x="Time (hours)",
       y="OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
  )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_Lb_AR2-1_F6_summary_121126.png", plot = Lb_t_summary, width = 9, height = 6, units = "in", dpi = 300)


wt_t_summary<-df_summ|>
  filter(trial=="wt")|>
  ggplot(aes(x = total_time, y = mean, color=treatment)) +
  geom_line() +
  geom_point(size = 1) +
  geom_vline(
    xintercept = c(14.9, 37.7, 60.5, 76.3),
    linetype = "dashed",
    color = "grey60"
  )+
  scale_x_continuous(
    breaks = seq(0, 92, by = 23),
    labels = c("Day 1", "Day 2", "Day 3", "Day 4", "Day 5")
  ) +
  labs(title = "Cipro-BZB, ALE Stage2-1, Summary",
       subtitle = "Strain = wt_F10, w/ New TECAN",
       x="Time (hours)",
       y="OD",
       color ="Cipro conc.(ug/mL)",
       caption = str_wrap("Previous treatment: Cipro conc. = 0.0667ug/mL; Growth control: cipro conc.= 0; MHB-only blank: cipro conc.= NA", width = 52)
  )+
  theme_classic()

ggsave("./plots_ggsave/ALE/AR2-1/Cipro_BZB_wt_AR2-1_F10_summary_121126.png", plot = wt_t_summary, width = 9, height = 6, units = "in", dpi = 300)


