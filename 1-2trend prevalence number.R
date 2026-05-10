library(tidyverse)
library(scales)
library(ggsci)  # 用于顶级期刊配色，如 scale_color_lancet()

df <- read.csv("1 trend1990-2023 global china 5SDI.csv", header = TRUE)

df1 <- df %>% 
  filter(measure_name == "Prevalence") %>% 
  filter(location_id %in% c(44634, 44635, 44636, 44637, 44639, 1, 6)) %>% 
  filter(cause_name == "Low back pain") %>% 
  filter(metric_name == "Number")   # 注意是 Number 而非 Rate

ggplot(df1, aes(x = year, y = val, color = location_name, linetype = location_name)) +
  geom_line(size = 0.8) +
  geom_point(size = 1.5) +
  theme_classic(base_size = 12) +
  labs(x = "Year", y = "Number of prevalent cases of low back pain (millions)") +
  scale_y_continuous(
    labels = label_number(scale = 1e-6, suffix = "M", accuracy = 1),
    expand = expansion(mult = c(0.02, 0.05))
  ) +
  scale_color_lancet() +
  theme(
    legend.position = "right",   # 图例放在右侧（原为 "top"）
    legend.title = element_blank(),
    axis.title = element_text(face = "bold"),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3)
  )