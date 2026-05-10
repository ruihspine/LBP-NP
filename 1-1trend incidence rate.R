library(tidyverse)
library(scales)
library(ggsci)

df <- read.csv("1 trend1990-2023 global china 5SDI.csv", header = TRUE)

df1 <- df %>% 
  filter(measure_name == "Incidence") %>% 
  filter(location_id %in% c(44634, 44635, 44636, 44637, 44639, 1, 6)) %>% 
  filter(cause_name == "Low back pain") %>% 
  filter(metric_name == "Rate")

ggplot(df1, aes(x = year, y = val, color = location_name, linetype = location_name)) +
  geom_line(size = 0.8) +
  geom_point(size = 1.5) +
  theme_classic(base_size = 12) +
  labs(
    x = "Year",
    y = "Age-standardized incidence rate of low back pain (per 100,000)"
  ) +
  scale_y_continuous(
    labels = label_number(accuracy = 1, big.mark = ",")
  ) +
  scale_color_lancet() +
  theme(
    legend.position = "right",            # 图例放在右侧（原为 top）
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(size = 10),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3)
  )