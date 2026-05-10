library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df = read.csv("21 region.csv", header = TRUE)

# 定义共同的颜色和位置顺序
colors <- rev(c("#67001f", "#b2182b", "#d6604d", "#f4a582", "#fddbc7",
                "#f7f7f7", "#d1e5f0", "#92c5de", "#4393c3", "#2166ac"))

loc <- c(
  "Global", "China", "High-income Asia Pacific", "High-income North America", "Western Europe",
  "Australasia", "Andean Latin America", "Tropical Latin America", "Central Latin America",
  "Southern Latin America", "Caribbean", "Central Europe", "Eastern Europe", "Central Asia",
  "North Africa and Middle East", "South Asia", "Southeast Asia", "East Asia", "Oceania",
  "Western Sub-Saharan Africa", "Eastern Sub-Saharan Africa", "Central Sub-Saharan Africa",
  "Southern Sub-Saharan Africa"
)

######## 第一幅图：Incidence ########
dfx_incidence <- df %>% 
  filter(measure_name == "Incidence") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>%  # 确保name_21已定义
  filter(year == 2023) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name != "Liver cancer") %>% 
  filter(metric_name == "Rate") %>% 
  filter(age_id == 24)

dfxb_incidence <- dfx_incidence %>% 
  group_by(location_name) %>%
  mutate(rank = rank(-val, ties.method = "min")) %>%
  ungroup() %>% 
  mutate(location = location_name, cause = cause_name)

# 使用Global排序
rankloc <- "Global"
x_incidence <- dfxb_incidence %>% 
  filter(location == rankloc) %>% 
  arrange(rank)

# 计算分位数断点
breaks_incidence <- quantile(dfx_incidence$val, 
                             probs = seq(0, 1, length.out = 11), 
                             na.rm = TRUE)
breaks_incidence <- breaks_incidence[-1]

# 格式化断点标签
formatted_breaks_incidence <- vector("character", length(breaks_incidence))
formatted_breaks_incidence[1] <- paste("0 -", format(breaks_incidence[1], digits = 4, nsmall = 1))
for (i in 2:length(breaks_incidence)) {
  formatted_breaks_incidence[i] <- paste(
    format(breaks_incidence[i - 1], digits = 4, nsmall = 1), 
    "-", 
    format(breaks_incidence[i], digits = 4, nsmall = 1)
  )
}

# 准备绘图数据
dfxb_incidence <- dfxb_incidence %>% 
  mutate(location = factor(location, levels = loc)) %>%
  mutate(cause = factor(cause, levels = rev(x_incidence$cause))) %>%
  mutate(asr = replace_na(val, -99)) %>%
  mutate(asr_cut = cut(asr, 
                       breaks = c(-Inf, breaks_incidence), 
                       labels = formatted_breaks_incidence))

# 绘图
p1 <- ggplot(dfxb_incidence, aes(x = location, y = cause, fill = asr_cut)) + 
  geom_tile(color = "white") +
  geom_text(aes(label = rank), color = "black", size = 3) + 
  scale_fill_manual(name = "Incidence rate", 
                    values = colors, 
                    guide = guide_legend(reverse = TRUE)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title = element_blank()) +
  labs(title = "")

######## 第二幅图：DALYs ########
dfx_dalys <- df %>% 
  filter(measure_name == "DALYs (Disability-Adjusted Life Years)") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>% 
  filter(year == 2023) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name != "Liver cancer") %>% 
  filter(metric_name == "Rate") %>% 
  filter(age_id == 24)

dfxb_dalys <- dfx_dalys %>% 
  group_by(location_name) %>%
  mutate(rank = rank(-val, ties.method = "min")) %>%
  ungroup() %>% 
  mutate(location = location_name, cause = cause_name)

# 使用Global排序（使用DALYs自己的数据）
x_dalys <- dfxb_dalys %>% 
  filter(location == rankloc) %>% 
  arrange(rank)

# 计算分位数断点
breaks_dalys <- quantile(dfx_dalys$val, 
                         probs = seq(0, 1, length.out = 11), 
                         na.rm = TRUE)
breaks_dalys <- breaks_dalys[-1]

# 格式化断点标签
formatted_breaks_dalys <- vector("character", length(breaks_dalys))
formatted_breaks_dalys[1] <- paste("0 -", format(breaks_dalys[1], digits = 4, nsmall = 1))
for (i in 2:length(breaks_dalys)) {
  formatted_breaks_dalys[i] <- paste(
    format(breaks_dalys[i - 1], digits = 4, nsmall = 1), 
    "-", 
    format(breaks_dalys[i], digits = 4, nsmall = 1)
  )
}

# 准备绘图数据（使用DALYs自己的排序）
dfxb_dalys <- dfxb_dalys %>% 
  mutate(location = factor(location, levels = loc)) %>%
  mutate(cause = factor(cause, levels = rev(x_dalys$cause))) %>%  # 使用x_dalys$cause
  mutate(asr = replace_na(val, -99)) %>%
  mutate(asr_cut = cut(asr, 
                       breaks = c(-Inf, breaks_dalys), 
                       labels = formatted_breaks_dalys))

# 绘图
p2 <- ggplot(dfxb_dalys, aes(x = location, y = cause, fill = asr_cut)) + 
  geom_tile(color = "white") +
  geom_text(aes(label = rank), color = "black", size = 3) + 
  scale_fill_manual(name = "DALYs rate", 
                    values = colors, 
                    guide = guide_legend(reverse = TRUE)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title = element_blank()) +
  labs(title = "")
p1+p2


ggsave("heatmap 11.pdf",width = 18,height = 8)

# 使用patchwork组合图形
combined_plot <- p1 / p2 + plot_layout(guides = "collect")
print(combined_plot)

# 或者分别显示
print(p1)
print(p2)