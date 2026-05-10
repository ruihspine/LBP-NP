library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df = read.csv("age trend.csv", header = T)

# 数据筛选（与之前一致）
dfx = df %>% 
  filter(measure_name == "Incidence") %>%
  filter(location_id %in% c(1)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(cause_name %in% c("Low back pain", "Neck pain")) %>% 
  filter(!metric_name == "Percent") %>%
  filter(age_id %in% c(1, 5:20, 30, 31, 32, 235))

# 年龄标签微调
dfx = dfx %>% 
  mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                            paste(age_name, "years"), age_name))

# 年龄排序
dfid = dfx %>% 
  select(age_id, age_name) %>% 
  distinct(age_id, .keep_all = TRUE) %>%
  left_join(., dfage) %>% 
  arrange(id)

dfx = left_join(dfx, dfid) %>% filter(!is.na(id))
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))

# 拆分 Number 和 Rate
df1_number <- dfx %>% filter(metric_name == "Number")
df1_rate   <- dfx %>% filter(metric_name == "Rate")

# 缩放因子
max_number <- max(df1_number$val)
max_rate   <- max(df1_rate$val)
scaling_factor <- max_number / max_rate

# 定义配色（色盲友好，且区分填充与线条）
fill_colors <- c("Low back pain" = "#E41A1C",   # 红色
                 "Neck pain"    = "#377EB8")   # 蓝色
line_colors <- c("Low back pain" = "#E41A1C",
                 "Neck pain"    = "#377EB8")

# 绘图
p <- ggplot() +
  # 柱状图 (Number)
  geom_bar(data = df1_number, 
           aes(x = age_name, y = val, fill = cause_name),
           stat = "identity", 
           position = position_dodge(width = 0.9),
           color = "gray20",        # 边框深灰色
           linewidth = 0.3,
           alpha = 0.7) +
  # 误差条 (Number)
  geom_errorbar(data = df1_number,
                aes(x = age_name, ymin = lower, ymax = upper, group = cause_name, color = cause_name),
                position = position_dodge(0.9),
                width = 0.3,
                linewidth = 0.5) +
  # 折线图 (Rate, 缩放后)
  geom_line(data = df1_rate,
            aes(x = age_name, y = val * scaling_factor, group = cause_name, color = cause_name),
            position = position_dodge(0.9),
            linewidth = 1.2) +
  # 点标记
  geom_point(data = df1_rate,
             aes(x = age_name, y = val * scaling_factor, group = cause_name, color = cause_name),
             position = position_dodge(0.9),
             size = 1.8) +
  # 置信区间带 (Rate)
  geom_ribbon(data = df1_rate,
              aes(x = age_name, ymin = lower * scaling_factor, ymax = upper * scaling_factor,
                  group = cause_name, fill = cause_name),
              alpha = 0.3,
              position = position_dodge(width = 0.9)) +
  labs(x = "Age group", 
       y = "Incident cases (×1,000)") +
  scale_y_continuous(
    labels = label_number(unit = "K", scale = 1e-3, accuracy = 1),
    expand = c(0, 0),
    sec.axis = sec_axis(~ . / scaling_factor,
                        name = "Age-standardized incidence rate (per 100,000)")
  ) +
  scale_fill_manual(values = fill_colors, name = "Cause") +
  scale_color_manual(values = line_colors, name = "Cause") +
  theme_classic(base_family = "sans") +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.8, "cm"),
    # 自定义图例样式：让图例同时显示柱状图和折线图的符号
    legend.key = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 12, face = "bold"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.line = element_line(color = "black", linewidth = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3),
    panel.grid.minor.y = element_blank(),
    plot.margin = margin(5, 10, 5, 5)
  )

# 修正图例显示（让柱状图和折线图在图例中均出现）
p <- p + 
  guides(
    fill = guide_legend(override.aes = list(alpha = 0.7, color = "gray20", linetype = 0)),
    color = guide_legend(override.aes = list(linetype = 1, size = 1.2))
  )

p
# 输出
ggsave("YLDs_plot.pdf", plot = p, width = 8.7, height = 6.5, dpi = 300)
ggsave("YLDs_plot.tiff", plot = p, width = 8.7, height = 6.5, dpi = 600, compression = "lzw")