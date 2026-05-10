library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df = read.csv("age trend.csv", header = T)
colnames(df)
dim(df)

######## ######## ######## ######## ######## 
## 数据筛选：仅保留两种疾病，2023年，全球（location_id=1），指定年龄段
dfx = df %>% 
  filter(measure_name == "Incidence") %>%
  filter(location_id %in% c(1)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(cause_name %in% c("Low back pain", "Neck pain")) %>%   # 两种疾病
  filter(!metric_name == "Percent") %>%
  filter(age_id %in% c(1, 5:20, 30, 31, 32, 235))

# 对年龄标签进行微调（保留原逻辑）
dfx = dfx %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"),
                                        paste(age_name, "years"),
                                        age_name))

# 构建年龄排序（依赖GBD.Rdata中的dfage）
dfid = dfx %>% 
  select(age_id, age_name) %>% 
  distinct(age_id, .keep_all = TRUE) %>%
  left_join(., dfage) %>% 
  arrange(id)

dfx = left_join(dfx, dfid) %>% filter(!is.na(id))
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))

# 分别提取 Number 和 Rate 数据
df1_number <- dfx %>% filter(metric_name == "Number")
df1_rate  <- dfx %>% filter(metric_name == "Rate")

# 计算缩放因子，用于双y轴
max_number <- max(df1_number$val)
max_rate   <- max(df1_rate$val)
scaling_factor <- max_number / max_rate

# 绘图：柱状图为 Number，折线图为 Rate，分组均为 cause_name
ggplot() +
  # 柱状图：Number
  geom_bar(data = df1_number, 
           aes(x = age_name, y = val, fill = cause_name),
           stat = "identity", position = position_dodge(), color = "black") +
  # 误差条：Number
  geom_errorbar(data = df1_number,
                aes(x = age_name, ymin = lower, ymax = upper, group = cause_name),
                position = position_dodge(0.9), width = 0.25) +
  # 折线图：Rate（按缩放比例显示）
  geom_line(data = df1_rate,
            aes(x = age_name, y = val * scaling_factor, group = cause_name, color = cause_name),
            position = position_dodge(0.9)) +
  # 置信区间带：Rate
  geom_ribbon(data = df1_rate,
              aes(x = age_name, ymin = lower * scaling_factor, ymax = upper * scaling_factor,
                  group = cause_name, fill = cause_name),
              alpha = 0.5, position = position_dodge(width = 0.9)) +
  labs(x = "Age", y = "Number of YLDs") +
  scale_y_continuous(
    labels = label_number(unit = "K"),
    sec.axis = sec_axis(~ . / scaling_factor, 
                        name = "Age-standardised YLDs rate per 100 000 population")
  ) +
  # 配色：区分两种疾病
  scale_fill_manual(values = c("Low back pain" = "skyblue", "Neck pain" = "lightpink"),
                    name = "Cause") +
  scale_color_manual(values = c("Low back pain" = "blue", "Neck pain" = "red"),
                     name = "Cause") +
  theme_classic() +
  theme(
    legend.position = "right",
    axis.text.x = element_text(angle = 65, hjust = 1),
    axis.title.x = element_text(size = 10, face = "bold"),
    axis.title.y = element_text(size = 10, face = "bold"),
    axis.text = element_text(size = 8),
    legend.text = element_text(size = 8),
    legend.title = element_text(size = 8)
  )

# 保存图片
ggsave("i.pdf")
ggsave("YLDs_plot.tiff",
       width = 8.7,
       height = 6.5,
       dpi = 600,
       compression = "lzw")