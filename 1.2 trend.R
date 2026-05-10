library(tidyverse)
library(scales)
df = read.csv("1 trend1990-2023 global china 5SDI.csv", header = T)

# 筛选数据：Incidence、指定地区、两种疾病、Rate
df1 = df %>% 
  filter(measure_name == "Incidence") %>% 
  filter(location_id %in% c(44634, 44635, 44636, 44637, 44639, 1, 6)) %>% 
  filter(cause_name %in% c("Low back pain", "Neck pain")) %>%   # 两种疾病
  filter(metric_name == "Rate")                                 # 年龄标准化率

# 如果数据中包含 sex_name 且并非只有 Female，可取消下行注释以确保只保留女性
# df1 = df1 %>% filter(sex_name == "Female")

dfx = df1

# 绘制堆叠柱状图：按疾病堆叠，分面显示地区
ggplot(dfx, aes(x = year, y = val, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack") +
  facet_wrap(~ location_name, scales = "free") +
  theme_classic() +
  ggsci::scale_fill_nejm() +                                    # NEJM配色
  labs(
    x = "Year",
    y = "Age-standardized incidence rate per 100 000 population",
    fill = "Cause"                                              # 图例标题
  ) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(size = 12),       # 分面标题字体大小
    axis.title.x = element_text(size = 12),     # x轴标题字体大小
    axis.title.y = element_text(size = 12),     # y轴标题字体大小
    axis.text.x = element_text(size = 12),      # x轴刻度标签字体大小
    axis.text.y = element_text(size = 12),      # y轴刻度标签字体大小
    legend.title = element_text(size = 12),     # 图例标题字体大小
    legend.text = element_text(size = 12),      # 图例标签字体大小
    legend.position = "right"                   # 图例位置改为右侧
  )

# 保存图片
ggsave("Figure 2 trend 2.pdf", width = 8, height = 6, dpi = 300)
