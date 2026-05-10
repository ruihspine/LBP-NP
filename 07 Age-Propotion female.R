library(tidyverse)
library(patchwork)
library(scales) 
library(ggsci)
library(cowplot)

rm(list = ls())
load("./data/GBD.Rdata")
df=read.csv("07 Age-Propotion.csv",header = T)
colnames(df)

dfx=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(1)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(sex_name=="Female") %>% 
  filter(metric_name=="Rate") %>% 
  filter(age_id %in% c(1,5:20,30,31,32,235))

dfx=dfx %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"), 
                                      paste(age_name, "years"), 
                                      age_name)) 
dfage=dfage %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"), 
                                          paste(age_name, "years"), 
                                          age_name)) 

dfid=dfx %>% select(age_id,age_name) %>% distinct(age_id,.keep_all = T) %>% 
  left_join(.,dfage) %>% arrange(id)
dfx=left_join(dfx,dfid) %>% filter(!is.na(id))
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))

# 关键修改：将 HIV/AIDS 放在因子水平的最后面，这样它会在堆叠图的底部
# 因为 ggplot2 的堆叠条默认是从底部开始向上堆积的
# 我们需要先获取所有疾病名称
all_diseases <- unique(dfx$cause_name)

# 将 HIV/AIDS 移到列表的末尾
hiv_aids_index <- which(all_diseases == "HIV/AIDS")
if (length(hiv_aids_index) > 0) {
  # 创建新的因子水平顺序：先放其他疾病，最后放 HIV/AIDS
  disease_levels <- c(all_diseases[-hiv_aids_index], "HIV/AIDS")
  
  # 将 cause_name 转换为因子，并设置水平顺序
  dfx$cause_name <- factor(dfx$cause_name, levels = disease_levels)
} else {
  warning("HIV/AIDS not found in the data")
}

###############################################################################
# 第一个图表 - 使用theme_classic
p1 <- ggplot(dfx, aes(x = age_name, y = val, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = label_number(unit = "K"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  coord_flip() + 
  labs(x = "", y = "Age-standardised incidence rate per 100 000 population, Global", fill = "") +  # 根据之前的讨论，使用更专业的表述
  theme_classic() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(hjust = 1, size = 10),
    axis.text.y = element_text(hjust = 1, size = 10),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "none",
    plot.margin = margin(10, 5, 10, 10)
  )

# 计算比例数据 - 注意这里也需要保持相同的因子顺序
dfx2 <- dfx %>%
  group_by(age_name) %>%
  mutate(total_val = sum(val)) %>%
  mutate(proportion = val / total_val)

# 第二个图表 - 使用theme_classic
p2 <- ggplot(dfx2, aes(x = age_name, y = proportion, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = scales::percent_format(scale = 100),
    expand = expansion(mult = c(0, 0))
  ) +
  coord_flip() + 
  labs(x = "", y = "Proportional distribution (%)", fill = "") +
  theme_classic() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(hjust = 1, size = 10),
    axis.text.y = element_blank(),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 5)
  )

# 创建共享图例
legend <- get_legend(
  p1 + 
    theme_classic() +
    theme(legend.position = "bottom",
          legend.box = "horizontal",
          legend.text = element_text(size = 9),
          legend.title = element_blank(),
          legend.margin = margin(t = 5, b = 5)) +
    guides(fill = guide_legend(nrow = 1, byrow = TRUE, reverse = TRUE))  # 注意这里添加了 reverse = TRUE
)

# 组合图表
combined_plot <- (p1 + p2) + 
  plot_layout(ncol = 2, widths = c(1.2, 1))

final_plot <- combined_plot / legend +
  plot_layout(ncol = 1, heights = c(8, 0.8))

print(final_plot)

# 保存为PDF，高dpi
ggsave("age-propotion number global number.pdf", plot = final_plot, 
       width = 12, height = 6, dpi = 300)
p




























##########################################################################
library(tidyverse)
library(patchwork)
library(scales) 
library(ggsci)  # 添加ggsci库

rm(list = ls())
load("./data/GBD.Rdata")
df=read.csv("07 Age-Propotion.csv",header = T)
colnames(df)

dfx=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(1)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(sex_name=="Female") %>% 
  filter(metric_name=="Number") %>% 
  filter(age_id %in% c(1,5:20,30,31,32,235))

dfx=dfx %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"), 
                                      paste(age_name, "years"), 
                                      age_name)) 
dfage=dfage %>% mutate(age_name = if_else(age_name %in% c("80-84", "85-89", "90-94"), 
                                          paste(age_name, "years"), 
                                          age_name)) 

dfid=dfx %>% select(age_id,age_name) %>% distinct(age_id,.keep_all = T) %>% 
  left_join(.,dfage) %>% arrange(id)
dfx=left_join(dfx,dfid) %>% filter(!is.na(id))
dfx$age_name <- factor(dfx$age_name, levels = unique(dfid$age_name[order(dfid$id)]))







###############################################################################
# 第一个图表 - 使用theme_classic
p1 <- ggplot(dfx, aes(x = age_name, y = val, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = label_number(unit = "K"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  coord_flip() + 
  labs(x = "", y = "Global burden of prevalent cases", fill = "") +
  theme_classic() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(hjust = 1, size = 10),
    axis.text.y = element_text(hjust = 1, size = 10),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "none",
    plot.margin = margin(10, 5, 10, 10)
  )

dfx2 <- dfx %>%
  group_by(age_name) %>%
  mutate(total_val = sum(val)) %>%
  mutate(proportion = val / total_val)


# 第二个图表 - 使用theme_classic
p2 <- ggplot(dfx2, aes(x = age_name, y = proportion, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = scales::percent_format(scale = 100),
    expand = expansion(mult = c(0, 0))
  ) +
  coord_flip() + 
  labs(x = "", y = "Proportional distribution (%)", fill = "") +
  theme_classic() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(hjust = 1, size = 10),
    axis.text.y = element_blank(),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 5)
  )

# 创建共享图例（使用theme_classic风格）
legend <- cowplot::get_legend(
  p1 + 
    theme_classic() +
    theme(legend.position = "bottom",
          legend.box = "horizontal",
          legend.text = element_text(size = 9),
          legend.title = element_blank(),
          legend.margin = margin(t = 5, b = 5)) +
    guides(fill = guide_legend(nrow = 1, byrow = TRUE))
)

# 组合图表
combined_plot <- (p1 + p2) + 
  plot_layout(ncol = 2, widths = c(1.2, 1))

final_plot <- combined_plot / legend +
  plot_layout(ncol = 1, heights = c(8, 0.8))  # 减少图例所占高度

print(final_plot)



# 保存为PDF，高dpi
ggsave("age-propotion incidence number china.pdf", plot = final_plot, width = 12, height = 6, dpi = 300)












# 第一个图表 - 垂直条形图（原始方向）
p1 <- ggplot(dfx, aes(x = age_name, y = val, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = label_number(unit = "K"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(x = "", y = "Cases number of prevalence", fill = "Cause Name") +
  theme_bw() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "right",
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 10),
    plot.margin = margin(10, 10, 10, 10)
  )

# 计算比例数据
dfx2 <- dfx %>%
  group_by(age_name) %>%
  mutate(total_val = sum(val)) %>%
  mutate(proportion = val / total_val)

# 第二个图表 - 百分比堆积条形图
p2 <- ggplot(dfx2, aes(x = age_name, y = proportion, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack", color = "black", width = 0.7) +
  scale_y_continuous(
    labels = scales::percent_format(scale = 100),  # 使用proportion直接乘以100显示百分比
    expand = expansion(mult = c(0, 0))
  ) +
  labs(x = "", y = "Percentage", fill = "Cause Name") +
  theme_bw() +
  scale_fill_npg() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 11, margin = margin(t = 10)),
    legend.position = "right",
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 10),
    plot.margin = margin(10, 10, 10, 10)
  )

# 显示两个图表
print(p1)
print(p2)

# 或者并排显示
p1 + p2 + plot_layout(ncol = 2, widths = c(1, 1))



#############################################################333
