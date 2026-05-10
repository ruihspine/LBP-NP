# 加载所需包
library(dplyr)
library(tidyverse)
library(patchwork)
rm(list = ls())
load("./data/GBD.Rdata")

# 读取数据（请根据实际文件名修改）
df <- read.csv("eapc 2.csv", stringsAsFactors = FALSE)

df <- df %>% 
  filter(measure_name == "YLDs (Years Lived with Disability)") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>% 
  #filter(year %in% c(1990)) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name == "Neck pain")
# 处理 val, upper, lower：转为百分数（×100），四舍五入保留一位小数
df <- df %>%
  mutate(
    val_pct = round(val * 100, 1),
    upper_pct = round(upper * 100, 1),
    lower_pct = round(lower * 100, 1)
  )

# 新增 formatted 列：第一行 "5.1%"，第二行 "(2.3 to 7.1)"
df$formatted <- with(df, paste0(val_pct, "%\n(", lower_pct, " to ", upper_pct, ")"))

# 按 location_id 排序
df <- df %>% arrange(location_id)

# 保存结果（保留所有原始列及新增列）
write.csv(df, "1111 eapc2222_processed.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 完成提示
cat("处理完成，已保存为 1111_processed.csv\n")