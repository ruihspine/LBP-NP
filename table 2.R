# 加载必要的包（如果未安装请先运行 install.packages("dplyr")）
library(dplyr)
library(tidyverse)
library(patchwork)
rm(list = ls())
load("./data/GBD.Rdata")

# 读取原始数据
dfx <- read.csv("table 1990 number.csv", stringsAsFactors = FALSE)

df <- dfx %>% 
  filter(measure_name == "Incidence") %>% 
  filter(location_id %in% c(1, 6, name_21)) %>% 
  filter(year %in% c(1990)) %>% 
  filter(sex_name == "Female") %>% 
  filter(cause_name == "Neck pain",
         metric_name == "Number")

# 对 val, upper, lower 四舍五入并转为整数
df <- df %>%
  mutate(
    val = round(val, 0) %>% as.integer(),
    upper = round(upper, 0) %>% as.integer(),
    lower = round(lower, 0) %>% as.integer()
  )

# 新增 formatted 列：第一行 val，第二行 (lower to upper)，用换行符分隔
df$formatted <- with(df, paste0(val, "\n(", lower, " to ", upper, ")"))

# 按 location_id 排序（升序，可根据需要改为 desc(location_id)）
df <- df %>% arrange(location_id)

# 保存为新的 CSV 文件（支持中文，Excel 可正常打开）
write.csv(df, "11111_processed.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 提示完成
cat("处理完成，已保存为 11111_processed.csv\n")