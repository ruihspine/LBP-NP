# 加载必要的包（如果未安装请先运行 install.packages("dplyr")）
library(dplyr)

# 读取原始数据
df <- read.csv("11111.csv", stringsAsFactors = FALSE)

# 对 val, upper, lower 四舍五入并转为整数
df <- df %>%
  mutate(
    val = round(val, 0) %>% as.integer(),
    upper = round(upper, 0) %>% as.integer(),
    lower = round(lower, 0) %>% as.integer()
  )

# 新增 formatted 列：第一行 val，第二行 (lower to upper)，用换行符分隔
df$formatted <- with(df, paste0(val, "\n(", lower, " to ", upper, ")"))

# 保存为新的 CSV 文件（支持中文，Excel 可正常打开）
write.csv(df, "11111_processed.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 提示完成
cat("处理完成，已保存为 1111_processed.csv\n")