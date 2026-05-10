#######################################
### 1. 散点图 (Scatter Plot)
# 创建示例数据
df <- data.frame(
  x = rnorm(100),  # 100个正态分布随机数
  y = rnorm(100)
)

# 绘制散点图
ggplot(df, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 2) +   # geom_point用于绘制散点图
  labs(title = "Scatter Plot", x = "X-axis", y = "Y-axis") +   # 添加标题和轴标签
  theme_minimal()   # 使用简约主题


#######################################
### 2. 线图 (Line Plot)
# 创建示例数据
df <- data.frame(
  x = 1:100,
  y = cumsum(rnorm(100))  # 累积和
)

# 绘制线图
ggplot(df, aes(x = x, y = y)) +
  geom_line(color = "red", size = 1) +   # geom_line用于绘制线图
  labs(title = "Line Plot", x = "X-axis", y = "Y-axis") +   # 添加标题和轴标签
  theme_minimal()   # 使用简约主题

#######################################
### 3. 柱状图 (Bar Plot)
# 创建示例数据
df <- data.frame(
  category = c("A", "B", "C", "D"),
  count = c(23, 45, 12, 67)
)

# 绘制柱状图
ggplot(df, aes(x = category, y = count)) +
  geom_bar(stat = "identity", fill = "green") +   # geom_bar用于绘制柱状图，stat = "identity"表示使用数据中的值
  labs(title = "Bar Plot", x = "Category", y = "Count") +   # 添加标题和轴标签
  theme_minimal()   # 使用简约主题



#######################################
### 4. the forcats library
# Library
library(ggplot2)
library(dplyr)

# Dataset 1: one value per group
data <- data.frame(
  name=c("north","south","south-east","north-west","south-west","north-east","west","east"),
  val=sample(seq(1,10), 8 )
)

# load the library
library(forcats)

# Reorder following the value of another column:
data %>%
  mutate(name = fct_reorder(name, val)) %>%
  ggplot( aes(x=name, y=val)) +
  geom_bar(stat="identity", fill="#f68060", alpha=.6, width=.4) +
  coord_flip() +
  xlab("") +
  theme_bw()

# Reverse side
data %>%
  mutate(name = fct_reorder(name, desc(val))) %>%
  ggplot( aes(x=name, y=val)) +
  geom_bar(stat="identity", fill="#f68060", alpha=.6, width=.4) +
  coord_flip() +
  xlab("") +
  theme_bw()

# Dataset 2: several values per group (natively provided in R)
# mpg





