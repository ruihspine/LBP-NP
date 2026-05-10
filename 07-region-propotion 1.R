library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df=read.csv("21 region propotion.csv",header = T)
colnames(df)

######## ######## ######## ######## ######## 
## Table1
# 找到"East Asia"的位置  加入了China
east_asia_index <- which(loc21 == "Global")

# 在"East Asia"后面插入"China"
loc21 <- c(loc21[1:east_asia_index], "China", loc21[(east_asia_index+1):length(loc21)])

#删除 Global  因为做number条形图是  global数值太大，导致其他地区看不清楚
#loc21 <- loc21[-1]

dfx=df %>% filter(measure_name=="Prevalence") %>% 
  filter(location_name %in% c(loc21)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(!sex_name=="Both") %>% 
  filter(!cause_name=="Liver cancer",
         metric_name=="Number"
  ) %>% 
  filter(age_id %in% c(24))



#agex=c(1,5:20,30,31,32,235)

dfx$location_name <- factor(dfx$location_name, levels = loc21)
df1=dfx #%>% filter(age_id %in% agex) %>% mutate(age_name=factor(age_name,levels=x8$age_name)) 
# Load the ggplot2 package
# First, let's prepare the data by dividing it into two separate data frames: one for Number and one for Rate.

############################################################
###### Both male and Female
############################################################

dfx1=dfx %>% filter(sex_name=="Female")
# Assuming dfx1 is your dataframe and contains the variables: age_name, val, and sex_name

# Assuming dfx1 is your dataframe and contains the variables: age_name, val, and sex_name
# Determine the range of the y-axis values for proper label placement
y_max1 <- max((dfx1$val))
y_max2 <- min((dfx1$val))

p1=ggplot(dfx, aes(x = location_name, y = val, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(x = "", y = "Prevalent cases", fill = "") +
  theme_classic() +
  ggplot2::coord_flip()+
  scale_y_continuous(labels = label_number(unit = "K"))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")


p1
# Rotate x-axis labels for better readability
dfx2 <- dfx %>%
  #filter(age_name=="Female") %>% 
  group_by(location_name) %>%
  mutate(total_val = sum(val)) %>%
  mutate(proportion = val / total_val)

p2=ggplot(dfx2, aes(x = location_name, y = proportion * 100, fill = cause_name)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +  # Format y-axis as percentage
  labs(x = "", y = "Proportion of prevalent case(%)", fill = "") +
  ggplot2::coord_flip()+
  theme_classic() +
  theme(axis.text.x = element_text(angle = 0, hjust = 1)) # Rotate x-axis labels for better readability


p2
p1+p2


ggsave("无世界  prevalence rate.pdf", 
       width = 12, height = 6, dpi = 300)
