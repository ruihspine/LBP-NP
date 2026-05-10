library(tidyverse)
library(scales)
df=read.csv("1 trend1990-2023 global china 5SDI.csv",header = T)
colnames(df)


######## ######## ######## ######## ######## 
## Table1
df1=df %>% filter(measure_name=="Incidence") %>% 
  filter(location_id %in% c(44634,44635,44636,44637,44639,1,6)) %>% 
  filter(cause_name=="Low back pain") %>% 
  #filter(age_id==27) %>% 
  filter(metric_name=="Rate") #%>% 
 # filter(sex_name=="Both") 


ggplot(df1, aes(x = year, y = val, fill = location_name)) +
  #geom_ribbon(aes(ymin = lower, ymax = upper, fill = location_name), alpha = 0.2, show.legend = T) + 
  geom_line(aes(color = location_name,linetype=location_name)) +
  geom_point(aes(color = location_name,linetype=location_name)) +
  #facet_wrap(~ sex_name, scales = 'free') +
  theme_classic()+
labs(y = "Age-standardized incidence rate of low back pain (per 100,000)")  # 将纵坐标标题改为 "Prevalence number"
