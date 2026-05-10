library(tidyverse)
library(patchwork)
library(scales)
rm(list = ls())
load("./data/GBD.Rdata")
df=read.csv("21 region.csv",header = T)
colnames(df)

######## ######## ######## ######## ######## 
## Table1
dfx=df %>% filter(measure_name=="Prevalence") %>% 
  filter(location_id %in% c(1,name_21)) %>% 
  filter(year %in% c(2023)) %>% 
  filter(sex_name=="Female") %>% 
  filter(!cause_name=="Liver cancer",
    metric_name=="Number"
  ) %>% 
  filter(age_id %in% c(24))





# Define the colors for the breaks (adjusted to be reversed)
colors <- rev(c("#67001f", "#b2182b", "#d6604d", "#f4a582", "#fddbc7",
                "#f7f7f7", "#d1e5f0", "#92c5de", "#4393c3", "#2166ac"))

# Assuming dfx is your original dataframe with columns: 'cause', 'location', and 'val'
# First, generate the ranks for each cause across locations
loc=c(
  "Global","High-income Asia Pacific","High-income North America","Western Europe",
  "Australasia","Andean Latin America", "Tropical Latin America","Central Latin America",
  "Southern Latin America","Caribbean","Central Europe","Eastern Europe","Central Asia",
  "North Africa and Middle East","South Asia","Southeast Asia","East Asia","Oceania",
  "Western Sub-Saharan Africa", "Eastern Sub-Saharan Africa","Central Sub-Saharan Africa",
  "Southern Sub-Saharan Africa")


dfxb <- dfx %>% #filter(cause %in% causex) %>% 
  group_by(location_name) %>%
  mutate(rank = rank(-val, ties.method = "min")) %>%
  ungroup() %>% 
  mutate(location=location_name,cause=cause_name)

rankloc="Global"
x = dfxb %>% filter(location == rankloc) %>% arrange(rank)

# Calculate the quantile breaks
breaks <- quantile(dfx$val, probs = seq(0, 1, length.out = 11), na.rm = TRUE)


dfxb = dfxb %>% 
  mutate(location = factor(location, level = loc)) %>%
  mutate(cause = factor(cause, level = rev((x$cause))))

# Calculate the quantile breaks for DALYs
breaks <- quantile(dfxb$val, probs = seq(0, 1, length.out = 11), na.rm = TRUE)
breaks = breaks[-1]

# Initialize an empty vector to store the formatted breaks
formatted_breaks = vector("character", length(breaks))

# Set the first break manually to start from 0
formatted_breaks[1] = paste("0 -", format(breaks[1], digits = 4, nsmall = 1))

# Iterate over the breaks and format them
for (i in 2:length(breaks)) {
  formatted_breaks[i] = paste(format(breaks[i - 1], digits = 4, nsmall = 1), "-", format(breaks[i], digits = 4, nsmall = 1))
}

# Print the formatted breaks
print(formatted_breaks)

# Cut break for DALYs
dfxb = dfxb %>%
  mutate(asr = replace_na(val, -99)) %>%
  mutate(asr_cut = cut(asr, breaks = c(-Inf, breaks), 
                       labels = formatted_breaks))

# Plot map for DALYs
p1=ggplot(dfxb, aes(x = location, y = cause, fill = asr_cut)) + 
  geom_tile(color = "white") +
  geom_text(aes(label = rank), color = "black", size = 3) + 
  scale_fill_manual(name = "Prevalence number", values = colors, guide = guide_legend(reverse = TRUE)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank()) +
  labs(fill = "Value", y = "", x = "")


p2=ggplot(dfxb, aes(x = location, y = cause, fill = asr_cut)) + 
  geom_tile(color = "white") +
  #geom_text(aes(label = rank), color = "black", size = 3) + 
  scale_fill_manual(name = "Prevalence number", values = colors, guide = guide_legend(reverse = TRUE)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank()) +
  labs(fill = "Value", y = "", x = "")


p1+p2

ggsave("heatmap prevalence number.pdf",width = 18,height = 8)




