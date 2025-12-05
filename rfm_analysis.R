library(dplyr)
library(lubridate)
library(rfm)
my_data<-read.csv("C:/Users/user/Downloads/flo_data_20k.csv")
head(my_data)
str(my_data)
my_data <- my_data %>%
mutate(
first_order_date = as.Date(first_order_date),
last_order_date = as.Date(last_order_date),
last_order_date_online = as.Date(last_order_date_online),
last_order_date_offline = as.Date(last_order_date_offline)
)
names(my_data)
my_data<-read.csv("C:/Users/user/Downloads/flo_data_20k.csv")
names(my_data)
my_data <- my_data %>%
mutate(
first_order_date = as.Date(first_order_date),
last_order_date = as.Date(last_order_date),
last_order_date_online = as.Date(last_order_date_online),
last_order_date_offline = as.Date(last_order_date_offline)
)
head(my_data)
names(my_data)
my_data <- my_data %>%
mutate(
first_order_date = as.Date(first_order_date),
last_order_date = as.Date(last_order_date),
last_order_date_online = as.Date(last_order_date_online),
last_order_date_offline = as.Date(last_order_date_offline)
)
str(my_data)
#Creating RFM variables
analysis_date <- as.Date("2021-02-28")
#Creating RFM Fields
rfm_data <- my_data %>%
mutate(
recency = as.numeric(analysis_date - last_order_date),
frequency = order_num_total_ever_online + order_num_total_ever_offline,
monetary = customer_value_total_ever_online + customer_value_total_ever_offline
) %>%
select(master_id, recency, frequency, monetary)
head(rfm_data)
summary(rfm_data)
#Correct Analysis Date
max(my_data$last_order_date)
#Recalculating RFM Correctly
analysis_date <- as.Date("2021-05-30")
rfm_data <- my_data %>%
mutate(
recency = as.numeric(analysis_date - last_order_date),
frequency = order_num_total_ever_online + order_num_total_ever_offline,
monetary = customer_value_total_ever_online + customer_value_total_ever_offline
) %>%
select(master_id, recency, frequency, monetary)
summary(rfm_data)
head(rfm_data)
#Computing RFM Scores
rfm_scores <- rfm_data %>%
mutate(
r_score = ntile(-recency, 5),   # negative recency so that low recency = high score
f_score = ntile(frequency, 5),
m_score = ntile(monetary, 5),
rfm_score = paste0(r_score, f_score, m_score)
)
#Segmenting Customers Using RFM Score Patterns
rfm_scores <- rfm_scores %>%
mutate(
segment = case_when(
r_score == 5 & f_score == 5 & m_score == 5 ~ "Champions",
r_score >= 4 & f_score >= 4 ~ "Loyal Customers",
r_score == 5 & f_score <= 2 ~ "Recent Customers",
r_score <= 2 & f_score >= 4 ~ "Potential Loyalists",
r_score <= 2 & f_score <= 2 ~ "At Risk",
TRUE ~ "Others"
)
)
table(rfm_scores$segment)
head(rfm_scores)
#Creating Filtered Datasets for each segment
champions <- rfm_scores %>% 
filter(segment == "Champions")
at_risk <- rfm_scores %>% 
filter(segment == "At Risk")
potential_loyalists <- rfm_scores %>% 
filter(segment == "Potential Loyalists")
#Exporting each segment as a CSV file
write.csv(champions,
"champions_customers.csv",
row.names = FALSE)
write.csv(at_risk,
"atrisk_customers.csv",
row.names = FALSE)
write.csv(potential_loyalists,
"potential_loyalists_customers.csv",
row.names = FALSE)
#Check working directory
getwd()
#Distribution Plot using ggplot2
library(ggplot2)
segment_summary <- rfm_scores %>%
count(segment) %>%
arrange(desc(n))
library(dplyr)
segment_summary
#Bar plot
ggplot(segment_summary, aes(x = reorder(segment, -n), y = n)) +
geom_bar(stat = "identity", fill = "steelblue") +
geom_text(aes(label = n), vjust = -0.4, size = 4) +
labs(
title = "Customer Distribution by RFM Segment",
x = "Segment",
y = "Number of Customers"
) +
theme_minimal(base_size = 13) +
theme(
axis.text.x = element_text(angle = 45, hjust = 1)
)
#Building a Recency–Frequency–Monetary Heatmap
rfm_heatmap <- rfm_scores %>%
mutate(
recency_bin = ntile(recency, 5),     # 5 bins for recency
frequency_bin = ntile(frequency, 5), # 5 bins for frequency
monetary_bin = ntile(monetary, 5)    # 5 bins for monetary
)
heatmap_data <- rfm_heatmap %>%
group_by(recency_bin, frequency_bin) %>%
summarise(
avg_monetary = mean(monetary, na.rm = TRUE),
count = n()
) %>%
ungroup()
#Plotting RFM Heatmap
library(ggplot2)
ggplot(heatmap_data, aes(x = frequency_bin, 
y = recency_bin, 
fill = avg_monetary)) +
geom_tile(color = "white") +
scale_fill_gradient(low = "lightblue", high = "darkblue") +
labs(
title = "RFM Heatmap: Average Monetary Value",
x = "Frequency (Binned)",
y = "Recency (Binned)",
fill = "Avg Monetary"
) +
theme_minimal(base_size = 13)
#Saving/dowloading the RFM Heatmap
ggsave("rfm_heatmap.png", width = 8, height = 6, dpi = 300)
getwd()
setwd("C:/Users/user/Downloads")
ggsave("rfm_heatmap.png", width = 8, height = 6, dpi = 300)

