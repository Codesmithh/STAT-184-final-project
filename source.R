library(dplyr)
library(ggplot2)

five_year_filtered <- read.csv("C:/Users/amsmi/OneDrive/Desktop/Final Project 888/5 Year Dataset/stock_details_5_years.csv")
jun_25_data <-read.csv("C:/Users/amsmi/OneDrive/Desktop/Final Project 888/Jun 2025 Dataset/stock_data_july_2025.csv")
print(colnames(jun_25_data))

#join operation to remove stocks from the second dataset that are not in the primary dataset
five_year_filtered <- five_year_filtered %>%
semi_join(jun_25_data, by = c("Company" = "Ticker"))

#Data wrangling/mutation to create the volatility variable for our datasets
jun_25_data$Volatility <- (jun_25_data$High.Price - jun_25_data$Low.Price) / jun_25_data$Open.Price
five_year_filtered <- five_year_filtered %>% mutate(Volatility = (High - Low) / Open)

#Binning our data by dividend yield for multivariate analysis
jun_25_data <- jun_25_data%>%
mutate(DivYieldBin = cut_number(Dividend.Yield, n = 4,labels = c("Low", "Medium", "High", "Very High")))


#Table reducing our large dataset into a few summary variables
avg_volatility_table <- jun25Data %>%
group_by(DivYieldBin) %>%
summarize(mean_volatility = mean(Volatility, na.rm = TRUE), mean_pe_ratio = mean(PE.Ratio, na.rm = TRUE)) %>%
arrange(DivYieldBin)


avg_volatility_table

#Plotting our relationship
ggplot(jun_25_data, aes(x = PE.Ratio, y = Volatility, color = DivYieldBin)) +
geom_point(alpha = 0.7, size = 2) +
scale_color_brewer(palette = "Dark2") +
labs(title = "Intraday Volatility vs P/E Ratio by Dividend Yield", x = "P/E Ratio", y = "Volatility",color = "Dividend Yield") +
theme_minimal()

print(colnames(jun_25_data))
print(colnames(five_year_filtered))


#Standardizing volume in both datasets for better analysis for question 2

jun_25_data <- jun_25_data %>%
group_by(Ticker) %>%
mutate(Volume_z = scale(Volume.Traded)) %>%
ungroup()

five_year_filtered <- five_year_filtered %>%
group_by(Company) %>%
mutate(Volume_z = scale(Volume)) %>%
ungroup()


# splitting volume z scores into 10 bins for line plot
volatility_line_data <- jun_25_data %>%
mutate(Volume_bin = cut_number(Volume_z, 10)) %>%
group_by(Volume_bin) %>%
summarize(avg_volatility = mean(Volatility, na.rm = TRUE)) %>%
ungroup()

#plotting the relationship
ggplot(volatility_line_data, aes(x = Volume_bin, y = avg_volatility, group = 1)) +
geom_line(color = "blue", size = 1) +
geom_point(color = "red") +
labs(title = "Average Volatility by Volume Z-Score Bin",x = "Volume Z-Score Bin", y = "Average Volatility") + 
theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1))

#confirming relationship with historical data, setting up bins

volatility_line_hist <- five_year_filtered %>%
mutate(Volume_bin = cut_number(Volume_z, 10)) %>% group_by(Volume_bin) %>% summarize(avg_volatility = mean(Volatility, na.rm = TRUE)) %>% ungroup()

# plotting relationship
ggplot(volatility_line_hist, aes(x = Volume_bin, y = avg_volatility, group = 1)) +
geom_line(color = "blue", size = 1) +
geom_point(color = "red") +
labs(title = "Average Volatility by Volume Z-Score Bin (5-Year Historical)", x = "Volume Z-Score Bin", y = "Average Volatility") +
theme_minimal() +
theme(axis.text.x = element_text(angle = 45, hjust = 1))


#function to encapsulate difference between close and open prices
calc_pct_change <- function(open, close) {
return((close - open) / open * 100)
}

#applying it to datasets
jun_25_data <- jun_25_data %>% mutate(Close_Open_Pct = calc_pct_change(Open.Price, Close.Price))
five_year_filtered <- five_year_filtered %>% mutate(Close_Open_Pct = calc_pct_change(Open, Close))

#summary statistics table to get an idea of the distribution
summary_table_jun25 <- jun_25_data %>% 
summarize(avg_pct_change = mean(Close_Open_Pct, na.rm = TRUE), median_pct_change = median(Close_Open_Pct, na.rm = TRUE),sd_pct_change = sd(Close_Open_Pct, na.rm = TRUE))

# Summary table for 5-year historical data
summary_table_hist <- five_year_filtered %>%
summarize(avg_pct_change = mean(Close_Open_Pct, na.rm = TRUE),median_pct_change = median(Close_Open_Pct, na.rm = TRUE), sd_pct_change = sd(Close_Open_Pct, na.rm = TRUE))


#combining data to create overlapping density plots(tried to make histogram but sample sizes are different, I don't think we learned this in class but I looked at ggplot doc)
combined_data <- bind_rows(five_year_filtered %>% mutate(Period = "Historical"), jun_25_data %>% mutate(Period = "June 2025"))

#creating density plot
ggplot(combined_data, aes(x = Close_Open_Pct, color = Period, fill = Period)) + geom_density(alpha = 0.3) +
labs(title = "Density of Close-to-Open Percent Changes", x = "Percent Change (%)", y = "Density", color = "Time Period", fill = "Time Period") +
theme_minimal()