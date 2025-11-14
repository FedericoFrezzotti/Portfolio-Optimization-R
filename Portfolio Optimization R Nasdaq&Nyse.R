#### ECONOMICS OF FINANCIAL MARKETS EXAM CODE FREZZOTTI/FALASCA ########

# to clear the Environment
rm(list = ls())

# Rstudio packages to install
install.packages("readxl") # To read the data
install.packages("moments") # For skewness and kurtosis
install.packages("dplyr") # to clean data
install.packages("knitr") # to create tables
install.packages("kableExtra") # to create tables
install.packages("corrplot") # to plot Var Cov matrix
install.packages("pheatmap") # to plot the heatmap
install.packages("ggplot2") # to plot the heatmap
install.packages("reshape2") # to plot the heatmap
install.packages("cluster") # to control the validity of the number of clusters
install.packages("quadprog") #compute the non-negative weights
install.packages("BLCOP") #compute the Black Littermann
install.packages("tidyverse")
install.packages("ROI")
install.packages("ROI.plugin.quadprog")
install.packages("PerformanceAnalytics")
install.packages("tibble")


# To load the packages
library(readxl)
library(moments)
library(dplyr)
library(knitr)
library(kableExtra)
library(corrplot)
library(pheatmap)
library(ggplot2)
library(reshape2)
library(cluster)
library(quadprog)
library(BLCOP)
library(tidyverse)
library(ROI)
library(ROI.plugin.quadprog)
library(PerformanceAnalytics)
library(tibble)


# Extracting all the data of the excel file
# (I changed the name of the file in "Data Exam Economics, remember to change the path)
nasdaq_monthly_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "nasdaq monthly")
nasdaq_daily_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "nasdaq daily")
funds_daily_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "funds  daily")
funds_monthly_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "funds monthly")
Index_daily_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "Index daily")
Index_monthly_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "Index monthly")
NASDAQ_daily_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = " NASDAQ daily")
NASDAQ_monthly_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "NASDAQmonthly")
nyse_daily_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = "NYSEdaily")
nyse_monthly_base <- read_excel("C:/Users/fedef/Downloads/Data Exam Economics.xlsx",sheet = " NYSE monthly")

# to have a copy of the data
nasdaq_monthly <- nasdaq_monthly_base
nasdaq_daily <- nasdaq_daily_base
funds_daily <- funds_daily_base
funds_monthly <- funds_monthly_base
Index_daily <- Index_daily_base
Index_monthly <- Index_monthly_base
nyse_daily <- nyse_daily_base
nyse_monthly <- nyse_monthly_base
NASDAQ_daily <- NASDAQ_daily_base
NASDAQ_monthly <- NASDAQ_monthly_base

# just to check the data corresponds
nasdaq_monthly
nasdaq_daily 
funds_daily 
funds_monthly 
Index_daily 
Index_monthly
nyse_daily 
nyse_monthly 
NASDAQ_daily 
NASDAQ_monthly 

## Question 1
# stock returns for Nasdaq
# daily

nasdaq_daily

# Clean the data
# library(dplyr)
# We need to remove the first 2 rows and clean the table
# to remove the first 2 rows
nasdaq_daily <- nasdaq_daily[-c(1, 2), ] 
# To call the first column as "Date"
names(nasdaq_daily)[1] <- "Date" 
# to convert the column into a data format
nasdaq_daily$Date <- as.Date(nasdaq_daily$Date) 
# Now we convert the stocks that are seen as character to numbers
nasdaq_daily <- nasdaq_daily %>%
  mutate(across(-Date, as.numeric))

nasdaq_daily
# the data are clean, but in order to do computations it is better to use a matrix
# for this reason I'm going to create a new object, called "nasdaq_daily_data" that 
# is a matrix containing the same values that will be used for computations
nasdaq_daily_data <- as.matrix(nasdaq_daily)
# now convert again all characters in numbers, excluding the column with dates
nasdaq_daily_data <- nasdaq_daily_data[, -1] 
nasdaq_daily_data <- apply(nasdaq_daily_data, 2, function(x) as.numeric(trimws(x)))
nasdaq_daily_data
# check if there are any NAs
any(is.na(nasdaq_daily_data))

# we have also another sheet with NASDAQ stocks, so first of all I'll clean the second file and then
# I will check if there is any repetition of stocks in the 2 files
NASDAQ_daily
# Clean the file
NASDAQ_daily <- NASDAQ_daily[-c(1, 2), ] 
names(NASDAQ_daily)[1] <- "Date" 
str(NASDAQ_daily$Date)
NASDAQ_daily$Date <- as.Date(as.numeric(NASDAQ_daily$Date), origin = "1899-12-30")
NASDAQ_daily

NASDAQ_daily_data <- as.matrix(NASDAQ_daily)
NASDAQ_daily_data <- NASDAQ_daily_data[, -1] 
NASDAQ_daily_data <- apply(NASDAQ_daily_data, 2, function(x) as.numeric(trimws(x)))
NASDAQ_daily_data
any(is.na(NASDAQ_daily_data))
sum(is.na(NASDAQ_daily_data))



# Now we can check if there is any stock that repeats itself in the 2 files
# Estract the names (escluding 'Date')
names_1 <- colnames(nasdaq_daily_data)
names_2 <- colnames(NASDAQ_daily_data)

# Names of the first file but not in the second
not_in_2 <- setdiff(names_1, names_2)
not_in_2

# Names of the second file but not in the first
not_in_1 <- setdiff(names_2, names_1)
not_in_1

# Common names
common_names <- intersect(names_1, names_2)
common_names
# they have no stocks in common


# we can now compute the stock returns for daily observations

# create a matrix that will store all the values obtained
nasdaq_daily_data

returns_nasdaq_daily1 <- matrix(data = NA, nrow = nrow(nasdaq_daily_data),ncol = ncol(nasdaq_daily_data))

# Note that in the matrix containing all the values for the various stocks there are a lot of NAs.
# It is not possible to compute the returns with NAs. A solution could be to remove all the rows with 
# at least an NA, but by doing so we could lose too much data and also the returns would refer to different
# lengths of time. We could also try to execute a forforward fill, but with so many Nas together there would
# be an high probability to estimate wrong values.
# For these reasons I decided to compute the correspond return if and only if there is a numerical value
# for both the current and last time given a particular stock.

for (k in 1:ncol(nasdaq_daily_data)) {
  for (i in 2:nrow(nasdaq_daily_data)) {
    if (!is.na(nasdaq_daily_data[i,k]) && !is.na(nasdaq_daily_data[i-1,k])){
    returns_nasdaq_daily1[i,k]<- (nasdaq_daily_data[i,k]-nasdaq_daily_data[i-1,k])/nasdaq_daily_data[i-1,k]}
  }
}
returns_nasdaq_daily1
head(returns_nasdaq_daily1)



# now do the same with NASDAQ
NASDAQ_daily_data

returns_nasdaq_daily2 <- matrix(data = NA, nrow = nrow(NASDAQ_daily_data),ncol = ncol(NASDAQ_daily_data))

for (k in 1:ncol(NASDAQ_daily_data)) {
  for (i in 2:nrow(NASDAQ_daily_data)) {
    if (!is.na(NASDAQ_daily_data[i,k]) && !is.na(NASDAQ_daily_data[i-1,k])){
      returns_nasdaq_daily2[i,k]<- (NASDAQ_daily_data[i,k]-NASDAQ_daily_data[i-1,k])/NASDAQ_daily_data[i-1,k]}
  }
}
returns_nasdaq_daily2
head(returns_nasdaq_daily2)


# Obviously, the first row is NA because there is not data for the day before to use to compute the return
# to compute the next statistics, I'll remove it

returns_nasdaq_daily1 <- returns_nasdaq_daily1[-1,]
returns_nasdaq_daily1
returns_nasdaq_daily2 <- returns_nasdaq_daily2[-1,]
returns_nasdaq_daily2
# compute the mean
means_nasdaq_daily1 <- apply(returns_nasdaq_daily1,2,mean)
means_nasdaq_daily1
means_nasdaq_daily2 <- apply(returns_nasdaq_daily2,2,function(x) mean(x, na.rm = TRUE))
means_nasdaq_daily2
# compute the standard deviation
sd_nasdaq_daily1 <- apply(returns_nasdaq_daily1,2,sd)
sd_nasdaq_daily1
sd_nasdaq_daily2 <- apply(returns_nasdaq_daily2,2,function(x) sd(x, na.rm = TRUE))
sd_nasdaq_daily2
# compute the variance
var_nasdaq_daily1 <- apply(returns_nasdaq_daily1,2,var)
var_nasdaq_daily1
var_nasdaq_daily2 <- apply(returns_nasdaq_daily2,2,function(x) var(x, na.rm = TRUE))
var_nasdaq_daily2
# compute the skewness
skewness_nasdaq_daily1 <- apply(returns_nasdaq_daily1,2,skewness)
skewness_nasdaq_daily1
skewness_nasdaq_daily2 <- apply(returns_nasdaq_daily2,2,function(x) skewness(x, na.rm = TRUE))
skewness_nasdaq_daily2
# compute the kurtosis
kurtosis_nasdaq_daily1 <- apply(returns_nasdaq_daily1,2,kurtosis)
kurtosis_nasdaq_daily1
kurtosis_nasdaq_daily2 <- apply(returns_nasdaq_daily2,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_nasdaq_daily2
##### table for data 

# to create a table, first we need to extract all the title names
stocknames_nasdaq_daily <- c(colnames(nasdaq_daily[-1]),colnames(NASDAQ_daily[-1]))
stocknames_nasdaq_daily
# if we want to use abbreviations:
nasdaq_daily_base
abbreviation <- nasdaq_daily_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector1 <-gsub("^U:", "", as.character(unlist(abbreviation)))
abbreviation_vector1
# same with the second file
NASDAQ_daily_base
abbreviation <- NASDAQ_daily_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector2 <-gsub("^@", "", as.character(unlist(abbreviation)))
abbreviation_vector2
# put them together
abbreviation_vector<-c(abbreviation_vector1,abbreviation_vector2)
abbreviation_vector

# now create a data frame that stores all the previous results
# put stocknames_nasdaq_daily instead of abbreviation vector to have the complete names
results <- data.frame(
  Stock = abbreviation_vector,
  Mean = c(means_nasdaq_daily1,means_nasdaq_daily2),
  Variance = c(var_nasdaq_daily1,var_nasdaq_daily2),
  Standad_Deviation = c(sd_nasdaq_daily1,sd_nasdaq_daily2),
  Kurtosis = c(kurtosis_nasdaq_daily1,kurtosis_nasdaq_daily2),
  Skewness = c(skewness_nasdaq_daily1,skewness_nasdaq_daily2)
)
results

# the final step is to represent them, these are 2 ways to do it
results %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Nasdaq daily") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed", "responsive"))


results %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Nasdaq daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

#we decided to use the second method to represent the table

################################

# Do the same steps for monthly Nasdaq, daily Nyse and monthly Nyse


# create a plot with the returns daily
returns_nasdaq_daily1
# transform it into a dataframe
returns_nasdaq_daily_df <- as.data.frame(returns_nasdaq_daily1)
# add the dates
vector_date <-nasdaq_daily$Date
vector_date <- vector_date[-1]
returns_nasdaq_daily_df$Date <- vector_date
returns_nasdaq_daily_df
# change the name of the columns
colnames(returns_nasdaq_daily_df) <- c(abbreviation_vector1,"Date")
# Reshape the data to long format for ggplot
returns_long <- melt(returns_nasdaq_daily_df, id.vars = "Date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Daily Time Series of the First 23 Nasdaq Stocks",
       x = "Date",
       y = "Daily Returns",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "left", 
        plot.title = element_text(hjust = 0.5))




# Nasdaq monthly
nasdaq_monthly
NASDAQ_monthly
nasdaq_monthly <- nasdaq_monthly[-c(1, 2), ] 
names(nasdaq_monthly)[1] <- "Date" 
nasdaq_monthly$Date <- as.Date(nasdaq_monthly$Date) 
nasdaq_monthly <- nasdaq_monthly %>%
  mutate(across(-Date, as.numeric))

nasdaq_monthly
nasdaq_monthly_data <- as.matrix(nasdaq_monthly)
nasdaq_monthly_data <- nasdaq_monthly_data[, -1] 
nasdaq_monthly_data <- apply(nasdaq_monthly_data, 2, function(x) as.numeric(trimws(x)))
nasdaq_monthly_data
any(is.na(nasdaq_monthly_data))

# I will check if there is any repetition of stocks in the 2 files
NASDAQ_monthly
# Clean the file
NASDAQ_monthly <- NASDAQ_monthly[-c(1, 2), ] 
names(NASDAQ_monthly)[1] <- "Date" 
NASDAQ_monthly <- NASDAQ_monthly %>%
  mutate(across(-Date, as.numeric))
NASDAQ_monthly

NASDAQ_monthly_data <- as.matrix(NASDAQ_monthly)
NASDAQ_monthly_data <- NASDAQ_monthly_data[, -1] 
NASDAQ_monthly_data <- apply(NASDAQ_monthly_data, 2, function(x) as.numeric(trimws(x)))
NASDAQ_monthly_data
any(is.na(NASDAQ_monthly_data))
sum(is.na(NASDAQ_monthly_data))

names_1 <- colnames(nasdaq_monthly_data)
names_2 <- colnames(NASDAQ_monthly_data)
not_in_2 <- setdiff(names_1, names_2)
not_in_2
not_in_1 <- setdiff(names_2, names_1)
not_in_1
common_names <- intersect(names_1, names_2)
common_names


# returns
returns_nasdaq_monthly1 <- matrix(data = NA, nrow = nrow(nasdaq_monthly_data),ncol = ncol(nasdaq_monthly_data))

for (k in 1:ncol(nasdaq_monthly_data)) {
  for (i in 2:nrow(nasdaq_monthly_data)) {
    returns_nasdaq_monthly1[i,k]<- (nasdaq_monthly_data[i,k]-nasdaq_monthly_data[i-1,k])/nasdaq_monthly_data[i-1,k]
  }
}
returns_nasdaq_monthly1
head(returns_nasdaq_monthly1)
returns_nasdaq_monthly1 <- returns_nasdaq_monthly1[-1,]
returns_nasdaq_monthly1

NASDAQ_monthly_data

returns_nasdaq_monthly2 <- matrix(data = NA, nrow = nrow(NASDAQ_monthly_data),ncol = ncol(NASDAQ_monthly_data))

for (k in 1:ncol(NASDAQ_monthly_data)) {
  for (i in 2:nrow(NASDAQ_monthly_data)) {
    if (!is.na(NASDAQ_monthly_data[i,k]) && !is.na(NASDAQ_monthly_data[i-1,k])){
      returns_nasdaq_monthly2[i,k]<- (NASDAQ_monthly_data[i,k]-NASDAQ_monthly_data[i-1,k])/NASDAQ_monthly_data[i-1,k]}
  }
}
returns_nasdaq_monthly2
head(returns_nasdaq_monthly2)


returns_nasdaq_monthly2 <- returns_nasdaq_monthly2[-1,]
returns_nasdaq_monthly2
# compute the mean
means_nasdaq_monthly1 <- apply(returns_nasdaq_monthly1,2,mean)
means_nasdaq_monthly1
means_nasdaq_monthly2 <- apply(returns_nasdaq_monthly2,2,function(x) mean(x, na.rm = TRUE))
means_nasdaq_monthly2
# compute the standard deviation
sd_nasdaq_monthly1 <- apply(returns_nasdaq_monthly1,2,sd)
sd_nasdaq_monthly1
sd_nasdaq_monthly2 <- apply(returns_nasdaq_monthly2,2,function(x) sd(x, na.rm = TRUE))
sd_nasdaq_monthly2
# compute the variance
var_nasdaq_monthly1 <- apply(returns_nasdaq_monthly1,2,var)
var_nasdaq_monthly1
var_nasdaq_monthly2 <- apply(returns_nasdaq_monthly2,2,function(x) var(x, na.rm = TRUE))
var_nasdaq_monthly2
# compute the skewness
skewness_nasdaq_monthly1 <- apply(returns_nasdaq_monthly1,2,skewness)
skewness_nasdaq_monthly1
skewness_nasdaq_monthly2 <- apply(returns_nasdaq_monthly2,2,function(x) skewness(x, na.rm = TRUE))
skewness_nasdaq_monthly2
# compute the kurtosis
kurtosis_nasdaq_monthly1 <- apply(returns_nasdaq_monthly1,2,kurtosis)
kurtosis_nasdaq_monthly1
kurtosis_nasdaq_monthly2 <- apply(returns_nasdaq_monthly2,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_nasdaq_monthly2

stocknames_nasdaq_monthly <- c(colnames(nasdaq_monthly[-1]),colnames(NASDAQ_monthly[-1]))


# if we want to use abbreviations:
nasdaq_monthly_base
abbreviation <- nasdaq_monthly_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector1 <-gsub("^U:", "", as.character(unlist(abbreviation)))
abbreviation_vector1
# same with the second file
NASDAQ_monthly_base
abbreviation <- NASDAQ_monthly_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector2 <-gsub("^@", "", as.character(unlist(abbreviation)))
abbreviation_vector2
# put them together
abbreviation_vector<-c(abbreviation_vector1,abbreviation_vector2)
abbreviation_vector

results_nasdaq_monthly <- data.frame(
  Stock = abbreviation_vector,
  Mean = c(means_nasdaq_monthly1,means_nasdaq_monthly2),
  Variance = c(var_nasdaq_monthly1,var_nasdaq_monthly2),
  Standad_Deviation = c(sd_nasdaq_monthly1,sd_nasdaq_monthly2),
  Kurtosis = c(kurtosis_nasdaq_monthly1,kurtosis_nasdaq_monthly2),
  Skewness = c(skewness_nasdaq_monthly1,skewness_nasdaq_monthly2)
)
results_nasdaq_monthly

# create a table of the results
results_nasdaq_monthly %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Nasdaq monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# do the same plot of before with monthly data
returns_nasdaq_monthly1

returns_nasdaq_monthly_df <- as.data.frame(returns_nasdaq_monthly1)
vector_date <-nasdaq_monthly$Date
vector_date <- vector_date[-1]
returns_nasdaq_monthly_df$Date <- vector_date
vector_date
returns_nasdaq_monthly_df
# change the name of the columns
colnames(returns_nasdaq_monthly_df) <- c(abbreviation_vector1,"Date")
# Reshape the data to long format for ggplot
returns_long <- melt(returns_nasdaq_monthly_df, id.vars = "Date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Monthly Time Series of the First 23 Nasdaq Stocks",
       x = "Date",
       y = "Monthly Returns",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 3))



# Daily Nyse
nyse_daily
nyse_daily <- nyse_daily[-c(1, 2), ] 
names(nyse_daily)[1] <- "Date" 
nyse_daily$Date <- as.Date(nyse_daily$Date) 
nyse_daily <- nyse_daily %>%
  mutate(across(-Date, as.numeric))

nyse_daily
nyse_daily_data <- as.matrix(nyse_daily)
nyse_daily_data <- nyse_daily_data[, -1] 
nyse_daily_data <- apply(nyse_daily_data, 2, function(x) as.numeric(trimws(x)))
nyse_daily_data
any(is.na(nyse_daily_data))
sum(is.na(nyse_daily_data))

# returns
returns_nyse_daily <- matrix(data = NA, nrow = nrow(nyse_daily_data),ncol = ncol(nyse_daily_data))
for (k in 1:ncol(nyse_daily_data)) {
  for (i in 2:nrow(nyse_daily_data)) {
    if (!is.na(nyse_daily_data[i,k]) && !is.na(nyse_daily_data[i-1,k])){
      returns_nyse_daily[i,k]<- (nyse_daily_data[i,k]-nyse_daily_data[i-1,k])/nyse_daily_data[i-1,k]}
  }
}

returns_nyse_daily
head(returns_nyse_daily)
returns_nyse_daily <- returns_nyse_daily[-1,]
returns_nyse_daily

# means
means_nyse_daily <- apply(returns_nyse_daily,2,function(x) mean(x, na.rm = TRUE))
means_nyse_daily

# compute the standard deviation
sd_nyse_daily <- apply(returns_nyse_daily,2,function(x) sd(x, na.rm = TRUE))
sd_nyse_daily

# compute the variance
var_nyse_daily <- apply(returns_nyse_daily,2,function(x) var(x, na.rm = TRUE))
var_nyse_daily

# compute the skewness
skewness_nyse_daily <- apply(returns_nyse_daily,2,function(x) skewness(x, na.rm = TRUE))
skewness_nyse_daily

# compute the kurtosis
kurtosis_nyse_daily <- apply(returns_nyse_daily,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_nyse_daily

nyse_daily_base
abbreviation <- nyse_daily_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector <-gsub("^U:", "", as.character(unlist(abbreviation)))


results_nyse_daily <- data.frame(
  Stock = abbreviation_vector,
  Mean = means_nyse_daily,
  Variance = var_nyse_daily,
  Standad_Deviation = sd_nyse_daily,
  Kurtosis = kurtosis_nyse_daily,
  Skewness = skewness_nyse_daily
)
results_nyse_daily

# create a table of the results
results_nyse_daily %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Nyse daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")


# do the same plot of before with daily data of Nyse for the first 10 stocks
returns_nyse_daily

returns_nyse_daily_df <- as.data.frame(returns_nyse_daily)
vector_date <-nyse_daily$Date
vector_date <- vector_date[-1]
returns_nyse_daily_df$Date <- vector_date
returns_nyse_daily_df
vector_date
# change the name of the columns
abbreviation_vector
colnames(returns_nyse_daily_df) <- c(abbreviation_vector,"Date")
returns_nyse_daily_df <- returns_nyse_daily_df[,c(1:10)]
returns_nyse_daily_df <- cbind(returns_nyse_daily_df,vector_date)
returns_nyse_daily_df
# Reshape the data to long format for ggplot
returns_long <- melt(returns_nyse_daily_df, id.vars = "vector_date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = vector_date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Daily Time Series of the First 10 Nyse Stocks",
       x = "Date",
       y = "Monthly Returns",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))


##### Nyse monthly ######
nyse_monthly
nyse_monthly <- nyse_monthly[-c(1, 2), ] 
names(nyse_monthly)[1] <- "Date" 
nyse_monthly$Date <- as.Date(nyse_monthly$Date) 
nyse_monthly <- nyse_monthly %>%
  mutate(across(-Date, as.numeric))

nyse_monthly
nyse_monthly_data <- as.matrix(nyse_monthly)
nyse_monthly_data <- nyse_monthly_data[, -1] 
nyse_monthly_data <- apply(nyse_monthly_data, 2, function(x) as.numeric(trimws(x)))
nyse_monthly_data
any(is.na(nyse_monthly_data))
sum(is.na(nyse_monthly_data))

# returns
returns_nyse_monthly <- matrix(data = NA, nrow = nrow(nyse_monthly_data),ncol = ncol(nyse_monthly_data))
for (k in 1:ncol(nyse_monthly_data)) {
  for (i in 2:nrow(nyse_monthly_data)) {
    if (!is.na(nyse_monthly_data[i,k]) && !is.na(nyse_monthly_data[i-1,k])){
      returns_nyse_monthly[i,k]<- (nyse_monthly_data[i,k]-nyse_monthly_data[i-1,k])/nyse_monthly_data[i-1,k]}
  }
}

returns_nyse_monthly
head(returns_nyse_monthly)
returns_nyse_monthly <- returns_nyse_monthly[-1,]
returns_nyse_monthly

# means
means_nyse_monthly <- apply(returns_nyse_monthly,2,function(x) mean(x, na.rm = TRUE))
means_nyse_monthly

# compute the standard deviation
sd_nyse_monthly <- apply(returns_nyse_monthly,2,function(x) sd(x, na.rm = TRUE))
sd_nyse_monthly

# compute the variance
var_nyse_monthly <- apply(returns_nyse_monthly,2,function(x) var(x, na.rm = TRUE))
var_nyse_monthly

# compute the skewness
skewness_nyse_monthly <- apply(returns_nyse_monthly,2,function(x) skewness(x, na.rm = TRUE))
skewness_nyse_monthly

# compute the kurtosis
kurtosis_nyse_monthly <- apply(returns_nyse_monthly,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_nyse_monthly

nyse_monthly_base
abbreviation <- nyse_monthly_base[1, ]
abbreviation
abbreviation <- abbreviation[-1]
abbreviation_vector <-gsub("^U:", "", as.character(unlist(abbreviation)))
abbreviation_vector


results_nyse_monthly <- data.frame(
  Stock = abbreviation_vector,
  Mean = means_nyse_monthly,
  Variance = var_nyse_monthly,
  Standad_Deviation = sd_nyse_monthly,
  Kurtosis = kurtosis_nyse_monthly,
  Skewness = skewness_nyse_monthly
)
results_nyse_monthly

# create a table of the results
results_nyse_monthly %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Nyse monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# do the same plot of before with monthly data of Nyse for the first 10 stocks
returns_nyse_monthly

returns_nyse_monthly_df <- as.data.frame(returns_nyse_monthly)
vector_date <-nyse_monthly$Date
vector_date <- vector_date[-1]
returns_nyse_monthly_df$Date <- vector_date
returns_nyse_monthly_df
vector_date
# change the name of the columns
abbreviation_vector
colnames(returns_nyse_monthly_df) <- c(abbreviation_vector,"Date")
returns_nyse_monthly_df <- returns_nyse_monthly_df[,c(1:10)]
returns_nyse_monthly_df <- cbind(returns_nyse_monthly_df,vector_date)
returns_nyse_monthly_df
# Reshape the data to long format for ggplot
returns_long <- melt(returns_nyse_monthly_df, id.vars = "vector_date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = vector_date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Monthly Time Series of the First 10 Nyse Stocks",
       x = "Date",
       y = "Monthly Returns",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))







# Question 3 
# Variance Covariance Matrix and Correlation Matrix




#############
## Nyse Matrices
returns_nyse_daily
# While computing the statistics, we wrote the code in order to be able to compute every statistic with 
# the highest possible precision and withouth removing any column. However, when computing the variance
# covariance matrix and the correlation matrix we cannot do the same thing and it is necessary to check
# how many columns presents NAs

# This is a function to count the number of NA for each column
count_na_per_column <- function(df) {
  na_count <- colSums(is.na(df)) # Count the number of NAs
  na_columns <- na_count[na_count > 0] # Take only columns with NAs
  list(
    total_columns_with_na = length(na_columns), # Total number of columns with at least  1 NA
    na_per_column = na_columns # Number of Nas for each column
  )
}
count_na_per_column(returns_nyse_daily)
length(colSums(returns_nyse_daily))
# out of 134 columns, only 3 have NAs, and a lot of them (in order, 398, 968 and 705).
# For this reason, to avoid biases we will remove these columns
returns_nyse_daily2 <- returns_nyse_daily[, colSums(is.na(returns_nyse_daily)) == 0]
returns_nyse_daily2
str(returns_nyse_daily2)

returns_nyse_monthly2 <- returns_nyse_monthly[, colSums(is.na(returns_nyse_monthly)) == 0]
returns_nyse_monthly2

# correlation matrix daily Nyse
abbreviation <- nyse_daily_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector <-gsub("^U:", "", as.character(unlist(abbreviation)))
# remember to remove the columns with NA
abbreviation_vector <- abbreviation_vector[which( colSums(is.na(returns_nyse_daily)) == 0)]
abbreviation_vector_nyse <- abbreviation_vector
corr_matrix_nyse_daily <- cor(returns_nyse_daily2)
returns_nyse_daily2
corr_matrix_nyse_daily
rownames(corr_matrix_nyse_daily) <- abbreviation_vector
colnames(corr_matrix_nyse_daily) <- abbreviation_vector

corrplot(corr_matrix_nyse_daily,tl.pos = "n" ,method = "color",tl.srt = 45, title = "Correlation Matrix Daily Nyse", tl.cex = 0.25,tl.col = "black", mar = c(0, 0, 1, 0))
min(corr_matrix_nyse_daily)

# correlation matrix monthly Nyse
abbreviation <- nyse_monthly_base[1, ]
abbreviation <- abbreviation[-1]
abbreviation_vector <-gsub("^U:", "", as.character(unlist(abbreviation)))
# remember to remove the columns with NA
abbreviation_vector <- abbreviation_vector[which( colSums(is.na(returns_nyse_monthly)) == 0)]
corr_matrix_nyse_monthly <- cor(returns_nyse_monthly2)
corr_matrix_nyse_monthly
rownames(corr_matrix_nyse_monthly) <- abbreviation_vector
colnames(corr_matrix_nyse_monthly) <- abbreviation_vector

corrplot(corr_matrix_nyse_monthly,tl.pos = "n" , method = "color", title = "Correlation Matrix Monthly Nyse", tl.srt = 45,tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))


# covariance Matrix Nyse daily
cov_matrix_nyse_daily <- cov(returns_nyse_daily2)
cov_matrix_nyse_daily
corrplot(cov_matrix_nyse_daily, method = "color", title = "Covariance Matrix Daily Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# We can see from this graph are too low so that it is too difficult to understand the difference in values
# by the colors. To solve this problem, we are going to scale all the values so that they will have a percentage
# value compared the the highest value in all the matrix. By doing this way, all the values will stay between
# -1 and 1
scaled_cov_matrix_nyse_daily <- cov_matrix_nyse_daily / max(abs(cov_matrix_nyse_daily))
scaled_cov_matrix_nyse_daily
corrplot(scaled_cov_matrix_nyse_daily,tl.pos = "n" , method = "color", title = "Covariance Matrix Daily Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))

# covariance Matrix Nyse monthly
cov_matrix_nyse_monthly <- cov(returns_nyse_monthly2)
cov_matrix_nyse_monthly
corrplot(cov_matrix_nyse_monthly, method = "color", title = "Covariance Matrix Monthly Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# As before, scale the values
scaled_cov_matrix_nyse_monthly <- cov_matrix_nyse_monthly / max(abs(cov_matrix_nyse_monthly))
scaled_cov_matrix_nyse_monthly
corrplot(scaled_cov_matrix_nyse_monthly,tl.pos = "n" , method = "color", title = "Covariance Matrix Monthly Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))






############ NASDAQ


# create only a matrix with the returns
nasdaq_daily
NASDAQ_daily
returns_nasdaq_daily1
returns_nasdaq_daily2
# find the rows with the same dates
nasdaq_daily$Date
NASDAQ_daily$Date
which(nasdaq_daily$Date %in% NASDAQ_daily$Date)
common_dates <- which(nasdaq_daily$Date %in% NASDAQ_daily$Date)
common_dates
length(common_dates)
nrow(NASDAQ_daily)
# all the dates in NASDAQ_daily are part of nasdaq_daily -> NASDAQ_daily is included in nasdaq_daily
nasdaq_daily <- nasdaq_daily[common_dates,]
nasdaq_daily
NASDAQ_daily
# they now have the same number of rows
nrow(NASDAQ_daily)
nrow(nasdaq_daily)
NASDAQ_DAILY <- cbind(nasdaq_daily,NASDAQ_daily)
NASDAQ_DAILY
# now compute again the returns
# first check how many columns have NAs and how many of them
NASDAQ_DAILY
common_dates <- head(common_dates, -1)
length(common_dates)
returns_nasdaq_daily1 <- returns_nasdaq_daily1[common_dates,]
returns_nasdaq_daily1
returns_NASDAQ_DAILY <- cbind(returns_nasdaq_daily1,returns_nasdaq_daily2)
returns_NASDAQ_DAILY

count_na_per_column(returns_NASDAQ_DAILY)
length(colSums(returns_NASDAQ_DAILY))
column_out_nasdaq_daily <- which(colSums(is.na(returns_NASDAQ_DAILY))>0)

returns_NASDAQ_DAILY <- returns_NASDAQ_DAILY[,-column_out_nasdaq_daily]
returns_NASDAQ_DAILY
count_na_per_column(returns_NASDAQ_DAILY)

abbreviation_vector <-c(abbreviation_vector1,abbreviation_vector2)
abbreviation_vector_nasdaq_daily <- abbreviation_vector[-column_out_nasdaq_daily]
abbreviation_vector_nasdaq_daily

 

# Variance Covariance matrix for nasdaq daily
cov_matrix_nasdaq_daily <- cov(returns_NASDAQ_DAILY)
cov_matrix_nasdaq_daily
corrplot(cov_matrix_nasdaq_daily,tl.pos = "n", method = "color", tl.cex = 0.7, title = "Covariance Matrix (Daily)",cl.lim = c(-0.05, 0.05))
scaled_cov_matrix_nasdaq_daily <- cov_matrix_nasdaq_daily / max(abs(cov_matrix_nasdaq_daily))
scaled_cov_matrix_nasdaq_daily
corrplot(scaled_cov_matrix_nasdaq_daily,tl.pos = "n" , method = "color", title = "Covariance Matrix scaled Daily Nasdaq", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# another way to plot it is:
corrplot(cov_matrix_nasdaq_daily,tl.pos = "n", method = "color", tl.cex = 0.7, title = "Covariance Matrix (Daily)",is.corr = FALSE)
# but we preferred to stay with the tipe of graph

# Correlation Matrix fo Nasdaq daily
corr_matrix_nasdaq_daily <- cor(returns_NASDAQ_DAILY)
corr_matrix_nasdaq_daily
corrplot(corr_matrix_nasdaq_daily,tl.pos = "n", method = "color", tl.cex = 0.7, title = "Correlation Matrix (Daily)",cl.lim = c(-0.05, 0.05))










# create only a matrix with the returns
nasdaq_monthly[25,]
NASDAQ_monthly
returns_nasdaq_monthly1
returns_nasdaq_monthly2
# find the rows with the same dates
common_dates_m <- c(25:nrow(nasdaq_monthly))
common_dates_m
nasdaq_monthly<-nasdaq_monthly[common_dates_m,]
nasdaq_monthly

# they now have the same number of rows
nrow(NASDAQ_monthly)
nrow(nasdaq_monthly)
NASDAQ_MONTHLY <- cbind(nasdaq_monthly,NASDAQ_monthly)
NASDAQ_MONTHLY
# now compute again the returns
# first check how many columns have NAs and how many of them
NASDAQ_MONTHLY
common_dates_m <- head(common_dates_m, -1)
length(common_dates_m)
common_dates_m <- common_dates_m-1
common_dates_m
returns_nasdaq_monthly1 <- returns_nasdaq_monthly1[common_dates_m,]
returns_nasdaq_monthly1
returns_NASDAQ_MONTHLY <- cbind(returns_nasdaq_monthly1,returns_nasdaq_monthly2)
returns_NASDAQ_MONTHLY

count_na_per_column(returns_NASDAQ_MONTHLY)
length(colSums(returns_NASDAQ_MONTHLY))
column_out_nasdaq_monthly <- which(colSums(is.na(returns_NASDAQ_MONTHLY))>0)
column_out_nasdaq_monthly
returns_NASDAQ_MONTHLY <- returns_NASDAQ_MONTHLY[,-column_out_nasdaq_monthly]
returns_NASDAQ_MONTHLY
count_na_per_column(returns_NASDAQ_MONTHLY)

abbreviation_vector <-c(abbreviation_vector1,abbreviation_vector2)
abbreviation_vector_nasdaq_monthly <- abbreviation_vector[-column_out_nasdaq_monthly]
abbreviation_vector_nasdaq_monthly



# Variance Covariance matrix for nasdaq monthly
cov_matrix_nasdaq_monthly <- cov(returns_NASDAQ_MONTHLY)
cov_matrix_nasdaq_monthly
corrplot(cov_matrix_nasdaq_monthly,tl.pos = "n", method = "color", tl.cex = 0.7, title = "Covariance Matrix (Monthly)",cl.lim = c(-0.05, 0.05))
scaled_cov_matrix_nasdaq_monthly <- cov_matrix_nasdaq_monthly / max(abs(cov_matrix_nasdaq_monthly))
scaled_cov_matrix_nasdaq_monthly
corrplot(scaled_cov_matrix_nasdaq_monthly,tl.pos = "n" , method = "color", title = "Covariance Matrix scaled Monthly Nasdaq", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))


# Correlation Matrix fo Nasdaq monthly
corr_matrix_nasdaq_monthly <- cor(returns_NASDAQ_MONTHLY)
corr_matrix_nasdaq_monthly
corrplot(corr_matrix_nasdaq_monthly,tl.pos = "n", method = "color", tl.cex = 0.7, title = "Correlation Matrix (Daily)",cl.lim = c(-0.05, 0.05))

















#### Question 5 #########
# notice: using this method had happened a couple of times that the colors of the groups are inverted
# sample of 12 securities from Nyse dataset
# We'll stay with the same securities used for the var cov matrix and corr matrix
returns_nyse_daily2
# Annualized return
annualized_returns <- colMeans(returns_nyse_daily2, na.rm = TRUE) * 252
annualized_returns
# Annualized volatility
annualized_volatility <- apply(returns_nyse_daily2, 2, sd, na.rm = TRUE) * sqrt(252)
annualized_volatility
# Combine inside a data frame
summary_stats_nyse_daily <- data.frame(
  Returns <- annualized_returns,
  Volatility <- annualized_volatility
)


# Utilize the K-means algorithm
# Let's do 5 clusters
kmeans_result <- kmeans(summary_stats_nyse_daily, centers = 5)
kmeans_result
# Add the clusters to the data
summary_stats_nyse_daily$Cluster <- as.factor(kmeans_result$cluster)
summary_stats_nyse_daily
colnames(summary_stats_nyse_daily)<-c("Returns", "Volatility","Cluster")

centers_daily <- as.data.frame(kmeans_result$centers)
colnames(centers_daily) <- c("Returns", "Volatility")
centers_daily

ggplot(summary_stats_nyse_daily, aes(x = Returns, y = Volatility, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_point(data = centers_daily, 
             aes(x = Returns, y = Volatility), 
             size = 5, shape = 8, color = "black") +
  labs(title = "K-Means Clustering daily (K=5)",
       x = "Annualized Returns",
       y = "Annualized Volatility") +
  theme_minimal()



# Elbow method: to find the optimal number of clusters
# Compute the sum of distorsion given k
distorsions <- sapply(2:10, function(k) {
  kmeans(summary_stats_nyse_daily, centers = k)$tot.withinss
})

# Plot of the curve
plot(2:10, distorsions, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of Clusters (K)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Curve daily")
#  from the graph K=5

# chose the stocks based on the clusters
# good cluster with low variance

# to control the validity of clusters we can use the Silhouette method
sil_score <- silhouette(kmeans_result$cluster, dist(summary_stats_nyse_daily))
plot(sil_score, col = summary_stats_nyse_daily$Cluster, main = "Silhouette Plot daily")
sil_score

# Clusters 3 and 4 are more robust, consistent, and have higher scores.
# This result confirms that the clusters identified by the model are well-separated.
# The focus can be placed on clusters 3 and 4 for further analysis, as they seem to contain the majority of well-defined data.


# Utilize the K-means algorithm_Monthly
# Let's do 5 clusters
returns_nyse_monthly2
# Annualized return
annualized_returns_monthly <- colMeans(returns_nyse_monthly2, na.rm = TRUE) * 12
annualized_returns_monthly
# Annualized volatility
annualized_volatility_monthly <- apply(returns_nyse_monthly2, 2, sd, na.rm = TRUE) * sqrt(12)
annualized_volatility_monthly
# Combine inside a data frame
summary_stats_nyse_monthly <- data.frame(
  Returns <- annualized_returns_monthly,
  Volatility <- annualized_volatility_monthly
)
summary_stats_nyse_monthly


kmeans_result_monthly <- kmeans(summary_stats_nyse_monthly, centers = 5)
kmeans_result_monthly
# Add the clusters to the data
summary_stats_nyse_monthly$Cluster <- as.factor(kmeans_result_monthly$cluster)
summary_stats_nyse_monthly
colnames(summary_stats_nyse_monthly) <- c("Returns", "Volatility","Cluster")
centers_monthly <- as.data.frame(kmeans_result_monthly$centers)
colnames(centers_monthly) <- c("Returns", "Volatility")
centers_monthly

ggplot(summary_stats_nyse_monthly, aes(x = Returns, y = Volatility, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_point(data = centers_monthly, 
             aes(x = Returns, y = Volatility), 
             size = 5, shape = 8, color = "black") +
  labs(title = "K-Means Clustering monthly (K=5)",
       x = "Annualized Returns",
       y = "Annualized Volatility") +
  theme_minimal()


#Finding the optimal number of clusters for K-means: Elbow Method
#Calculate the sum of distortions for different values of K
distorsions <- sapply(2:10, function(k) {
  kmeans(summary_stats_nyse_monthly, centers = k)$tot.withinss
})

# Plot della curva
plot(2:10, distorsions, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of Clusters (K)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Curve monthly")
# from graph K=4 o K=5



# to control the validity of clusters we can use the Silhouette method
sil_score <- silhouette(kmeans_result_monthly$cluster, dist(summary_stats_nyse_monthly))
plot(sil_score, col = summary_stats_nyse_monthly$Cluster, main = "Silhouette Plot monthly")
sil_score


# choose the data

corr_matrix_nyse_daily
count_corr <- 0
limit <- 0
count_i<-c() # Vector to store row indices of low correlations
count_k <- c()  # Vector to store column indices of low correlations

# Iterate over the daily correlation matrix to find correlations <= 0
for (i in 1:nrow(corr_matrix_nyse_daily)) {
  for (k in 1:ncol(corr_matrix_nyse_daily)) {
    if (corr_matrix_nyse_daily[i,k]==0 | corr_matrix_nyse_daily[i,k]<0){
      # Append row and column indeces
      count_i<- c(count_i,i)
      count_k<- c(count_k,k)
      
      count_corr<-count_corr+1 # Increment 
    }
  }
}
count_corr
count_i
count_k
returns_nyse_daily2
abbreviation_vector <- abbreviation_vector_nyse
abbreviation_vector[count_i]
abbreviation_vector[count_k]
# Check the total length of the abbreviation vector to control the consistency
length(abbreviation_vector)

count_i
count_k
# which groups are they part of?
summary_stats_nyse_daily[count_i,]
summary_stats_nyse_daily[count_k,]

# repeat the same thing with monthly data and lower corr
# monthly
corr_matrix_nyse_monthly
count_corr_monthly <- 0
limit <- 0
count_i_monthly<-c()
count_k_monthly <- c()
for (i in 1:nrow(corr_matrix_nyse_monthly)) {
  for (k in 1:ncol(corr_matrix_nyse_monthly)) {
    if (corr_matrix_nyse_monthly[i,k]==(-0.3) | corr_matrix_nyse_monthly[i,k]<(-0.3)){
      count_i_monthly<- c(count_i_monthly,i)
      count_k_monthly<- c(count_k_monthly,k)
      
      count_corr_monthly<-count_corr_monthly+1
    }
  }
}
count_corr_monthly
count_i_monthly
count_k_monthly
returns_nyse_daily2
abbreviation_vector[count_i_monthly]
abbreviation_vector[count_k_monthly]

length(abbreviation_vector)




######monthly
# Define a sequence of thresholds for correlations (from -0.3 to 0 in steps of 0.05)
lim_seq_corr<-seq(from=-0.3,to=0,by=0.05)

# Initialize variables
stock_taken <- c() # Vector to store stocks that have already been analyzed
# Vectors to store row and column indices
count_i_monthly<-c()
count_k_monthly <- c()

# Iterate over the sequence of thresholds
for (j in lim_seq_corr) {
  # Iterate over the rows of the monthly correlation matrix
  for (i in 1:nrow(corr_matrix_nyse_monthly)) {
    # Iterate over the columns of the monthly correlation matrix
    for (k in 1:ncol(corr_matrix_nyse_monthly)) {
      # Check if the stock has not already been analyzed
      if (length(intersect(i,stock_taken))==0){
        # Check if the correlation meets the current threshold
      if (corr_matrix_nyse_monthly[i,k]==j | corr_matrix_nyse_monthly[i,k]<j){
        # Check if the stock belongs to Cluster 2 or Cluster 5
        if (summary_stats_nyse_monthly$Cluster[i]==2 || summary_stats_nyse_monthly$Cluster[i]==5){
        count_i_monthly<- c(count_i_monthly,i)
        count_k_monthly<- c(count_k_monthly,k)
        stock_taken <- c(stock_taken,i)  # Add the stock to the list of analyzed stocks
        count_corr_monthly<-count_corr_monthly+1
        }
      }
      }
    }
  }
  
}
# Output the current threshold being analyzed
j
stock_taken
# Output the row and column indices of low correlations
count_i_monthly
count_k_monthly
i
# Display the summary statistics for all stocks
summary_stats_nyse_monthly
# control clusters: Extract the cluster for the first stock
summary_stats_nyse_monthly$Cluster[1]
# Retrieve the clusters of the analyzed stocks
clusters<- c()
for (i in 1:length(stock_taken)) {
  clusters<- c(clusters,summary_stats_nyse_monthly$Cluster[stock_taken[i]])
}
clusters

# control correlation
corr_taken<-c()
for (i in 1:length(stock_taken)) {
  corr_taken<- c(corr_taken,corr_matrix_nyse_monthly[count_i_monthly[i],count_k_monthly[i]])
}
corr_taken


#### daily
# repeat the same thing
lim_seq_corr<-seq(from=-0.3,to=0,by=0.05)
corr_matrix_nyse_daily
stock_taken_daily <- c()
count_i_daily<-c()
count_k_daily<- c()
count_corr_daily<- 0
for (j in lim_seq_corr) {
  for (i in 1:nrow(corr_matrix_nyse_daily)) {
    for (k in 1:ncol(corr_matrix_nyse_daily)) {
      if (length(intersect(i,stock_taken_daily))==0){
        if (corr_matrix_nyse_daily[i,k]==j | corr_matrix_nyse_daily[i,k]<j){
          if (summary_stats_nyse_daily$Cluster[i]==2 || summary_stats_nyse_daily$Cluster[i]==5){
            count_i_daily<- c(count_i_daily,i)
            count_k_daily<- c(count_k_daily,k)
            stock_taken_daily <- c(stock_taken_daily,i)
            count_corr_daily<-count_corr_daily+1
          }
        }
      }
    }
  }
  
}
stock_taken_daily
count_i_daily
count_k_daily
abbreviation_vector[stock_taken_daily]
abbreviation_vector[stock_taken]
stock_taken
abbreviation_vector[count_i_monthly]
abbreviation_vector[count_k_monthly]
count_k_monthly




####  
# after some thoughts, we chose these stocks for nyse
stocks_taken_Nyse <- c(27,41,55,69,71,97,104,108,125,126,131)
length(stocks_taken_Nyse)  # Check the number of selected stocks
# Filter daily returns for the selected stocks
returns_chosen_nyse_daily2<-returns_nyse_daily2[,stocks_taken_Nyse]
returns_chosen_nyse_daily2

# Those are extra stocks for a backup portfolio
# We also tried to run the code with these stocks
stocks_taken_Nyse7 <- c(27,29,41,55,69,71,97,104,125,126)

# Compute the correlation matrix for the chosen daily returns
corr_matrix_nyse_daily_chosen <- cor(returns_chosen_nyse_daily2)
# Plot the correlation matrix for daily returns
corrplot(corr_matrix_nyse_daily_chosen, method = "color", title = "Correlation Matrix Daily Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# Filter monthly returns for the selected stocks
returns_chosen_nyse_monthly2<-returns_nyse_monthly2[,stocks_taken_Nyse]
# Compute the correlation matrix for the chosen monthly returns
corr_matrix_nyse_monthly_chosen <- cor(returns_chosen_nyse_monthly2)
# Plot the correlation matrix for monthly returns
corrplot(corr_matrix_nyse_monthly_chosen, method = "color", title = "Correlation Matrix Daily Nyse", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# Create the abbreviations for the selected stocks
abbreviation_vector_chosen_nyse <- abbreviation_vector_nyse[stocks_taken_Nyse]
abbreviation_vector_chosen_nyse
# Extract summary statistics for the selected stocks
summary_stats_nyse_daily[stocks_taken_Nyse,]
# Create a data frame with annualized returns and volatility for the selected stocks
results_annualized_nyse_daily <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  annualized_returns = summary_stats_nyse_daily[stocks_taken_Nyse,1],
  annualized_volatility = summary_stats_nyse_daily[stocks_taken_Nyse,2]
)
results_annualized_nyse_daily

# create a table of the results
results_annualized_nyse_daily %>%
  kbl(caption = "Annualized returns and volatility daily Nyse") %>%  # Add a caption
  kable_styling("striped", full_width = F) %>%
  column_spec(1:3, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# plot the behavior of the stocks-Nyse
# daily
nyse_daily_stocks_taken <-  nyse_daily[,stocks_taken_Nyse+1]
nyse_daily_stocks_taken
# +1 because we need to take into consideration the column with dates
vector_date <-nyse_daily$Date
vector_date
# change the name of the columns
abbreviation_vector_chosen_nyse <- abbreviation_vector[stocks_taken_Nyse]
abbreviation_vector_chosen_nyse
nyse_daily_stocks_taken <- cbind(nyse_daily_stocks_taken, vector_date)
colnames(nyse_daily_stocks_taken) <- c(abbreviation_vector_chosen_nyse,"Date")
nyse_daily_stocks_taken

# Reshape the data to long format for ggplot
returns_long <- melt(nyse_daily_stocks_taken, id.vars = "Date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.7) + # Add lines
  labs(title = "Daily price stocks chosen Nyse",
       x = "Date",
       y = "Daily Price",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", # Position the legend at the bottom 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))


# monthly
nyse_monthly_stocks_taken <-  nyse_monthly[,stocks_taken_Nyse+1]
nyse_monthly_stocks_taken
# +1 because we need to take into consideration the column with dates
vector_date <-nyse_monthly$Date
vector_date
# change the name of the columns
nyse_monthly_stocks_taken <- cbind(nyse_monthly_stocks_taken, vector_date)
colnames(nyse_monthly_stocks_taken) <- c(abbreviation_vector_chosen_nyse,"Date")
nyse_monthly_stocks_taken

# Reshape the data to long format for ggplot
returns_long <- melt(nyse_monthly_stocks_taken, id.vars = "Date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Monthly price stocks chosen Nyse",
       x = "Date",
       y = "Monthly Price",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))









#### Question 4 #########
# sample of 12 securities from Nasdaq dataset
# Do the same passages we did with nyse
# We'll stay with the same securities used for the var cov matrix and corr matrix
returns_NASDAQ_DAILY
# Annualized return
annualized_returns_Nasdaq_daily <- colMeans(returns_NASDAQ_DAILY, na.rm = TRUE) * 252
annualized_returns_Nasdaq_daily
# Annualized volatility
annualized_volatility_Nasdaq_daily <- apply(returns_NASDAQ_DAILY, 2, sd, na.rm = TRUE) * sqrt(252)
annualized_volatility_Nasdaq_daily
# Combine inside a data frame
summary_stats_nasdaq_daily <- data.frame(
  Returns <- annualized_returns_Nasdaq_daily,
  Volatility <- annualized_volatility_Nasdaq_daily
)

# Utilize the K-means algorithm
# Let's do 5 clusters
kmeans_result <- kmeans(summary_stats_nasdaq_daily, centers = 5)
kmeans_result
# Add the clusters to the data
summary_stats_nasdaq_daily$Cluster <- as.factor(kmeans_result$cluster)
summary_stats_nasdaq_daily
colnames(summary_stats_nasdaq_daily)<-c("Returns", "Volatility","Cluster")

centers_daily <- as.data.frame(kmeans_result$centers)
colnames(centers_daily) <- c("Returns", "Volatility")
centers_daily

ggplot(summary_stats_nasdaq_daily, aes(x = Returns, y = Volatility, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_point(data = centers_daily, 
             aes(x = Returns, y = Volatility), 
             size = 5, shape = 8, color = "black") +
  labs(title = "K-Means Clustering daily (K=5)",
       x = "Annualized Returns",
       y = "Annualized Volatility") +
  theme_minimal()


# Elbow method
distorsions <- sapply(2:10, function(k) {
  kmeans(summary_stats_nasdaq_daily, centers = k)$tot.withinss
})

# Plot 
plot(2:10, distorsions, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of Clusters (K)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Curve daily")
# K=4 or k=5


# to control the validity of clusters we can use the Silhouette method
sil_score <- silhouette(kmeans_result$cluster, dist(summary_stats_nasdaq_daily))
plot(sil_score, col = summary_stats_nasdaq_daily$Cluster, main = "Silhouette Plot daily")
sil_score



# Utilize the K-means algorithm_Monthly
# Let's do 5 clusters
returns_NASDAQ_MONTHLY
# Annualized return
annualized_returns_nasdaq_monthly <- colMeans(returns_NASDAQ_MONTHLY, na.rm = TRUE) * 12
annualized_returns_nasdaq_monthly
# Annualized volatility
annualized_volatility_nasdaq_monthly <- apply(returns_NASDAQ_MONTHLY, 2, sd, na.rm = TRUE) * sqrt(12)
annualized_volatility_nasdaq_monthly
# Combine inside a data frame
summary_stats_nasdaq_monthly <- data.frame(
  Stocks <- abbreviation_vector_nasdaq_daily,
  Returns <- annualized_returns_nasdaq_monthly,
  Volatility <- annualized_volatility_nasdaq_monthly
)
colnames(summary_stats_nasdaq_monthly) <- c("Stock","Returns","Volatility")
# create a table of the results
summary_stats_nasdaq_monthly %>%
  kbl(caption = "Annualized returns and volatility daily Nasdaq") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:3, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

kmeans_result_nasdaq_monthly <- kmeans(summary_stats_nasdaq_monthly[,2:3], centers = 5)
kmeans_result_nasdaq_monthly
# Add the clusters to the data
summary_stats_nasdaq_monthly$Cluster <- as.factor(kmeans_result_nasdaq_monthly$cluster)
summary_stats_nasdaq_monthly
colnames(summary_stats_nasdaq_monthly)<-c("Stock","Returns", "Volatility","Cluster")

centers_nasdaq_monthly <- as.data.frame(kmeans_result_nasdaq_monthly$centers)
colnames(centers_nasdaq_monthly) <- c("Returns", "Volatility")
centers_nasdaq_monthly

ggplot(summary_stats_nasdaq_monthly, aes(x = Returns, y = Volatility, color = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_point(data = centers_nasdaq_monthly, 
             aes(x = Returns, y = Volatility), 
             size = 5, shape = 8, color = "black") +
  labs(title = "K-Means Clustering monthly (K=5)",
       x = "Annualized Returns",
       y = "Annualized Volatility") +
  theme_minimal()


#Elbow method
distorsions <- sapply(2:10, function(k) {
  kmeans(summary_stats_nasdaq_monthly[,2:4], centers = k)$tot.withinss
})

# Plot 
plot(2:10, distorsions, type = "b", pch = 19, frame = FALSE,
     xlab = "Number of Clusters (K)", ylab = "Total Within-Cluster Sum of Squares",
     main = "Elbow Curve monthly")
# K=4 or K=5

# to control the validity of clusters we can use the Silhouette method
sil_score <- silhouette(kmeans_result_nasdaq_monthly$cluster, dist(summary_stats_nasdaq_monthly[,2:4]))
plot(sil_score, col = summary_stats_nasdaq_monthly$Cluster, main = "Silhouette Plot monthly")
sil_score

# Clusters 3 and 4 are more robust, consistent, and have higher scores.
# This result confirms that the clusters identified by the model are well-separated.
# The focus can be placed on clusters 3 and 4 for further analysis, as they seem to contain the majority of well-defined data.




# choose data

corr_matrix_nasdaq_daily
count_corr <- 0
limit <- 0
count_i<-c()
count_k <- c()
for (i in 1:nrow(corr_matrix_nasdaq_daily)) {
  for (k in 1:ncol(corr_matrix_nasdaq_daily)) {
    if (corr_matrix_nasdaq_daily[i,k]==0 | corr_matrix_nasdaq_daily[i,k]<0){
      count_i<- c(count_i,i)
      count_k<- c(count_k,k)
      
      count_corr<-count_corr+1
    }
  }
}
count_corr
count_i
count_k
returns_NASDAQ_DAILY
abbreviation_vector_nasdaq_daily[count_i]
abbreviation_vector_nasdaq_daily[count_k]

length(abbreviation_vector_nasdaq_daily)

count_i
count_k
# which group?
summary_stats_nasdaq_daily[count_i,]
summary_stats_nasdaq_daily[count_k,]


# monthly
corr_matrix_nasdaq_monthly
count_corr_monthly <- 0
limit <- 0
count_i_monthly<-c()
count_k_monthly <- c()
for (i in 1:nrow(corr_matrix_nasdaq_monthly)) {
  for (k in 1:ncol(corr_matrix_nasdaq_monthly)) {
    if (corr_matrix_nasdaq_monthly[i,k]==(-0.3) | corr_matrix_nasdaq_monthly[i,k]<(-0.3)){
      count_i_monthly<- c(count_i_monthly,i)
      count_k_monthly<- c(count_k_monthly,k)
      
      count_corr_monthly<-count_corr_monthly+1
    }
  }
}
count_corr_monthly
count_i_monthly
count_k_monthly
returns_NASDAQ_MONTHLY
abbreviation_vector_nasdaq_monthly[count_i_monthly]
abbreviation_vector_nasdaq_monthly[count_k_monthly]

length(abbreviation_vector_nasdaq_monthly)




######monthly
lim_seq_corr<-seq(from=-0.3,to=0,by=0.05)

stock_taken <- c()
count_i_monthly<-c()
count_k_monthly <- c()


for (j in lim_seq_corr) {
  for (i in 1:nrow(corr_matrix_nasdaq_monthly)) {
    for (k in 1:ncol(corr_matrix_nasdaq_monthly)) {
      if (length(intersect(i,stock_taken))==0){
        if (corr_matrix_nasdaq_monthly[i,k]==j | corr_matrix_nasdaq_monthly[i,k]<j){
          if (summary_stats_nasdaq_monthly$Cluster[i]==1 || summary_stats_nasdaq_monthly$Cluster[i]==2){
            count_i_monthly<- c(count_i_monthly,i)
            count_k_monthly<- c(count_k_monthly,k)
            stock_taken <- c(stock_taken,i)
            count_corr_monthly<-count_corr_monthly+1
          }
        }
      }
    }
  }
  
}
j
stock_taken
count_i_monthly
count_k_monthly
i
summary_stats_nasdaq_monthly
# control clusters 
summary_stats_nasdaq_monthly$Cluster[1]
clusters<- c()
for (i in 1:length(stock_taken)) {
  clusters<- c(clusters,summary_stats_nasdaq_monthly$Cluster[stock_taken[i]])
}
clusters

# control correlation
corr_taken<-c()
for (i in 1:length(stock_taken)) {
  corr_taken<- c(corr_taken,corr_matrix_nasdaq_monthly[count_i_monthly[i],count_k_monthly[i]])
}
corr_taken


#### daily
lim_seq_corr<-seq(from=-0.3,to=0,by=0.05)
corr_matrix_nasdaq_daily
stock_taken_daily <- c()
count_i_daily<-c()
count_k_daily<- c()
count_corr_daily<- 0
for (j in lim_seq_corr) {
  for (i in 1:nrow(corr_matrix_nasdaq_daily)) {
    for (k in 1:ncol(corr_matrix_nasdaq_daily)) {
      if (length(intersect(i,stock_taken_daily))==0){
        if (corr_matrix_nasdaq_daily[i,k]==j | corr_matrix_nasdaq_daily[i,k]<j){
          if (summary_stats_nasdaq_daily$Cluster[i]==1 || summary_stats_nasdaq_daily$Cluster[i]==4){
            count_i_daily<- c(count_i_daily,i)
            count_k_daily<- c(count_k_daily,k)
            stock_taken_daily <- c(stock_taken_daily,i)
            count_corr_daily<-count_corr_daily+1
          }
        }
      }
    }
  }
  
}
stock_taken_daily
count_i_daily
count_k_daily
abbreviation_vector_nasdaq_daily[stock_taken_daily]
abbreviation_vector_nasdaq_daily[stock_taken]
stock_taken
abbreviation_vector_nasdaq_daily[count_i_monthly]
abbreviation_vector_nasdaq_daily[count_k_monthly]
count_k_monthly

summary_stats_nasdaq_daily
summary_stats_nasdaq_monthly




####  
## Those are the stocks we chose for Nasdaq
stocks_taken_Nasdaq <- c(1,3,4,10,24,33,34,37,56,83)
# Check the number of stocks selected for Nasdaq
length(stocks_taken_Nasdaq)
# Filter daily returns for the selected Nasdaq stocks
returns_chosen_NASDAQ_DAILY <-returns_NASDAQ_DAILY[,stocks_taken_Nasdaq]
returns_chosen_NASDAQ_DAILY
# Compute the correlation matrix and plot it
corr_matrix_nasdaq_daily_chosen <- cor(returns_chosen_NASDAQ_DAILY)
corrplot(corr_matrix_nasdaq_daily_chosen, method = "color", title = "Correlation Matrix Daily Nasdaq", tl.cex = 0.25, tl.col = "black", mar = c(0, 0, 1, 0))
# Filter monthly returns for the selected Nasdaq stocks
returns_chosen_NASDAQ_MONTHLY<-returns_NASDAQ_MONTHLY[,stocks_taken_Nasdaq]
abbreviation_vector_chosen_nasdaq <- abbreviation_vector_nasdaq_daily[stocks_taken_Nasdaq]
abbreviation_vector_chosen_nasdaq
# Compute the correlation matrix for the selected monthly returns
corr_matrix_nasdaq_monthly_chosen <- cor(returns_chosen_NASDAQ_MONTHLY)
colnames(corr_matrix_nasdaq_monthly_chosen) <- abbreviation_vector_chosen_nasdaq
row.names(corr_matrix_nasdaq_monthly_chosen) <- abbreviation_vector_chosen_nasdaq
corrplot(corr_matrix_nasdaq_monthly_chosen, method = "color", title = "Correlation Matrix Monthly Nasdaq", tl.cex = 0.5, tl.col = "black", mar = c(0, 0, 1, 0))

# Display the selected stocks and their summary statistics
stocks_taken_Nasdaq
summary_stats_nasdaq_daily[stocks_taken_Nasdaq,]
# Create a data frame with annualized returns and volatility for the selected Nasdaq stocks
results_annualized_nasdaq_daily <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  annualized_returns = summary_stats_nasdaq_daily[stocks_taken_Nasdaq,1],
  annualized_volatility = summary_stats_nasdaq_daily[stocks_taken_Nasdaq,2]
)
results_annualized_nasdaq_daily

# create a table of the results
results_annualized_nasdaq_daily %>%
  kbl(caption = "Annualized returns and volatility daily Nasdaq") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:3, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# plot the behavior of the stocks-Nasdaq
# daily
nasdaq_daily_stocks_taken <-  NASDAQ_DAILY[,stocks_taken_Nasdaq+1]
# +1 because we need to take into consideration the column with dates
# now make again the right stocks of nasdaq
nasdaq_daily_stocks_taken
# Select specific columns to keep
# this part of the code is made to put together all the stocks taken for nasdaq
to_keep <- c(1:4)
nasdaq_daily_stocks_taken <- nasdaq_daily_stocks_taken[,to_keep]
nasdaq_daily_stocks_taken <- cbind(nasdaq_daily_stocks_taken, NASDAQ_DAILY[,stocks_taken_Nasdaq+2] )
nasdaq_daily_stocks_taken
to_keep <- c(1:4,9:12)
nasdaq_daily_stocks_taken <- nasdaq_daily_stocks_taken[,to_keep]
nasdaq_daily_stocks_taken
NASDAQ_DAILY[,59]
NASDAQ_DAILY[,89]
nasdaq_daily_stocks_taken <- cbind(nasdaq_daily_stocks_taken,NASDAQ_DAILY[,59],NASDAQ_DAILY[,89])
nasdaq_daily_stocks_taken
# change the name of the columns
colnames(nasdaq_daily_stocks_taken)<-abbreviation_vector_chosen_nasdaq
nasdaq_daily_stocks_taken
abbreviation_vector_chosen_nasdaq
# Extract the date vector
vector_date <-NASDAQ_DAILY$Date
vector_date
# Add the date column to the daily stock prices
nasdaq_daily_stocks_taken <- cbind(nasdaq_daily_stocks_taken, vector_date)
colnames(nasdaq_daily_stocks_taken) <- c(abbreviation_vector_chosen_nasdaq,"Date")
nasdaq_daily_stocks_taken

# Reshape the data to long format for ggplot
returns_long <- melt(nasdaq_daily_stocks_taken, id.vars = "Date")
returns_long
returns_long[,3] <- as.numeric(returns_long[,3])

# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.5) +
  labs(title = "Daily price stocks chosen Nyse",
       x = "Date",
       y = "Daily Price",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))

# monthly
# repeat the same identical steps
NASDAQ_MONTHLY
nasdaq_monthly_stocks_taken <-  NASDAQ_MONTHLY[,stocks_taken_Nasdaq+1]
nasdaq_monthly_stocks_taken
to_keep <- c(1:4)
nasdaq_monthly_stocks_taken <- nasdaq_monthly_stocks_taken[,to_keep]
nasdaq_monthly_stocks_taken <- cbind(nasdaq_monthly_stocks_taken, NASDAQ_MONTHLY[,stocks_taken_Nasdaq+2] )
nasdaq_monthly_stocks_taken
to_keep <- c(1:4,9:12)
nasdaq_monthly_stocks_taken <- nasdaq_monthly_stocks_taken[,to_keep]
nasdaq_monthly_stocks_taken
NASDAQ_MONTHLY[,59]
NASDAQ_MONTHLY[,89]
nasdaq_monthly_stocks_taken <- cbind(nasdaq_monthly_stocks_taken,NASDAQ_MONTHLY[,59],NASDAQ_MONTHLY[,89])
nasdaq_monthly_stocks_taken
# change the name of the columns
colnames(nasdaq_monthly_stocks_taken)<-abbreviation_vector_chosen_nasdaq
nasdaq_monthly_stocks_taken
abbreviation_vector_chosen_nasdaq
# +1 because we need to take into consideration the column with dates
vector_date <-NASDAQ_MONTHLY$Date
vector_date
# change the name of the columns
nasdaq_monthly_stocks_taken <- cbind(nasdaq_monthly_stocks_taken, vector_date)
colnames(nasdaq_monthly_stocks_taken) <- c(abbreviation_vector_chosen_nasdaq,"Date")
nasdaq_monthly_stocks_taken

# Reshape the data to long format for ggplot
returns_long <- melt(nasdaq_monthly_stocks_taken, id.vars = "Date")
returns_long
# plot with ggplot
ggplot(returns_long, aes(x = Date, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  labs(title = "Monthly price stocks chosen Nasdaq",
       x = "Date",
       y = "Monthly Price",
       color = "Stocks") +
  theme_minimal() +
  theme(legend.position = "bottom", 
        plot.title = element_text(hjust = 0.5))+
  guides(color = guide_legend(nrow = 2))



### QUESTION 7
# Daily
returns_nyse_daily2
abbreviation_vector
# Filter daily returns for the selected NYSE stocks
returns_chosen_nyse_daily2<-returns_nyse_daily2[,stocks_taken_Nyse]
returns_chosen_nyse_daily2
# Compute the covariance matrix for the selected daily returns
cov_matrix_chosen_nyse_daily <- cov(returns_chosen_nyse_daily2)
cov_matrix_chosen_nyse_daily
# Compute the inverse of the covariance matrix
inverse_cov_matrix_nyse_daily <- solve(cov_matrix_chosen_nyse_daily)
inverse_cov_matrix_nyse_daily
# Compute the mean returns for each stock
mu <- colMeans(returns_chosen_nyse_daily2)
returns_chosen_nyse_daily2
mu
# Define a vector of ones for weights calculation
ones<- rep(1, length(mu))
# Compute the numerator and denominator for weights
numerator <- inverse_cov_matrix_nyse_daily%*%mu
denominator <- as.numeric(t(ones) %*% inverse_cov_matrix_nyse_daily %*% mu)
denominator
# Calculate the portfolio weights
weights_assets <- numerator/denominator
weights_assets
# Verify the weights sum to 1
sum(weights_assets)

stocks_taken_Nyse
abbreviation_vector_chosen_nyse
# plot the results: Barplot of weights
weights_assets <- as.vector(weights_assets) # Convert weights to a vector
weights_assets
# create a barplot to show the weights
barplot(weights_assets,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "green",
        xlab = "Stocks",
        main = "weights asset daily nyse",
        ylim = c(min(weights_assets),max(weights_assets)),
        ylab = "Weight",
        las=2) # Rotate axis labels for better readability
abbreviation_vector_chosen_nyse

# Create a data frame of weights for the table
results_weight_nyse_daily <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = weights_assets
)
results_weight_nyse_daily

# create a table of the results
results_weight_nyse_daily %>%
  kbl(caption = "Weight assets daily Nyse") %>% # Add a caption
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>% # Bold columns with left border
  row_spec(0, background = "lightblue") # Highlight the header row

# Monthly
# repeat the same steps of before
returns_nyse_monthly2
abbreviation_vector
returns_chosen_nyse_monthly2<-returns_nyse_monthly2[,stocks_taken_Nyse]
returns_chosen_nyse_monthly2
cov_matrix_chosen_nyse_monthly <- cov(returns_chosen_nyse_monthly2)
cov_matrix_chosen_nyse_monthly
inverse_cov_matrix_nyse_monthly <- solve(cov_matrix_chosen_nyse_monthly)
inverse_cov_matrix_nyse_monthly
mu_nyse_monthly <- colMeans(returns_chosen_nyse_monthly2)
mu_nyse_monthly
ones<- rep(1, length(mu_nyse_monthly))
numerator <- inverse_cov_matrix_nyse_monthly%*%mu_nyse_monthly
denominator <- as.numeric(t(ones) %*% inverse_cov_matrix_nyse_monthly %*% mu_nyse_monthly)
denominator
weights_assets_nyse_monthly <- numerator/denominator
weights_assets_nyse_monthly
sum(weights_assets)

# plot the results
abbreviation_vector_chosen_nyse
weights_assets_nyse_monthly <- as.vector(weights_assets_nyse_monthly)
weights_assets_nyse_monthly
# create a barplot to show the weights
barplot(weights_assets_nyse_monthly,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "green",
        xlab = "Stocks",
        main = "weights asset monthly nyse",
        ylim = c(min(weights_assets_nyse_monthly),max(weights_assets_nyse_monthly)),
        ylab = "Weight",
        las=2)
abbreviation_vector_chosen_nyse

results_weight_nyse_monthly <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = weights_assets_nyse_monthly
)
results_weight_nyse_monthly

# create a table of the results
results_weight_nyse_monthly %>%
  kbl(caption = "Weight assets monthly Nyse") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")


### QUESTION 8
# In the same way we did with Nyse, compute the Mean Variance opt. port. allocation
# Daily
returns_NASDAQ_DAILY
abbreviation_vector_nasdaq_daily
returns_chosen_NASDAQ_DAILY<-returns_NASDAQ_DAILY[,stocks_taken_Nasdaq]
returns_chosen_NASDAQ_DAILY
cov_matrix_chosen_nasdaq_daily <- cov(returns_chosen_NASDAQ_DAILY)
cov_matrix_chosen_nasdaq_daily
inverse_cov_matrix_nasdaq_daily <- solve(cov_matrix_chosen_nasdaq_daily)
inverse_cov_matrix_nasdaq_daily
mu_nasaq_daily <- colMeans(returns_chosen_NASDAQ_DAILY)
returns_chosen_NASDAQ_DAILY
mu_nasaq_daily
ones<- rep(1, length(mu_nasaq_daily))
numerator <- inverse_cov_matrix_nasdaq_daily%*%mu_nasaq_daily
denominator <- as.numeric(t(ones) %*% inverse_cov_matrix_nasdaq_daily %*% mu_nasaq_daily)
denominator

weights_assets_nasdaq_daily <- numerator/denominator
weights_assets_nasdaq_daily
sum(weights_assets_nasdaq_daily)

stocks_taken_Nasdaq
abbreviation_vector_chosen_nasdaq
# plot the results
abbreviation_vector_chosen_nasdaq
weights_assets_nasdaq_daily <- as.vector(weights_assets_nasdaq_daily)
weights_assets_nasdaq_daily
# create a barplot to show the weights
barplot(weights_assets_nasdaq_daily,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "green",
        xlab = "Stocks",
        main = "weights asset daily nasdaq",
        ylim = c(min(weights_assets_nasdaq_daily),max(weights_assets_nasdaq_daily)),
        ylab = "Weight",
        las=2)
abbreviation_vector_chosen_nasdaq

results_weight_nasdaq_daily <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = weights_assets_nasdaq_daily
)
results_weight_nasdaq_daily

# create a table of the results
results_weight_nasdaq_daily %>%
  kbl(caption = "Weight assets daily Nasdaq") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# Monthly
returns_NASDAQ_MONTHLY
abbreviation_vector_nasdaq_monthly
returns_chosen_NASDAQ_MONTHLY<-returns_NASDAQ_MONTHLY[,stocks_taken_Nasdaq]
returns_chosen_NASDAQ_MONTHLY
cov_matrix_chosen_NASDAQ_MONTHLY <- cov(returns_chosen_NASDAQ_MONTHLY)
cov_matrix_chosen_NASDAQ_MONTHLY
inverse_cov_matrix_nasdaq_monthly <- solve(cov_matrix_chosen_NASDAQ_MONTHLY)
inverse_cov_matrix_nasdaq_monthly
mu_nasdaq_monthly <- colMeans(returns_chosen_NASDAQ_MONTHLY)
mu_nasdaq_monthly
ones<- rep(1, length(mu_nasdaq_monthly))
numerator <- inverse_cov_matrix_nasdaq_monthly%*%mu_nasdaq_monthly
denominator <- as.numeric(t(ones) %*% inverse_cov_matrix_nasdaq_monthly %*% mu_nasdaq_monthly)
denominator
numerator
weights_assets_nasdaq_monthly <- numerator/denominator
weights_assets_nasdaq_monthly
sum(weights_assets_nasdaq_monthly)

# plot the results
abbreviation_vector_chosen_nasdaq
weights_assets_nasdaq_monthly <- as.vector(weights_assets_nasdaq_monthly)
weights_assets_nasdaq_monthly
# create a barplot to show the weights
barplot(weights_assets_nasdaq_monthly,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "green",
        xlab = "Stocks",
        main = "weights asset monthly nasdaq",
        ylim = c(min(weights_assets_nasdaq_monthly),max(weights_assets_nasdaq_monthly)),
        ylab = "Weight",
        las=2)
abbreviation_vector_chosen_nasdaq

results_weight_nasdaq_monthly <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = weights_assets_nasdaq_monthly
)
results_weight_nasdaq_monthly

# create a table of the results
results_weight_nasdaq_monthly %>%
  kbl(caption = "Weight assets monthly Nasdaq") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")




# Question 10
# Daily
mu
# Define the constraints for daily weights: sum = 1 and w_i >= 0
constraint_nyse_daily <- cbind(1, diag(1, nrow = length(mu))) # Constraints matrix
constraint_nyse_daily
constraint_nyse_daily2 <- c(1, rep(0, length(mu))) # Constraints vector
constraint_nyse_daily2
# Solve the quadratic programming problem
solution <- solve.QP(cov_matrix_chosen_nyse_daily, mu, constraint_nyse_daily, constraint_nyse_daily2, meq = 1)
solution
# Extract the non-negative weights
weights_assets_not_negative <- solution$solution
weights_assets_not_negative
# create a barplot to show the weights
barplot(weights_assets_not_negative,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nyse",
        ylim = c(min(weights_assets_not_negative),max(weights_assets_not_negative)),
        ylab = "Weight",
        las=2)
# Create a data frame of the non-negative weights
results_weight_nyse_daily_nn <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = weights_assets_not_negative
)
results_weight_nyse_daily_nn

# create a table of the results
results_weight_nyse_daily_nn %>%
  kbl(caption = "Weight assets daily Nyse non-negativity") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# Monthly
# same steps of daily
mu_nyse_monthly
constraint_nyse_monthly <- cbind(1, diag(1, nrow = length(mu_nyse_monthly))) # Vincoli: somma = 1 e w_i >= 0
constraint_nyse_monthly
constraint_nyse_monthly2 <- c(1, rep(0, length(mu_nyse_monthly))) 
constraint_nyse_monthly2

solution_nyse_monthly <- solve.QP(cov_matrix_chosen_nyse_monthly, mu_nyse_monthly, constraint_nyse_monthly, constraint_nyse_monthly2, meq = 1)
solution_nyse_monthly
weights_assets_not_negative_monthly <- solution_nyse_monthly$solution
weights_assets_not_negative_monthly
# create a barplot to show the weights
barplot(weights_assets_not_negative_monthly,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nyse",
        ylim = c(min(weights_assets_not_negative_monthly),max(weights_assets_not_negative_monthly)),
        ylab = "Weight",
        las=2)



results_weight_nyse_monthly_nn <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = weights_assets_not_negative_monthly
)
results_weight_nyse_monthly_nn

# create a table of the results
results_weight_nyse_monthly_nn %>%
  kbl(caption = "Weight assets monthly Nyse non-negativity") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# Question 9
# follow the same procedure used with nyse
# Daily
mu_nasaq_daily
constraint_nasdaq_daily <- cbind(1, diag(1, nrow = length(mu_nasaq_daily))) # Constraints sum = 1 e w_i >= 0
constraint_nasdaq_daily
constraint_nasdaq_daily2 <- c(1, rep(0, length(mu_nasaq_daily))) 
constraint_nasdaq_daily2

solution <- solve.QP(cov_matrix_chosen_nasdaq_daily, mu_nasaq_daily, constraint_nasdaq_daily, constraint_nasdaq_daily2, meq = 1)
solution
weights_assets_not_negative_nasdaq_daily <- solution$solution
weights_assets_not_negative_nasdaq_daily
# create a barplot to show the weights
barplot(weights_assets_not_negative_nasdaq_daily,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nasdaq",
        ylim = c(min(weights_assets_not_negative_nasdaq_daily),max(weights_assets_not_negative_nasdaq_daily)),
        ylab = "Weight",
        las=2)

results_weight_nasdaq_daily_nn <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = weights_assets_not_negative_nasdaq_daily
)
results_weight_nasdaq_daily_nn

# create a table of the results
results_weight_nasdaq_daily_nn %>%
  kbl(caption = "Weight assets daily Nasdaq non-negativity") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# Monthly
mu_nasdaq_monthly
constraint_nasdaq_monthly <- cbind(1, diag(1, nrow = length(mu_nasdaq_monthly))) 
constraint_nasdaq_monthly
constraint_nasdaq_monthly2 <- c(1, rep(0, length(mu_nasdaq_monthly))) 
constraint_nasdaq_monthly2

solution_nasdaq_monthly <- solve.QP(cov_matrix_chosen_NASDAQ_MONTHLY, mu_nasdaq_monthly, constraint_nasdaq_monthly, constraint_nasdaq_monthly2, meq = 1)
solution_nasdaq_monthly
weights_assets_not_negative_nasdaq_monthly <- solution_nasdaq_monthly$solution
weights_assets_not_negative_nasdaq_monthly
# create a barplot to show the weights
barplot(weights_assets_not_negative_nasdaq_monthly,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nasdaq",
        ylim = c(min(weights_assets_not_negative_nasdaq_monthly),max(weights_assets_not_negative_nasdaq_monthly)),
        ylab = "Weight",
        las=2)



results_weight_nasdaq_monthly_nn <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = weights_assets_not_negative_nasdaq_monthly
)
results_weight_nasdaq_monthly_nn

# create a table of the results
results_weight_nasdaq_monthly_nn %>%
  kbl(caption = "Weight assets monthly Nasdaq non-negativity") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")




# Question 11
# daily
# Compute the mean return of the weighted portfolio
weights_assets_not_negative
mean_weighted_nyse_daily<-0
for (i in 1:length(weights_assets_not_negative)) {
  mean_weighted_nyse_daily <- mean_weighted_nyse_daily+weights_assets_not_negative[i]*mu[i]
}
mean_weighted_nyse_daily

#variance and standard deviation
cov_matrix_chosen_nyse_daily
weights_assets_not_negative
variance_daily_nyse_chosen <- t(weights_assets_not_negative)%*%cov_matrix_chosen_nyse_daily%*%weights_assets_not_negative
variance_daily_nyse_chosen # Display the portfolio variance
sd_daily_nyse_chosen <- sqrt(variance_daily_nyse_chosen)
sd_daily_nyse_chosen # Display the standard deviation

# kurtosis
returns_chosen_nyse_daily2
weights_assets_not_negative
returns_weighted_chosen_nyse_daily2 <- as.vector(returns_chosen_nyse_daily2%*%weights_assets_not_negative)
returns_weighted_chosen_nyse_daily2 # Display the weighted returns
kurtosis_weighted_nyse_daily <- kurtosis(returns_weighted_chosen_nyse_daily2)
kurtosis_weighted_nyse_daily # Display the kurtosis
# skewness
skewness_weighted_nyse_daily <- skewness(returns_weighted_chosen_nyse_daily2)
skewness_weighted_nyse_daily
# Compile the results into a data frame
results_optimal_portfolio_nyse_daily <- data.frame(
  Stock = "Optimal portfolio nyse daily",
  Mean = mean_weighted_nyse_daily,
  Variance = variance_daily_nyse_chosen,
  Standad_Deviation = sd_daily_nyse_chosen,
  Kurtosis = kurtosis_weighted_nyse_daily,
  Skewness = skewness_weighted_nyse_daily
)
results_optimal_portfolio_nyse_daily

# create a table of the results
results_optimal_portfolio_nyse_daily %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for optimal portfolio nyse daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")


# monthly 
# same steps of what we did for daily
# mean
weights_assets_not_negative_monthly
mean_weighted_nyse_monthly<-0
for (i in 1:length(weights_assets_not_negative_monthly)) {
  mean_weighted_nyse_monthly <- mean_weighted_nyse_monthly+weights_assets_not_negative_monthly[i]*mu_nyse_monthly[i]
}
mean_weighted_nyse_monthly

#variance and standard deviation
cov_matrix_chosen_nyse_monthly
weights_assets_not_negative_monthly
variance_monthly_nyse_chosen <- t(weights_assets_not_negative_monthly)%*%cov_matrix_chosen_nyse_monthly%*%weights_assets_not_negative_monthly
variance_monthly_nyse_chosen
sd_monthly_nyse_chosen <- sqrt(variance_monthly_nyse_chosen)
sd_monthly_nyse_chosen

# kurtosis
returns_chosen_nyse_monthly2
weights_assets_not_negative_monthly
returns_weighted_chosen_nyse_monthly2 <- as.vector(returns_chosen_nyse_monthly2%*%weights_assets_not_negative_monthly)
returns_weighted_chosen_nyse_monthly2
kurtosis_weighted_nyse_monthly <- kurtosis(returns_weighted_chosen_nyse_monthly2)
kurtosis_weighted_nyse_monthly
# skewness
skewness_weighted_nyse_monthly <- skewness(returns_weighted_chosen_nyse_monthly2)
skewness_weighted_nyse_monthly

results_optimal_portfolio_nyse_monthly <- data.frame(
  Stock = "Optimal portfolio nyse monthly",
  Mean = mean_weighted_nyse_monthly,
  Variance = variance_monthly_nyse_chosen,
  Standad_Deviation = sd_monthly_nyse_chosen,
  Kurtosis = kurtosis_weighted_nyse_monthly,
  Skewness = skewness_weighted_nyse_monthly
)
results_optimal_portfolio_nyse_monthly

# create a table of the results
results_optimal_portfolio_nyse_monthly %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for optimal portfolio nyse monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")





# Question 12
# daily
# follow question 11
# Compute the mean return of the weighted Nasdaq portfolio (daily)
weights_assets_not_negative_nasdaq_daily
mean_weighted_nasdaq_daily<-0
for (i in 1:length(weights_assets_not_negative_nasdaq_daily)) {
  mean_weighted_nasdaq_daily <- mean_weighted_nasdaq_daily+weights_assets_not_negative_nasdaq_daily[i]*mu_nasaq_daily[i]
}
mean_weighted_nasdaq_daily
mean_weighted_nasdaq_daily*252 # Annualized mean return

#variance and standard deviation
cov_matrix_chosen_nasdaq_daily
weights_assets_not_negative_nasdaq_daily
variance_daily_nasdaq_chosen <- t(weights_assets_not_negative_nasdaq_daily)%*%cov_matrix_chosen_nasdaq_daily%*%weights_assets_not_negative_nasdaq_daily
variance_daily_nasdaq_chosen
sd_daily_nasdaq_chosen <- sqrt(variance_daily_nasdaq_chosen)
sd_daily_nasdaq_chosen
sd_daily_nasdaq_chosen*sqrt(252) # Annualized standard deviation

# kurtosis
returns_chosen_NASDAQ_DAILY
weights_assets_not_negative_nasdaq_daily
returns_weighted_chosen_NASDAQ_DAILY <- as.vector(returns_chosen_NASDAQ_DAILY%*%weights_assets_not_negative_nasdaq_daily)
returns_weighted_chosen_NASDAQ_DAILY
kurtosis_weighted_nasdaq_daily <- kurtosis(returns_weighted_chosen_NASDAQ_DAILY)
kurtosis_weighted_nasdaq_daily
# skewness
skewness_weighted_nasdaq_daily <- skewness(returns_weighted_chosen_NASDAQ_DAILY)
skewness_weighted_nasdaq_daily

results_optimal_portfolio_nasdaq_daily <- data.frame(
  Stock = "Optimal portfolio nasdaq daily",
  Mean = mean_weighted_nasdaq_daily,
  Variance = variance_daily_nasdaq_chosen,
  Standad_Deviation = sd_daily_nasdaq_chosen,
  Kurtosis = kurtosis_weighted_nasdaq_daily,
  Skewness = skewness_weighted_nasdaq_daily
)
results_optimal_portfolio_nasdaq_daily

# create a table of the results
results_optimal_portfolio_nasdaq_daily %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for optimal portfolio nasdaq daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")


# monthly
# mean
weights_assets_not_negative_nasdaq_monthly
mean_weighted_nasdaq_monthly<-0
for (i in 1:length(weights_assets_not_negative_nasdaq_monthly)) {
  mean_weighted_nasdaq_monthly <- mean_weighted_nasdaq_monthly+weights_assets_not_negative_nasdaq_monthly[i]*mu_nasdaq_monthly[i]
}
mean_weighted_nasdaq_monthly
mean_weighted_nasdaq_monthly*12


#variance and standard deviation
cov_matrix_chosen_NASDAQ_MONTHLY
weights_assets_not_negative_nasdaq_monthly
variance_monthly_nasdaq_chosen <- t(weights_assets_not_negative_nasdaq_monthly)%*%cov_matrix_chosen_NASDAQ_MONTHLY%*%weights_assets_not_negative_nasdaq_monthly
variance_monthly_nasdaq_chosen
sd_monthly_nasdaq_chosen <- sqrt(variance_monthly_nasdaq_chosen)
sd_monthly_nasdaq_chosen
sd_monthly_nasdaq_chosen*sqrt(12)

# kurtosis
returns_chosen_NASDAQ_MONTHLY
weights_assets_not_negative_nasdaq_monthly
returns_weighted_chosen_NASDAQ_MONTHLY <- as.vector(returns_chosen_NASDAQ_MONTHLY%*%weights_assets_not_negative_nasdaq_monthly)
returns_weighted_chosen_NASDAQ_MONTHLY
kurtosis_weighted_nasdaq_monthly <- kurtosis(returns_weighted_chosen_NASDAQ_MONTHLY)
kurtosis_weighted_nasdaq_monthly
# skewness
skewness_weighted_nasdaq_monthly <- skewness(returns_weighted_chosen_NASDAQ_MONTHLY)
skewness_weighted_nasdaq_monthly

results_optimal_portfolio_nasdaq_monthly <- data.frame(
  Stock = "Optimal portfolio nyse monthly",
  Mean = mean_weighted_nasdaq_monthly,
  Variance = variance_monthly_nasdaq_chosen,
  Standad_Deviation = sd_monthly_nasdaq_chosen,
  Kurtosis = kurtosis_weighted_nasdaq_monthly,
  Skewness = skewness_weighted_nasdaq_monthly
)
results_optimal_portfolio_nasdaq_monthly

# create a table of the results
results_optimal_portfolio_nasdaq_monthly %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for optimal portfolio nasdaq monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")




# QUESTION 14
# Efficient Frontier Function with Non-Negativity Constraints
efficient_frontier_nn <- function(returns) {
  # compute returns and covariance matrix
  mean_returns <- colMeans(returns)
  cov_matrix <- cov(returns)
  # Add a small value to the diagonal of the covariance matrix for numerical stability
  diag(cov_matrix) <- diag(cov_matrix) + 1e-6
  n_assets <- ncol(returns)
  # Initialize constraints
  ones <- rep(1, n_assets)
  
  # Target returns
  min_return <- min(mean_returns)
  max_return <- max(mean_returns)
  target_returns <- seq(min_return, max_return, length.out = 100)
  
  # Save risk and weights
  risks <- numeric(length(target_returns))
  weights <- matrix(0, nrow = length(target_returns), ncol = n_assets)
  
  # Optimization of target returns
  for (i in seq_along(target_returns)) {
    Dmat <- 2 * cov_matrix
    dvec <- rep(0, n_assets)
    Amat <- cbind(ones, mean_returns, diag(n_assets)) # Constraints matrix
    bvec <- c(1, target_returns[i], rep(0, n_assets)) # Constraints vector
    meq <- 2   # Equality constraints: sum(weights) = 1 and return = target_returns[i]
    
    # solution of the quadratic problem
    result <- tryCatch(
      solve.QP(Dmat, dvec, Amat, bvec, meq),
      error = function(e) NULL  # In case of errors
    )
    # Store results if the optimization is successful
    if (!is.null(result)) {
      risks[i] <- sqrt(result$value)
      weights[i, ] <- result$solution
    } else {
      risks[i] <- NA
      weights[i, ] <- NA
    }
  }
  
  # Remove the solutions that are not valid
  valid <- !is.na(risks)
  risks <- risks[valid]
  target_returns <- target_returns[valid]
  weights <- weights[valid, ]
  
  # Risk, returns and weights together for the efficient frontier
  frontier <- tibble(
    Risk = risks,
    Return = target_returns,
    Weights = split(weights, row(weights))
  )
  
  # Filter only the efficient portfolios
  frontier <- frontier %>%
    arrange(Risk) %>%
    filter(Return == cummax(Return))  
  
  return(frontier)
}

# Compute the efficient frontier with constraints
frontier_monthly_rn <- efficient_frontier_nn(returns_chosen_nyse_monthly2)
# put together expected returns, standard deviation and the names of the stocks 
sd_chosen_monthly_nyse_av <- sd_nyse_monthly[stocks_taken_Nyse]
sd_chosen_monthly_nyse_av
points_data <- data.frame(
  Return = mu_nyse_monthly, 
  Risk = sd_chosen_monthly_nyse_av,             
  Name = abbreviation_vector_chosen_nyse        
)
points_data
# plot it
ggplot(frontier_monthly_rn, aes(x = Risk, y = Return)) +
  geom_line(color = "black", linewidth = 1) +   # Efficient frontier
  geom_point(data = points_data, aes(x = Risk, y = Return), color = "red", size = 3) +  # Points of stocks
  geom_text(data = points_data, aes(x = Risk, y = Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3, color = "black") +  # Names of stocks
  annotate("point", x = sd_monthly_nyse_chosen, y = mean_weighted_nyse_monthly, 
           color = "green", size = 3) +  # Optimal portfolio
  labs(
    title = "Efficient Frontier",
    x = " Standard deviation",
    y = "Expected returns"
  ) +
  theme_minimal()

# daily
# Compute the standard deviations of selected stocks (daily)
sd_chosen_daily_nyse_av <- sd_nyse_daily[stocks_taken_Nyse]
# Compute the efficient frontier for daily returns
frontier_monthly_rn <- efficient_frontier_nn(returns_chosen_nyse_daily2)
# Create a data frame for the selected stocks
points_data_chosen_nyse_daily <- data.frame(
  Return = mu,  # Mean daily returns of selected stocks
  Risk = sd_chosen_daily_nyse_av,   # Standard deviation            
  Name = abbreviation_vector_chosen_nyse        
)
points_data_chosen_nyse_daily
# Plot the efficient frontier with stock points and optimal portfolio
ggplot(frontier_monthly_rn, aes(x = Risk, y = Return)) +
  geom_line(color = "black", size = 1) +  
  geom_point(data = points_data_chosen_nyse_daily, aes(x = Risk, y = Return), color = "red", size = 3) +  # Points of stocks
  geom_text(data = points_data_chosen_nyse_daily, aes(x = Risk, y = Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3, color = "black") +  # Names of stocks
  annotate("point", x = sd_daily_nyse_chosen, y = mean_weighted_nyse_daily, 
           color = "green", size = 3) +  # Optimal portfolio
  labs(
    title = "Efficient Frontier",
    x = " Standard deviation",
    y = "Expected returns"
  ) +
  theme_minimal()

# QUESTION 13
# repeat the same passages of the last question
# nasdaq daily
frontier_monthly_rn <- efficient_frontier_nn(returns_chosen_NASDAQ_DAILY)
var_chosen_daily_nasdaq_av <- diag(cov_matrix_chosen_nasdaq_daily)
var_chosen_daily_nasdaq_av
sd_chosen_daily_nasdaq_av <- sqrt(var_chosen_daily_nasdaq_av)
sd_chosen_daily_nasdaq_av
points_data_chosen_nasdaq_daily <- data.frame(
  Return = mu_nasaq_daily, 
  Risk = sd_chosen_daily_nasdaq_av,              
  Name = abbreviation_vector_chosen_nasdaq        
)
points_data_chosen_nasdaq_daily
ggplot(frontier_monthly_rn, aes(x = Risk, y = Return)) +
  geom_line(color = "black", size = 1) +  
  geom_point(data = points_data_chosen_nasdaq_daily, aes(x = Risk, y = Return), color = "red", size = 3) +  # Points of stocks
  geom_text(data = points_data_chosen_nasdaq_daily, aes(x = Risk, y = Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3, color = "black") +  # Names of stocks
  annotate("point", x = sd_daily_nasdaq_chosen, y = mean_weighted_nasdaq_daily, 
           color = "green", size = 3) +  # Optimal portfolio
  labs(
    title = "Efficient Frontier",
    x = " Standard deviation",
    y = "Expected returns"
  ) +
  theme_minimal()


# nasdaq monthly
frontier_monthly_rn <- efficient_frontier_nn(returns_chosen_NASDAQ_MONTHLY)
var_chosen_monthly_nasdaq_av <- diag(cov_matrix_chosen_NASDAQ_MONTHLY)
var_chosen_monthly_nasdaq_av
sd_chosen_monthly_nasdaq_av <- sqrt(var_chosen_monthly_nasdaq_av)
sd_chosen_monthly_nasdaq_av
points_data_chosen_nasdaq_monthly <- data.frame(
  Return = mu_nasdaq_monthly, 
  Risk = sd_chosen_monthly_nasdaq_av,              
  Name = abbreviation_vector_chosen_nasdaq        
)
points_data_chosen_nasdaq_monthly
sd_monthly_nasdaq_chosen
mean_weighted_nasdaq_monthly
ggplot(frontier_monthly_rn, aes(x = Risk, y = Return)) +
  geom_line(color = "black", size = 1) +  
  geom_point(data = points_data_chosen_nasdaq_monthly, aes(x = Risk, y = Return), color = "red", size = 3) +  # Points of stocks
  geom_text(data = points_data_chosen_nasdaq_monthly, aes(x = Risk, y = Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3, color = "black") +  # Names of stocks
  annotate("point", x = sd_monthly_nasdaq_chosen, y = mean_weighted_nasdaq_monthly, 
           color = "green", size = 3) +  # Optimal portfolio
  labs(
    title = "Efficient Frontier",
    x = " Standard deviation",
    y = "Expected returns"
  ) +
  theme_minimal()




##  QUESTION 15
Index_daily 
Index_monthly

# Index Daily
# clen the data
Index_daily
Index_daily <- Index_daily[-c(1, 2), ]  # Remove the first two rows
Index_daily <- Index_daily[,-c(4:6)] # Remove unnecessary columns
# Rename the first and fourth columns
names(Index_daily)[1] <- "DateSP500" 
names(Index_daily)[4] <- "DateNasdaq" 

# Convert date columns to Date format
Index_daily$DateSP500 <- as.Date(Index_daily$DateSP500) 
Index_daily$DateNasdaq <- as.Date(Index_daily$DateNasdaq) 
# Convert index values to numeric
Index_daily$`S&P 500 COMPOSITE - PRICE INDEX`<- as.numeric(Index_daily$`S&P 500 COMPOSITE - PRICE INDEX`)
Index_daily$`S&P 500 COMPOSITE - TOT RETURN IND`<- as.numeric(Index_daily$`S&P 500 COMPOSITE - TOT RETURN IND`)
Index_daily$`NASDAQ COMPOSITE - PRICE INDEX` <- as.numeric(Index_daily$`NASDAQ COMPOSITE - PRICE INDEX`)
Index_daily$`NASDAQ COMPOSITE - TOT RETURN IND`<- as.numeric(Index_daily$`NASDAQ COMPOSITE - TOT RETURN IND`)
Index_daily
# Extract SP500 data as a matrix
Index_daily_data_SP500 <- as.matrix(Index_daily[,2:3])
Index_daily_data_SP500
Index_daily_data_SP500 <- apply(Index_daily_data_SP500, 2, function(x) as.numeric(trimws(x)))
Index_daily_data_SP500
any(is.na(Index_daily_data_SP500))
sum(is.na(Index_daily_data_SP500))
# there are NAs because the last 5 rows
# I'll remove them
Index_daily_data_SP500 <- Index_daily_data_SP500[-((nrow(Index_daily_data_SP500) - 4):nrow(Index_daily_data_SP500)), ] 


# returns
returns_Index_daily_SP500 <- matrix(data = NA, nrow = nrow(Index_daily_data_SP500),ncol = ncol(Index_daily_data_SP500))
for (k in 1:ncol(Index_daily_data_SP500)) {
  for (i in 2:nrow(Index_daily_data_SP500)) {
    if (!is.na(Index_daily_data_SP500[i,k]) && !is.na(Index_daily_data_SP500[i-1,k])){
      returns_Index_daily_SP500[i,k]<- (Index_daily_data_SP500[i,k]-Index_daily_data_SP500[i-1,k])/Index_daily_data_SP500[i-1,k]}
  }
}

returns_Index_daily_SP500
head(returns_Index_daily_SP500)
returns_Index_daily_SP500 <- returns_Index_daily_SP500[-1,]
returns_Index_daily_SP500

# compute the statistics
# means
means_Index_daily_SP500 <- apply(returns_Index_daily_SP500,2,function(x) mean(x, na.rm = TRUE))
means_Index_daily_SP500

# compute the standard deviation
sd_Index_daily_SP500 <- apply(returns_Index_daily_SP500,2,function(x) sd(x, na.rm = TRUE))
sd_Index_daily_SP500

# compute the variance
var_Index_daily_SP500 <- apply(returns_Index_daily_SP500,2,function(x) var(x, na.rm = TRUE))
var_Index_daily_SP500

# compute the skewness
skewness_Index_daily_SP500 <- apply(returns_Index_daily_SP500,2,function(x) skewness(x, na.rm = TRUE))
skewness_Index_daily_SP500

# compute the kurtosis
kurtosis_Index_daily_SP500 <- apply(returns_Index_daily_SP500,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_Index_daily_SP500

Index_daily_base
abbreviation <- Index_daily_base[1, ]
abbreviation
abbreviation <- abbreviation[-1]
# Abbreviations for the SP500 data
abbreviation_vector_SP500 <- c("SP500 prices", "SP500 returns") 
abbreviation_vector_SP500

# put them together
results_Index_daily_SP500 <- data.frame(
  Stock = abbreviation_vector_SP500,
  Mean = means_Index_daily_SP500,
  Variance = var_Index_daily_SP500,
  Standad_Deviation = sd_Index_daily_SP500,
  Kurtosis = kurtosis_Index_daily_SP500,
  Skewness = skewness_Index_daily_SP500
)
results_Index_daily_SP500

# create a table of the results
results_Index_daily_SP500 %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Index SP500 daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# NASDAQ daily
# as before, clean the data
Index_daily_data_NASDAQ <- as.matrix(Index_daily[,5:6])
Index_daily_data_NASDAQ
Index_daily_data_NASDAQ <- apply(Index_daily_data_NASDAQ, 2, function(x) as.numeric(trimws(x)))
Index_daily_data_NASDAQ
any(is.na(Index_daily_data_NASDAQ))  # Check for NA values
sum(is.na(Index_daily_data_NASDAQ))


# returns
returns_Index_daily_NASDAQ <- matrix(data = NA, nrow = nrow(Index_daily_data_NASDAQ),ncol = ncol(Index_daily_data_NASDAQ))
for (k in 1:ncol(Index_daily_data_NASDAQ)) {
  for (i in 2:nrow(Index_daily_data_NASDAQ)) {
    if (!is.na(Index_daily_data_NASDAQ[i,k]) && !is.na(Index_daily_data_NASDAQ[i-1,k])){
      returns_Index_daily_NASDAQ[i,k]<- (Index_daily_data_NASDAQ[i,k]-Index_daily_data_NASDAQ[i-1,k])/Index_daily_data_NASDAQ[i-1,k]}
  }
}

returns_Index_daily_NASDAQ
head(returns_Index_daily_NASDAQ)
returns_Index_daily_NASDAQ <- returns_Index_daily_NASDAQ[-1,] # Remove first row
returns_Index_daily_NASDAQ

# Compute statistics
# means
means_Index_daily_NASDAQ <- apply(returns_Index_daily_NASDAQ,2,function(x) mean(x, na.rm = TRUE))
means_Index_daily_NASDAQ

# compute the standard deviation
sd_Index_daily_NASDAQ <- apply(returns_Index_daily_NASDAQ,2,function(x) sd(x, na.rm = TRUE))
sd_Index_daily_NASDAQ

# compute the variance
var_Index_daily_NASDAQ <- apply(returns_Index_daily_NASDAQ,2,function(x) var(x, na.rm = TRUE))
var_Index_daily_NASDAQ

# compute the skewness
skewness_Index_daily_NASDAQ <- apply(returns_Index_daily_NASDAQ,2,function(x) skewness(x, na.rm = TRUE))
skewness_Index_daily_NASDAQ

# compute the kurtosis
kurtosis_Index_daily_NASDAQ <- apply(returns_Index_daily_NASDAQ,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_Index_daily_NASDAQ

Index_daily_base
abbreviation <- Index_daily_base[1, ]
abbreviation
abbreviation <- abbreviation[-1]
# Abbreviations for NASDAQ data
abbreviation_vector_NASDAQ <- c("NASDAQ prices", "NASDAQ returns") 
abbreviation_vector_NASDAQ

# Compile results into a data frame
results_Index_daily_NASDAQ <- data.frame(
  Stock = abbreviation_vector_NASDAQ,
  Mean = means_Index_daily_NASDAQ,
  Variance = var_Index_daily_NASDAQ,
  Standad_Deviation = sd_Index_daily_NASDAQ,
  Kurtosis = kurtosis_Index_daily_NASDAQ,
  Skewness = skewness_Index_daily_NASDAQ
)
results_Index_daily_NASDAQ

# create a table of the results
results_Index_daily_NASDAQ %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Index NASDAQ daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# Index Monthly
# repeat the same steps of before
Index_monthly
Index_monthly <- Index_monthly[-c(1, 2), ] 
Index_monthly <- Index_monthly[,-c(4:6)] 
names(Index_monthly)[1] <- "DateSP500" 
names(Index_monthly)[4] <- "DateNasdaq" 

Index_monthly$DateSP500 <- as.Date(Index_monthly$DateSP500) 
Index_monthly$DateNasdaq <- as.Date(Index_monthly$DateNasdaq) 
Index_monthly$`S&P 500 COMPOSITE - PRICE INDEX`<- as.numeric(Index_monthly$`S&P 500 COMPOSITE - PRICE INDEX`)
Index_monthly$`S&P 500 COMPOSITE - TOT RETURN IND`<- as.numeric(Index_monthly$`S&P 500 COMPOSITE - TOT RETURN IND`)
Index_monthly$`NASDAQ COMPOSITE - PRICE INDEX` <- as.numeric(Index_monthly$`NASDAQ COMPOSITE - PRICE INDEX`)
Index_monthly$`NASDAQ COMPOSITE - TOT RETURN IND`<- as.numeric(Index_monthly$`NASDAQ COMPOSITE - TOT RETURN IND`)
Index_monthly
Index_monthly_data_SP500 <- as.matrix(Index_monthly[,2:3])
Index_monthly_data_SP500
Index_monthly_data_SP500 <- apply(Index_monthly_data_SP500, 2, function(x) as.numeric(trimws(x)))
Index_monthly_data_SP500
any(is.na(Index_monthly_data_SP500))
sum(is.na(Index_monthly_data_SP500))
# this time there are not NAs
Index_monthly_data_SP500

# returns
returns_Index_monthly_SP500 <- matrix(data = NA, nrow = nrow(Index_monthly_data_SP500),ncol = ncol(Index_monthly_data_SP500))
for (k in 1:ncol(Index_monthly_data_SP500)) {
  for (i in 2:nrow(Index_monthly_data_SP500)) {
    if (!is.na(Index_monthly_data_SP500[i,k]) && !is.na(Index_monthly_data_SP500[i-1,k])){
      returns_Index_monthly_SP500[i,k]<- (Index_monthly_data_SP500[i,k]-Index_monthly_data_SP500[i-1,k])/Index_monthly_data_SP500[i-1,k]}
  }
}

returns_Index_monthly_SP500
head(returns_Index_monthly_SP500)
returns_Index_monthly_SP500 <- returns_Index_monthly_SP500[-1,]
returns_Index_monthly_SP500

# means
means_Index_monthly_SP500 <- apply(returns_Index_monthly_SP500,2,function(x) mean(x, na.rm = TRUE))
means_Index_monthly_SP500

# compute the standard deviation
sd_Index_monthly_SP500 <- apply(returns_Index_monthly_SP500,2,function(x) sd(x, na.rm = TRUE))
sd_Index_monthly_SP500

# compute the variance
var_Index_monthly_SP500 <- apply(returns_Index_monthly_SP500,2,function(x) var(x, na.rm = TRUE))
var_Index_monthly_SP500

# compute the skewness
skewness_Index_monthly_SP500 <- apply(returns_Index_monthly_SP500,2,function(x) skewness(x, na.rm = TRUE))
skewness_Index_monthly_SP500

# compute the kurtosis
kurtosis_Index_monthly_SP500 <- apply(returns_Index_monthly_SP500,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_Index_monthly_SP500

Index_monthly_base
abbreviation <- Index_monthly_base[1, ]
abbreviation
abbreviation <- abbreviation[-1]
abbreviation_vector_SP500 <- c("SP500 prices", "SP500 returns") 
abbreviation_vector_SP500

results_Index_monthly_SP500 <- data.frame(
  Stock = abbreviation_vector_SP500,
  Mean = means_Index_monthly_SP500,
  Variance = var_Index_monthly_SP500,
  Standad_Deviation = sd_Index_monthly_SP500,
  Kurtosis = kurtosis_Index_monthly_SP500,
  Skewness = skewness_Index_monthly_SP500
)
results_Index_monthly_SP500

# create a table of the results
results_Index_monthly_SP500 %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Index SP500 monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")





# NASDAQ
Index_monthly_data_NASDAQ <- as.matrix(Index_monthly[,5:6])
Index_monthly_data_NASDAQ
Index_monthly_data_NASDAQ <- apply(Index_monthly_data_NASDAQ, 2, function(x) as.numeric(trimws(x)))
Index_monthly_data_NASDAQ
any(is.na(Index_monthly_data_NASDAQ))
sum(is.na(Index_monthly_data_NASDAQ))

# returns
returns_Index_monthly_NASDAQ <- matrix(data = NA, nrow = nrow(Index_monthly_data_NASDAQ),ncol = ncol(Index_monthly_data_NASDAQ))
for (k in 1:ncol(Index_monthly_data_NASDAQ)) {
  for (i in 2:nrow(Index_monthly_data_NASDAQ)) {
    if (!is.na(Index_monthly_data_NASDAQ[i,k]) && !is.na(Index_monthly_data_NASDAQ[i-1,k])){
      returns_Index_monthly_NASDAQ[i,k]<- (Index_monthly_data_NASDAQ[i,k]-Index_monthly_data_NASDAQ[i-1,k])/Index_monthly_data_NASDAQ[i-1,k]}
  }
}

returns_Index_monthly_NASDAQ
head(returns_Index_monthly_NASDAQ)
returns_Index_monthly_NASDAQ <- returns_Index_monthly_NASDAQ[-1,]
returns_Index_monthly_NASDAQ

# means
means_Index_monthly_NASDAQ <- apply(returns_Index_monthly_NASDAQ,2,function(x) mean(x, na.rm = TRUE))
means_Index_monthly_NASDAQ

# compute the standard deviation
sd_Index_monthly_NASDAQ <- apply(returns_Index_monthly_NASDAQ,2,function(x) sd(x, na.rm = TRUE))
sd_Index_monthly_NASDAQ

# compute the variance
var_Index_monthly_NASDAQ <- apply(returns_Index_monthly_NASDAQ,2,function(x) var(x, na.rm = TRUE))
var_Index_monthly_NASDAQ

# compute the skewness
skewness_Index_monthly_NASDAQ <- apply(returns_Index_monthly_NASDAQ,2,function(x) skewness(x, na.rm = TRUE))
skewness_Index_monthly_NASDAQ

# compute the kurtosis
kurtosis_Index_monthly_NASDAQ <- apply(returns_Index_monthly_NASDAQ,2,function(x) kurtosis(x, na.rm = TRUE))
kurtosis_Index_monthly_NASDAQ

Index_monthly_base
abbreviation <- Index_monthly_base[1, ]
abbreviation
abbreviation <- abbreviation[-1]
abbreviation_vector_NASDAQ <- c("NASDAQ prices", "NASDAQ returns") 
abbreviation_vector_NASDAQ

results_Index_monthly_NASDAQ <- data.frame(
  Stock = abbreviation_vector_NASDAQ,
  Mean = means_Index_monthly_NASDAQ,
  Variance = var_Index_monthly_NASDAQ,
  Standad_Deviation = sd_Index_monthly_NASDAQ,
  Kurtosis = kurtosis_Index_monthly_NASDAQ,
  Skewness = skewness_Index_monthly_NASDAQ
)
results_Index_monthly_NASDAQ

# create a table of the results
results_Index_monthly_NASDAQ %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for Index NASDAQ monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

#############################

# QUESTION 16
# Compute Beta for each stock of Nyse
# daily
returns_chosen_nyse_daily2
returns_Index_daily_SP500[,2]
var_Index_daily_SP500[2]
beta_values_nyse_daily <- apply(returns_chosen_nyse_daily2, 2, function(returns_chosen_nyse_daily2) cov(returns_chosen_nyse_daily2,returns_Index_daily_SP500[,2]) / var_Index_daily_SP500[2])
beta_values_nyse_daily  # Display beta values for individual stocks

# Beta portfolio
weights_assets_not_negative
beta_portfolio_nyse_daily <- sum(weights_assets_not_negative * beta_values_nyse_daily)
beta_portfolio_nyse_daily

# Compile results into a data frame (daily)
results_beta_nyse_daily <- data.frame(
  Stock = c(abbreviation_vector_chosen_nyse,"Optimal portfolio"), # Stock names
  Beta = c(beta_values_nyse_daily,beta_portfolio_nyse_daily) # Beta values
)
results_beta_nyse_daily

# create a table of the results
results_beta_nyse_daily %>%
  kbl(caption = "Beta for securities and portfolio") %>%
  kable_styling("striped", full_width = F) %>% # Apply striped style with fixed width
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue") %>%  ## Highlight the header row
  row_spec(nrow(results_beta_nyse_daily), background = "lightgreen")


# monthly
# Check if there is the same number of rows between returns and SP500 data (monthly)
nrow(returns_chosen_nyse_monthly2)
nrow(returns_Index_monthly_SP500)
returns_chosen_nyse_monthly2
returns_Index_monthly_SP500[,2]
var_Index_monthly_SP500[2]
# Calculate beta values for each NYSE stock (monthly)
beta_values_nyse_monthly <- apply(returns_chosen_nyse_monthly2, 2, function(returns_chosen_nyse_monthly2) cov(returns_chosen_nyse_monthly2,returns_Index_monthly_SP500[,2]) / var_Index_monthly_SP500[2])
beta_values_nyse_monthly

# Beta portfolio
weights_assets_not_negative_monthly
beta_portfolio_nyse_monthly <- sum(weights_assets_not_negative_monthly * beta_values_nyse_monthly)
beta_portfolio_nyse_monthly

results_beta_nyse_monthly <- data.frame(
  Stock = c(abbreviation_vector_chosen_nyse,"Optimal portfolio"),
  Beta = c(beta_values_nyse_monthly,beta_portfolio_nyse_monthly)
)
results_beta_nyse_monthly

# create a table of the results
results_beta_nyse_monthly %>%
  kbl(caption = "Beta for securities and portfolio") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue") %>%  # Evidenzia l'intestazione
  row_spec(nrow(results_beta_nyse_daily), background = "lightgreen")



# QUESTION 17
# Compute Beta for each stock of Nasdaq (again we repeat the steps of the last question)
# daily
returns_chosen_NASDAQ_DAILY
nrow(returns_Index_daily_NASDAQ)
nrow(returns_chosen_NASDAQ_DAILY)
# in order to compute the next operations, the number of rows must be equal
returns_Index_daily_NASDAQ <- returns_Index_daily_NASDAQ[1:(nrow(returns_Index_daily_NASDAQ) - 5),]
returns_Index_daily_NASDAQ
var_Index_daily_NASDAQ[2]
cov(returns_chosen_NASDAQ_DAILY,returns_Index_daily_NASDAQ[,2])
returns_Index_daily_NASDAQ[2]
beta_values_nasdaq_daily <- apply(returns_chosen_NASDAQ_DAILY, 2, function(returns_chosen_NASDAQ_DAILY) cov(returns_chosen_NASDAQ_DAILY,returns_Index_daily_NASDAQ[,2]) / var_Index_daily_NASDAQ[2])
beta_values_nasdaq_daily

# Beta portfolio
weights_assets_not_negative_nasdaq_daily
beta_portfolio_nasdaq_daily <- sum(weights_assets_not_negative_nasdaq_daily * beta_values_nasdaq_daily)
beta_portfolio_nasdaq_daily

# Compile results into a data frame
results_beta_nasdaq_daily <- data.frame(
  Stock = c(abbreviation_vector_chosen_nasdaq,"Optimal portfolio"),
  Beta = c(beta_values_nasdaq_daily,beta_portfolio_nasdaq_daily)
)
results_beta_nasdaq_daily

# create a table of the results
results_beta_nasdaq_daily %>%
  kbl(caption = "Beta for securities and portfolio") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue") %>%  
  row_spec(nrow(results_beta_nasdaq_daily), background = "lightgreen")


# monthly
nrow(returns_chosen_NASDAQ_MONTHLY)
nrow(returns_Index_monthly_NASDAQ)
returns_chosen_NASDAQ_MONTHLY
returns_Index_monthly_NASDAQ
returns_Index_monthly_NASDAQ[,2]
var_Index_monthly_NASDAQ[2]
beta_values_nasdaq_monthly <- apply(returns_chosen_NASDAQ_MONTHLY, 2, function(returns_chosen_NASDAQ_MONTHLY) cov(returns_chosen_NASDAQ_MONTHLY,returns_Index_monthly_NASDAQ[,2]) / var_Index_monthly_NASDAQ[2])
beta_values_nasdaq_monthly

# Beta portfolio
weights_assets_not_negative_nasdaq_monthly
beta_portfolio_nasdaq_monthly <- sum(weights_assets_not_negative_nasdaq_monthly * beta_values_nasdaq_monthly)
beta_portfolio_nasdaq_monthly

results_beta_nasdaq_monthly <- data.frame(
  Stock = c(abbreviation_vector_chosen_nasdaq,"Optimal portfolio"),
  Beta = c(beta_values_nasdaq_monthly,beta_portfolio_nasdaq_monthly)
)
results_beta_nasdaq_monthly

# create a table of the results
results_beta_nasdaq_monthly %>%
  kbl(caption = "Beta for securities and portfolio") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue") %>%  
  row_spec(nrow(results_beta_nasdaq_monthly), background = "lightgreen")






# QUESTION 18
# daily
# Daily Risk-Free Rate
Risk_free_rate <- 0.02 
Risk_free_rate_daily <- Risk_free_rate/252
Risk_free_rate_daily
means_Index_daily_SP500[2] # Mean return of the SP500 index (daily)

# 1. Calculate expected returns for each security
SML_nyse_daily <- Risk_free_rate_daily + beta_values_nyse_daily * (means_Index_daily_SP500[2] - Risk_free_rate_daily)
SML_nyse_daily
# 2. Calculate expected return for the portfolio
SML_nyse_daily_portfolio <- Risk_free_rate_daily + beta_portfolio_nyse_daily * (means_Index_daily_SP500[2] - Risk_free_rate_daily)
SML_nyse_daily_portfolio

# 3. Create the Security Market Line data
sml_data <- data.frame(
  Beta = seq(0, max(beta_values_nyse_daily) + 0.5, length.out = 100),  # Beta da 0 a un valore leggermente superiore al massimo
  Expected_Return = Risk_free_rate_daily + seq(0, max(beta_values_nyse_daily) + 0.5, length.out = 100) * (means_Index_daily_SP500[2] - Risk_free_rate_daily)  # Calcola SML
)

abbreviation_vector_chosen_nyse
# 4. Create data frame for securities and portfolio
asset_data <- data.frame(
  Name = abbreviation_vector_chosen_nyse, # Security names
  Beta = beta_values_nyse_daily, # Security betas
  Expected_Return = SML_nyse_daily # Expected returns from SML
)

portfolio_data <- data.frame(
  Name = "Portfolio",  # Portfolio name
  Beta = beta_portfolio_nyse_daily, # Portfolio beta
  Expected_Return = SML_nyse_daily_portfolio # Portfolio expected return
)

# combine those data together
all_data <- rbind(asset_data, portfolio_data)

# Plot the SML with securities and portfolio
ggplot(sml_data, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  # Security Market Line
  geom_point(data = all_data, aes(x = Beta, y = Expected_Return, color = Name), size = 3) +  #  Security and portfolio points
  geom_text(data = all_data, aes(x = Beta, y = Expected_Return, label = Name), hjust = -0.2, vjust = -0.5, size = 3) +   # Security names
  labs(
    title = "Security Market Line (SML)",
    x = "Beta",
    y = "Expected return"
  ) +
  theme_minimal()

# extra stocks for the second portfolio
#stock_taken_Nyse <- c(27,29,41,55,69,71,97,104,125,126,131)
# a <- colMeans(returns_nyse_daily2[,stock_taken_Nyse])

# Plot the SML with observed returns
# Observed returns of selected securities
returns_chosen_daily_nyse_av <- colMeans(returns_chosen_nyse_daily2)
asset_data <- data.frame(
  Name = abbreviation_vector_chosen_nyse,
  Beta = beta_values_nyse_daily,
  Observed_Return = returns_chosen_daily_nyse_av
)

ggplot(sml_data, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  
  geom_point(data = asset_data, aes(x = Beta, y = Observed_Return), color = "darkblue", size = 3) + # Observed values 
  geom_text(data = asset_data, aes(x = Beta, y = Observed_Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "SML with observed values",
    x = "Beta",
    y = "Expected returns"
  ) +
  theme_minimal()

# monthly
# repeat the same steps
Risk_free_rate <- 0.02 
# monthly risk free rate
Risk_free_rate_monthly <- Risk_free_rate/12
Risk_free_rate_monthly
means_Index_monthly_SP500[2]

# 1.Calculate expected returns for each security
SML_nyse_monthly <- Risk_free_rate_monthly + beta_values_nyse_monthly * (means_Index_monthly_SP500[2] - Risk_free_rate_monthly)
SML_nyse_monthly
SML_nyse_monthly_portfolio <- Risk_free_rate_monthly + beta_portfolio_nyse_monthly * (means_Index_monthly_SP500[2] - Risk_free_rate_monthly)
SML_nyse_monthly_portfolio

sml_data_nyse_monthly <- data.frame(
  Beta = seq(0, max(beta_values_nyse_monthly) + 0.5, length.out = 100),  # Beta da 0 a un valore leggermente superiore al massimo
  Expected_Return = Risk_free_rate_monthly + seq(0, max(beta_values_nyse_monthly) + 0.5, length.out = 100) * (means_Index_monthly_SP500[2] - Risk_free_rate_monthly)  # Calcola SML
)

abbreviation_vector_chosen_nyse
# Dataframe
asset_data_nyse_monthly <- data.frame(
  Name = abbreviation_vector_chosen_nyse,  # Names of securities
  Beta = beta_values_nyse_monthly,
  Expected_Return = SML_nyse_monthly
)

portfolio_data_nyse_monthly <- data.frame(
  Name = "Portfolio",  # Name of portfolio
  Beta = beta_portfolio_nyse_monthly,
  Expected_Return = SML_nyse_monthly_portfolio
)
# combine them
all_data_nyse_monthly <- rbind(asset_data_nyse_monthly, portfolio_data_nyse_monthly)

# plot the graph
ggplot(sml_data_nyse_monthly, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  # Security Market Line
  geom_point(data = all_data_nyse_monthly, aes(x = Beta, y = Expected_Return, color = Name), size = 3) +  # Points
  geom_text(data = all_data_nyse_monthly, aes(x = Beta, y = Expected_Return, label = Name), hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "Security Market Line (SML)",
    x = "Beta",
    y = "Expected return"
  ) +
  theme_minimal()


# Plot the SML with observed returns
returns_chosen_monthly_nyse_av <- colMeans(returns_chosen_nyse_monthly2)
asset_data_nyse_monthly <- data.frame(
  Name = abbreviation_vector_chosen_nyse,
  Beta = beta_values_nyse_monthly,
  Observed_Return = returns_chosen_monthly_nyse_av
)

# plot
ggplot(sml_data_nyse_monthly, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  
  geom_point(data = asset_data_nyse_monthly, aes(x = Beta, y = Observed_Return), color = "darkblue", size = 3) +  
  geom_text(data = asset_data_nyse_monthly, aes(x = Beta, y = Observed_Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "SML with observed values",
    x = "Beta",
    y = "Expected returns"
  ) +
  theme_minimal()


# QUESTION 19
# repeat all the same steps with Nasdaq
# daily
Risk_free_rate <- 0.02 
Risk_free_rate_daily <- Risk_free_rate/252
Risk_free_rate_daily
means_Index_daily_NASDAQ[2]

# 1. Calculate expected returns for each security
SML_nasdaq_daily <- Risk_free_rate_daily + beta_values_nasdaq_daily * (means_Index_daily_NASDAQ[2] - Risk_free_rate_daily)
SML_nasdaq_daily
SML_nasdaq_daily_portfolio <- Risk_free_rate_daily + beta_portfolio_nasdaq_daily * (means_Index_daily_NASDAQ[2] - Risk_free_rate_daily)
SML_nasdaq_daily_portfolio

sml_data_nasdaq_daily <- data.frame(
  Beta = seq(0, max(beta_values_nasdaq_daily) + 0.5, length.out = 100),  # Beta da 0 a un valore leggermente superiore al massimo
  Expected_Return = Risk_free_rate_daily + seq(0, max(beta_values_nasdaq_daily) + 0.5, length.out = 100) * (means_Index_daily_NASDAQ[2] - Risk_free_rate_daily)  # Calcola SML
)

abbreviation_vector_chosen_nasdaq
# Dataframe
asset_data <- data.frame(
  Name = abbreviation_vector_chosen_nasdaq,  # Names of securities
  Beta = beta_values_nasdaq_daily,
  Expected_Return = SML_nasdaq_daily
)

portfolio_data <- data.frame(
  Name = "Portfolio",  # Nome del portafoglio
  Beta = beta_portfolio_nasdaq_daily,
  Expected_Return = SML_nasdaq_daily_portfolio
)

all_data_nasdaq_daily <- rbind(asset_data, portfolio_data)


ggplot(sml_data_nasdaq_daily, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  # Security Market Line
  geom_point(data = all_data_nasdaq_daily, aes(x = Beta, y = Expected_Return, color = Name), size = 3) +  # Points
  geom_text(data = all_data_nasdaq_daily, aes(x = Beta, y = Expected_Return, label = Name), hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "Security Market Line (SML)",
    x = "Beta",
    y = "Expected return"
  ) +
  theme_minimal()


mu_nasaq_daily
asset_data <- data.frame(
  Name = abbreviation_vector_chosen_nasdaq,
  Beta = beta_values_nasdaq_daily,
  Observed_Return = mu_nasaq_daily
)

ggplot(sml_data_nasdaq_daily, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  
  geom_point(data = asset_data, aes(x = Beta, y = Observed_Return), color = "darkblue", size = 3) +  
  geom_text(data = asset_data, aes(x = Beta, y = Observed_Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "SML with observed values",
    x = "Beta",
    y = "Expected returns"
  ) +
  theme_minimal()

# monthly
Risk_free_rate <- 0.02 
Risk_free_rate_monthly <- Risk_free_rate/12
Risk_free_rate_monthly
means_Index_monthly_NASDAQ[2]

# 1. Calculate expected returns for each security
SML_nasdaq_monthly <- Risk_free_rate_monthly + beta_values_nasdaq_monthly * (means_Index_monthly_NASDAQ[2] - Risk_free_rate_monthly)
SML_nasdaq_monthly
SML_nasdaq_monthly_portfolio <- Risk_free_rate_monthly + beta_portfolio_nasdaq_monthly * (means_Index_monthly_NASDAQ[2] - Risk_free_rate_monthly)
SML_nasdaq_monthly_portfolio

sml_data_nasdaq_monthly <- data.frame(
  Beta = seq(0, max(beta_values_nasdaq_monthly) + 0.5, length.out = 100),  # Beta da 0 a un valore leggermente superiore al massimo
  Expected_Return = Risk_free_rate_monthly + seq(0, max(beta_values_nasdaq_monthly) + 0.5, length.out = 100) * (means_Index_monthly_NASDAQ[2] - Risk_free_rate_monthly)  # Calcola SML
)

abbreviation_vector_chosen_nasdaq
# 5. Create the dataframe
asset_data_nasdaq_monthly <- data.frame(
  Name = abbreviation_vector_chosen_nasdaq,  # Names of securitiess
  Beta = beta_values_nasdaq_monthly,
  Expected_Return = SML_nasdaq_monthly
)

portfolio_data_nasdaq_monthly <- data.frame(
  Name = "Portfolio",  
  Beta = beta_portfolio_nasdaq_monthly,
  Expected_Return = SML_nasdaq_monthly_portfolio
)

all_data_nasdaq_monthly <- rbind(asset_data_nasdaq_monthly, portfolio_data_nasdaq_monthly)


ggplot(sml_data_nasdaq_monthly, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  # Security Market Line
  geom_point(data = all_data_nasdaq_monthly, aes(x = Beta, y = Expected_Return, color = Name), size = 3) +  # Points
  geom_text(data = all_data_nasdaq_monthly, aes(x = Beta, y = Expected_Return, label = Name), hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "Security Market Line (SML)",
    x = "Beta",
    y = "Expected return"
  ) +
  theme_minimal()


mu_nasdaq_monthly
asset_data_nasdaq_monthly <- data.frame(
  Name = abbreviation_vector_chosen_nasdaq,
  Beta = beta_values_nasdaq_monthly,
  Observed_Return = mu_nasdaq_monthly
)

ggplot(sml_data_nasdaq_monthly, aes(x = Beta, y = Expected_Return)) +
  geom_line(color = "blue", size = 1) +  
  geom_point(data = asset_data_nasdaq_monthly, aes(x = Beta, y = Observed_Return), color = "darkblue", size = 3) +  
  geom_text(data = asset_data_nasdaq_monthly, aes(x = Beta, y = Observed_Return, label = Name), 
            hjust = -0.2, vjust = -0.5, size = 3) +  
  labs(
    title = "SML with observed values",
    x = "Beta",
    y = "Expected returns"
  ) +
  theme_minimal()




# QUESTION 20
# Black Littermann
# Nyse
# Matrix P

stocks_taken_Nyse

# Matrix P (views on selected stocks)
p1<-c(1,0,0,0,0,0,0,0,0,0,0)
p2<-c(0,-1,0,0,0,0,1,0,0,0,0)
p3<-c(0,0,1,0,0,0,0,0,0,0,0)
p4<-c(0,0,0,1,0,0,0,0,0,0,0)
p5<-c(0,0,0,0,1,0,0,0,0,0,0)
p6<-c(0,0,0,0,0,1,0,-1,0,0,0)
p7<-c(0,0,0,0,0,0,1,0,0,0,0)
p8<-c(0,0,0,0,0,0,0,0,1,0,0)
p9<-c(-0.5,0,0,-0.5,0,0,0,0,0,1,0)
p10<-c(0,0,0,1,0,0,0,0,0,0,-1)
P<- rbind(p1,p2,p3,p4,p5,p6,p7,p8,p9,p10)
P

# Vector q (expected returns for views)
q <- c(0.06, 0.03, 0.04, 0.04, -0.01, 0.01, 0.05, 0.05,0.01,0.01)
# result
print(P)
print(q)
q_nyse_monthly <- q/12
q_nyse_monthly
q_nyse_daily <- q/252
q_nyse_daily

## Monthly Black-Litterman Model

omega_nyse_monthly<- diag(P%*%cov_matrix_chosen_nyse_monthly%*%t(P)) # View uncertainties
omega_nyse_monthly
omega_matrix_nyse_monthly <- diag(omega_nyse_monthly)
omega_matrix_nyse_monthly

lambda <- 3 # Risk aversion coefficient
weights_assets_not_negative_monthly
returns_chosen_monthly_nyse_av
m_i <- returns_chosen_monthly_nyse_av/sum(returns_chosen_monthly_nyse_av) # Market implied returns
m_i

cov_matrix_chosen_nyse_monthly
p_i <- lambda*cov_matrix_chosen_nyse_monthly%*%m_i # Prior mean returns
p_i  

tau <- 0.025 # Scaling factor for uncertainty
tau

# Posterior mean and covariance
# part 1
mu_post1 <- solve(solve(tau*cov_matrix_chosen_nyse_monthly)+t(P)%*%solve(omega_matrix_nyse_monthly)%*%P)
mu_post1
# part 2
mu_post2 <- (solve(tau*cov_matrix_chosen_nyse_monthly)%*%p_i+t(P)%*%solve(omega_matrix_nyse_monthly)%*%q_nyse_monthly)
mu_post2
# both together
mu_post_nyse_monthly <- mu_post1%*%mu_post2
mu_post_nyse_monthly

cov_nyse_monthly_post <- cov_matrix_chosen_nyse_monthly+(solve(solve(tau*cov_matrix_chosen_nyse_monthly)+t(P)%*%solve(omega_matrix_nyse_monthly)%*%P)-cov_matrix_chosen_nyse_monthly)
cov_nyse_monthly_post

# Input data
mu_post_nyse_monthly
cov_nyse_monthly_post

# Optimization using solve.QP
Dmat <- cov_nyse_monthly_post                 # Adjusted covariance matrix
dvec <- rep(0, length(mu_post_nyse_monthly))  # Linear coefficient vector

# Costruzione della matrice dei vincoli
Amat <- cbind(
  rep(1, length(mu_post_nyse_monthly)),       # Sum of weights = 1
  diag(1, length(mu_post_nyse_monthly))      # Non-negativity constraints
)

# Constraints vector
bvec <- c(1, rep(0, length(mu_post_nyse_monthly))) 
# Number of equality constraints
meq <- 1                             

# Solution
result <- solve.QP(Dmat, dvec, Amat, bvec, meq)

# Optimal portfolio weights
w_optimal_nyse_monthly <- result$solution 
print(w_optimal_nyse_monthly)
# create a barplot to show the weights
barplot(w_optimal_nyse_monthly,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nyse BL",
        ylim = c(min(w_optimal_nyse_monthly),max(w_optimal_nyse_monthly)),
        ylab = "Weight",
        las=2)


# Compile results into a data frame
results_weight_nyse_monthly_nn_BL <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = w_optimal_nyse_monthly
)
results_weight_nyse_monthly_nn_BL

# create a table of the results
results_weight_nyse_monthly_nn_BL %>%
  kbl(caption = "Weight assets monthly Nyse non-negativity BL") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# daily
# repeat the same steps of monthly
#the views here are the same in both nyse daily and monthly (the same applies with Nasdaq)
# only the vector q will have scaled values regarding we are using months or days (q_nyse_daily; q_nyse_monthly)
omega_nyse_daily<- diag(P%*%cov_matrix_chosen_nyse_daily%*%t(P))
omega_nyse_daily
omega_matrix_nyse_daily <- diag(omega_nyse_daily)
omega_matrix_nyse_daily

lambda <- 3

returns_chosen_daily_nyse_av
m_i <- returns_chosen_daily_nyse_av/sum(returns_chosen_daily_nyse_av)
m_i

cov_matrix_chosen_nyse_daily
p_i <- lambda*cov_matrix_chosen_nyse_daily%*%m_i
p_i  

tau <- 0.025
tau

mu_post1 <- solve(solve(tau*cov_matrix_chosen_nyse_daily)+t(P)%*%solve(omega_matrix_nyse_daily)%*%P)
mu_post1
mu_post2 <- (solve(tau*cov_matrix_chosen_nyse_daily)%*%p_i+t(P)%*%solve(omega_matrix_nyse_daily)%*%q_nyse_daily)
mu_post2
mu_post_nyse_daily <- mu_post1%*%mu_post2
mu_post_nyse_daily

cov_nyse_daily_post <- cov_matrix_chosen_nyse_daily+(solve(solve(tau*cov_matrix_chosen_nyse_daily)+t(P)%*%solve(omega_matrix_nyse_daily)%*%P)-cov_matrix_chosen_nyse_daily)
cov_nyse_daily_post

# Input data
mu_post_nyse_daily
cov_nyse_daily_post

# Optimization 
Dmat <- cov_nyse_daily_post                 
dvec <- rep(0, length(mu_post_nyse_daily))  

# constraints
Amat <- cbind(
  rep(1, length(mu_post_nyse_daily)),       
  diag(1, length(mu_post_nyse_daily))       
)

# Constraints vector
bvec <- c(1, rep(0, length(mu_post_nyse_daily)))
# 1 equality constraint
meq <- 1  

result <- solve.QP(Dmat, dvec, Amat, bvec, meq)

# Optimal portfolio weights
w_optimal_nyse_daily <- result$solution 
print(w_optimal_nyse_daily)
# create a barplot to show the weights
barplot(w_optimal_nyse_daily,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nyse BL",
        ylim = c(min(w_optimal_nyse_daily),max(w_optimal_nyse_daily)),
        ylab = "Weight",
        las=2)


# Compile results into a data frame
results_weight_nyse_daily_nn_BL <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = w_optimal_nyse_daily
)
results_weight_nyse_daily_nn_BL

# create a table of the results
results_weight_nyse_daily_nn_BL %>%
  kbl(caption = "Weight assets daily Nyse non-negativity BL") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")




# QUESTION 21
# Black Littermann
# as question 20
# Nasdaq
# matrix P
stocks_taken_Nasdaq

p1<-c(1,0,0,0,0,0,0,0,0,0)
p2<-c(0,1,0,-1,0,0,0,0,0,0)
p3<-c(0,0,1,0,0,0,0,0,0,0)
p4<-c(0,0,0,0,1,0,0,0,0,0)
p5<-c(0,0,0,0,0,1,-1,0,0,0)
p6<-c(0,0,0,0,0,0,0,1,0,0)
p7<-c(0,0,0,0,0,1,0,0,-1,1)
P_nasdaq<- rbind(p1,p2,p3,p4,p5,p6,p7)
P_nasdaq
# Vector q
q_nasdaq <- c(0.08, 0.01, 0.06, 0.07, 0.03, 0.05, 0.02)
# result
print(P_nasdaq)
print(q_nasdaq)
q_nasdaq_monthly <- q_nasdaq/12
q_nasdaq_monthly
q_nasdaq_daily <- q_nasdaq/252
q_nasdaq_daily

cov_matrix_chosen_NASDAQ_MONTHLY
# monthly
omega_nasdaq_monthly<- diag(P_nasdaq%*%cov_matrix_chosen_NASDAQ_MONTHLY%*%t(P_nasdaq))
omega_nasdaq_monthly
omega_matrix_nasdaq_monthly <- diag(omega_nasdaq_monthly)
omega_matrix_nasdaq_monthly

lambda <- 3
weights_assets_not_negative_nasdaq_monthly
mu_nasdaq_monthly
m_i <- mu_nasdaq_monthly/sum(mu_nasdaq_monthly)
m_i

cov_matrix_chosen_NASDAQ_MONTHLY
p_i <- lambda*cov_matrix_chosen_NASDAQ_MONTHLY%*%m_i
p_i  

tau <- 0.025
tau

mu_post1 <- solve(solve(tau*cov_matrix_chosen_NASDAQ_MONTHLY)+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_monthly)%*%P_nasdaq)
mu_post1
mu_post2 <- (solve(tau*cov_matrix_chosen_NASDAQ_MONTHLY)%*%p_i+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_monthly)%*%q_nasdaq_monthly)
mu_post2
mu_post_nasdaq_monthly <- mu_post1%*%mu_post2
mu_post_nasdaq_monthly

cov_nasdaq_monthly_post <- cov_matrix_chosen_NASDAQ_MONTHLY+(solve(solve(tau*cov_matrix_chosen_NASDAQ_MONTHLY)+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_monthly)%*%P_nasdaq)-cov_matrix_chosen_NASDAQ_MONTHLY)
cov_nasdaq_monthly_post

# Input data
mu_post_nasdaq_monthly
cov_nasdaq_monthly_post

# Parameters (constraints)
Dmat <- cov_nasdaq_monthly_post                 
dvec <- rep(0, length(mu_post_nasdaq_monthly))  


Amat <- cbind(
  rep(1, length(mu_post_nasdaq_monthly)),       # Sum of weights = 1
  diag(1, length(mu_post_nasdaq_monthly))       # Non-negativity constraints
)

# Constraints vector
bvec <- c(1, rep(0, length(mu_post_nasdaq_monthly))) 
meq <- 1                            


result <- solve.QP(Dmat, dvec, Amat, bvec, meq)

# Optimal portfolio weights
w_optimal_nasdaq_monthly <- result$solution #optimal weights
print(w_optimal_nasdaq_monthly)
# create a barplot to show the weights
barplot(w_optimal_nasdaq_monthly,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nasdaq BL",
        ylim = c(min(w_optimal_nasdaq_monthly),max(w_optimal_nasdaq_monthly)),
        ylab = "Weight",
        las=2)


# dataframe to store the results
results_weight_nasdaq_monthly_nn_BL <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = w_optimal_nasdaq_monthly
)
results_weight_nasdaq_monthly_nn_BL

# create a table of the results
results_weight_nasdaq_monthly_nn_BL %>%
  kbl(caption = "Weight assets monthly Nasdaq non-negativity BL") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")



# daily
# as before
cov_matrix_chosen_nasdaq_daily
omega_nasdaq_daily<- diag(P_nasdaq%*%cov_matrix_chosen_nasdaq_daily%*%t(P_nasdaq))
omega_nasdaq_daily
omega_matrix_nasdaq_daily <- diag(omega_nasdaq_daily)
omega_matrix_nasdaq_daily

lambda <- 3
weights_assets_not_negative_nasdaq_daily
mu_nasaq_daily
m_i <- mu_nasaq_daily/sum(mu_nasaq_daily)
m_i

cov_matrix_chosen_nasdaq_daily
p_i <- lambda*cov_matrix_chosen_nasdaq_daily%*%m_i
p_i  

tau <- 0.025
tau

mu_post1 <- solve(solve(tau*cov_matrix_chosen_nasdaq_daily)+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_daily)%*%P_nasdaq)
mu_post1
mu_post2 <- (solve(tau*cov_matrix_chosen_nasdaq_daily)%*%p_i+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_daily)%*%q_nasdaq_daily)
mu_post2
mu_post_nasdaq_daily <- mu_post1%*%mu_post2
mu_post_nasdaq_daily

cov_nasdaq_daily_post <- cov_matrix_chosen_nasdaq_daily+(solve(solve(tau*cov_matrix_chosen_nasdaq_daily)+t(P_nasdaq)%*%solve(omega_matrix_nasdaq_daily)%*%P_nasdaq)-cov_matrix_chosen_nasdaq_daily)
cov_nasdaq_daily_post

# Input data
mu_post_nasdaq_daily
cov_nasdaq_daily_post

# optimization
Dmat <- cov_nasdaq_daily_post                 
dvec <- rep(0, length(mu_post_nasdaq_daily))  


Amat <- cbind(
  rep(1, length(mu_post_nasdaq_daily)),       
  diag(1, length(mu_post_nasdaq_daily))       
)

# Constraints
bvec <- c(1, rep(0, length(mu_post_nasdaq_daily))) 
meq <- 1                             


result <- solve.QP(Dmat, dvec, Amat, bvec, meq)

# Optimal weights
w_optimal_nasdaq_daily <- result$solution 
print(w_optimal_nasdaq_daily)
# create a barplot to show the weights
barplot(w_optimal_nasdaq_daily,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nasdaq BL",
        ylim = c(min(w_optimal_nasdaq_daily),max(w_optimal_nasdaq_daily)),
        ylab = "Weight",
        las=2)



results_weight_nasdaq_daily_nn_BL <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = w_optimal_nasdaq_daily
)
results_weight_nasdaq_daily_nn_BL

# create a table of the results
results_weight_nasdaq_daily_nn_BL %>%
  kbl(caption = "Weight assets daily Nasdaq non-negativity BL") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")












# just some notes on the bayesian model, unfortunately we didn't have time to neither test  it well, comment it or put it in the report 
{
## Pure Bayesian Model
# Input
returns_chosen_daily_nyse_av
mu
df_nyse_daily <- 10
cov_matrix_chosen_nyse_daily
returns_chosen_nyse_daily2
bar_y_nyse_daily <- 1/nrow(returns_chosen_nyse_daily2)
# for each day, the mean of the row of returns
mean_returns_daily_nyse <- c()
for (i in 1:nrow(returns_chosen_nyse_daily2)) {
  mean_returns_daily_nyse <- c(mean_returns_daily_nyse,mean(returns_chosen_nyse_daily2[i,]))
}
mean_returns_daily_nyse

#
str(bar_y_nyse_daily)
cov_y_nyse_daily1 <- 1/(nrow(returns_chosen_nyse_daily2))*(returns_chosen_nyse_daily2-bar_y_nyse_daily)%*%t(returns_chosen_nyse_daily2-bar_y_nyse_daily)
cov_y_nyse_daily1
cov_y_nyse_daily2 <- (returns_chosen_nyse_daily2-returns_chosen_daily_nyse_av)%*%t(returns_chosen_nyse_daily2-returns_chosen_daily_nyse_av)
str(cov_y_nyse_daily2)
str(returns_chosen_daily_nyse_av)
t(returns_chosen_daily_nyse_av)
t(returns_chosen_nyse_daily2-returns_chosen_daily_nyse_av)
bar_y_nyse_daily
returns_chosen_nyse_daily2-bar_y_nyse_daily
returns_chosen_nyse_daily2



# Rimuovere la colonna del periodo per i calcoli
Y <- as.matrix(returns_chosen_nyse_daily2)  # T x n
Y
# Prior media (mu_0):
mu_0 <- returns_chosen_daily_nyse_av  

sigma_y <- cov(Y)  
tau <- 0.025  
Sigma_0 <- tau * sigma_y  

Y_bar <- colMeans(Y)


Sigma_Y <- cov(Y)
# Parametro tau 
tau <- 1 / nrow(Y)  # t = 1 / T

inv_Sigma_0 <- solve(Sigma_0)  
inv_Sigma_Y <- solve(Sigma_Y)  
Sigma_post <- solve(tau * inv_Sigma_0 + nrow(Y) * inv_Sigma_Y)  


mu_post <- Sigma_post %*% (tau * inv_Sigma_0 %*% mu_0 + nrow(Y) * inv_Sigma_Y %*% Y_bar)

print(mu_post)

print(Sigma_post)


# Funzione per calcolare i pesi ottimali con vincoli
calculate_optimal_weights <- function(mu_post, Sigma_post, R_t = NULL) {
  # Numero di asset
  n <- length(mu_post)
  
  # Matrice dei coefficienti di rischio 
  Dmat <- Sigma_post
  
  # Vettore del rendimento atteso 
  dvec <- rep(0, n)  # Minimizzazione del rischio -> vettore nullo
  
  # Costruzione della matrice dei vincoli 
  # Vincoli: somma pesi = 1 e pesi non negativi
  Amat <- cbind(
    rep(1, n),          # Vincolo: somma dei pesi = 1
    diag(1, n)          # Vincolo: non negatività (w_i >= 0)
  )
  

  if (!is.null(R_t)) {
    Amat <- cbind(Amat, mu_post) 
  }
  
  # Costanti dei vincoli 
  bvec <- c(1, rep(0, n))  # 1 per la somma dei pesi, 0 per w_i >= 0
  if (!is.null(R_t)) {
    bvec <- c(bvec, R_t)  # Aggiungi il rendimento minimo richiesto
  }
  
  # Numero di vincoli di uguaglianza 
  meq <- 1  # Solo la somma dei pesi è un vincolo di uguaglianza
  
  # Risoluzione 
  result <- solve.QP(Dmat, dvec, Amat, bvec, meq)
  
  i
  w_optimal <- result$solution
  
  return(w_optimal)
}

R_t <- NULL  

# Calcola i pesi ottimali
w_optimal <- calculate_optimal_weights(mu_post, Sigma_post, R_t)
print(w_optimal)
# create a barplot to show the weights
barplot(w_optimal,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nyse Bayes",
        ylim = c(min(weights_assets_not_negative_monthly),max(weights_assets_not_negative_monthly)),
        ylab = "Weight",
        las=2)



results_weight_nyse_monthly_nn_BL <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = w_optimal
)
results_weight_nyse_monthly_nn_BL

# create a table of the results
results_weight_nyse_monthly_nn_BL %>%
  kbl(caption = "Weight assets monthly Nyse non-negativity BL") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

}




# QUESTION 22

# Function to compute GMVP (Global Minimum Variance Portfolio)
global_minimum_variance <- function(cov_matrix) {
  n <- ncol(cov_matrix) # Number of assets
  
  # matrix for the optimization problem
  Dmat <- cov_matrix # Covariance matrix
  dvec <- rep(0, n) # Linear coefficient vector
  
  # Constraints: sum(weights) = 1 and weights >= 0
  Amat <- cbind(1, diag(1, n)) 
  bvec <- c(1, rep(0, n)) 
  
  # Solution of the opt. problem
  solution <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)
  w_gmvp <- solution$solution
  # optimal weights
  
  return(w_gmvp)
}
# now we can use the function


# daily
w_gmvp_nyse_daily <- global_minimum_variance(cov_matrix_chosen_nyse_daily)
w_gmvp_nyse_daily

# Compile the GMVP weights into a data frame
results_weight_nyse_daily_nn_gmvp <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = w_gmvp_nyse_daily # GMVP weights
)

results_weight_nyse_daily_nn_gmvp
# create a table of the results
results_weight_nyse_daily_nn_gmvp %>%
  kbl(caption = "Weight assets daily Nyse non-negativity GMVP") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# create a barplot to show the GMVP weights
barplot(w_gmvp_nyse_daily,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nyse GMVP",
        ylim = c(min(weights_assets_not_negative_monthly),max(weights_assets_not_negative_monthly)),
        ylab = "Weight",
        las=2)

# sharpe ratio

# Compute the weighted mean return for GMVP (daily)
mean_weighted_nyse_daily_GMVP<-0
for (i in 1:length(w_gmvp_nyse_daily)) {
  mean_weighted_nyse_daily_GMVP <- mean_weighted_nyse_daily_GMVP+w_gmvp_nyse_daily[i]*mu[i]
}
mean_weighted_nyse_daily_GMVP

# Compute the variance and standard deviation for GMVP (daily)
variance_daily_nyse_chosen_GMVP <- t(w_gmvp_nyse_daily)%*%cov_matrix_chosen_nyse_daily%*%w_gmvp_nyse_daily
variance_daily_nyse_chosen_GMVP
sd_daily_nyse_chosen_GMVP <- sqrt(variance_daily_nyse_chosen_GMVP)
sd_daily_nyse_chosen_GMVP
Risk_free_rate_daily

# Compute the Sharpe ratio for GMVP (daily)
sharpe_ratio_nyse_daily <- (mean_weighted_nyse_daily_GMVP-Risk_free_rate_daily)/sd_daily_nyse_chosen_GMVP
sharpe_ratio_nyse_daily


# monthly
w_gmvp_nyse_monthly <- global_minimum_variance(cov_matrix_chosen_nyse_monthly)
w_gmvp_nyse_monthly


results_weight_nyse_monthly_nn_gmvp <- data.frame(
  Stock = abbreviation_vector_chosen_nyse,
  Weight = w_gmvp_nyse_monthly
)
results_weight_nyse_monthly_nn_gmvp

# create a table of the results
results_weight_nyse_monthly_nn_gmvp %>%
  kbl(caption = "Weight assets monthly Nyse non-negativity GMVP") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(w_gmvp_nyse_monthly,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nyse GMVP",
        ylim = c(min(weights_assets_not_negative_monthly),max(weights_assets_not_negative_monthly)),
        ylab = "Weight",
        las=2)

# sharpe ratio
# Compute the weighted mean return
mean_weighted_nyse_monthly_GMVP<-0
for (i in 1:length(w_gmvp_nyse_monthly)) {
  mean_weighted_nyse_monthly_GMVP <- mean_weighted_nyse_monthly_GMVP+w_gmvp_nyse_monthly[i]*mu_nyse_monthly[i]
}
mean_weighted_nyse_monthly_GMVP
# Compute the variance and standard deviation
variance_monthly_nyse_chosen_GMVP <- t(w_gmvp_nyse_monthly)%*%cov_matrix_chosen_nyse_monthly%*%w_gmvp_nyse_monthly
variance_monthly_nyse_chosen_GMVP
sd_monthly_nyse_chosen_GMVP <- sqrt(variance_monthly_nyse_chosen_GMVP)
sd_monthly_nyse_chosen_GMVP
# Compute the Sharpe ratio
Risk_free_rate_monthly
sharpe_ratio_nyse_monthly <- (mean_weighted_nyse_monthly_GMVP-Risk_free_rate_monthly)/sd_monthly_nyse_chosen_GMVP
sharpe_ratio_nyse_monthly


# QUESTION 23
# same steps as in the last question
# daily
w_gmvp_nasdaq_daily <- global_minimum_variance(cov_matrix_chosen_nasdaq_daily)
w_gmvp_nasdaq_daily


results_weight_nasdaq_daily_nn_gmvp <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = w_gmvp_nasdaq_daily
)
results_weight_nasdaq_daily_nn_gmvp

# create a table of the results
results_weight_nasdaq_daily_nn_gmvp %>%
  kbl(caption = "Weight assets daily Nasdaq non-negativity GMVP") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(w_gmvp_nasdaq_daily,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative daily nasdaq GMVP",
        ylim = c(min(w_gmvp_nasdaq_daily),max(w_gmvp_nasdaq_daily)),
        ylab = "Weight",
        las=2)

# sharpe ratio
w_gmvp_nasdaq_daily
mu_nasaq_daily
mean_weighted_nasdaq_daily_GMVP<-0
for (i in 1:length(w_gmvp_nasdaq_daily)) {
  mean_weighted_nasdaq_daily_GMVP <- mean_weighted_nasdaq_daily_GMVP+w_gmvp_nasdaq_daily[i]*mu_nasaq_daily[i]
}
mean_weighted_nasdaq_daily_GMVP
variance_daily_nasdaq_chosen_GMVP <- t(w_gmvp_nasdaq_daily)%*%cov_matrix_chosen_nasdaq_daily%*%w_gmvp_nasdaq_daily
variance_daily_nasdaq_chosen_GMVP
sd_daily_nasdaq_chosen_GMVP <- sqrt(variance_daily_nasdaq_chosen_GMVP)
sd_daily_nasdaq_chosen_GMVP
Risk_free_rate_daily
# calculation of sharpe ratio
sharpe_ratio_nasdaq_daily <- (mean_weighted_nasdaq_daily_GMVP-Risk_free_rate_daily)/sd_daily_nasdaq_chosen_GMVP
sharpe_ratio_nasdaq_daily

# monthly
w_gmvp_nasdaq_monthly <- global_minimum_variance(cov_matrix_chosen_NASDAQ_MONTHLY)
w_gmvp_nasdaq_monthly


results_weight_nasdaq_monthly_nn_gmvp <- data.frame(
  Stock = abbreviation_vector_chosen_nasdaq,
  Weight = w_gmvp_nasdaq_monthly
)
results_weight_nasdaq_monthly_nn_gmvp

# create a table of the results
results_weight_nasdaq_monthly_nn_gmvp %>%
  kbl(caption = "Weight assets monthly Nasdaq non-negativity GMVP") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(1:2, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(w_gmvp_nasdaq_monthly,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "blue",
        xlab = "Stocks",
        main = "weights asset non-negative monthly nasdaq GMVP",
        ylim = c(min(w_gmvp_nasdaq_monthly),max(w_gmvp_nasdaq_monthly)),
        ylab = "Weight",
        las=2)

# sharpe ratio
w_gmvp_nasdaq_monthly
mean_weighted_nasdaq_monthly_GMVP<-0
for (i in 1:length(w_gmvp_nasdaq_monthly)) {
  mean_weighted_nasdaq_monthly_GMVP <- mean_weighted_nasdaq_monthly_GMVP+w_gmvp_nasdaq_monthly[i]*mu_nasdaq_monthly[i]
}
mean_weighted_nasdaq_monthly_GMVP
variance_monthly_nasdaq_chosen_GMVP <- t(w_gmvp_nasdaq_monthly)%*%cov_matrix_chosen_NASDAQ_MONTHLY%*%w_gmvp_nasdaq_monthly
variance_monthly_nasdaq_chosen_GMVP
sd_monthly_nasdaq_chosen_GMVP <- sqrt(variance_monthly_nasdaq_chosen_GMVP)
sd_monthly_nasdaq_chosen_GMVP
Risk_free_rate_monthly
# sharpe ratio calculation
sharpe_ratio_nasdaq_monthly <- (mean_weighted_nasdaq_monthly_GMVP-Risk_free_rate_monthly)/sd_monthly_nasdaq_chosen_GMVP
sharpe_ratio_nasdaq_monthly

# sharpe ratio of our optimal portfolio
# nyse daily
sharpe_ratio_nyse_daily_op <- (mean_weighted_nyse_daily- Risk_free_rate_daily)/sd_daily_nyse_chosen
sharpe_ratio_nyse_daily_op # Sharpe Ratio for NYSE daily portfolio

# NYSE Monthly Portfolio
sharpe_ratio_nyse_monthly_op <- (mean_weighted_nyse_monthly- Risk_free_rate_monthly)/sd_monthly_nyse_chosen
sharpe_ratio_nyse_monthly_op # Sharpe Ratio for NYSE monthly portfolio
mean_weighted_nyse_monthly
Risk_free_rate_monthly
sd_monthly_nyse_chosen

# Nasdaq Daily Portfolio
sharpe_ratio_nasdaq_daily_op <- (mean_weighted_nasdaq_daily- Risk_free_rate_daily)/sd_daily_nasdaq_chosen
sharpe_ratio_nasdaq_daily_op # Sharpe Ratio for Nasdaq daily portfolio

# Nasdaq Monthly Portfolio
sharpe_ratio_nasdaq_monthly_op <- (mean_weighted_nasdaq_monthly- Risk_free_rate_monthly)/sd_monthly_nasdaq_chosen
sharpe_ratio_nasdaq_monthly_op # Sharpe Ratio for Nasdaq monthly portfolio


# sharpe ratio black litterman
# NYSE Daily Black-Litterman Portfolio
mean_weighted_nyse_daily_BL<-0
for (i in 1:length(w_optimal_nyse_daily)) {
  mean_weighted_nyse_daily_BL <- mean_weighted_nyse_daily_BL+w_optimal_nyse_daily[i]*mu_post_nyse_daily[i]
}
mean_weighted_nyse_daily_BL
variance_nyse_daily_BL <- t(w_optimal_nyse_daily)%*%cov_nyse_daily_post%*%w_optimal_nyse_daily
variance_nyse_daily_BL
sd_daily_nyse_BL <- sqrt(variance_nyse_daily_BL)
sd_daily_nyse_BL
sharpe_ratio_nyse_daily_BL <- (mean_weighted_nyse_daily_BL- Risk_free_rate_daily)/sd_daily_nyse_BL
sharpe_ratio_nyse_daily_BL # Sharpe Ratio for NYSE daily (Black-Litterman)

# NYSE Monthly Black-Litterman Portfolio
mean_weighted_nyse_monthly_BL<-0
for (i in 1:length(w_optimal_nyse_monthly)) {
  mean_weighted_nyse_monthly_BL <- mean_weighted_nyse_monthly_BL+w_optimal_nyse_monthly[i]*mu_post_nyse_monthly[i]
}
mean_weighted_nyse_monthly_BL
variance_nyse_monthly_BL <- t(w_optimal_nyse_monthly)%*%cov_nyse_monthly_post%*%w_optimal_nyse_monthly
variance_nyse_monthly_BL
sd_monthly_nyse_BL <- sqrt(variance_nyse_monthly_BL)
sd_monthly_nyse_BL
sharpe_ratio_nyse_monthly_BL <- (mean_weighted_nyse_monthly_BL- Risk_free_rate_monthly)/sd_monthly_nyse_BL
sharpe_ratio_nyse_monthly_BL # Sharpe Ratio for NYSE monthly (Black-Litterman)

# Nasdaq Daily Black-Litterman Portfolio
mean_weighted_nasdaq_daily_BL<-0
for (i in 1:length(w_optimal_nasdaq_daily)) {
  mean_weighted_nasdaq_daily_BL <- mean_weighted_nasdaq_daily_BL+w_optimal_nasdaq_daily[i]*mu_post_nasdaq_daily[i]
}
mean_weighted_nasdaq_daily_BL
variance_nasdaq_daily_BL <- t(w_optimal_nasdaq_daily)%*%cov_nasdaq_daily_post%*%w_optimal_nasdaq_daily
variance_nasdaq_daily_BL
sd_daily_nasdaq_BL <- sqrt(variance_nasdaq_daily_BL)
sd_daily_nasdaq_BL
sharpe_ratio_nasdaq_daily_BL <- (mean_weighted_nasdaq_daily_BL- Risk_free_rate_daily)/sd_daily_nasdaq_BL
sharpe_ratio_nasdaq_daily_BL # Sharpe Ratio for Nasdaq daily (Black-Litterman)

# Nasdaq Monthly Black-Litterman Portfolio
mean_weighted_nasdaq_monthly_BL<-0
for (i in 1:length(w_optimal_nasdaq_monthly)) {
  mean_weighted_nasdaq_monthly_BL <- mean_weighted_nasdaq_monthly_BL+w_optimal_nasdaq_monthly[i]*mu_post_nasdaq_monthly[i]
}
mean_weighted_nasdaq_monthly_BL
variance_nasdaq_monthly_BL <- t(w_optimal_nasdaq_monthly)%*%cov_nasdaq_monthly_post%*%w_optimal_nasdaq_monthly
variance_nasdaq_monthly_BL
sd_monthly_nasdaq_BL <- sqrt(variance_nasdaq_monthly_BL)
sd_monthly_nasdaq_BL
sharpe_ratio_nasdaq_monthly_BL <- (mean_weighted_nasdaq_monthly_BL- Risk_free_rate_monthly)/sd_monthly_nasdaq_BL
sharpe_ratio_nasdaq_monthly_BL  # Sharpe Ratio for Nasdaq monthly (Black-Litterman)





# QUESTION 24

# Define weights for combining BL, GMVP, and OP portfolios
weight_nyse <- c(0.4,0.3,0.3) # Weights for NYSE portfolios
weight_nasdaq <- c(0.5,0.4,0.1) # Weights for Nasdaq portfolios
# BL GMVP OP

# nyse daily
w_optimal_nyse_daily
w_gmvp_nyse_daily
weights_assets_not_negative

w_optimal_nyse_monthly
w_gmvp_nyse_monthly
weights_assets_not_negative_monthly

w_optimal_nasdaq_daily
w_gmvp_nasdaq_daily
weights_assets_not_negative_nasdaq_daily

w_optimal_nasdaq_monthly
w_gmvp_nasdaq_monthly
weights_assets_not_negative_nasdaq_monthly

weight_final_nyse_daily <- w_optimal_nyse_daily*weight_nyse[1]+w_gmvp_nyse_daily*weight_nyse[2]+weights_assets_not_negative*weight_nyse[3]
weight_final_nyse_daily   # Final combined weights (NYSE Daily)

# Final combined returns (NYSE Daily)
returns_chosen_nyse_daily2
returns_chosen_nyse_daily_final <- matrix(data = NA, nrow = nrow(returns_chosen_nyse_daily2),ncol = ncol(returns_chosen_nyse_daily2))
for (i in 1:ncol(returns_chosen_nyse_daily2)) {
  returns_chosen_nyse_daily_final[,i] <- returns_chosen_nyse_daily2[,i]*weight_final_nyse_daily[i]
}
returns_chosen_nyse_daily_final

# NYSE Monthly Combined Weights and Returns
weight_final_nyse_monthly <- w_optimal_nyse_monthly*weight_nyse[1]+w_gmvp_nyse_monthly*weight_nyse[2]+weights_assets_not_negative_monthly*weight_nyse[3]
weight_final_nyse_monthly # Final combined weights (NYSE Monthly)
returns_chosen_nyse_monthly2
returns_chosen_nyse_monthly_final <- matrix(data = NA, nrow = nrow(returns_chosen_nyse_monthly2),ncol = ncol(returns_chosen_nyse_monthly2))
for (i in 1:ncol(returns_chosen_nyse_monthly2)) {
  returns_chosen_nyse_monthly_final[,i] <- returns_chosen_nyse_monthly2[,i]*weight_final_nyse_monthly[i]
}
returns_chosen_nyse_monthly_final # Final combined returns (NYSE Monthly)

# Nasdaq Daily Combined Weights and Returns
weight_final_nasdaq_daily <- w_optimal_nasdaq_daily*weight_nasdaq[1]+w_gmvp_nasdaq_daily*weight_nasdaq[2]+weights_assets_not_negative_nasdaq_daily*weight_nasdaq[3]
weight_final_nasdaq_daily
returns_chosen_NASDAQ_DAILY
returns_chosen_nasdaq_daily_final <- matrix(data = NA, nrow = nrow(returns_chosen_NASDAQ_DAILY),ncol = ncol(returns_chosen_NASDAQ_DAILY))
for (i in 1:ncol(returns_chosen_NASDAQ_DAILY)) {
  returns_chosen_nasdaq_daily_final[,i] <- returns_chosen_NASDAQ_DAILY[,i]*weight_final_nasdaq_daily[i]
}
returns_chosen_nasdaq_daily_final # Final combined weights (Nasdaq Daily)

# Nasdaq Monthly Combined Weights and Returns
weight_final_nasdaq_monthly <- w_optimal_nasdaq_monthly*weight_nasdaq[1]+w_gmvp_nasdaq_monthly*weight_nasdaq[2]+weights_assets_not_negative_nasdaq_monthly*weight_nasdaq[3]
weight_final_nasdaq_monthly # Final combined weights (Nasdaq Monthly)
returns_chosen_NASDAQ_MONTHLY
returns_chosen_nasdaq_monthly_final <- matrix(data = NA, nrow = nrow(returns_chosen_NASDAQ_MONTHLY),ncol = ncol(returns_chosen_NASDAQ_MONTHLY))
for (i in 1:ncol(returns_chosen_NASDAQ_MONTHLY)) {
  returns_chosen_nasdaq_monthly_final[,i] <- returns_chosen_NASDAQ_MONTHLY[,i]*weight_final_nasdaq_monthly[i]
}
returns_chosen_nasdaq_monthly_final # Final combined returns (Nasdaq Monthly)



# new statistics

# mean
mu_nyse_daily_final <- colMeans(returns_chosen_nyse_daily_final)
mu_nyse_daily_final

# Weighted mean return for the portfolio
weight_final_nyse_daily
mean_weighted_final_nyse_daily<-0
for (i in 1:length(weight_final_nyse_daily)) {
  mean_weighted_final_nyse_daily <- mean_weighted_final_nyse_daily+weight_final_nyse_daily[i]*mu_nyse_daily_final[i]
}
mean_weighted_final_nyse_daily

#variance and standard deviation
cov_matrix_final_nyse_daily <- cov(returns_chosen_nyse_daily_final) # Covariance matrix
cov_matrix_final_nyse_daily
weight_final_nyse_daily
variance_daily_nyse_final <- t(weight_final_nyse_daily)%*%cov_matrix_final_nyse_daily%*%weight_final_nyse_daily
variance_daily_nyse_final # Display portfolio variance
sd_daily_nyse_final <- sqrt(variance_daily_nyse_final)
sd_daily_nyse_final # Display portfolio standard deviation

# kurtosis
returns_weighted_chosen_nyse_daily_final <- as.vector(returns_chosen_nyse_daily_final%*%weight_final_nyse_daily)
returns_weighted_chosen_nyse_daily_final
kurtosis_weighted_nyse_daily_final <- kurtosis(returns_weighted_chosen_nyse_daily_final)
kurtosis_weighted_nyse_daily_final
# skewness
skewness_weighted_nyse_daily_final <- skewness(returns_weighted_chosen_nyse_daily_final)
skewness_weighted_nyse_daily_final

# Compile results into a data frame
results_optimal_portfolio_nyse_daily_final <- data.frame(
  Stock = "Final portfolio nyse daily",
  Mean = mean_weighted_final_nyse_daily,
  Variance = variance_daily_nyse_final,
  Standad_Deviation = sd_daily_nyse_final,
  Kurtosis = kurtosis_weighted_nyse_daily_final,
  Skewness = skewness_weighted_nyse_daily_final
)
results_optimal_portfolio_nyse_daily_final

# create a table of the results
results_optimal_portfolio_nyse_daily_final %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for final portfolio nyse daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")

# create a barplot to show the final weights
barplot(weight_final_nyse_daily,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "green",
        xlab = "Stocks",
        main = "weights asset daily nyse",
        ylim = c(min(weight_final_nyse_daily),max(weight_final_nyse_daily)),
        ylab = "Weight",
        las=2)


# repeat the same steps for Nyse monthly, Nasdaq daily and Nasdaq Monthly
# Nyse monthly
# mean
mu_nyse_monthly_final <- colMeans(returns_chosen_nyse_monthly_final)
mu_nyse_monthly_final
weight_final_nyse_monthly
mean_weighted_final_nyse_monthly<-0
for (i in 1:length(weight_final_nyse_monthly)) {
  mean_weighted_final_nyse_monthly <- mean_weighted_final_nyse_monthly+weight_final_nyse_monthly[i]*mu_nyse_monthly_final[i]
}
mean_weighted_final_nyse_monthly

#variance and standard deviation
cov_matrix_final_nyse_monthly <- cov(returns_chosen_nyse_monthly_final)
cov_matrix_final_nyse_monthly
weight_final_nyse_monthly
variance_monthly_nyse_final <- t(weight_final_nyse_monthly)%*%cov_matrix_final_nyse_monthly%*%weight_final_nyse_monthly
variance_monthly_nyse_final 
sd_monthly_nyse_final <- sqrt(variance_monthly_nyse_final)
sd_monthly_nyse_final

# kurtosis
returns_weighted_chosen_nyse_monthly_final <- as.vector(returns_chosen_nyse_monthly_final%*%weight_final_nyse_monthly)
returns_weighted_chosen_nyse_monthly_final
kurtosis_weighted_nyse_monthly_final <- kurtosis(returns_weighted_chosen_nyse_monthly_final)
kurtosis_weighted_nyse_monthly_final
# skewness
skewness_weighted_nyse_monthly_final <- skewness(returns_weighted_chosen_nyse_monthly_final)
skewness_weighted_nyse_monthly_final

results_optimal_portfolio_nyse_monthly_final <- data.frame(
  Stock = "Final portfolio nyse monthly",
  Mean = mean_weighted_final_nyse_monthly,
  Variance = variance_monthly_nyse_final,
  Standad_Deviation = sd_monthly_nyse_final,
  Kurtosis = kurtosis_weighted_nyse_monthly_final,
  Skewness = skewness_weighted_nyse_monthly_final
)
results_optimal_portfolio_nyse_monthly_final

# create a table of the results
results_optimal_portfolio_nyse_monthly_final %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for final portfolio nyse monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(weight_final_nyse_monthly,
        names.arg = abbreviation_vector_chosen_nyse,
        col = "green",
        xlab = "Stocks",
        main = "weights asset monthly nyse",
        ylim = c(min(weight_final_nyse_monthly),max(weight_final_nyse_monthly)),
        ylab = "Weight",
        las=2)




# Nasdaq daily
# mean
mu_nasdaq_daily_final <- colMeans(returns_chosen_nasdaq_daily_final)
mu_nasdaq_daily_final
weight_final_nasdaq_daily
mean_weighted_final_nasdaq_daily<-0
for (i in 1:length(weight_final_nasdaq_daily)) {
  mean_weighted_final_nasdaq_daily <- mean_weighted_final_nasdaq_daily+weight_final_nasdaq_daily[i]*mu_nasdaq_daily_final[i]
}
mean_weighted_final_nasdaq_daily

#variance and standard deviation
cov_matrix_final_nasdaq_daily <- cov(returns_chosen_nasdaq_daily_final)
cov_matrix_final_nasdaq_daily
weight_final_nasdaq_daily
variance_daily_nasdaq_final <- t(weight_final_nasdaq_daily)%*%cov_matrix_final_nasdaq_daily%*%weight_final_nasdaq_daily
variance_daily_nasdaq_final 
sd_daily_nasdaq_final <- sqrt(variance_daily_nasdaq_final)
sd_daily_nasdaq_final

# kurtosis
returns_weighted_chosen_nasdaq_daily_final <- as.vector(returns_chosen_nasdaq_daily_final%*%weight_final_nasdaq_daily)
returns_weighted_chosen_nasdaq_daily_final
kurtosis_weighted_nasdaq_daily_final <- kurtosis(returns_weighted_chosen_nasdaq_daily_final)
kurtosis_weighted_nasdaq_daily_final
# skewness
skewness_weighted_nasdaq_daily_final <- skewness(returns_weighted_chosen_nasdaq_daily_final)
skewness_weighted_nasdaq_daily_final


results_optimal_portfolio_nasdaq_daily_final <- data.frame(
  Stock = "Final portfolio nasdaq daily",
  Mean = mean_weighted_final_nasdaq_daily,
  Variance = variance_daily_nasdaq_final,
  Standad_Deviation = sd_daily_nasdaq_final,
  Kurtosis = kurtosis_weighted_nasdaq_daily_final,
  Skewness = skewness_weighted_nasdaq_daily_final
)
results_optimal_portfolio_nasdaq_daily_final

# create a table of the results
results_optimal_portfolio_nasdaq_daily_final %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for final portfolio nasdaq daily") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(weight_final_nasdaq_daily,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "green",
        xlab = "Stocks",
        main = "weights asset daily nasdaq",
        ylim = c(min(weight_final_nasdaq_daily),max(weight_final_nasdaq_daily)),
        ylab = "Weight",
        las=2)

# Nasdaq monthly
# mean
mu_nasdaq_monthly_final <- colMeans(returns_chosen_nasdaq_monthly_final)
mu_nasdaq_monthly_final
weight_final_nasdaq_monthly
mean_weighted_final_nasdaq_monthly<-0
for (i in 1:length(weight_final_nasdaq_monthly)) {
  mean_weighted_final_nasdaq_monthly <- mean_weighted_final_nasdaq_monthly+weight_final_nasdaq_monthly[i]*mu_nasdaq_monthly_final[i]
}
mean_weighted_final_nasdaq_monthly

#variance and standard deviation
cov_matrix_final_nasdaq_monthly <- cov(returns_chosen_nasdaq_monthly_final)
cov_matrix_final_nasdaq_monthly
weight_final_nasdaq_monthly
variance_monthly_nasdaq_final <- t(weight_final_nasdaq_monthly)%*%cov_matrix_final_nasdaq_monthly%*%weight_final_nasdaq_monthly
variance_monthly_nasdaq_final 
sd_monthly_nasdaq_final <- sqrt(variance_monthly_nasdaq_final)
sd_monthly_nasdaq_final

# kurtosis
returns_weighted_chosen_nasdaq_monthly_final <- as.vector(returns_chosen_nasdaq_monthly_final%*%weight_final_nasdaq_monthly)
returns_weighted_chosen_nasdaq_monthly_final
kurtosis_weighted_nasdaq_monthly_final <- kurtosis(returns_weighted_chosen_nasdaq_monthly_final)
kurtosis_weighted_nasdaq_monthly_final
# skewness
skewness_weighted_nasdaq_monthly_final <- skewness(returns_weighted_chosen_nasdaq_monthly_final)
skewness_weighted_nasdaq_monthly_final

results_optimal_portfolio_nasdaq_monthly_final <- data.frame(
  Stock = "Final portfolio nasdaq monthly",
  Mean = mean_weighted_final_nasdaq_monthly,
  Variance = variance_monthly_nasdaq_final,
  Standad_Deviation = sd_monthly_nasdaq_final,
  Kurtosis = kurtosis_weighted_nasdaq_monthly_final,
  Skewness = skewness_weighted_nasdaq_monthly_final
)
results_optimal_portfolio_nasdaq_monthly_final

# create a table of the results
results_optimal_portfolio_nasdaq_monthly_final %>%
  kbl(caption = "Mean, Variance, Standard Deviation, Kurtosis and Skewness for final portfolio nasdaq monthly") %>%
  kable_styling("striped", full_width = F) %>%
  column_spec(2:6, bold = TRUE, border_left = TRUE) %>%
  row_spec(0, background = "lightblue")
# create a barplot to show the weights
barplot(weight_final_nasdaq_monthly,
        names.arg = abbreviation_vector_chosen_nasdaq,
        col = "green",
        xlab = "Stocks",
        main = "weights asset monthly nasdaq",
        ylim = c(min(weight_final_nasdaq_monthly),max(weight_final_nasdaq_monthly)),
        ylab = "Weight",
        las=2)

