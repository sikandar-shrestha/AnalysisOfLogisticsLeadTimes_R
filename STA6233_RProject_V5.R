
########################################################################
########################################################################
#####  R Script Prepared by : Sikandar Shrestha                #########
########################################################################
########################################################################


### Import libraries
library(readxl)       # To read Excel File
library(dplyr)        # Data plier in R: To data manipulation in R
library(tidyr)        # Tidy data in R: To reshaping data or making tidy data in R           
library(ggplot2)      # Data Visualization
library(scales)       # Scales functions for Visualization
library(fastDummies)  # To fast one-hot encode for categorical variables
library(corrplot)     # Correlation plot

###################################################################################################################
## (a)Read the Raw-Data and Calendar worksheets of RawData.xlsx into R. 
## DO NOT CHANGE the name of the input file or specify a particular working directory. 
## This ensures that I can run the file on my machine without making any environment changes to match your script.
###################################################################################################################

# Read a Raw-Data worksheet
raw_data <- read_xlsx("RawData.xlsx")
# To check the summary of raw_data dataset
summary(raw_data)
str(raw_data)
# Read a Calendar worksheet
calendar <- read_xlsx(path="RawData.xlsx",sheet=2)
# To check the summary & structure of calendar dataset
summary(calendar)
str(calendar)

###################################################################################################################           
## (b) Add Quarter and Year columns to the Raw-Data sheet by matching the Receipt Date listed in that 
## worksheet to the date ranges specified in the Calendar sheet. Do not hard code any of the date values!
###################################################################################################################                                                       
     
# Joined data
raw_data <- raw_data |>
            left_join(calendar
                      ,by = join_by(`Receipt Date`>= Start_Date
                                    ,`Receipt Date` <= End_date)
            ) |>
            # keep only Quarter and Year
            select(-`S.No`, -Start_Date, -End_date)  


# Check the original joined dataset "raw_data"
summary(raw_data)
str(raw_data)
head(raw_data)

###################################################################################################################
## (c) Calculate In-transit Lead Time and Manufacturing Lead Time for each row in the joined dataset.
###################################################################################################################

# Calculate Lead Times
raw_data_v2 <- raw_data %>%
                mutate(
                  # Manufacturing Time = Ship Date - Purchase Order
                  Manufacturing_Lead_Time = as.numeric(difftime(`Ship Date` ,`PO Download Date`,units="days")),
                  # Transit Time = Receipt Date - Ship Date
                  In_Transit_Lead_Time = as.numeric(difftime(`Receipt Date` ,`Ship Date`,units="days"))
                )


# To check the joined dataset "raw_data"
summary(raw_data_v2)
str(raw_data_v2)
head(raw_data_v2)

###################################################################################################################
## (d) Clean all columns of Raw-Data to ensure no unusual or missing values are included in the dataset. 
## The date columns do not need to be cleaned, but other columns, especially the In-transit Lead Time and 
## Manufacturing Lead Time columns, will require significant cleaning.
###################################################################################################################


# To check missing values
colSums(is.na(raw_data_v2))


# Create objects to finding the median of manufacturing and transit time to impute 
median_mfg <- median(raw_data_v2$Manufacturing_Lead_Time, na.rm = TRUE)
median_mfg

median_transit <- median(raw_data_v2$In_Transit_Lead_Time, na.rm = TRUE)
median_transit


raw_data_v3 <- raw_data_v2 %>%
               mutate(
                Manufacturing_Lead_Time = ifelse(is.na(Manufacturing_Lead_Time) | Manufacturing_Lead_Time < 0 | Manufacturing_Lead_Time >365
                                                 ,median_mfg
                                                 ,Manufacturing_Lead_Time),
                In_Transit_Lead_Time = ifelse(is.na(In_Transit_Lead_Time) | In_Transit_Lead_Time < 0 | In_Transit_Lead_Time >365
                                              ,median_transit
                                              ,In_Transit_Lead_Time)
              ) %>%
              select(-`PO Download Date`,
                     -`Ship Date`,
                     -`Receipt Date`)



# Check cleaned joined dataset "raw_data_v3"
summary(raw_data_v3)
str(raw_data_v3)

###################################################################################################################
## (e) Only full rows that contain mostly NAs should be deleted from the dataset. 
## For all other unusual or missing values, impute new values.
###################################################################################################################

# To check missing values 
colSums(is.na(raw_data_v3))

# Remove rows that are mostly NAs
# Remove rows with ≥50% missing values, keeping only sufficiently complete observations
clean_data <- raw_data_v3[rowSums(is.na(raw_data_v3)) < (ncol(raw_data_v3) / 2), ]

# To check missing values
colSums(is.na(clean_data))

# Impute the missing values
clean_data <- clean_data %>%
              mutate(
                LOB = ifelse(is.na(LOB), "Unknown", LOB),
                Origin = ifelse(is.na(Origin), "Unknown", Origin),
                `Ship Mode` = ifelse(is.na(`Ship Mode`), "Unknown", `Ship Mode`),
                Quarter = ifelse(is.na(Quarter), "Unknown", Quarter),
                Year = ifelse(is.na(Year), median(Year, na.rm = TRUE), Year)
              )

# To check missing values
colSums(is.na(clean_data))

# To check the summary & structure dataset "clean_data"
summary(clean_data)
str(clean_data)

###################################################################################################################
## (f) After the data cleaning process, explore the columns with both numeric and graphical methods. 
## E.g., finding the relationships between the In-transit Lead Time and any other columns that may affect it.
###################################################################################################################

# To Check summary of clean_data
summary(clean_data)

### Numeric method to find the relationships between the In_transit_Lead_Time and any other columns that may affect it

# Summary to analyze In_Transit_Lead_Time grouped by `Origin` 
clean_data %>%
  group_by(Origin) %>%
  summarise(
    avg_transit = mean(In_Transit_Lead_Time, na.rm = TRUE),
    med_transit = median(In_Transit_Lead_Time, na.rm = TRUE),
    count=n()
  )

# Summary to analyze In_Transit_Lead_Time grouped by `Ship Mode` 
clean_data %>%
  group_by(`Ship Mode`) %>%
  summarise(
    avg_transit = mean(In_Transit_Lead_Time, na.rm = TRUE),
    median_transit = median(In_Transit_Lead_Time, na.rm = TRUE),
    count = n()
  )

# Summary to analyze In_Transit_Lead_Time grouped by `Quarter`
clean_data %>%
  group_by(Quarter) %>%
  summarise(
    avg_transit = mean(In_Transit_Lead_Time, na.rm = TRUE),
    med_transit = median(In_Transit_Lead_Time, na.rm = TRUE),
    count=n()
  )

### Graphical method to find the relationships between the In-transit Lead Time and any other columns that may affect it

# Histogram of In_Transit_Lead_Time
ggplot(clean_data, aes(x = In_Transit_Lead_Time)) +
  geom_histogram(bins = 30) +
  scale_x_continuous(labels = label_number()) +
  labs(title = "Distribution of In-Transit Lead Time",
       x = "In-Transit Lead Time (Days)",
       y = "Frequency")

# Boxplot of In_Transit_Lead_Time
ggplot(clean_data, aes(x = `Origin`, y = In_Transit_Lead_Time)) +
  geom_boxplot() +
  scale_y_continuous(labels = label_number()) +
  labs(title = "In-Transit Lead Time by Origin",
       x = "Origin",
       y = "In-Transit Lead Time (days)")


# Boxplot of `In_Transit_Lead_Time` Vs `Ship Mode`
ggplot(clean_data, aes(x =`Ship Mode`, y = In_Transit_Lead_Time)) +
  geom_boxplot() +
  scale_y_continuous(labels = label_number()) +
  labs(title = "In-Transit Lead Time by Ship Mode",
       x = "Ship Mode",
       y = "In-Transit Lead Time (days)")

# Boxplot of `In_Transit_Lead_Time` Vs `Quarter`
ggplot(clean_data, aes(x = Quarter, y = In_Transit_Lead_Time)) +
  geom_boxplot() +
  scale_y_continuous(labels = label_number()) +
  labs(title = "In-Transit Lead Time by Quarter",
       x = "Quarter",
       y = "In-Transit Lead Time (days)")
       

###############################################################################################################################################
## (g) Calculate and report correlations between all variables.                                                                             ###
## This must be either a correlation plot or a table that lists each predictor’s correlation with In-transit Lead Time in descending order. ###
## Since you need to calculate the correlation between In-transit lead time and other affecting factors,                                    ###
## this requires all variables considered are numeric.                                                                                      ###
## Therefore, you need to convert the LOB, Origin, Ship Mode, and Quarter to numeric variables.                                             ###
## You can consider one-hot encode those categorical variables.                                                                             ###
## To do so, you can use the dummy_cols() function from the fastDummies package.                                                            ###
## Please do some self learning about one-hot encode and the aforementioned function.                                                       ###
###############################################################################################################################################

# Check the dataset
str(clean_data)

clean_data_v2 <- dummy_cols(clean_data,
                         select_columns = c("LOB",
                                            "Origin",
                                            "Ship Mode",
                                            "Quarter"),
                         remove_first_dummy = TRUE,
                         remove_selected_columns = TRUE)
str(clean_data_v2)

numeric_data <- clean_data_v2%>%
                select(where(is.numeric))

str(numeric_data)

cor_matrix <- cor(numeric_data, use = "complete.obs")
cor_matrix

corrplot(cor_matrix,
         method = "color",
         tl.cex = 0.6,       # Size of text label / variable names
         tl.col = "black",   # Color of text label / variable name
         title = "Correlation Matrix with all Variables",
         mar = c(0,0,1,0))  # margin size c(bottom, left, top, right)

############################################################################################################################
## (h) Your R code must include at least one user created functions that are used in your exploration and cleaning process. 
## That function cannot be the get_upper_tri function that I used in the Exploratory Data Analysis module.
############################################################################################################################

# Check joined dataset
summary(raw_data)
str(raw_data)

# User-created function to clean supply chain dataset
clean_supply_data <- function(df) {
  
                                  # Calculate Lead Times
                                  df <- df %>%
                                        mutate(
                                             # Manufacturing Time = Ship Date - Purchase Order
                                             Manufacturing_Lead_Time = as.numeric(difftime(`Ship Date` ,`PO Download Date`,units="days")),
                                             # Transit Time = Receipt Date - Ship Date
                                             In_Transit_Lead_Time = as.numeric(difftime(`Receipt Date` ,`Ship Date`,units="days"))
                                             )
  
                                 
                                  
                                  # Clean Manufacturing Lead Time
                                  df$Manufacturing_Lead_Time[df$Manufacturing_Lead_Time < 0 |df$Manufacturing_Lead_Time > 365 
                                                             | is.na(df$Manufacturing_Lead_Time)
                                  ] <- median(df$Manufacturing_Lead_Time, na.rm = TRUE)
                                  
                                  # Clean In-Transit Lead Time
                                  df$In_Transit_Lead_Time[df$In_Transit_Lead_Time < 0 |df$In_Transit_Lead_Time > 365 
                                                          | is.na(df$In_Transit_Lead_Time)
                                  ] <- median(df$In_Transit_Lead_Time, na.rm = TRUE)
                                  
                                  # Remove rows with mostly missing values
                                  df <- df[rowSums(is.na(df)) < (ncol(df)/2), ]
                                  
                                  # Impute missing categorical values
                                  df$LOB[is.na(df$LOB)] <- "Unknown"
                                  df$Origin[is.na(df$Origin)] <- "Unknown"
                                  df$`Ship Mode`[is.na(df$`Ship Mode`)] <- "Unknown"
                                  df$Quarter[is.na(df$Quarter)] <- "Unknown"
                                  df$Year[is.na(df$Year)] <-  median(df$Year, na.rm = TRUE)
                                  
                                  # remove non needed variables
                                  df <- df %>% select(-`PO Download Date`, -`Ship Date`, -`Receipt Date`)
                                  return(df)
                                
                                  }


# Apply User Created Function on the original joined dataset `raw_data`
clean_df <- clean_supply_data(raw_data)

summary(clean_df)
str(clean_df)

# Create a numeric-only dataset for correlation
numeric_data <- clean_df %>%
                # Ensure these are factors so R knows how to dummy them
                mutate(across(c(LOB, Origin, `Ship Mode`, Quarter), as.factor)) 
# check structure of numeric_data
str(numeric_data)

# Generate the dummy variables (the -1 removes the constant intercept column)
dummies <- model.matrix(~ LOB + Origin + `Ship Mode` + Quarter - 1, data = numeric_data)

# Combine the original Lead Times with the new dummy matrix
numeric_data_final <- cbind(
                      clean_df %>% 
                      select(Year, Manufacturing_Lead_Time,In_Transit_Lead_Time),
                             as.data.frame(dummies)
                             )
numeric_data_final

# Now your correlation will work perfectly!
cor_matrix_final <- cor(numeric_data_final, use = "complete.obs")
cor_matrix_final


corrplot(cor_matrix_final,
         method = "color",
         type = "upper",
         tl.cex = 0.6,       # Size of text label / variable names
         tl.col = "black",   # Color of text label / variable name
         title = "Correlation Matrix with Dummy Variables",
         mar = c(0,0,1,0)   # margin size c(bottom, left, top, right)
         )



