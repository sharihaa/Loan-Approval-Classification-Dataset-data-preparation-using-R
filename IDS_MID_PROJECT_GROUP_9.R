setwd("G:\\PROJECT DS")
getwd()
install.packages("readxl")       
install.packages("dplyr")        
install.packages("ROSE")
install.packages("caTools")
install.packages("ggplot2")    
install.packages("scales")      
install.packages("forcats")    
install.packages("treemapify")  
library(ROSE)
library(readxl);
library(dplyr); 
library(caTools);
dataframe <- read_xlsx("IDS Sec-F Midterm Summer 24-25 Loan Approval Classification Dataset - modified.xlsx")
dataframe

any(is.na(dataframe))
sum(is.na(dataframe))
colSums(is.na(dataframe))

get_mode <- function(x) {
  uniq_vals <- na.omit(unique(x))
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}

dataframe_mean <- dataframe
for (col in names(dataframe_mean)) {
  if (is.numeric(dataframe_mean[[col]])) {
    dataframe_mean[[col]][is.na(dataframe_mean[[col]])] <- mean(dataframe_mean[[col]], na.rm = TRUE)
  } else {
    dataframe_mean[[col]][is.na(dataframe_mean[[col]])] <- mode(dataframe_mean[[col]])
  }
}

dataframe_median <- dataframe
for (col in names(dataframe_median)) {
  if (is.numeric(dataframe_median[[col]])) {
    dataframe_median[[col]][is.na(dataframe_median[[col]])] <- median(dataframe_median[[col]], na.rm = TRUE)
  } else {
    dataframe_median[[col]][is.na(dataframe_median[[col]])] <- mode(dataframe_median[[col]])
  }
}

print(colSums(is.na(dataframe_mean)))
print(colSums(is.na(dataframe_median)))

dataframe_mode <- dataframe
for (col in names(dataframe_mode)) {
  mode_value <- get_mode(dataframe_mode[[col]])
  dataframe_mode[[col]][is.na(dataframe_mode[[col]])] <- mode_value
}

colSums(is.na(dataframe_mode))


na_counts<-colSums(is.na(dataframe)) 
barplot(na_counts,  
        main = "Missing Values Count per Column",  
        xlab = "Columns",  
        ylab = "Missing Values",  
        col = "purple",
        las=2) 

detect_outliers <- function(data) {
  for(col_name in names(data)) {
    if(is.numeric(data[[col_name]])) {
      Q1 <- quantile(data[[col_name]], 0.25, na.rm = TRUE)
      Q3 <- quantile(data[[col_name]], 0.75, na.rm = TRUE)
      IQR <- Q3 - Q1
      
      lower_bound <- Q1 - 1.5 * IQR
      upper_bound <- Q3 + 1.5 * IQR
      
      outliers <- data[[col_name]][data[[col_name]] < lower_bound | data[[col_name]] > upper_bound]
      
      if(length(outliers) > 0) {
        cat("Outliers in column:", col_name, "\n")
        print(outliers)
        cat("\n")
      }
    }
  }
}

detect_outliers(dataframe)
handle_outliers_iqr <- function(data) {
  for (col_name in names(data)) {
    if (is.numeric(data[[col_name]])) {
      Q1 <- quantile(data[[col_name]], 0.25, na.rm = TRUE)
      Q3 <- quantile(data[[col_name]], 0.75, na.rm = TRUE)
      IQR <- Q3 - Q1
      
      lower_bound <- Q1 - 1.5 * IQR
      upper_bound <- Q3 + 1.5 * IQR
      
     
      data[[col_name]][data[[col_name]] < lower_bound | data[[col_name]] > upper_bound] <- NA
    }
  }
  return(data)
}

dataframe_clean <- handle_outliers_iqr(dataframe)

x <- dataframe$person_age
normalized <- (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
normalized

dataframe_cat_to_num <- dataframe


dataframe_cat_to_num$person_gender <- factor(dataframe_cat_to_num$person_gender, 
                                             levels = c("female", "male"), 
                                             labels = c(0, 1))


dataframe_cat_to_num$person_home_ownership <- factor(dataframe$person_home_ownership, 
                                          levels = c("RENT", "OWN", "MORTGAGE"), 
                                          labels = c(1, 2, 3))
head(dataframe_cat_to_num)
num_to_cat <- dataframe


num_to_cat$loan_status <- factor(num_to_cat$loan_status, 
                                 levels = c(0, 1), 
                                 labels = c("Declined", "Approved"))


num_to_cat$cb_person_cred_hist_length <- factor(num_to_cat$cb_person_cred_hist_length, 
                                                levels = c(2, 3, 4), 
                                                labels = c("LOW", "MEDIUM", "HIGH"))


head(num_to_cat)

duplicates <- dataframe[duplicated(dataframe), ]
duplicates

duplicates_row<-unique(dataframe)
duplicates_row



top_age <- dataframe %>% filter(person_age <= 25)
head(top_age)


top_income <- dataframe %>% filter(person_income > 50000)
head(top_income)

top_exp <- dataframe %>% filter(person_emp_exp >= 5)
head(top_exp)

top_interest <- dataframe %>% filter(loan_int_rate < 10)
head(top_interest)

top_credit <- dataframe %>% filter(credit_score > 700)
head(top_credit)

top_loan_amnt <- dataframe %>% filter(loan_amnt > 20000)
head(top_loan_amnt)

top_loan_percent_income <- dataframe %>% filter(loan_percent_income < 0.5)
head(top_loan_percent_income)

top_cred_hist <- dataframe %>% filter(cb_person_cred_hist_length >= 3)
head(top_cred_hist)

top_approved <- dataframe %>% filter(loan_status == 1)
head(top_approved)

top_prev_defaults <- dataframe %>% filter(previous_loan_defaults_on_file == "Yes")
head(top_prev_defaults)

top_male <- dataframe %>% filter(person_gender == "male")
head(top_male)

top_master <- dataframe %>% filter(person_education == "Master")
head(top_master)

top_rent <- dataframe %>% filter(person_home_ownership == "RENT")
head(top_rent)

top_medical <- dataframe %>% filter(loan_intent == "MEDICAL")
head(top_medical)

valid_dataframe <- dataframe

valid_dataframe$person_age <- as.numeric(valid_dataframe$person_age)
valid_dataframe$person_age[valid_dataframe$person_age < 0 | valid_dataframe$person_age > 100] <- NA
valid_dataframe$person_age[is.na(valid_dataframe$person_age)] <- median(valid_dataframe$person_age, na.rm = TRUE)

valid_dataframe$person_gender <- tolower(valid_dataframe$person_gender)
valid_dataframe$person_gender[valid_dataframe$person_gender %in% c("malee", "feemale")] <- NA
valid_dataframe$person_gender[is.na(valid_dataframe$person_gender)] <- names(sort(table(valid_dataframe$person_gender), decreasing = TRUE))[1]

valid_dataframe$person_education[is.na(valid_dataframe$person_education)] <- "Unknown"

valid_dataframe$person_income <- as.numeric(valid_dataframe$person_income)
cap <- quantile(valid_dataframe$person_income, 0.99, na.rm = TRUE)
valid_dataframe$person_income[valid_dataframe$person_income > cap] <- cap
valid_dataframe$person_income[is.na(valid_dataframe$person_income)] <- median(valid_dataframe$person_income, na.rm = TRUE)

valid_dataframe$person_emp_exp <- as.numeric(valid_dataframe$person_emp_exp)
valid_dataframe$person_emp_exp[valid_dataframe$person_emp_exp > 50] <- NA
valid_dataframe$person_emp_exp[is.na(valid_dataframe$person_emp_exp)] <- median(valid_dataframe$person_emp_exp, na.rm = TRUE)

valid_dataframe$person_home_ownership <- toupper(valid_dataframe$person_home_ownership)
valid_dataframe$person_home_ownership[valid_dataframe$person_home_ownership %in% c("RENTT", "OOWN")] <- NA
valid_dataframe$person_home_ownership[is.na(valid_dataframe$person_home_ownership)] <- names(sort(table(valid_dataframe$person_home_ownership), decreasing = TRUE))[1]

valid_dataframe$previous_loan_defaults_on_file[is.na(valid_dataframe$previous_loan_defaults_on_file)] <- "Unknown"

valid_dataframe <- valid_dataframe[!is.na(valid_dataframe$loan_status), ]

valid_dataframe


set.seed(42) 
balanced_df <- ovun.sample(loan_status ~ ., data = valid_dataframe, method = "over", seed = 42)$data

print(table(balanced_df$loan_status))


set.seed(123)
split <- sample.split(balanced_df$loan_status, SplitRatio = 0.70)
training_set <- subset(balanced_df, split == TRUE)
testing_set <- subset(balanced_df, split == FALSE)

cat("Dimensions of Training Set:", dim(training_set), "\n")
cat("Dimensions of Testing Set:", dim(testing_set), "\n\n")


cat("--- Statistical Analysis of Applicant Income (person_income) ---\n")
income_mean <- mean(training_set$person_income)
income_median <- median(training_set$person_income)
income_range <- range(training_set$person_income)
income_iqr <- IQR(training_set$person_income)
income_var <- var(training_set$person_income)
income_sd <- sd(training_set$person_income)

income_mean
income_median
income_range
income_iqr
income_var
income_sd


cat("--- Statistical Analysis of Loan Amount (loan_amnt) ---\n")
loan_mean <- mean(training_set$loan_amnt)
loan_median <- median(training_set$loan_amnt)
loan_range <- range(training_set$loan_amnt)
loan_iqr <- IQR(training_set$loan_amnt)
loan_var <- var(training_set$loan_amnt)
loan_sd <- sd(training_set$loan_amnt)

loan_mean
loan_median
loan_range
loan_iqr
loan_var
loan_sd

plot(
  training_set$person_income,
  training_set$loan_amnt,
  main = "Scatter Plot: Applicant Income vs Loan Amount",
  xlab = "Applicant Income",
  ylab = "Loan Amount",
  pch = 19,            
  col = rgb(0.2, 0.4, 0.6, 0.6) 
)
abline(lm(loan_amnt ~ person_income, data = training_set), col = "black", lwd = 2)


cat("--- Statistical Analysis of Applicant Education (person_education) ---\n")
education_mode <- mode(training_set$person_education)
cat("Mode (Most Frequent Category):", education_mode, "\n")
print(table(training_set$person_education))


cat("--- Statistical Analysis of Loan Intent (loan_intent) ---\n")
intent_mode <-mode(training_set$loan_intent)
cat("Mode (Most Frequent Category):", intent_mode, "\n")
print(table(training_set$loan_intent))


distinct(dataframe, person_gender, person_education, .keep_all = TRUE)
arrange(dataframe, desc(person_income))

select(dataframe, person_gender, person_income, loan_amnt)

rename_data <- rename(dataframe, income = person_income)
newcolumn_data <- mutate(dataframe, income_k = person_income / 1000)
newcolumn_data
newcolumn2_data <- transmute(dataframe, income_k = person_income / 1000)
summarize(dataframe, avg_income = mean(person_income, na.rm = TRUE))

dataframe %>%
  group_by(person_gender) %>%
  summarize(avg_income = mean(person_income, na.rm = TRUE))
rename_data









str(valid_dataframe)

head(valid_dataframe)




library(ggplot2)
library(dplyr)
library(scales)
library(forcats)
library(treemapify)  


scatter_plot2 <- ggplot(valid_dataframe, aes(x = person_age, y = credit_score, color = factor(loan_status))) +
  geom_point(alpha = 0.6) +
  labs(title = "Scatter Plot of Age vs. Credit Score",
       x = "Person Age",
       y = "Credit Score",
       color = "Loan Status") +
  theme_minimal()

print(scatter_plot2)

box_plot2 <- ggplot(valid_dataframe, aes(x = person_education, y = credit_score, fill = person_gender)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Box Plot of Credit Score by Education and Gender",
       x = "Education Level",
       y = "Credit Score",
       fill = "Gender") +
  theme_minimal()

print(box_plot2)

pie_data2 <- valid_dataframe %>%
  count(person_home_ownership) %>%
  mutate(percentage = n / sum(n))

pie_chart2 <- ggplot(pie_data2, aes(x = "", y = percentage, fill = person_home_ownership)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = scales::percent(percentage)), position = position_stack(vjust = 0.5)) +
  labs(title = "Pie Chart of Home Ownership Types", fill = "Home Ownership") +
  theme_void()

print(pie_chart2)

bar_chart2 <- ggplot(valid_dataframe, aes(y = fct_rev(fct_infreq(person_education)))) +
  geom_bar(fill = "darkorange") +
  labs(title = "Bar Chart of Education Levels",
       x = "Count",
       y = "Education") +
  theme_minimal()

print(bar_chart2)

install.packages("tibble")   # only if not installed
library(tibble)


corr_matrix2 <- valid_dataframe %>%
  select_if(is.numeric) %>%
  cor(use = "pairwise.complete.obs")

corr_melted2 <- as.data.frame(corr_matrix2) %>%
  rownames_to_column("var1") %>%
  tidyr::pivot_longer(-var1, names_to = "var2", values_to = "correlation")

heat_map2 <- ggplot(corr_melted2, aes(x = var1, y = var2, fill = correlation)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "Heatmap of Correlations")

print(heat_map2)

df_sample2 <- valid_dataframe %>% sample_n(min(300, nrow(valid_dataframe)))

bubble_chart2 <- ggplot(df_sample2, aes(x = person_age, y = person_income, size = person_emp_exp, color = person_gender)) +
  geom_point(alpha = 0.7) +
  scale_size(range = c(1, 12), name = "Employment Exp.") +
  labs(title = "Bubble Chart of Age, Income, and Employment Exp.",
       x = "Person Age",
       y = "Person Income",
       color = "Gender") +
  theme_minimal()

print(bubble_chart2)

