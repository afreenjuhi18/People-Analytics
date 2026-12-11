# install.packages(c("dplyr", "readr", "stringr"))   # run once if needed
library(dplyr)    # data manipulation (filter, joins, distinct)
library(readr)    # read_csv / write_csv
library(stringr)  # text cleaning (str_trim)

getwd()       # should be your folder
list.files()  # should list both CSV files

#2. Import and inspect the datasets
# Employee_ID forced to text so IDs are never treated as numbers
emp_raw <- read_csv("HRM4020_NorthStar_Employee_Master.csv",
                    col_types = cols(Employee_ID = col_character()))
lp_raw  <- read_csv("HRM4020_NorthStar_Learning_Performance.csv",
                    col_types = cols(Employee_ID = col_character()))

emp <- emp_raw   # work on copies; the raw data stays untouched
lp  <- lp_raw

dim(emp); dim(lp)                    # observations x variables
names(emp); names(lp)                # variable names
glimpse(emp); glimpse(lp)            # data types
summary(emp); summary(lp)            # descriptive statistics
colSums(is.na(emp)); colSums(is.na(lp))   # missing values per variable
table(emp$Department); table(emp$Job_Level)  # categories

#3. Assess the linking variable
n_distinct(emp$Employee_ID); nrow(emp)   # unique vs total rows
n_distinct(lp$Employee_ID);  nrow(lp)

emp$Employee_ID[duplicated(emp$Employee_ID)]   # which ID repeats?
emp %>% filter(Employee_ID == "E017")          # look at it

sum(is.na(emp$Employee_ID)); sum(is.na(lp$Employee_ID))   # blank IDs
sum(emp$Employee_ID != str_trim(emp$Employee_ID))         # stray spaces
sum(lp$Employee_ID  != str_trim(lp$Employee_ID))

setdiff(emp$Employee_ID, lp$Employee_ID)   # in master only
setdiff(lp$Employee_ID, emp$Employee_ID)   # in learning only

#4. Missing data 
emp[!complete.cases(emp), ]   # rows with any NA (should be none)
lp[!complete.cases(lp), ]

#5. Duplicate record
emp[duplicated(emp), ]   # fully identical rows
lp[duplicated(lp), ]

emp <- distinct(emp)     # keep one copy of identical rows
nrow(emp)                # 40
anyDuplicated(emp$Employee_ID)   # 0 = no repeated IDs left

#6. Errors, inconsistencies and unusual values
table(emp$Department)    # "HR" vs "Human Resources"
emp$Department[emp$Department == "HR"] <- "Human Resources"
table(emp$Department)    # HR is merged: Human Resources = 7

# Plausible ranges
summary(emp$Tenure_Years); summary(emp$Salary)
summary(lp$Training_Hours); summary(lp$Performance_Rating); summary(lp$Engagement_Score)

# Statistical outliers (empty numeric(0) means none)
boxplot.stats(emp$Tenure_Years)$out
boxplot.stats(emp$Salary)$out
boxplot.stats(lp$Training_Hours)$out
boxplot.stats(lp$Performance_Rating)$out

# Impossible values (all should be 0)
sum(emp$Tenure_Years < 0); sum(emp$Salary <= 0); sum(lp$Training_Hours < 0, na.rm = TRUE)
sum(lp$Performance_Rating < 1 | lp$Performance_Rating > 5, na.rm = TRUE)

#7. Prepare relevant variable
emp$Department <- factor(emp$Department)    # categorical
emp$Job_Level  <- factor(emp$Job_Level,     # categorical with a natural order
                         levels = c("L1", "L2", "L3", "L4"), ordered = TRUE)
str(emp); str(lp)    # numeric columns are already numeric; ID stays text

#9. Combine the datasets
only_emp <- anti_join(emp, lp, by = "Employee_ID")   # master with no learning record
only_lp  <- anti_join(lp, emp, by = "Employee_ID")   # learning with no master record
only_emp; only_lp          # E040 and E041

combined <- inner_join(emp, lp, by = "Employee_ID")  # keep IDs present in BOTH
nrow(combined)             # 39

final <- combined %>% filter(!is.na(Training_Hours), !is.na(Performance_Rating))
nrow(final)                # 37
setdiff(combined$Employee_ID, final$Employee_ID)   # E006 E025

# Validate the prepared dataset

dim(final)                          # 37 x 8
colSums(is.na(final))               # all 0
anyDuplicated(final$Employee_ID)    # 0
str(final); summary(final)          # types and ranges
table(final$Department); table(final$Job_Level)
all(final$Employee_ID %in% emp$Employee_ID & final$Employee_ID %in% lp$Employee_ID)  # TRUE

write_csv(final, "NorthStar_Prepared_Dataset.csv")
