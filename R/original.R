source(here::here("R", "utilities.R"))

# Read data
data <- read.csv(here("data", "raw", "CCES22_Common_OUTPUT_vv_topost.csv"))

# Recoding----------------------------------------------------------------------
## Demographic variables--------------------------------------------------------

## Gender
data$gender4 <- as.character(data$gender4)
data$gender4_r <- case_when(
  data$gender4 == 1 ~ "Man",
  data$gender4 == 2 ~ "Woman",
  data$gender4 %in% c(3, 4) ~ "Other gender"
)

data$gender4_r <- factor(
  data$gender4_r,
  levels = c("Man", "Woman", "Other gender")
)

## Education
data$educ <- as.character(data$educ)
data$educ_r <- case_when(
  data$educ == 1 ~ "Under HS",
  data$educ == 2 ~ "HS",
  data$educ %in% c(3, 4, 5) ~ "College",
  data$educ == 6 ~ "post-grad"
)

data$educ_r <- factor(
  data$educ_r,
  levels = c("Under HS", "HS", "College", "post-grad"),
  labels = c("Under HS", "HS", "College", "post-grad")
)

## Race
table(data$race)
data$race <- as.character(data$race)
data$race_r <- case_when(
  data$race == 1 ~ "White",
  data$race == 2 ~ "Black",
  data$race == 3 ~ "Hispanic",
  data$race == 4 ~ "Asian",
  data$race %in% c(5, 6, 7, 8) ~ "Other race"
)

data$race_r <- factor(
  data$race_r,
  levels = c("White", "Black", "Hispanic", "Asian", "Other race")
)
table(data$race_r)


## state of Residence
data$inputstate <- as.character(data$inputstate)

## Region
data$region <- as.character(data$region)


### Party registration
#data$CC22_360 <- as.character(data$CC22_360)
#table(data$CC22_360)
#data$CC22_360_r <- case_when(
#  data$CC22_360 == 1 ~ "None",
#  data$CC22_360 == 2 ~ "Democratic party",
#  data$CC22_360 == 3 ~ "Republican party",
#  TRUE ~ NA_character_
#)
#data$CC22_360_r <- factor(
#  data$CC22_360_r,
#  levels = c("None", "Republican party", "Democratic party"),
#  labels = c("None", "Republican party", "Democratic party")
#)



## 7 point Party ID-----------------------------------------------------------
# R -> D(+)
# Not sure, independent, dk -> Non-partisan
table(data$pid7)
data$pid7 <- as.character(data$pid7)
data$pid7_r <- case_when(
  data$pid7 == 1 ~ "Strong Democrat",
  data$pid7 == 2 ~ "Not very strong Democrat",
  data$pid7 == 7 ~ "Strong Republican",
  data$pid7 == 6 ~ "Not very strong Republican",
  data$pid7 == 3 ~ "Lean Democrat",
  data$pid7 == 5 ~ "Lean Republican",
  data$pid7 %in% c(4, 8) ~ "Non-partisan"
)
data$pid7_r <- factor(
  data$pid7_r,
  levels = c(
    "Strong Republican", "Not very strong Republican", "Lean Republican",
    "Non-partisan", "Lean Democrat", "Not very strong Democrat", "Strong Democrat"
  )
)
table(data$pid7_r)
## independent variable--------------------------------------------------------
# 0 = Republican, 1 = Democrat
# Health care
data$CC22_327a_r <- ifelse(data$CC22_327a == 1, 1, 0)
table(data$CC22_327a)
table(data$CC22_327a_r)

data$CC22_327b_r <- ifelse(data$CC22_327b == 1, 1, 0)
table(data$CC22_327b)
table(data$CC22_327b_r)

data$CC22_327c_r <- ifelse(data$CC22_327c == 1, 0, 1)
table(data$CC22_327c)
table(data$CC22_327c_r)

# Gun control
data$CC22_330a_r <- ifelse(data$CC22_330a == 1, 0, 1)
table(data$CC22_330a)
table(data$CC22_330a_r)

data$CC22_330b_r <- ifelse(data$CC22_330b == 1, 1, 0)
table(data$CC22_330b)
table(data$CC22_330b_r)

data$CC22_330c_r <- ifelse(data$CC22_330c == 1, 0, 1)
table(data$CC22_330c)
table(data$CC22_330c_r)

data$CC22_330d_r <- ifelse(data$CC22_330d == 1, 1, 0)
table(data$CC22_330d)
table(data$CC22_330d_r)

data$CC22_330e_r <- ifelse(data$CC22_330e == 1, 1, 0)
table(data$CC22_330e)
table(data$CC22_330e_r)

data$CC22_330f_r <- ifelse(data$CC22_330f == 1, 0, 1)
table(data$CC22_330f)
table(data$CC22_330f_r)


# Immigration
data$CC22_331a_r <- ifelse(data$CC22_331a == 1, 1, 0)
table(data$CC22_331a)
table(data$CC22_331a_r)

data$CC22_331b_r <- ifelse(data$CC22_331b == 1, 0, 1)
table(data$CC22_331b)
table(data$CC22_331b_r)

data$CC22_331c_r <- ifelse(data$CC22_331c == 1, 0, 1)
table(data$CC22_331c)
table(data$CC22_331c_r)

data$CC22_331d_r <- ifelse(data$CC22_331d == 1, 0, 1)
table(data$CC22_331d)
table(data$CC22_331d_r)

# Abortion

data$CC22_332a_r <- ifelse(data$CC22_332a == 1, 1, 0)
table(data$CC22_332a)
table(data$CC22_332a_r)

data$CC22_332d_r <- ifelse(data$CC22_332d == 1, 0, 1)
table(data$CC22_332d)
table(data$CC22_332d_r)

data$CC22_332e_r <- ifelse(data$CC22_332e == 1, 0, 1)
table(data$CC22_332e)
table(data$CC22_332e_r)

data$CC22_332f_r <- ifelse(data$CC22_332f == 1, 0, 1)
table(data$CC22_332f)
table(data$CC22_332f_r)

# Environment
data$CC22_333a_r <- ifelse(data$CC22_333a == 1, 1, 0)
table(data$CC22_333a)
table(data$CC22_333a_r)

data$CC22_333b_r <- ifelse(data$CC22_333b == 1, 1, 0)
table(data$CC22_333b)
table(data$CC22_333b_r)

data$CC22_333c_r <- ifelse(data$CC22_333c == 1, 1, 0)
table(data$CC22_333c)
table(data$CC22_333c_r)

data$CC22_333d_r <- ifelse(data$CC22_333d == 1, 1, 0)
table(data$CC22_333d)
table(data$CC22_333d_r)

data$CC22_333e_r <- ifelse(data$CC22_333e == 1, 0, 1)
table(data$CC22_333e)
table(data$CC22_333e_r)

# Rate your ideology
## 0: Conservative ~ 1: Liberal
data$CC22_340a <- as.character(data$CC22_340a)
table(data$CC22_340a)
data$CC22_340a_r <- case_when(
  data$CC22_340a == 1 ~ "Very liberal",
  data$CC22_340a == 2 ~ "Liberal",
  data$CC22_340a == 3 ~ "Somewhat liberal",
  data$CC22_340a == 4 ~ "Moderate",
  data$CC22_340a == 5 ~ "Somewhat conservative",
  data$CC22_340a == 6 ~ "Conservative",
  data$CC22_340a == 7 ~ "Very conservative",
  TRUE ~ NA_character_
)

data$CC22_340a_r <- factor(
  data$CC22_340a_r,
  levels = c(
    "Very conservative", "Conservative", "Somewhat conservative",
    "Moderate", "Somewhat liberal", "Liberal", "Very liberal"
  ),
  labels = c(1, 2, 3, 4, 5, 6, 7)
)
table(data$CC22_340a_r)
## dependent variable-----------------------------------------------------------
### 2020 president election turnout---------------------------------------------

table(data$presvote20post)
data$presvote20post <- as.character(data$presvote20post)
data$presvote20post_r <- case_when(
  data$presvote20post %in% c(1, 2, 3, 4, 5) ~ "Yes",
  data$presvote20post == 6 ~ "No"
)
data$presvote20post_r <- factor(data$presvote20post_r,
                                levels = c("No", "Yes"),
                                labels = c(0, 1)
)

table(data$presvote20post_r)
class(data$presvote20post_r)

### political interest----------------------------------------------------------
# 3 : most of the time
# 2 : some ot the time
# 1 : only now and then
# 0 : Hardly at all & Don't know
table(data$newsint)
data$newsint_r <- case_when(
  data$newsint == 1 ~ 3,
  data$newsint == 2 ~ 2,
  data$newsint == 3 ~ 1,
  data$newsint %in% c(4, 7) ~ 0,
) 
table(data$newsint_r)

### money donate----------------------------------------------------------------
data$CC22_430b_r <- apply(data[, c("CC22_430b_1", "CC22_430b_2", "CC22_430b_3",
                                   "CC22_430b_4","CC22_430b_5", "CC22_430b_6", 
                                   "CC22_430b_7", "CC22_430b_8", 
                                   "CC22_430b_9", "CC22_430b_10")], 1, function(row) {
                                     if(any(row == 1, na.rm = TRUE)) {
                                       return(1)
                                     } else {
                                       return(0)
                                     }
                                   })
data$CC22_430b_r <- ifelse(data$CC22_430b_1 == 1|data$CC22_430b_2 == 1|
                             data$CC22_430b_3 == 1|data$CC22_430b_4 == 1|
                             data$CC22_430b_5 == 1|data$CC22_430b_6 == 1|
                             data$CC22_430b_7 == 1|data$CC22_430b_8 == 1|
                             data$CC22_430b_9 == 1|data$CC22_430b_10 == 1, 1, 0)
table(data$CC22_430b_r)

# Operational ideology----------------------------------------------------------
## How many 'issue == 1'

data <- data %>%
  mutate(
    sum_ones = rowSums(
      select(
        ., CC22_327a_r, CC22_327b_r, CC22_327c_r,
        CC22_330a_r, CC22_330b_r, CC22_330c_r, CC22_330d_r,
        CC22_330e_r, CC22_330f_r,
        CC22_331a_r, CC22_331b_r, CC22_331c_r, CC22_331d_r,
        CC22_332a_r, CC22_332d_r, CC22_332e_r, CC22_332f_r,
        CC22_333a_r, CC22_333b_r, CC22_333c_r, CC22_333d_r, CC22_333e_r
      )
    )
  )

## exclude "NA" or "symbolic moderate"
filtered_data <- data %>%
  filter(
    !is.na(pid7_r) & !is.na(CC22_340a_r) &
      !is.na(gender4_r) & !is.na(educ_r) &
      !is.na(race_r) & !is.na(inputstate) &
      !is.na(sum_ones)& CC22_340a_r != "4"
  )


## smybolic ido: facotr --> numeric으로: 대소 비교를 통한 sub-grouping
# (이걸 왜 했는지 기억이 안나네)
filtered_data$CC22_340a_r_n <-
  as.numeric(as.character(filtered_data$CC22_340a_r))
class(filtered_data$CC22_340a_r_n)

table(filtered_data$CC22_340a_r)


## Distinguish symbolic liberal and conservative
# data$CC22_340a_r < 4: symbolic conservative
filtered_data <- filtered_data %>%
  mutate(sym_C = ifelse(CC22_340a_r_n < 4, 1, 0))


# data$CC22_340a_r > 4: symbolic liberal
filtered_data <- filtered_data %>%
  mutate(sym_L = ifelse(CC22_340a_r_n > 4, 1, 0))


# 1. Distribution of data$sym_L == 1
plot_sym_L <- ggplot(filtered_data %>% filter(sym_L == 1), aes(x = sum_ones)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black") +
  labs(
    title = "symbolic liberal",
    x = "Liberal issue support",
    y = "number of observations"
  ) +
  theme_minimal()

# 2. Distribution of data$sym_C == 1
plot_sym_C <- ggplot(filtered_data %>% filter(sym_C == 1), aes(x = sum_ones)) +
  geom_histogram(binwidth = 1, fill = "red", color = "black") +
  labs(
    title = "symbolic conservative",
    x = "Liberal issue support",
    y = "number of obervations"
  ) +
  theme_minimal()

# Graph visualization
plot_sym_L + plot_sym_C


# Mismatch/Incongruity----------------------------------------------------------
## 2 levels of classification---------------------------------------------------

# Find incongruous observations from each group(sym_L and sym_C)
filtered_data <- filtered_data %>%
  mutate(
    sym_L_inco = ifelse(sym_L == 1 & sum_ones < 11, 1, 0),
    sym_C_inco = ifelse(sym_C == 1 & sum_ones >= 11, 1, 0)
  )

# Total incongruity regardless of symbolic ideology (data$inco)
filtered_data <- filtered_data %>%
  mutate(inco = ifelse(sym_L_inco == 1 | sym_C_inco == 1, 1, 0))

table(filtered_data$sym_L_inco)
table(filtered_data$sym_C_inco)
table(filtered_data$inco)

## Distribution of incongruous electorate---------------------------------------

# Number of sym_L, sym_C observations
num_sym_L <- sum(filtered_data$sym_L == 1, na.rm = TRUE)
num_sym_L
num_sym_L_inco <- sum(filtered_data$sym_L_inco == 1, na.rm = TRUE)
num_sym_L_inco

num_sym_C <- sum(filtered_data$sym_C == 1, na.rm = TRUE)
num_sym_C
num_sym_C_inco <- sum(filtered_data$sym_C_inco == 1, na.rm = TRUE)
num_sym_C_inco

# ratio by symbolic ideology
num_sym_L_inco / num_sym_L
num_sym_C_inco / num_sym_C

# Total ratio
num_inco <- sum(filtered_data$inco == 1, na.rm = TRUE)
num_inco

num_inco / (num_sym_L + num_sym_C)

# mean, median, sd
median_sym_L <-
  median(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)
mean_sym_L <-
  mean(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)
sd_sym_L <-
  sd(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)

median_sym_C <-
  median(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)
mean_sym_C <-
  mean(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)
sd_sym_C <-
  sd(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)

# Output of the results
median_sym_L
mean_sym_L
sd_sym_L

median_sym_C
mean_sym_C
sd_sym_C

# Regression--------------------------------------------------------------------
## m1: Interaction term of (pid7) and incongruity-------------------------------
filtered_data1 <- filtered_data %>%
  filter(
    !is.na(presvote20post_r)
  )
## turnout <-- numeric 
filtered_data1$presvote20post_r <-
  as.numeric(as.character(filtered_data1$presvote20post_r))
class(filtered_data1$presvote20post_r)

m1 <- lm(
  presvote20post_r ~
    inco + pid7_r + CC22_340a_r + pid7_r:inco +
    gender4_r + educ_r + race_r + inputstate,
  data = filtered_data1
)
summary(m1)

## Result1
stargazer(m1, type = "text", align = TRUE, no.space = TRUE)


## m2: political interest ~ incongruity-----------------------------------------
filtered_data2 <- filtered_data %>%
  filter(
    !is.na(newsint_r)
  )

m2 <- lm(
  newsint_r ~
    inco + pid7_r + CC22_340a_r + pid7_r:inco +
    gender4_r + educ_r + race_r + inputstate,
  data = filtered_data2
)
summary(m2)

## Result2
stargazer(m2, type = "text", align = TRUE, no.space = TRUE)

## m3: money donation ~ incongruity---------------------------------------------
filtered_data3 <- filtered_data %>%
  filter(
    !is.na(CC22_430b_r)
  )
m3 <- lm(CC22_430b_r ~ inco + pid7_r + CC22_340a_r + pid7_r:inco +
           gender4_r + educ_r + race_r + inputstate,
         data = filtered_data)
summary(m3)

## Result3
stargazer(m3, type = "text", align = TRUE, no.space = TRUE)

