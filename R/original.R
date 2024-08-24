source(here::here("R", "utilities.R"))

# Read data 2022
data <- read.csv(here("data", "raw", "CCES22_Common_OUTPUT_vv_topost.csv"))

# Recoding----------------------------------------------------------------------
## Demographic variables--------------------------------------------------------

## Age
data$age <- 2022 - data$birthyr

class(data$age)
table(data$age)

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
  levels = c("Under HS", "HS", "College", "post-grad")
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

## family income
# "Prefer not to say" excluded(NA)
data$faminc_new <- as.character(data$faminc_new)
data$faminc_new_r <- case_when(
  data$faminc_new == 1 ~ "1",
  data$faminc_new == 2 ~ "2",
  data$faminc_new == 3 ~ "3",
  data$faminc_new == 4 ~ "4",
  data$faminc_new == 5 ~ "5",
  data$faminc_new == 6 ~ "6",
  data$faminc_new == 7 ~ "7",
  data$faminc_new == 8 ~ "8",
  data$faminc_new == 9 ~ "9",
  data$faminc_new == 10 ~ "10",
  data$faminc_new == 11 ~ "11",
  data$faminc_new == 12 ~ "12",
  data$faminc_new == 13 ~ "13",
  data$faminc_new == 14 ~ "14",
  data$faminc_new == 15 ~ "15",
  data$faminc_new == 16 ~ "16",
  data$faminc_new == 97 ~ NA
)

data$faminc_new_r <- factor(
  data$faminc_new_r,
  levels = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11",
             "12", "13", "14", "15", "16")
)
table(data$faminc_new)
table(data$faminc_new_r)


## state of Residence
data$inputstate <- as.character(data$inputstate)

## religion
data$religpew <- as.character(data$religpew)
data$relig <- case_when(
  data$religpew == 1 ~ "Protestant",
  data$religpew == 2 ~ "Roman Catholic",
  data$religpew == 3 ~ "Mormon",
  data$religpew == 4 ~ "Eastern Orthodox ",
  data$religpew == 5 ~ "Jewish",
  data$religpew == 6 ~ "Muslim",
  data$religpew == 7 ~ "Buddhist",
  data$religpew == 8 ~ "Hindu",
  data$religpew == 9 ~ "Atheist",
  data$religpew == 10 ~ "Agnostic",
  data$religpew == 11 ~ "None",
  data$religpew == 12 ~ "etc",
)
class(data$religpew)

## Voter Registartion
data$votereg_r <- case_when(
  data$votereg == 1 ~ "Yes",
  data$votereg == 2 ~ "No",
  data$votereg == 3 ~ "Don't know"
)
data$votereg_r <- factor(data$votereg_r, levels = c("Yes", "No", "Don't know"))

table(data$votereg)
class(data$votereg_r)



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

### media exposure -------------------------------------------------------------
data$midex24 <- ifelse(data$CC22_300_1 == 1 | data$CC22_300_2 == 1 |
                       data$CC22_300_3 == 1 | data$CC22_300_4 == 1 |
                       data$CC22_300_5 == 2, 1, 0)
data$midex24 <- case_when(
  data$midex24 == 1 ~ "Yes",
  data$midex24 == 0 ~ "No"
)
data$midex24 <- factor(data$midex24, levels = c("No", "Yes"))

table(data$midex24)


class(data$midex24)


## 7 point Party ID-------------------------------------------------------------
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
data$sym_ideo <- case_when(
  data$CC22_340a == 1 ~ "Very liberal",
  data$CC22_340a == 2 ~ "Liberal",
  data$CC22_340a == 3 ~ "Somewhat liberal",
  data$CC22_340a == 4 ~ "Moderate",
  data$CC22_340a == 5 ~ "Somewhat conservative",
  data$CC22_340a == 6 ~ "Conservative",
  data$CC22_340a == 7 ~ "Very conservative",
  TRUE ~ NA_character_
)

data$sym_ideo <- factor(
  data$sym_ideo,
  levels = c(
    "Very conservative", "Conservative", "Somewhat conservative",
    "Moderate", "Somewhat liberal", "Liberal", "Very liberal"
  ),
  labels = c(1, 2, 3, 4, 5, 6, 7)
)
table(data$sym_ideo)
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

### Political participation-----------------------------------------------------
## Contact a public official 
data$CC22_430a_5 <- as.character(data$CC22_430a_5)
data$cntpubof <- case_when(
  data$CC22_430a_5 == 1 ~ "1",
  data$CC22_430a_5 == 2 ~ "0"
)

table(data$cntpubof)

## Donate money to a candidate, campaign, or political organization
data$CC22_430a_6 <- as.character(data$CC22_430a_6)
data$mondon <- case_when(
  data$CC22_430a_6 == 1 ~ "1",
  data$CC22_430a_6 == 2 ~ "0"
)

table(data$mondon)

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

### exclude "NA" or "symbolic moderate"-----------------------------------------
filtered_data <- data %>%
  filter(
    !is.na(pid7_r) & !is.na(sym_ideo) &
      !is.na(gender4_r) & !is.na(educ_r) &
      !is.na(race_r) & !is.na(faminc_new_r) &
      !is.na(age) & !is.na(relig) &
      !is.na(inputstate) & !is.na(newsint_r) &
      !is.na(sum_ones) & sym_ideo != "4"
  )


## smybolic ido: facotr --> numeric으로: 대소 비교를 통한 sub-grouping
# (이걸 왜 했는지 기억이 안나네)
filtered_data$sym_ideo_n <-
  as.numeric(as.character(filtered_data$sym_ideo))
class(filtered_data$sym_ideo_n)

table(filtered_data$sym_ideo)


## Distinguish symbolic liberal and conservative
# data$sym_ideo < 4: symbolic conservative
filtered_data <- filtered_data %>%
  mutate(sym_C = ifelse(sym_ideo_n < 4, 1, 0))


# data$sym_ideo > 4: symbolic liberal
filtered_data <- filtered_data %>%
  mutate(sym_L = ifelse(sym_ideo_n > 4, 1, 0))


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
    inco + pid7_r + newsint_r + midex24 + votereg_r+ pid7_r:inco + age + relig + 
    gender4_r + faminc_new_r + educ_r + race_r + inputstate,
  data = filtered_data1
)
summary(m1)

## Result1
stargazer(m1, type = "text", align = TRUE, no.space = TRUE)

## m2, 3: Political participation ~ incongruity------------------------------------
filtered_data2 <- filtered_data %>%
  filter(
    !is.na(cntpubof)
  )
filtered_data2$cntpubof <-
  as.numeric(as.character(filtered_data2$cntpubof))
class(filtered_data2$cntpubof)

m2 <- lm(
  cntpubof ~ inco + pid7_r + newsint_r + midex24 + votereg_r + pid7_r:inco +
    age + relig + gender4_r + faminc_new_r + educ_r + race_r + inputstate,
  data = filtered_data2
)
summary(m2)

## Result2
stargazer(m2, type = "text", align = TRUE, no.space = TRUE)

## m3
filtered_data3 <- filtered_data %>%
  filter(
    !is.na(mondon)
  )
filtered_data3$mondon <-
  as.numeric(as.character(filtered_data3$mondon))
class(filtered_data3$mondon)
m3 <- lm(
  mondon ~ inco + pid7_r  + newsint_r + midex24 + votereg_r + pid7_r:inco +
    age + relig + gender4_r + faminc_new_r + educ_r + race_r + inputstate,
  data = filtered_data3
)
summary(m3)

## Result3
stargazer(m3, type = "text", align = TRUE, no.space = TRUE)



