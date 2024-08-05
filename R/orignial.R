install.packages("haven")
install.packages("gmodels", repos = "http://cran.r-project.org")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("patchwork")
install.packages("stargazer")
library(haven)
library(gmodels)
library(dplyr)
library(ggplot2)
library(patchwork)
library(scales)
library(stargazer)

# 파일 경로 확인 및 현재 작업 디렉토리 설정
file_path <- "C:/Users/82108/Desktop/Master/Mismatch_ideo/CCES22_Common_OUTPUT_vv_topost.csv"
setwd("C:/Users/82108/Desktop/Master/Mismatch_ideo")  # 파일이 있는 디렉토리로 변경

# 데이터 불러오기
data <- read.csv(file_path)

# Recoding--------------------------------------------------
## 인구통계 + 통제 변수--------------------------------------

## Gender
data$gender4 <- as.character(data$gender4)
data$gender4_r = case_when(
  data$gender4 == 1 ~ "Man",
  data$gender4 == 2 ~ "Woman",
  data$gender4 %in% c(3, 4) ~ "Other gender")

data$gender4_r <- factor(
  data$gender4_r, levels = c("Man", "Woman", "Other gender"),
  labels = c("Man", "Woman", "Other gender")
)

## Education
data$educ <- as.character(data$educ)
data$educ_r = case_when(
  data$educ == 1 ~ "Under HS",
  data$educ == 2 ~ "HS",
  data$educ %in% c(3, 4, 5) ~ "College",
  data$educ == 6 ~ "post-grad")

data$educ_r <- factor(
  data$educ_r, levels = c("Under HS", "HS", "College", "post-grad"),
  labels = c("Under HS", "HS", "College", "post-grad"))

## Race
table(data$race)
data$race <- as.character(data$race)
data$race_r = case_when(
  data$race == 1 ~ "White",
  data$race == 2  ~ "Black",
  data$race == 3 ~ "Hispanic",
  data$race == 4 ~ "Asian",
  data$race %in% c(5, 6, 7, 8) ~ "Other race"
)

data$race_r <- factor(
  data$race_r, levels = c("White","Black", "Hispanic", "Asian", "Other race"),
  labels = c("White","Black", "Hispanic", "Asian", "Other race")
)
table(data$race_r)

## 7 point Party ID
# R -> D(+)
# Not sure, independent, dk -> Non-partisan으로 다 묶음
table(data$pid7)
data$pid7 <- as.character(data$pid7)
data$pid7_r = case_when(
  data$pid7 == 1 ~ "Strong Democrat",
  data$pid7 == 2 ~ "Not very strong Democrat",
  data$pid7 == 7~ "Strong Republican",
  data$pid7 == 6 ~ "Not very strong Republican",
  data$pid7 == 3 ~ "Lean Democrat",
  data$pid7 == 5 ~ "Lean Republican",
  data$pid7 %in% c(4, 8) ~ "Non-partisan"
)
data$pid7_r <- factor(
  data$pid7_r, levels = c("Strong Republican", "Not very strong Republican", "Lean Republican", "Non-partisan", "Lean Democrat", "Not very strong Democrat", "Strong Democrat"),
  labels = c("Strong Republican", "Not very strong Republican", "Lean Republican", "Non-partisan", "Lean Democrat", "Not very strong Democrat", "Strong Democrat")
)
table(data$pid7_r)

## state of Residence
data$inputstate <- as.character(data$inputstate)

## Region
data$region <- as.character(data$region)

##Party registration
data$CC22_360 <- as.character(data$CC22_360)
table(data$CC22_360)
data$CC22_360_r = case_when(
  data$CC22_360 == 1 ~ "None",
  data$CC22_360 == 2 ~ "Democratic party",
  data$CC22_360 == 3 ~ "Republican party",
  TRUE ~ NA_character_
)
data$CC22_360_r <- factor(
  data$CC22_360_r, 
  levels = c("None", "Republican party", "Democratic party"),
  labels = c("None", "Republican party", "Democratic party")
)

table(data$CC22_360_r)
## 독립변수-----------------------------------------------
# 0 = Republican, 1 = Demorat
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


#Immigration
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

#Abortion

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

#Environment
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

#Rate your ideology
## 0: Conservative ~ 1: Liberal
data$CC22_340a <- as.character(data$CC22_340a)
table(data$CC22_340a)
data$CC22_340a_r = case_when(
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
  data$CC22_340a_r, levels = c("Very conservative", "Conservative", "Somewhat conservative", "Moderate", "Somewhat liberal", "Liberal", "Very liberal"),
  labels = c(1, 2, 3, 4, 5, 6, 7)
)
table(data$CC22_340a_r)
##종속변수-----------------------------------------------------
#2020대선 turnout

table(data$presvote20post)
data$presvote20post <- as.character(data$presvote20post)
data$presvote20post_r = case_when(
  data$presvote20post %in% c(1, 2, 3, 4, 5) ~ "Yes",
  data$presvote20post == 6 ~ "No"
)
data$presvote20post_r <- factor(data$presvote20post_r, levels = c("No", "Yes"),
                                labels = c(0, 1))

table(data$presvote20post_r)
class(data$presvote20post_r)





#Operational ideology-----------------------------
## 각 관측치 별로 몇개의 issue == 1이 있는지 파악하기

data <- data %>%
  mutate(sum_ones = rowSums(select(., CC22_327a_r, CC22_327b_r, CC22_327c_r, 
                                   CC22_330a_r, CC22_330b_r, CC22_330c_r, CC22_330d_r, CC22_330e_r, CC22_330f_r, 
                                   CC22_331a_r, CC22_331b_r, CC22_331c_r, CC22_331d_r, 
                                   CC22_332a_r, CC22_332d_r, CC22_332e_r, CC22_332f_r, 
                                   CC22_333a_r, CC22_333b_r, CC22_333c_r, CC22_333d_r, CC22_333e_r)))




## NA나 상징적 중도가 없는 프레임 생성
filtered_data <- data %>%
  filter(!is.na(presvote20post_r) & !is.na(pid7_r) & !is.na(CC22_340a_r) & 
           !is.na(gender4_r) & !is.na(educ_r) & 
           !is.na(race_r) & !is.na(inputstate) & !is.na(sum_ones) & CC22_340a_r != "4")



## smybolic을 facotr에서 numeric으로: 대소 비교를 통한 sub-grouping
filtered_data$CC22_340a_r_n <- as.numeric(as.character(filtered_data$CC22_340a_r))
class(filtered_data$CC22_340a_r_n)

table(filtered_data$CC22_340a_r)


## 상징적 진보와 상징적 보수의 구분
# data$CC22_340a_r < 4: 상징적 보수인 관측치들
filtered_data <- filtered_data %>%
  mutate(sym_C = ifelse(CC22_340a_r_n < 4, 1, 0)
  )


# data$CC22_340a_r > 4: 상징적 진보인 관측치들
filtered_data <- filtered_data %>%
  mutate(sym_L = ifelse(CC22_340a_r_n > 4, 1, 0)
  )


# 1. data$sym_L == 1 인 관측치들의 sum_ones 분포
plot_sym_L <- ggplot(filtered_data %>% filter(sym_L == 1), aes(x = sum_ones)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black") +
  labs(title = "상징적 진보",
       x = "진보이슈 지지수",
       y = "관측치") +
  theme_minimal()

# 2. data$sym_C == 1 인 관측치들의 sum_ones 분포
plot_sym_C <- ggplot(filtered_data %>% filter(sym_C == 1), aes(x = sum_ones)) +
  geom_histogram(binwidth = 1, fill = "red", color = "black") +
  labs(title = "상징적 보수",
       x = "진보이슈 지지수",
       y = "관측치") +
  theme_minimal()

# 그래프 출력
plot_sym_L + plot_sym_C


# 각각 분포의 median: 진보 = 7, 보수 = 20
# Mismatch-----------------------------------------------------------------------
## 2 levels of classification------------------------------------------------------

# 상징적 진보, 보수 별로 비일관적인 관측치들 분리
filtered_data <- filtered_data %>%
  mutate(sym_L_inco = ifelse(sym_L == 1 & sum_ones < 11, 1, 0),
         sym_C_inco = ifelse(sym_C == 1 & sum_ones >= 11, 1, 0)
  )

# data$inco: 상징적 이념과 무관한 전체 비일관적 관측치
filtered_data <- filtered_data %>%
  mutate(inco = ifelse(sym_L_inco == 1 | sym_C_inco == 1, 1, 0))

table(filtered_data$sym_L_inco)
table(filtered_data$sym_C_inco)
table(filtered_data$inco)

##비일관적인 유권자는 몇 퍼센트?------------------------------------------------

# 상징 진보, 보수 각각 관측치 수
num_sym_L <- sum(filtered_data$sym_L == 1, na.rm = TRUE)
num_sym_L
num_sym_L_inco <- sum(filtered_data$sym_L_inco == 1, na.rm = TRUE)
num_sym_L_inco

num_sym_C <- sum(filtered_data$sym_C == 1, na.rm = TRUE)
num_sym_C
num_sym_C_inco <- sum(filtered_data$sym_C_inco == 1, na.rm = TRUE)
num_sym_C_inco

# 비율
num_sym_L_inco/ num_sym_L
num_sym_C_inco / num_sym_C

# 전체 비율
num_inco <- sum(filtered_data$inco == 1, na.rm = TRUE)
num_inco

num_inco / (num_sym_L + num_sym_C)

# 상징적 보수, 진보 각각 평균값, 중앙값, 표준편차
median_sym_L <- median(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)
mean_sym_L <- mean(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)
sd_sym_L <- sd(filtered_data$sum_ones[filtered_data$sym_L == 1], na.rm = TRUE)

median_sym_C <- median(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)
mean_sym_C <- mean(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)
sd_sym_C <- sd(filtered_data$sum_ones[filtered_data$sym_C == 1], na.rm = TRUE)


# Output the results
median_sym_L
mean_sym_L
sd_sym_L

median_sym_C
mean_sym_C
sd_sym_C

#회귀분석--------------------------------------------------------
## 종속 변수를 숫자형으로 변환
filtered_data$presvote20post_r <- as.numeric(as.character(filtered_data$presvote20post_r))
class(filtered_data$presvote20post_r)
m<- lm(presvote20post_r ~ inco + pid7_r+ CC22_340a_r + gender4_r + educ_r + race_r + inputstate, data = filtered_data)
summary(m)

## 결과표 예쁘게 출력
stargazer(m, type = "text", align = TRUE, no.space = TRUE)


## 정당일체감(pid7)과 비일관성의 상호작용 항 포함(pid는 독립변수 측정에 사용되지 않았음)
m2 <- lm(presvote20post_r ~ inco + pid7_r+ CC22_340a_r+ pid7_r:inco + gender4_r + educ_r + race_r + inputstate, data = filtered_data)
summary(m2)

## 결과표 예쁘게 출력
stargazer(m2, type = "text", align = TRUE, no.space = TRUE)