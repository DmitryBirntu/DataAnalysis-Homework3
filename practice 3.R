#--------------------start-------------------------------
# Get current working directory
getwd()
#----------------read dataset--------------------------
data_for_analysis<-read.csv("data_for_analysis.csv")

#-----------descriptive statistics------------------
summary(data_for_analysis)
#-----------for publication tables-----------------
#---------------Creating a custom table--------------
# Homework: Creating a custom table with descriptive statistics results
install.packages("gtsummary")
install.packages(c("cardx", "cards"))
library(cardx)
library(gtsummary)

tbl_summary(data_for_analysis)  # Automatic table
tbl_summary(data_for_analysis, by = outcome)  # By groups

#--------------Statistical Tests---------------------
value_outcome1<-data_for_analysis[data_for_analysis$outcome=="1",]$lipids1
hist(value_outcome1, col = "lightblue")

qqnorm(value_outcome1, main = "Q-Q Plot")
qqline(value_outcome1, col = "red", lwd = 2)

# Shapiro-Wilk test (for n < 5000)
shapiro.test(value_outcome1)


value_outcome0<-data_for_analysis[data_for_analysis$outcome=="0",]$lipids1
hist(value_outcome0, col = "lightgreen")

qqnorm(value_outcome0, main = "Q-Q Plot")
qqline(value_outcome0, col = "red", lwd = 2)

# Shapiro-Wilk test (for n < 5000)
shapiro.test(value_outcome0)

#-------Levene's Test for Homogeneity of Variance--------------
install.packages("car")
library(car)
str(data_for_analysis)
data_for_analysis$outcome<- as.factor(data_for_analysis$outcome)
car::leveneTest(lipids1 ~ outcome, data = data_for_analysis)
#---------------Application of the Brunner-Munzel test----------
install.packages("lawstat")
library(lawstat)
group1 <- data_for_analysis$lipids1[data_for_analysis$outcome == "0"]
group2 <- data_for_analysis$lipids1[data_for_analysis$outcome == "1"]

brunner.munzel.test(group1, group2)
#-------------comparison of results with other tests--------------
t.test(group1, group2)
wilcox.test(group1, group2)

#----------------------------EDA----------------------------------
install.packages("DataExplorer")
library(DataExplorer)
create_report(data_for_analysis)  # Generates HTML report with graphs and statistics
create_report(
  data = data_for_analysis,
  output_file = "EDA_Report.html",  
  output_dir = getwd(),                
  report_title = "EDA Report"          
)
#-----------------------HOMEWORK------------------------------------------
library(dplyr)

hormones <- c("hormone1","hormone2","hormone3","hormone4",
              "hormone5","hormone6","hormone7","hormone8",
              "hormone10_generated")

stats_table <- data_for_analysis |>
  group_by(outcome) |>
  summarise(across(all_of(hormones),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        sd   = ~sd(.x, na.rm = TRUE),
                        median = ~median(.x, na.rm = TRUE)),
                   .names = "{.col}_{.fn}"))
gtsummary::tbl_summary(data_for_analysis, by = outcome)

library(car)

hormones <- c("hormone1","hormone2","hormone3","hormone4",
              "hormone5","hormone6","hormone7","hormone8",
              "hormone10_generated")

data_for_analysis$outcome <- as.factor(data_for_analysis$outcome)

norm_results <- lapply(hormones, function(v) {
  x0 <- data_for_analysis[data_for_analysis$outcome == 0, v, drop = TRUE]
  x1 <- data_for_analysis[data_for_analysis$outcome == 1, v, drop = TRUE]
  
  sh0 <- shapiro.test(x0)
  sh1 <- shapiro.test(x1)
  
  lev <- leveneTest(data_for_analysis[[v]] ~ data_for_analysis$outcome)
  
  data.frame(
    variable = v,
    group0_p_shapiro = sh0$p.value,
    group1_p_shapiro = sh1$p.value,
    levene_p = lev[1, "Pr(>F)"]
  )
})

norm_table <- do.call(rbind, norm_results)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone1
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone1 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone1 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone1
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone1 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone1 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone2
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone2 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone2 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone2
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone2 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone2 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone3
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone3 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone3 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone3
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone3 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone3 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone4
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone4 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone4 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone4
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone4 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone4 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone5
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone5 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone5 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone5
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone5 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone5 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone6
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone6 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone6 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone6
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone6 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone6 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone7
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone7 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone7 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone7
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone7 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone7 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone8
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone8 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone8 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone8
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone8 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone8 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone9
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone9 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone9 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone9
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone9 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone9 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

value_outcome1 <- data_for_analysis[data_for_analysis$outcome == "1", ]$hormone10
hist(value_outcome1, col = "lightblue", main = "Histogram of hormone10 (outcome = 1)")
qqnorm(value_outcome1, main = "Q-Q Plot of hormone10 (outcome = 1)")
qqline(value_outcome1, col = "red", lwd = 2)

value_outcome0 <- data_for_analysis[data_for_analysis$outcome == "0", ]$hormone10
hist(value_outcome0, col = "lightgreen", main = "Histogram of hormone10 (outcome = 0)")
qqnorm(value_outcome0, main = "Q-Q Plot of hormone10 (outcome = 0)")
qqline(value_outcome0, col = "red", lwd = 2)

library(lawstat)

test_results <- lapply(hormones, function(v) {
  g0 <- data_for_analysis[data_for_analysis$outcome == 0, v, drop = TRUE]
  g1 <- data_for_analysis[data_for_analysis$outcome == 1, v, drop = TRUE]
  

  bm  <- brunner.munzel.test(g0, g1)
  

  tt  <- t.test(g0, g1, var.equal = TRUE)  # или FALSE, см. Levene
  

  wx  <- wilcox.test(g0, g1)
  
  data.frame(
    variable      = v,
    p_brunner     = bm$p.value,
    p_ttest       = tt$p.value,
    p_wilcoxon    = wx$p.value
  )
})

tests_table <- do.call(rbind, test_results)
tbl_summary(tests_table)

hormones_df <- data_for_analysis[, hormones]

df0 <- data_for_analysis[data_for_analysis$outcome == 0, hormones]
df1 <- data_for_analysis[data_for_analysis$outcome == 1, hormones]

corr0 <- cor(df0, use = "pairwise.complete.obs", method = "spearman")
corr1 <- cor(df1, use = "pairwise.complete.obs", method = "spearman")

heatmap(corr0, main = "Correlations (outcome = 0)")
heatmap(corr1, main = "Correlations (outcome = 1)")
