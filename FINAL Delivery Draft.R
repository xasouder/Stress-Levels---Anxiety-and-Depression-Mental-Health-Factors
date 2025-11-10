setwd("C:\\Users\\star-\\Data Science\\R stuff\\ToREG\\homework")

df <- read.csv("anxiety_depression_data.csv")

#loads dataset and libraries
summary(df)
str(df)
head(df)
library(ggplot2)
library(MASS)
library(dplyr)


# DATA UNDERSTANDING - target variable: Stress_level
summary(df$Stress_Level)

table(df$Stress_Level)
tabs<- as.data.frame(table(df$Stress_Level))
ggplot(data = tabs, aes(x=Var1, y = Freq)) + 
  geom_bar(stat = "identity")+
  labs(title = "Bar Chart of Stress Levels", x = "Stress Levels", y = "Frequency")

#creates stress variable with three categories:
#  1-low stress, 2-medium stress, 3-high stress
library(dplyr)
stress <- case_when(
  df$Stress_Level %in% 1:3 ~ "Low Stress",
  df$Stress_Level %in% 4:6 ~ "Medium Stress",
  df$Stress_Level %in% 7:9 ~ "High Stress"
)
df$stress<-stress
table(df$stress, df$Stress_Level)

# DATA UNDERSTANDING 
summary(df$Age)
round(prop.table(table(df$Gender)),3)#

ggplot(df, aes(x=Gender,y= Age,fill = factor(Gender))) +
  geom_boxplot(aes(fill = factor(Gender)), size=.5, width = .7, fatten = 1) + 
  coord_cartesian(ylim=c(0, 80)) 

tab <- as.data.frame(table(df$stress))
tab$Var1 <- factor(tab$Var1,
                   levels = c("Low Stress", "Medium Stress", "High Stress")
)  #labels = c("Low Stress", "Medium Stress", "High Stress")


#fix legend, change colors
ggplot(data = tab, aes(x = Var1, y = Freq, fill = Var1)) + 
  geom_bar(stat = "identity") +
  labs(title = "Bar Chart of Stress Levels", 
       x = "Stress Levels", 
       y = "Frequency",
       fill = "Stress Level") +
  theme_minimal() +
  theme(legend.position = "topright")


### DATA UNDERSTANDING - Predictor variables
#num_var <- df[, sapply(df, is.numeric)]
num_var <- data.frame(df$Age, df$Sleep_Hours, df$Physical_Activity_Hrs,
                      df$Social_Support_Score, df$Anxiety_Score,
                      df$Depression_Score, df$Family_History_Mental_Illness,
                      df$Chronic_Illnesses, df$Therapy, df$Meditation,
                      df$Financial_Stress, df$Work_Stress, df$Self_Esteem_Score,
                      df$Life_Satisfaction_Score, df$Loneliness_Score)
# Binary: Meditation, Therapy, Chronic_Illnesses, 
#         Family_History_Mental_Illness
#cat_var <- df[, sapply(df, !is.numeric)]
cat_var <- data.frame(df$Gender, df$Education_Level, df$Employment_Status,
                      df$Medication_Use, df$Substance_Use)
# df$Gender: nominal
# df$Education_Level: ordinal
# df$Employment_Status: nominal
# df$Medication_Use: ordinal
# df$Substance_Use: ordinal


#Histogram
for (col_name in names(num_var)) {
  hist(num_var[[col_name]],
       main = paste("Histogram of", col_name),
       xlab = col_name,
       col = "skyblue",
       border = "white")
}  # Binary: Meditation, Therapy, Chronic_Illnesses, Family_History_Mental_Illness

#Boxplot
for (col_name in names(num_var)) {
  boxplot(num_var[[col_name]],
          main = paste("Boxplot of", col_name),
          xlab = col_name,
          col = "skyblue",
          horizontal = T)
}  # No outliers
#Frequency table w/ percent + Bar plot
for (col_name in names(cat_var)) {
  cat("\nFrequency table for:", col_name, "\n")
  # Create frequency and percentage tables
  freq <- table(cat_var[[col_name]])
  perc <- round(prop.table(freq) * 100, 2)
  # Combine count and percent
  result <- data.frame(Frequency = as.vector(freq),
                       Percent = as.vector(perc),
                       row.names = names(freq))
  print(result)
  # Plot the bar chart
  barplot(freq,
          main = paste("Bar plot of", col_name),
          xlab = col_name,
          ylab = "Frequency",
          col = "skyblue",
          border = "white")
}  # Zoom in to see High school

#Check Missing values
any(is.na(df))
# sum(is.na(df))  #Count total number of missing values
# colSums(is.na(df))  #Count missing values per column
# round(colSums(is.na(df)) / nrow(df) * 100, 2) #Get missing value percentages per column
# missing_summary <- colSums(is.na(df))  #Show only columns that contain missing data
# missing_summary[missing_summary > 0]

#Check for duplicate rows
any(duplicated(df)) 
# sum(duplicated(df))  #Count how many duplicate rows
# df[duplicated(df), ]  #View the actual duplicate rows

#Chech multicollinearity
model <- lm(Stress_Level ~ . - stress, data = df)
summary(model)
library(car)
vif(model)

# #Check correlation table (for numeric variables)
# numeric_df <- df[, sapply(df, is.numeric)]
# cor(numeric_df, use = "complete.obs")

# Summary statistic
summary(df)

### DATA PREPROCESSING ###
# Convert character variables to factors
df[] <- lapply(df, function(x) if(is.character(x)) as.factor(x) else x)


### DATA MODELING AND EVALUATION ###
# Fit ordinal logistic regression
library(MASS)
mdl_ordinal <- polr(stress ~ Age + Gender + Education_Level + 
                      Employment_Status + Sleep_Hours + Physical_Activity_Hrs +
                      Social_Support_Score + Anxiety_Score + Depression_Score + 
                      Family_History_Mental_Illness + Chronic_Illnesses + 
                      Medication_Use + Therapy + Meditation + Substance_Use +
                      Financial_Stress + Work_Stress + Self_Esteem_Score + 
                      Life_Satisfaction_Score + Loneliness_Score,
                    data = df, Hess = TRUE)
summary(mdl_ordinal)


# Evaluate the full model
# Get p-values
ctable <- coef(summary(mdl_ordinal))
pval <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
ctable <- cbind(ctable, "p value" = pval)
ctable
AIC(mdl_ordinal)
BIC(mdl_ordinal)
# Some predictors are insignificant

# Variable selection
# Full model with all predictors
full_model <- polr(stress ~ . - Stress_Level,
                   data = df, Hess = TRUE)

null_model <- polr(stress ~ 1,
                   data = df, Hess = TRUE)

# Forward Selection
# need to specify limit
forward_model <- step(null_model, scope = list(lower = null_model, upper = full_model), 
                      direction = "forward")
summary(forward_model) 
#Work_Stress, 
#Life_Satisfaction_Score, 
#Age, 
#Family_History_Mental_Illness

# Backward Elimination
# no limit since we don't know the stop point
backward_model <- step(full_model, direction = "backward") 
summary(backward_model)
#Same as forward_model

# Stepwise Selection 
# need to specify the limit
stepwise_model <- step(null_model, scope = list(lower = null_model, upper = full_model), 
                       direction = "both")
summary(stepwise_model)
#Same as forward model

# Compare the Models
# we compare the models using AIC, BIC, Adjusted R^2, and Residual Standard Error (RSE).

# AIC values
aic_forward <- AIC(forward_model)
aic_backward <- AIC(backward_model)
aic_stepwise <- AIC(stepwise_model)

# BIC values
bic_forward <- BIC(forward_model)
bic_backward <- BIC(backward_model)
bic_stepwise <- BIC(stepwise_model)

# # Adjusted R^2 values - don't exist in polr
# adjr2_forward <- summary(forward_model)$adj.r.squared
# adjr2_backward <- summary(backward_model)$adj.r.squared
# adjr2_stepwise <- summary(stepwise_model)$adj.r.squared

# # Residual Standard Error (RSE) - don't exist in polr
# rse_forward <- summary(forward_model)$sigma
# rse_backward <- summary(backward_model)$sigma
# rse_stepwise <- summary(stepwise_model)$sigma

# Display the results
results <- data.frame(
  Method = c("Forward Selection", "Backward Elimination", "Stepwise Selection"),
  AIC = c(aic_forward, aic_backward, aic_stepwise),
  BIC = c(bic_forward, bic_backward, bic_stepwise)
  #Adjusted_R2 = c(adjr2_forward, adjr2_backward, adjr2_stepwise) - don't exist in polr
  #RSE = c(rse_forward, rse_backward, rse_stepwise) - don't exist in polr
)
print(results)

final_model <- polr(stress~Work_Stress+Life_Satisfaction_Score+
                      Age+Family_History_Mental_Illness,
                    data = df, Hess = TRUE)
summary(final_model)

# Evaluate the final model
# Get p-values
ctable <- coef(summary(final_model))
pval <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
ctable <- data.frame(cbind(ctable, "p value" = pval))
ctable
AIC(final_model)
BIC(final_model)
# All predictors are significant
# Evaluate models
predictions <- predict(final_model, type = "prob")
#install.packages("pROC")
library(pROC)
cstat<-multiclass.roc(df$stress, as.matrix(predictions))
cstat$auc

#the model is bad with the area under the curve being .528
#equivalent to a coin flip

# pseudo R^2: for categorical dependent variable
library(pscl)
pR2(final_model) 
# The model explains roughly 1–1.5% of the variance in stress level.
# While the model does fit slightly better than the null (G² = 15.49),
# the pseudo-R^2 values indicate a weak model fit, meaning the 
# predictors only slightly improve prediction of stress level.

# pseudo R^2: for categorical dependent variable
library(pscl)
pR2(full_model)
# The final ordinal logistic regression model fits better than the 
# null model (G² = 30.3). 
# However, the pseudo-R^2 values (McFadden = 0.0115, Nagelkerke = 0.028)
# indicate that the predictors collectively explain about 1–3% of the
# variability in stress levels — a weak overall fit, though potentially 
# meaningful if predictors are statistically significant individually.

# Likelihood ratio tests of ordinal regression models
anova(null_model, full_model, test = "Chisq") #check whether predictors 
# significantly improve model fit compared to a null model


# Interpretation of pR2 statistics
#1.a llh = log-likelihood of your fitted model (–1309.9)
#1.b llhNull = log-likelihood of a null model (–1317.7)
#=> model fits better than the null model, but not dramatically so
#2. Likelihood ratio statistic: G^2=15.49
#This measures how much better your model fits compared to the null model.
#3. McFadden’s R² = 0.0059  (0.2–0.4 = excellent fit, 0.1–0.2 = decent fit, < 0.05 = weak fit)
# 0.0059 (~0.6%) suggests the model explains very little variation 
# in stress level — so the predictors have a weak overall effect on 
# predicting the ordinal outcome.
#4. Cox & Snell: r2ML = 0.0128 (<0.02)
#5. Nagelkerke (Cragg-Uhle: r2CU = 0.0144 (<0.02)

### QUESTION: go with selected model or full model?

#visualizations focus on all of the significant predictors:
#barchart, histogram, boxplot
#answer three questions: what type of data are we using
#what are our hypotheses
#were we succesful in our analysis
#install.packages("ggmosaic")
vif<- vif(final_model)

ggplot(ctable, aes(x = rownames(ctable), y = t.value)) +
  geom_bar(stat = "identity", fill = c( "#C77CFF", "#619CFF","#F8766D","#00BA38","#00BFC4", "#F564E3")) +
  geom_hline(yintercept = 5, linetype = "dashed", color = "red") + 
  labs(title = "T.value of variables", y = "t.value", x = "Variables") + 
  theme_classic() + 
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

table(df$stress)
tab<-table(df$Work_Stress,df$stress)

#check boxplot try to put numbers to it and a 
#histogram of distribution of the frequency by stress level
df$stress <- factor(df$stress, levels = c("Low Stress", "Medium Stress", "High Stress"))

ggplot(df, aes(x = stress, y =Work_Stress)) +
  geom_boxplot(fill = c("#F8766D","#00BA38", "#619CFF")) + 
  labs(title = "Stress Levels by Amount of Stress for Work", y = "Level of Stress from Work", x = "Stress Levels") + 
  theme_classic()
chisq.test(df$stress, df$Work_Stress)

#barchart of stress by life satisfaction
ggplot(df, aes(x = stress, y =Life_Satisfaction_Score)) +
  geom_boxplot(fill = c("#F8766D","#00BA38", "#619CFF")) + 
  labs(title = "Stress Levels by Satisfaction of Life", y = "Life Satisfaction", x = "Stress Levels") + 
  theme_classic()
chisq.test(df$stress, df$Life_Satisfaction_Score)


heat_dat <- df %>%
  count(Work_Stress, stress) %>%  
  mutate(prop = n / sum(n)) 
ggplot(heat_dat, aes(x = Work_Stress, y= stress, fill=round(prop*100,2))) +
  geom_tile()+#binwidth = c(1,.8))
  geom_text(aes(label = paste0(round(prop*100, 2), "%")), size = 3)+
  scale_fill_gradient(low = "steelblue", high = "indianred", name = "Percent of Data") +
  scale_x_continuous(breaks = 1:9,labels= 1:9)+ 
  labs(title = "Heatmap of Work Stress Levels", y = "Stress Levels", x = "Levels of Work-Related Stress") + 
  theme_classic()

heat_data <- df %>%
  count(Life_Satisfaction_Score, stress) %>%  
  mutate(prop = n / sum(n)) 
ggplot(heat_data, aes(x = Life_Satisfaction_Score, y= stress, fill=round(prop*100,2))) +
  geom_tile()+#binwidth = c(1,.8))
  geom_text(aes(label = paste0(round(prop*100, 2), "%")), size = 3)+
  scale_fill_gradient(low = "steelblue", high = "indianred", name = "Percent of Data") +
  scale_x_continuous(breaks = 1:9,labels= 1:9)+ 
  labs(title = "Heatmap of Satisfaction in Life Score", y = "Stress Levels", x = "Levels of Work-Related Stress") + 
  theme_classic()

round(prop.table(table(df$Work_Stress, df$stress)),4)

library(effects)
summary(final_model)
plot(Effect(focal.predictors = c("Work_Stress", "Life_Satisfaction_Score"),
     mod = final_model), main = "WorkStress and Life Satisfaction Effects")

#fix later
library(ggeffects)
efects <-ggeffect(model = final_model, 
                   terms =  c("Work_Stress", "Life_Satisfaction_Score"))
ggplot(efects, aes(x = x, y = predicted, color = group)) +
  geom_line() +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), alpha = 0.2, color = "indianred") +
  facet_wrap(~group) +
  labs(
    x = "Work Stress",
    y = "Predicted probability",
    color = "Life Satisfaction",
    fill = "Life Satisfaction",
    title = "Effect of Work Stress and Life Satisfaction Score"
  ) +
  theme_classic()