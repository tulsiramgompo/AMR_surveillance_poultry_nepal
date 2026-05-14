library(readr)
library(stats)
library(car)
library(MASS)
library(tidyr)
library(dplyr)
library(ggplot2)
#-------------------------------------------------
  # Logistic Regression Analysis
 ## -------------------------------------------
library(readr)
setwd("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data")
national_wide_ecoli_data<-read_csv("C:\\Users\\GOMPOT\\OneDrive - The University of Melbourne\\Documents\\data_tulsi_phd\\selected_data\\meta_data\\nation_data_mdro_final_hatchery_removed_03_imputation_final_set_2.csv")
str(national_wide_ecoli_data)
dim(national_wide_ecoli_data)
head(national_wide_ecoli_data)

#Descriptive 
# Production types and MDR frequency
# Create the individual tables for different variables 
table(national_wide_ecoli_data$MDR_classification)
table1 <- table(national_wide_ecoli_data$Production_type, national_wide_ecoli_data$MDR_classification) # production type
table2 <- table(national_wide_ecoli_data$Medain_age_cat, national_wide_ecoli_data$MDR_classification) # Age category
table3 <- table(national_wide_ecoli_data$Medain_flock_size_cat, national_wide_ecoli_data$MDR_classification) #Flock size category
table4 <- table(national_wide_ecoli_data$Poultry_holdings_type, national_wide_ecoli_data$MDR_classification) # Poultry holdings type

# Convert the tables to data frames
df1 <- as.data.frame(table1)
df2 <- as.data.frame(table2)
df3 <- as.data.frame(table3)
df4 <- as.data.frame(table4)

# Add a column to each data frame to identify the type of table
df1$type <- "Production_type"
df2$type <- "Medain_age_cat"
df3$type <- "Medain_flock_size_cat"
df4$type <- "Poultry_holdings_type"

#Combine the data frames into a single table fro brief summary
combined_table <- rbind(df1, df2, df3, df4)
combined_table
### descriptive for the frequency
library(dplyr)
table(national_wide_ecoli_data$Production_type)
table(national_wide_ecoli_data$Poultry_holdings_type)

#age of bird in weeks
summary(national_wide_ecoli_data$Age_in_week) # age distributions
hist(national_wide_ecoli_data$Age_in_week) # histogram
quartiles_age_week<-quantile(national_wide_ecoli_data$Age_in_week, probs =c(0.25,0.5,0.75), na.rm = TRUE)
print(quartiles_age_week)


##Box plot showing age distributions
ggplot(national_wide_ecoli_data, aes (x=Production_type, y = Age_in_week,group=Production_type)) +
  geom_boxplot() +
  xlab("prodution types") + ylab("age(weeks)")

## Density plots
ggplot(national_wide_ecoli_data, aes (x=Age_in_week, color=Production_type)) +
  geom_density() +
  xlab("prodution types") + ylab("age(weeks)")

# Basic density
#Identifying Patterns
p<-ggplot(national_wide_ecoli_data, aes(x=Age_in_week, color=Production_type)) +
  geom_density()
  p
 p+  geom_vline(aes(xintercept=mean(Age_in_week))
                , color="blue", linetype="dashed", size=1)
 #check quartiles
 quartiles_age_week<-quantile(national_wide_ecoli_data$Age_in_week, probs =c(0.25,0.5,0.75), na.rm = TRUE)
 print(quartiles_age_week)

# Box plot showing flock size distributions

quartiles_flock_size<-quantile(national_wide_ecoli_data$Flock_size, probs =c(0.25,0.5,0.75), na.rm = TRUE)
print(quartiles_flock_size)

ggplot(national_wide_ecoli_data, aes (x=Production_type, y = Flock_size,group=Production_type)) +
  geom_boxplot() +
  xlab("prodution types") + ylab("Flock_size")

## Basic plot density
#Identifying Patterns
p<-ggplot(national_wide_ecoli_data, aes(x=Flock_size, color=Production_type)) +
  geom_density()
p
p+  geom_vline(aes(xintercept=mean(Flock_size))
               , color="blue", linetype="dashed", size=1)

# check quartiles being multimodal
#check quartiles
quartiles_flock_size<-quantile(national_wide_ecoli_data$Flock_size, probs =c(0.25,0.5,0.75), na.rm = TRUE)
print(quartiles_flock_size)
#25%  50%  75% 
#500 1300 2000 

## Summary tables 
summary(national_wide_ecoli_data$Production_type,national_wide_ecoli_data$Age_in_week)
class(national_wide_ecoli_data$Age_in_week)
table(national_wide_ecoli_data$Age_in_week)
summary(national_wide_ecoli_data$Age_in_week)
national_wide_ecoli_data$Age_in_week <- as.numeric(national_wide_ecoli_data$Age_in_week)
summary(national_wide_ecoli_data$Age_in_week)
#Summary statistics
median(national_wide_ecoli_data$Flock_size)
mean(national_wide_ecoli_data$Flock_size)
median(national_wide_ecoli_data$Age_in_week)
table(national_wide_ecoli_data$Medain_age_cat)
table(national_wide_ecoli_data$Medain_flock_size_cat)

#Making factors or categories before logistic regression

######################################
str(national_wide_ecoli_data)
national_wide_ecoli_data$Province<-as.factor(national_wide_ecoli_data$Province)
national_wide_ecoli_data$District_merge<-as.factor(national_wide_ecoli_data$District_merge)
national_wide_ecoli_data$Production_type<-as.factor(national_wide_ecoli_data$Production_type)
national_wide_ecoli_data$Poultry_holdings_type<-as.factor(national_wide_ecoli_data$Poultry_holdings_type)
national_wide_ecoli_data$Medain_age_cat<-as.factor(national_wide_ecoli_data$Medain_age_cat)
national_wide_ecoli_data$Medain_flock_size_cat<-as.factor(national_wide_ecoli_data$Medain_flock_size_cat)
national_wide_ecoli_data$MDR_classification<-as.factor(national_wide_ecoli_data$MDR_classification)
national_wide_ecoli_data$poultry_holding_cat_2<-as.factor(national_wide_ecoli_data$MDR_classification)

#Defining the outcome which as reference (# Note: In R, the first level given by levels() is always taken as the reference level)
# Create a binary response variable with 1 representing success (MDR positive) and 0  (non-MDR) representing failure
national_wide_ecoli_data$MDR_classification<-factor(national_wide_ecoli_data$MDR_classification, levels = c("non-MDR", "MDR"), labels = c(0,1)) ## This is very important otherwise flip the OR with the reference.

str(national_wide_ecoli_data)

## Uni variate analysis 

Model_001<- glm(MDR_classification ~ Production_type , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_001)
exp(coef(Model_001))
exp(confint(Model_001))

Model_002<- glm(MDR_classification ~ Poultry_holdings_type , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_002)
exp(coef(Model_002))
exp(confint(Model_002))

Model_003<- glm(MDR_classification ~ Medain_flock_size_cat , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_003)
exp(coef(Model_003))
exp(confint(Model_003))

Model_004<- glm(MDR_classification ~ Medain_age_cat , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_004)
exp(coef(Model_004))
exp(confint(Model_004))

### Multivariate data analysis: Variable selection based on causal graph DAGITY Model
#updates 10 September 2024 and 14 October
##Based on the Daggity Model, the Province acts as a confound-er and running Multivariable logistic regression including Province in it.
# Re-level the Province factor
national_wide_ecoli_data$Province <- relevel(national_wide_ecoli_data$Province, ref = "Karnali")
#checking the reference by contrast
contrasts(national_wide_ecoli_data$MDR_classification)
## Next model with  Production_type with  adjustment set as Province and holding types
Model_01<- glm(MDR_classification ~ Province + Production_type +Poultry_holdings_type , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_01)
exp(coef(Model_01))
exp(confint(Model_01))

## Next model with  poultry_holding_cat_2 as adjustment set Province .
Model_02 <- glm(MDR_classification ~  Poultry_holdings_type + Province, data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_02 ) # removed district for missing values
exp(coef(Model_02 ))
exp(confint(Model_02 ))

## Next model with Flock size + Production_type as adjustment set
Model_03 <- glm(MDR_classification ~ Medain_flock_size_cat + Production_type , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_03) # removed district for missing values
exp(coef(Model_03))
exp(confint(Model_03))

## Next model with Age_cat + Production_type as adjustment set
Model_04 <- glm(MDR_classification ~ Medain_age_cat+ Production_type , data = national_wide_ecoli_data, family = binomial(link="logit"))
summary(Model_04) # removed district for missing values
exp(coef(Model_04))
exp(confint(Model_04))

#Extract coefficients
library(sjPlot)
tab_model(Model_01, show.se = TRUE, show.p = TRUE, show.ci = TRUE)
coef_summary <- coef(Model_01)
exp_coef <- exp(coef_summary)
exp_ci <- exp(confint(Model_01))



##making CI plots for the Odds ratio
# Extract OR and CI
OR  <- exp(coef(Model_01))
CI  <- exp(confint(Model_01))

# Build dataframe
rval.df <- data.frame(
  term  = names(OR),
  est   = OR,
  lower = CI[,1],
  upper = CI[,2]
)

# Add rank and label columns
rval.df$rank     <- seq_len(nrow(rval.df))
rval.df$Province <- rval.df$term
rval.df$class    <- "Odds Ratio"


#Error bar plot of predicted probabilities:
  ggplot(data = rval.df, aes(x = rank, y = est)) +
  theme_bw() +
  facet_grid(~ class) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.08) +
  geom_point() +
  scale_x_continuous(limits = c(1,9), breaks = rval.df$rank, labels = rval.df$Province, name = "Province") +
  scale_y_continuous(breaks = seq(from = 0, to = 1, by = 0.1), name = "MDR prevalence") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  theme(axis.title = element_text(size = 14), axis.text = element_text(size = 12), strip.text = element_text(size = 12), legend.text = element_text(size = 12), legend.title = element_text(size = 12)) +
    coord_flip()

### Important: We are seeing quasi separation as Gandaki has extremly high MDR than reference provinces, so  using Firth logistic regression to stabilise the model.
  library(logistf)
  Model_firth <- logistf(MDR_classification ~ Province, data = national_wide_ecoli_data)
  
  #Province Gandaki  = 2.1827839 Gandaki has largest coefficent in the model. And, Province is a strong predictor of MDR classification (LRT = 38.25 on 6df, P<0.001).
  
  
## Make forest plot of CIs
  
  library(logistf)
  library(dplyr)
  
  # Extract coefficients
  coef_df <- data.frame(
    term  = names(Model_firth$coefficients),
    logOR = Model_firth$coefficients,
    lower = Model_firth$ci.lower,
    upper = Model_firth$ci.upper
  )
  
  # Convert to OR scale
  coef_df <- coef_df %>%
    mutate(
      OR    = exp(logOR),
      CI_lo = exp(lower),
      CI_hi = exp(upper)
    )
  
  # remove intercepts
  
  forest_df <- coef_df %>%
    filter(term != "(Intercept)") %>%
    mutate(
      Province = sub("Province", "", term),
      Province = factor(Province, levels = Province)  # preserve model order
    )
  
  # Forest plot
  
  library(ggplot2)
  
  ggplot(forest_df, aes(x = Province, y = OR)) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = CI_lo, ymax = CI_hi), width = 0.15) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") +
    scale_y_log10(
      name = "Odds Ratio (log scale)",
      breaks = c(0.5, 1, 2, 5, 10, 20)
    ) +
    xlab("Province") +
    theme_bw() +
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1, size = 12),
      axis.text.y  = element_text(size = 12),
      axis.title   = element_text(size = 14),
      panel.grid.minor = element_blank()
    )
  
  
## Predicted probabilities (Gives absolate MDR risks)
  
  library(dplyr)
  
  # Create new data with one row per province
  newdat <- data.frame(
    Province = unique(national_wide_ecoli_data$Province)
  )
  
  # Predict on link scale (log-odds)
  pred <- predict(Model_firth, newdata = newdat, type = "link", se.fit = TRUE)
  
  # Add predictions + 95% CI
  newdat <- newdat %>%
    mutate(
      fit_link = pred$fit,
      se_link  = pred$se.fit,
      lower_link = fit_link - 1.96 * se_link,
      upper_link = fit_link + 1.96 * se_link,
      
      # Convert to probabilities
      pred_prob = plogis(fit_link),
      lower = plogis(lower_link),
      upper = plogis(upper_link)
    )
  #reorder
  newdat <- newdat %>%
    arrange(pred_prob) %>%
    mutate(Province = factor(Province, levels = Province))
  
  #PLot
  library(ggplot2)
  
  ggplot(newdat, aes(x = Province, y = pred_prob)) +
    geom_point(size = 3, colour = "black") +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15) +
    scale_y_continuous(
      name = "Predicted MDR probability",
      limits = c(0, 1),
      breaks = seq(0, 1, 0.1)
    ) +
    xlab("Province") +
    theme_classic() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
      axis.text.y = element_text(size = 12),
      axis.title  = element_text(size = 14)
    )
  
  


