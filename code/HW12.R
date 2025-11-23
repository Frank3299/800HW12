##############################
#Zoology800 Homework Week 12 #
##############################

# Author: Frank
# Data: Nov-18-2025


#*********************************************************
#Homework Week 12
#Submission instructions
#Submit a single URL to a public GitHub repository on Canvas.  Please make sure it works – i.e., that you can clone the repo as a project yourself.  Be sure to indicate in the submission who is in your group.  Submit a single URL for each group, but if you’re not the one submitting the URL, submit a comment mentioning the name of the person submitting for your group.

#*********************************************************

#*********************************************************
#Problem 
#Black sea bass are a protogynous hermaphrodite – they change sex from female to male, although there are also primary males which first mature as males.  They do not change from male to female and they change sex primarily after the end of the spawning season (May to July).  The file BSB_tagging_data.xlsx contains the results of a tagging study conducted on this species.  Individual black sea bass (BSB) were captured, tagged with a unique identifier, and released on the “Date_at_capture.”  Some of these individuals were recaptured on the “Date_at_recapture.”  Sex and length were recorded at both time points (though this file only includes the “Length_at_capture.”  Sex change isn’t instantaneous, so some individuals recaptured while undergoing sex change are recorded as intersex. These individuals can also be thought of as having changed sex. 

#Note: the data contains only those individuals which were recaptured.  There may be irrelevant data in here and some observations with missing data that need to be deleted, but this is about as clean a data set as anyone will ever give you in real life.

#***********************************************************

#***********************************************************
#*Objective 1 
#A. Plot a probability density function (probability density vs. proportions from 0 to 1) for the proportion of female black sea bass that changed sex out of all those which were recaptured after the end of the spawning season (i.e., after July).  
      #a. Relevant functions: dbeta() 
#B. Give the 95% CI for the probability of sex change for these individuals in A above       #a. Relevant functions: qbeta() 
#***********************************************************

library(ggplot2)
library(dplyr)
library(readxl)
library(lubridate)

# read the data set
BSB <- read_xlsx("data/BSB_tagging_data.xlsx")
head(BSB)

BSB_1 <- BSB %>%
  mutate(Sex_at_recapture = ifelse(Sex_at_recapture == "Intersex", "M", Sex_at_recapture))


BSB_clean <- BSB_1 %>% 
  filter(!is.na(Date_at_capture), 
         !is.na(Date_at_recapture))

#check after July

BSB_after_July <- BSB_clean %>% 
  filter(month(Date_at_recapture) > 7)

BSB_after_July <- BSB_after_July %>% 
  mutate(sex_change = ifelse(Sex_at_capture == "F" & Sex_at_recapture == "M", 1, 0))

BSB_F <- BSB_after_July %>%
  filter(Sex_at_capture == "F")

x <- sum(BSB_F$sex_change)
n <- nrow(BSB_F)

### 6. Beta 分布参数 ----
alpha <- x + 1
beta  <- n - x + 1

### 7. A. 画 Beta 分布的概率密度函数 ----
p <- seq(0, 1, 0.001)

plot(p, dbeta(p, alpha, beta),
     type = "l",
     lwd = 2,
     xlab = "Proportion of sex change",
     ylab = "Probability density",
     main = "Posterior Beta Distribution of Sex-Change Probability")

### 8. B. 计算并打印 95% CI ----
CI <- qbeta(c(0.025, 0.975), alpha, beta)
CI


#***********************************************************
#Objective 2 
#A. Does the length of a female influence its probability of sex change given that it was recaptured after the end of the spawning season?  Give a p value to support your answer. 
  
    #a. Relevant functions: glm() 

#B. By how much is the log odds of sex change predicted to change for every millimeter increase in length? 

#C. Plot the relationship between the probability of sex change for these individuals and length. Overlay the model estimated relationship on the data.  Label axes appropriately and provide a figure caption 
    #a. Relevant functions: predict.glm(), ggplot2()

#***********************************************************

## Logistic regression: Does length predict sex change?
mod2 <- glm(sex_change ~ Length_at_capture,
            data = BSB_F,
            family = binomial)

summary(mod2)
