library(dplyr)

barcelona <- read.csv("C:/University/Year 4/Project/Maier Data/Barcelona_merged.csv")
germany <- read.csv("C:/University/Year 4/Project/Maier Data/Germany_merged.csv")

## Set up Dataframe 
# change subject number for germany
germany <- germany %>% mutate(Subject = Subject + 182)

# merge both files
df <- barcelona %>% bind_rows(germany, .id = "Country")

# keep only design rows
df <- df %>% 
  filter(Procedure.Block. == "designproc")

# merge ACC columns then recode new response column where 1 = negative and 0 = neutral
df <- df %>%
  mutate(
    Response = coalesce(TasteA.ACC, TasteB.ACC)
  )

# remove all columns except the new response column, condition variable, subject, stimneg, stimneu and session
df <- subset(df, select=c("Subject", "Session", "Stimneg", "Stimneu", "Procedure.Trial.", "Response"))

## Replicating Maier's t-test
# Calculate proportion of negative responses for each pt
pt_neg_resp <- df %>%
  group_by(Subject) %>%
  summarise(prop_negative = mean(Response))

# One-tailed t-test
t.test(pt_neg_resp$prop_negative, mu = 0.5, alternative = "less")

pt_neg_resp %>%
  summarise(
    mean_prop = mean(prop_negative),
    sd_prop = sd(prop_negative),
    n = n()
  )

### I have 2 less pt.s for some reason?? apart from that values are largely similar to Maier


## Mixed model attempt

library(lme4)

# Fit the model
model <- glmer(Response ~ Procedure.Trial. + (1|Subject), 
               data = df,
               family = binomial)

# View results
summary(model)