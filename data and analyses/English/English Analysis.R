# Transfer of Verb Placement in L3 French ...
# Analysis Scripts for English Data
# Last Updated: Apr 2026

library(tidyverse)
library(lme4)
library(lmerTest)

#set cutoff points (same as in the scripts for each speaker group)
accuracyThreshold <- 0.75
rtLowCutoff <- 100
rtHighCutoff <- 10000

#Import English data 
ENG <- read.csv('English/data/EnglishData_merged.csv', header = TRUE)

#Specify data types:
ENG <- ENG %>% 
  mutate(subjectcode = factor(subjectcode),
         itemNo = factor(itemNo),
         cond = factor(cond),
         rt = as.numeric(rt),
         qrt = as.numeric(qrt),
         acc = as.numeric(acc),
         speakerGroup = factor(speakerGroup),
         lextaleScore = as.numeric(lextaleScore)
  )

#Add log RTs for RT analyses:
ENG <- ENG %>% 
  mutate(logRT = log(rt))

# add in raw and scaled region length info
ENG <- ENG %>%
        mutate(regLen = nchar(word),
               zRegLen = scale(regLen)
              )

### Accuracy analyses and exclusion of low accuracy participants 
## Item number 1 is removed from the accuracy assessment because the answer 
## to these questions was to some extent ambiguous.

# Mean accuracy and mean accuracy by subject, by speaker group and by item:
mean(filter(ENG, region == 1, itemNo != 1)$acc)

#By subject:
meanaccS_ENG <- ENG %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(subjectcode, speakerGroup) %>% 
  summarize(meanacc = mean(acc))

#By item:
meanaccI_ENG <- ENG %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(itemNo) %>% summarize(meanacc = mean(acc))

# Identify and exclude (any) low accuracy subjects:
lowAcc <- meanaccS_ENG %>% filter(meanacc < accuracyThreshold)
ENG <- filter(ENG, !(subjectcode %in% lowAcc$subjectcode))
# All participants above the accuracy threshold.


# Mean accuracy by speaker group
meanaccG_ENG <- ENG %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(speakerGroup) %>%   
  summarize(meanacc = mean(acc))

# Check if there is there a signif diff in accuracy between L1 and L2 speakers?
contrasts(ENG$speakerGroup) <- c(-.5 , .5)
mdlAcc_ENG <- (glmer(acc ~ speakerGroup + (1 + speakerGroup | itemNo) +
                       (1 | subjectcode), data = filter(ENG, region == 1), 
                        family = binomial))
summary(mdlAcc_ENG)



### Exclude observations based on RT
nrow(ENG)
ENG <- filter(ENG, rt > rtLowCutoff & rt < rtHighCutoff)
nrow(ENG)


### Split the dataframe
 # The dataframe consists two "experiments" analyzed separately: 
 #    Experiment 1 (ADV):  2x1 Verb Position for structures with fronted adverbials (items 21-30). 
 #    Experiment 2 (SU):   2x2 Verb Position (V2/V3) x Clause Type (Main/Subordinate) in subject-initial clauses (items 1-20) 

SUitems <- c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18", "19", "20")
ADVitems <- c("21", "22", "23", "24", "25", "26", "27", "28", "29", "30")

ENG_ADV <- ENG %>% 
  filter(itemNo %in% ADVitems) %>% droplevels()

ENG_SU <- ENG %>% 
  filter(itemNo %in% SUitems) %>% droplevels()

# Add columns for factors/levels

ENG_SU <- ENG_SU %>% 
  mutate(clauseType = ifelse(cond == "POTHOS-MAIN-V2" | cond == "POTHOS-MAIN-V3", "MC", "RC"),
         verbPos = ifelse(cond == "POTHOS-MAIN-V2" | cond == "POTHOS-SUB-V2", "V2", "V3")
  )

ENG_SU$clauseType <- factor(ENG_SU$clauseType)
ENG_SU$verbPos <- factor(ENG_SU$verbPos)

ENG_ADV <- ENG_ADV %>% 
  mutate( verbPos = ifelse(cond == "XPOTHOS-vers1", "V2", "V3" ))
ENG_ADV$verbPos <- factor(ENG_ADV$verbPos)


### Experiment 1 Analysis and plots


# Check distribution of lists. 
# One list has slightly more observations per item
xtabs(~itemNo+cond, data = filter(ENG_ADV, region == 3))

## Reading time plots
plotting.regions <- c("1","2","3","4","5","6","7","8")

ADV_plotDf <- ENG_ADV %>% 
  filter(region %in% plotting.regions) %>%
  group_by(region, verbPos, speakerGroup) %>% 
  summarise(meanRT = mean(rt),
            se = sd(rt)/sqrt(n()),
            meanLogRT = mean(logRT),
            seLog = sd(logRT)/sqrt(n())
  )

# redo group labels to match labels in paper
ADV_plotDf$speakerGroup <- ifelse(ADV_plotDf$speakerGroup=="EL2","L1NO","L1EN")

ADV_plotDf$region <- factor(ADV_plotDf$region, levels = c("1","2","3","4","5","6","7","8")) 
ADV_EL1_p <- ggplot(filter(ADV_plotDf), 
                    aes(x = region,y = meanRT, linetype = verbPos,group = verbPos))+
                    geom_line(size = .7) +
                    geom_point(size = 2) + 
  geom_errorbar(aes(ymin = meanRT - se, ymax = meanRT + se), width=.06, linetype=1)+
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(linetype = "Verb Position") +
  labs(color = "Verb Position")+
  scale_x_discrete(breaks=c(1:8),labels=c("1", "2", "3", "4", "5","6","7","8")) +
  scale_y_continuous(breaks = seq(400, 1200, by = 100))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1, size = 10))+
  geom_rect(aes(xmin=4.5,xmax=6.5,ymin=475,ymax=1100), color="blue", fill=NA,linewidth=.25)+
  facet_grid(cols = vars(speakerGroup))  
ADV_EL1_p
    

## Statistical analysis: LMEMs on log-transformed RTs

# For the ENG_ADV manipulation, we ran lmer models with 
# Verb Position and Speaker Group as fixed effects, and Item and Subject as random effects.

# Introduce contrast coding, centered, simple-difference

contrasts(ENG_ADV$verbPos) <- c(-.5 , .5)
contrasts(ENG_ADV$speakerGroup) <- c(-.5 , .5)

### The Critical Region (region 5):

# first models without region length as a covariate

# maximal model (singular)
mdl_ENGR5_ADV.max <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                            + (1 + verbPos |subjectcode) + 
                              (1 + verbPos * speakerGroup |itemNo), 
                            data = filter(ENG_ADV, region == "5"), REML = F)

# model without random slopes for speakerCode and verbPos:speakerCode
# singular fit (random slope of verbPos by participant is problem)
mdl_ENGR5_ADV.m2 <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                        + (1 + verbPos |subjectcode) + 
                        (1 + verbPos |itemNo), 
                        data = filter(ENG_ADV, region == "5"), REML = F)
summary(mdl_ENGR5_ADV.m2)

# model without random slope for verbPos by participant
# still singular
mdl_ENGR5_ADV.m3 <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                            + (1 |subjectcode) + 
                              (1 + verbPos |itemNo), 
                            data = filter(ENG_ADV, region == "5"), REML = F)
summary(mdl_ENGR5_ADV.m3)

# intercept only model
mdl_ENGR5_ADV.m4 <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                            + (1 |subjectcode) + 
                              (1  |itemNo), 
                            data = filter(ENG_ADV, region == "5"), REML = F)
summary(mdl_ENGR5_ADV.m4)

# with region length for Reviewer 3
mdl_ENGR5_ADV.len <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                      + zRegLen + (1|subjectcode) + 
                        (1|itemNo), 
                      data = filter(ENG_ADV, region == "5"), REML = F)

summary(mdl_ENGR5_ADV.len)

# post-hoc analysis to see whether L2 proficiency interacts with verbPos
mdl_ENGR5_ADV.lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale +zRegLen
                       + (1  |subjectcode) + 
                        (1  |itemNo), 
                      data = filter(ENG_ADV, region == "5" & speakerGroup == "EL2"), REML = F)



## Spillover Region

# max model (doesn't converge)
mdl_ENGR6_ADV.max <- lmer(logRT ~ 1 + verbPos * speakerGroup  
                      + (1 + verbPos|subjectcode) + 
                        (1 + verbPos * speakerGroup | itemNo), 
                      data = filter(ENG_ADV, region == "6"), REML = F)

summary(mdl_ENGR6_ADV.max)

# model with only verbPos and random slopes (singular)
mdl_ENGR6_ADV.m2 <- lmer(logRT ~ 1 + verbPos * speakerGroup  
                          + (1 + verbPos | subjectcode) + 
                            (1 + verbPos | itemNo), 
                          data = filter(ENG_ADV, region == "6"), REML = F)

summary(mdl_ENGR6_ADV.m2)

# only verbPos random slope by participant
mdl_ENGR6_ADV.m3 <- lmer(logRT ~ 1 + verbPos * speakerGroup  
                         + (1 + verbPos | subjectcode) + 
                           (1 | itemNo), 
                         data = filter(ENG_ADV, region == "6"), REML = F)

summary(mdl_ENGR6_ADV.m3)

# with region length for Reviewer 3 (no meaningful difference)
mdl_ENGR6_ADV.m3len <- lmer(logRT ~ 1 + verbPos * speakerGroup  + zRegLen
                         + (1 + verbPos | subjectcode) + 
                           (1 | itemNo), 
                         data = filter(ENG_ADV, region == "6"), REML = F)

summary(mdl_ENGR6_ADV.m3len)


# post-hoc to see if proficiency interacts with VerbPosition 
mdl_ENGR6_ADV.m3lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale  
                            + (1 + verbPos | subjectcode) + 
                              (1 | itemNo), 
                            data = filter(ENG_ADV, region == "6" & speakerGroup=="EL2"), REML = F)

summary(mdl_ENGR6_ADV.m3lex)


### Analysis and Plots for Experiment 2

#Check distribution of lists per speakergroup.
xtabs(~itemNo+cond, data = filter(ENG_SU, region == 3, speakerGroup == "EL1"))
xtabs(~itemNo+cond, data = filter(ENG_SU, region == 3, speakerGroup == "EL2"))

## Statistical analysis

# We ran separate lmer models for each speaker group 

# coding scheme
contrasts(ENG_SU$clauseType) <- c(-.5 , .5)
contrasts(ENG_SU$verbPos) <- c(-.5 , .5)
contrasts(ENG_SU$speakerGroup) <- c(-.5,.5)

### L1 Analysis

# The Critical Region (Region 5)

# maximal model (doesn't converge)
mdl_EL1R5.max <- lmer(logRT ~ 1 + clauseType*verbPos 
                  + (1 + clauseType|subjectcode) +
                    (1 + clauseType*verbPos|itemNo), 
                    data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                    REML = F)

summary(mdl_EL1R5.max)

# Without by-item slope for clause:verbPos (singular)
mdl_EL1R5.m2 <- lmer(logRT ~ 1 + clauseType*verbPos 
                      + (1 + clauseType|subjectcode) +
                        (1 + clauseType+verbPos|itemNo), 
                      data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                      REML = F)

summary(mdl_EL1R5.m2)

# Without by-item slope for clauseType (singular)
mdl_EL1R5.m3 <- lmer(logRT ~ 1 + clauseType*verbPos 
                     + (1 + clauseType|subjectcode) +
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R5.m3)

# Without by-participant slope for clauseType (singular)
mdl_EL1R5.m4 <- lmer(logRT ~ 1 + clauseType*verbPos 
                     + (1 |subjectcode) +
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R5.m4)

# intercepts only
mdl_EL1R5.m5 <- lmer(logRT ~ 1 + verbPos* clauseType 
                     + (1 |subjectcode) +
                       (1 |itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R5.m5)



# region Length for Reviewer 3 (no appreciable difference)
mdl_EL1R5.m5len <- lmer(logRT ~ 1 + verbPos* clauseType + zRegLen
                     + (1 |subjectcode) +
                       (1 |itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R5.m5len)



## Spillover Region (Region 6)

#maximal (singular)
mdl_EL1R6.max <- lmer(logRT ~ 1 + clauseType*verbPos  + 
                    (1 + verbPos*clauseType|subjectcode) + 
                    (1 + verbPos*clauseType|itemNo), 
                  data = filter(ENG_SU, (region == "6" & speakerGroup == "EL1")),
                  REML = F)

summary(mdl_EL1R6.max)

# reduced (singular)
mdl_EL1R6.m2 <- lmer(logRT ~ 1 + clauseType*verbPos  + 
                        (1 + verbPos|subjectcode) + 
                        (1 + verbPos+clauseType|itemNo), 
                      data = filter(ENG_SU, (region == "6" & speakerGroup == "EL1")),
                      REML = F)

summary(mdl_EL1R6.m2)
coef(mdl_EL1R6.m2)


# further reduced 
mdl_EL1R6.m3 <- lmer(logRT ~ 1 + verbPos*clauseType  + 
                       (1 + verbPos|subjectcode) + 
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "6" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R6.m3)


# with region length for Reviewer 3 (no appreciable difference)
mdl_EL1R6.m3len <- lmer(logRT ~ 1 + verbPos*clauseType  + zRegLen +
                       (1 + verbPos|subjectcode) + 
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "6" & speakerGroup == "EL1")),
                     REML = F)

summary(mdl_EL1R6.m3len)





### L2 Analysis

## Critical Region (Region 5)

# maximal model (doesn't converge)
mdl_EL2R5.max <- lmer(logRT ~ 1 + clauseType*verbPos 
                      + (1 + clauseType|subjectcode) +
                        (1 + clauseType*verbPos|itemNo), 
                      data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                      REML = F)

summary(mdl_EL2R5.max)

# Without by-item slope for clause:verbPos (singular)
mdl_EL2R5.m2 <- lmer(logRT ~ 1 + clauseType*verbPos 
                     + (1 + clauseType|subjectcode) +
                       (1 + clauseType+verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                     REML = F)

summary(mdl_EL2R5.m2)

# Without by-item slope for clauseType (singular)
mdl_EL2R5.m3 <- lmer(logRT ~ 1 + clauseType*verbPos 
                     + (1 + clauseType|subjectcode) +
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                     REML = F)

summary(mdl_EL2R5.m3)

# Without by-participant slope for clauseType (singular)
mdl_EL2R5.m4 <- lmer(logRT ~ 1 + verbPos*clauseType 
                     + (1 |subjectcode) +
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                     REML = F)

summary(mdl_EL2R5.m4)
emmeans(mdl_EL2R5.m4, pairwise ~ verbPos | clauseType)



# region Length for Reviewer 3 (no appreciable difference)
mdl_EL2R5.m5len <- lmer(logRT ~ 1 + verbPos* clauseType + zRegLen
                        + (1 |subjectcode) +
                          (1 + verbPos|itemNo), 
                        data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                        REML = F)

summary(mdl_EL2R5.m5len)

# posthoc for L2 proficiency
mdl_EL2R5.m5lex <- lmer(logRT ~ 1 + verbPos* clauseType * scaleLexTale
                        + (1 |subjectcode) +
                          (1 |itemNo), 
                        data = filter(ENG_SU, (region == "5" & speakerGroup == "EL2")),
                        REML = F)


## Spillover Region (Region 6)

#maximal (singular)
mdl_EL2R6.max <- lmer(logRT ~ 1 + clauseType*verbPos  + 
                        (1 + verbPos*clauseType|subjectcode) + 
                        (1 + verbPos*clauseType|itemNo), 
                      data = filter(ENG_SU, (region == "6" & speakerGroup == "EL2")),
                      REML = F)

summary(mdl_EL2R6.max)

# reduced (singular)
mdl_EL2R6.m2 <- lmer(logRT ~ 1 + clauseType*verbPos  + 
                       (1 + verbPos|subjectcode) + 
                       (1 + verbPos+clauseType|itemNo), 
                     data = filter(ENG_SU, (region == "6" & speakerGroup == "EL2")),
                     REML = F)

summary(mdl_EL2R6.m2)
coef(mdl_EL2R6.m2)


# further reduced 
mdl_EL2R6.m3 <- lmer(logRT ~ 1 + verbPos*clauseType  + 
                       (1 + verbPos|subjectcode) + 
                       (1 + verbPos|itemNo), 
                     data = filter(ENG_SU, (region == "6" & speakerGroup == "EL2")),
                     REML = F)

summary(mdl_EL2R6.m3)


# with region length for Reviewer 3 (no appreciable difference)
mdl_EL2R6.m3len <- lmer(logRT ~ 1 + verbPos*clauseType  + zRegLen +
                          (1 + verbPos|subjectcode) + 
                          (1 + verbPos|itemNo), 
                        data = filter(ENG_SU, (region == "6" & speakerGroup == "EL2")),
                        REML = F)

summary(mdl_EL2R6.m3len)

# posthoc for L2 proficiency
mdl_EL2R6.m3lex <- lmer(logRT ~ 1 + verbPos*clauseType  * scaleLexTale +
                          (1 + verbPos|subjectcode) + 
                          (1 + verbPos|itemNo), 
                        data = filter(ENG_SU, (region == "6" & speakerGroup == "EL2")),
                        REML = F)

round(summary(mdl_EL2R6.m3lex),4)





## Reading time plots
plotting.regions <- c("1","2","3","4","5","6","7","8")

SU_plotDf <- ENG_SU %>% 
  filter(region %in% plotting.regions) %>%
  group_by(region, verbPos, speakerGroup, clauseType) %>% 
  summarise(meanRT = mean(rt),
            se = sd(rt)/sqrt(n()),
            meanLogRT = mean(logRT),
            seLog = sd(logRT)/sqrt(n())
  )

# redo group labels to match labels in paper
SU_plotDf$speakerGroup <- ifelse(SU_plotDf$speakerGroup=="EL2","L1NO","L1EN")

SU_plotDf$region <- factor(SU_plotDf$region, levels = c("1","2","3","4","5","6","7","8")) 
SU_E_p <- ggplot(filter(SU_plotDf), 
                    aes(x = region,y = meanRT, linetype = verbPos,group = verbPos))+
  geom_line(size = .7) +
  geom_point(size = 2) + 
  geom_errorbar(aes(ymin = meanRT - se, ymax = meanRT + se), width=.06, linetype=1)+
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(linetype = "Verb Position") +
  labs(color = "Verb Position")+
  scale_x_discrete(breaks=c(1:8),labels=c("1", "2", "3", "4", "5","6","7","8")) +
  scale_y_continuous(breaks = seq(400, 1200, by = 100))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1, size = 10))+
  geom_rect(aes(xmin=4.5,xmax=6.5,ymin=475,ymax=1100), color="blue", fill=NA,linewidth=.25)+
  facet_grid(cols = vars(speakerGroup), rows = vars(clauseType))  
SU_E_p


