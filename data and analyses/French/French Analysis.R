# Transfer of Verb Placement in L3 French ...
# Analysis Scripts for FRENCH Data
# Last Updated: Apr 2026

#set cutoff points (same as in the scripts for each speaker group)
accuracyThreshold <- 0.75
rtLowCutoff <- 100
rtHighCutoff <- 10000


# import SPR data
FRAL1 <- read.csv('French/data/FL1_spr_prepared.csv', header = TRUE)
FRAL3 <- read.csv('French/data/FL3_spr_prepared.csv', header = TRUE)

# import and merge in scaled LexTale scores for L3 French speakers 
lex = read.csv('French/data/LexTale_scores_French.csv', header = TRUE)
lex = mutate(lex, scaleLexTale = scale(lextaleScore))
FRAL1 = FRAL1 %>% mutate(lextaleScore = NA, scaleLexTale =NA)
FRAL3 = right_join(lex,FRAL3) %>% select(-row)

FRAL1$speakerGroup <- "FL1"
FRAL3$speakerGroup <- "FL3"

# put together data from all groups
FRA = rbind(FRAL1,FRAL3)

# specify data types
FRA <- FRA %>% 
  mutate(subjectcode = factor(subjectcode),
         itemNo = factor(itemNo),
         cond = factor(cond),
         rt = as.numeric(rt),
         qrt = as.numeric(qrt),
         acc = as.numeric(acc),
         speakerGroup = factor(speakerGroup),
         lextaleScpre = as.numeric(lextaleScore)
  )

#Add log RTs for RT analyses:
FRA <- FRA %>% 
  mutate(logRT = log(rt))

# add in raw and scaled region length info
FRA <- FRA %>%
  mutate(regLen = nchar(word),
         zRegLen = scale(regLen)
  )

### Accuracy analyses and exclusion of low accuracy participants 
## Items 1 and 60 were removed from the accuracy assessment because the answer 
## to these questions was to some extent ambiguous.

# Mean accuracy and mean accuracy by subject, by speaker group and by item:
mean(filter(FRA, region == 1, itemNo != 1, itemNo !=60)$acc)

#By subject:
meanaccS_FRA <- FRA %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(subjectcode, speakerGroup) %>% 
  summarize(meanacc = mean(acc))

#By item:
meanaccI_FRA <- FRA %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(itemNo) %>% summarize(meanacc = mean(acc))

## Identify and exclude (any) low accuracy subjects:
lowAcc <- meanaccS_FRA %>% filter(meanacc < accuracyThreshold)
FRA <- filter(FRA, !(subjectcode %in% lowAcc$subjectcode))

# In the L1 group, all participants are above the accuracy threshold. For the L3 
# group, 2 are excluded (MLAN008 and TOLAU940).

# Mean accuracy by speaker group
meanaccG_FRA <- FRA %>% 
  filter(itemNo != 1 & region == 1) %>%
  group_by(speakerGroup) %>%   
  summarize(meanacc = mean(acc))

# The mean accuracy for the L1 group is higher (0.962) than for the L3 group (0.890).


# Is there a significant difference in accuracy between L1 and L2 speakers? Yes.
contrasts(FRA$speakerGroup) <- c(-.5 , .5)
mdlAcc_FRA <- (glmer(acc ~ speakerGroup + (1 + speakerGroup | itemNo) + 
                       (1 | subjectcode), data = filter(FRA, region == 1), 
                      family = binomial))
summary(mdlAcc_FRA)

# Exclude observations by RT
nrow(FRA)
FRA <- filter(FRA, rt > rtLowCutoff & rt < rtHighCutoff)
nrow(FRA)

### Split the dataframe
# The dataframe consists two "experiments" analyzed separately: 
#    Experiment 1 (ADV):  2x1 Verb Position for structures with fronted adverbials (items 21-30). 
#    Experiment 2 (SU):   2x2 Verb Position (V2/V3) x Clause Type (Main/Subordinate) in subject-initial clauses (items 1-20) 

SUitems <- c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18", "19", "20")
ADVitems <- c("21", "22", "23", "24", "25", "26", "27", "28", "29", "30")

FRA_ADV <- FRA %>% 
  filter(itemNo %in% ADVitems) %>% droplevels()

FRA_SU <- FRA %>% 
  filter(itemNo %in% SUitems) %>% droplevels()

# add columns for factor levels
FRA_SU <- FRA_SU %>% 
  mutate(clauseType = ifelse(cond == "SCINDAPSUS-MAIN-V2" | cond == "SCINDAPSUS-MAIN-V3", "MC", "RC"),
         verbPos = ifelse(cond == "SCINDAPSUS-MAIN-V2" | cond == "SCINDAPSUS-SUB-V2", "V2", "V3")
  )

FRA_SU$clauseType <- factor(FRA_SU$clauseType)
FRA_SU$verbPos <- factor(FRA_SU$verbPos)

FRA_ADV <- FRA_ADV %>% 
  mutate( verbPos = ifelse(cond == "XSCINDAPSUS-vers1", "V2", "V3" ))
FRA_ADV$verbPos <- factor(FRA_ADV$verbPos)

### Experiment 1 Analysis and Plots

# Check distribution of lists. 
# Lists slightly unbalanced
xtabs(~itemNo+cond, data = filter(FRA_ADV, region == 3))


## Reading time plots
plotting.regions <- c("1","2","3","4","5","6","7","8")

ADV_plotDf <- FRA_ADV %>% 
  filter(region %in% plotting.regions) %>%
  group_by(region, verbPos, speakerGroup) %>% 
  summarise(meanRT = mean(rt),
            se = sd(rt)/sqrt(n()),
            meanLogRT = mean(logRT),
            seLog = sd(logRT)/sqrt(n())
  )

# redo group labels to match labels in paper
ADV_plotDf$speakerGroup <- ifelse(ADV_plotDf$speakerGroup=="FL1","L1FR","L1NO")

ADV_plotDf$region <- factor(ADV_plotDf$region, levels = c("1","2","3","4","5","6","7","8")) 
ADV_FL1_p <- ggplot(filter(ADV_plotDf), 
                    aes(x = region,y = meanRT, linetype = verbPos,group = verbPos))+
  geom_line(size = .7) +
  geom_point(size = 2) + 
  geom_errorbar(aes(ymin = meanRT - se, ymax = meanRT + se), width=.06, linetype=1)+
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(linetype = "Verb Position") +
  labs(color = "Verb Position")+
  scale_x_discrete(breaks=c(1:8),labels=c("1", "2", "3", "4", "5","6","7","8")) +
  scale_y_continuous(breaks = seq(500, 1600, by = 100))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1, size = 10))+
  geom_rect(aes(xmin=4.5,xmax=6.5,ymin=705,ymax=1550), color="blue", fill=NA,linewidth=.25)+
  facet_grid(cols = vars(speakerGroup))  
ADV_FL1_p


## Statistical Analysis

contrasts(FRA_ADV$verbPos) <- c(-.5 , .5)
contrasts(FRA_ADV$speakerGroup) <- c(-.5 , .5)

## Critical Region (region 5):


# maximal model is singular, iterative simplification performed, as in 
# English analysis file, end up with
# intercept only model, non-singular fit
mdl_FRAR5_ADV.m5 <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                          + (1|subjectcode) + 
                            (1 |itemNo), 
                          data = filter(FRA_ADV, region == "5"), REML = F)
summary(mdl_FRAR5_ADV.m5)

# model with region length for Reviewer 3
mdl_FRAR5_ADV.len <- lmer(logRT ~ 1 + verbPos * speakerGroup 
                          + zRegLen + (1|subjectcode) + 
                            (1|itemNo), 
                          data = filter(FRA_ADV, region == "5"), REML = F)

summary(mdl_FRAR5_ADV.len)

# post-hoc analysis to see whether L2 proficiency interacts with verbPos
mdl_FRAR5_ADV.lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale +
                            (1  |subjectcode) + 
                            (1  |itemNo), 
                          data = filter(FRA_ADV, region == "5" & speakerGroup == "FL3"), REML = F)

summary(mdl_FRAR5_ADV.lex)

# Spillover Region

# first convergent model 
mdl_FRAR6_ADV.m3 <- lmer(logRT ~ 1 + verbPos * speakerGroup  
                         + (1 + verbPos | subjectcode) + 
                           (1 | itemNo), 
                         data = filter(FRA_ADV, region == "6"), REML = F)

summary(mdl_FRAR6_ADV.m3)

# with region length for Reviewer 3 (no meaningful difference)
mdl_FRAR6_ADV.m3len <- lmer(logRT ~ 1 + verbPos * speakerGroup  + zRegLen
                            + (1 + verbPos | subjectcode) + 
                              (1 | itemNo), 
                            data = filter(FRA_ADV, region == "6"), REML = F)

summary(mdl_FRAR6_ADV.m3len)


# post-hoc to see if proficiency interacts with VerbPosition 
mdl_FRAR6_ADV.m3lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale  
                            + (1 | subjectcode) + 
                              (1 | itemNo), 
                            data = filter(FRA_ADV, region == "6" & speakerGroup=="FL3"), REML = F)

summary(mdl_FRAR6_ADV.m3lex)


### Experiment 2
##

# set contrasts
contrasts(FRA_SU$clauseType) <- c(-.5,.5)
contrasts(FRA_SU$verbPos) <- c(-.5,.5)
contrasts(FRA_SU$speakerGroup) <- c(-.5,.5)


## L1 analysis

# critical region
# convergent model (more complex models don't converge)
mdl_FL1R5.m4 <- lmer(logRT ~ 1 + verbPos * clauseType +
                       (1 + verbPos |subjectcode) +
                        (1 + verbPos |itemNo), 
                      data = filter(FRA_SU, (region == "5" & FRA_SU$speakerGroup=="FL1")),
                      REML = F)

summary(mdl_FL1R5.m4)
emmeans(mdl_FL1R5.m4, pairwise ~ verbPos | clauseType)


# spillover region
# convergent model (more complex models don't converge)
mdl_FL1R6.m4 <- lmer(logRT ~ 1 + verbPos * clauseType +
                        (1  |subjectcode) +
                        (1 + verbPos |itemNo), 
                      data = filter(FRA_SU, (region == "6" & FRA_SU$speakerGroup=="FL1")),
                      REML = F)

summary(mdl_FL1R6.m4)

# add length in for Reviewer 3
# no appreciable difference
mdl_FL1R6.m4 <- lmer(logRT ~ 1 + verbPos * clauseType + zRegLen +
                       (1  |subjectcode) +
                       (1 + verbPos |itemNo), 
                     data = filter(FRA_SU, (region == "6" & FRA_SU$speakerGroup=="FL1")),
                     REML = F)








## L2 Analysis

# critical region
# convergent model (more complex models don't converge)
mdl_FL3R5.m4 <- lmer(logRT ~ 1 + verbPos * clauseType +
                       (1 + verbPos |subjectcode) +
                       (1 + verbPos |itemNo), 
                     data = filter(FRA_SU, (region == "5" & FRA_SU$speakerGroup=="FL3")),
                     REML = F)

summary(mdl_FL3R5.m4)

# spillover region
# convergent model (more complex models don't converge)
mdl_FL3R6.m4 <- lmer(logRT ~ 1 + verbPos * clauseType +
                       (1  |subjectcode) +
                       (1  |itemNo), 
                     data = filter(FRA_SU, (region == "6" & FRA_SU$speakerGroup=="FL3")),
                     REML = F)

summary(mdl_FL3R6.m4)

# post hoc analyses
# with speaker group, critical region
mdl_FRpost.5 <- lmer(logRT ~ 1 + verbPos * speakerGroup +
                       (1 |subjectcode) +
                       (1   |itemNo), 
                     data = filter(FRA_SU, (region == "5" & clauseType == "MC")),
                     REML = F)

summary(mdl_FRpost.5)

# with speaker group, spillover region
mdl_FRpost.6 <- lmer(logRT ~ 1 + verbPos * speakerGroup +
                       (1  |subjectcode) +
                       (1 +verbPos  |itemNo), 
                     data = filter(FRA_SU, (region == "6" & clauseType == "MC")),
                     REML = F)

summary(mdl_FRpost.6)

# critical region, with proficiency scores
mdl_FRpost.5.lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale +
                       (1 |subjectcode) +
                       (1   |itemNo), 
                     data = filter(FRA_SU, (region == "5" & clauseType == "MC" & speakerGroup=="FL3")),
                     REML = F)

summary(mdl_FRpost.5.lex)

# spillover region, with proficiency scores
mdl_FRpost.6.lex <- lmer(logRT ~ 1 + verbPos * scaleLexTale +
                           (1 |subjectcode) +
                           (1  |itemNo), 
                         data = filter(FRA_SU, (region == "6" & clauseType == "MC" & speakerGroup=="FL3")),
                         REML = F)

summary(mdl_FRpost.6.lex)


## Reading time plots
plotting.regions <- c("1","2","3","4","5","6","7","8")

SU_plotDf <- FRA_SU %>% 
  filter(region %in% plotting.regions) %>%
  group_by(region, verbPos, speakerGroup, clauseType) %>% 
  summarise(meanRT = mean(rt),
            se = sd(rt)/sqrt(n()),
            meanLogRT = mean(logRT),
            seLog = sd(logRT)/sqrt(n())
  )

# redo group labels to match labels in paper
SU_plotDf$speakerGroup <- ifelse(SU_plotDf$speakerGroup=="FL3","L1NO","L1FR")

SU_plotDf$region <- factor(SU_plotDf$region, levels = c("1","2","3","4","5","6","7","8")) 
SU_F_p <- ggplot(filter(SU_plotDf), 
                 aes(x = region,y = meanRT, linetype = verbPos,group = verbPos))+
  geom_line(size = .7) +
  geom_point(size = 2) + 
  geom_errorbar(aes(ymin = meanRT - se, ymax = meanRT + se), width=.06, linetype=1)+
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(linetype = "Verb Position") +
  labs(color = "Verb Position")+
  scale_x_discrete(breaks=c(1:8),labels=c("1", "2", "3", "4", "5","6","7","8")) +
  scale_y_continuous(breaks = seq(500, 1600, by = 250))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1, size = 10))+
  geom_rect(aes(xmin=4.5,xmax=6.5,ymin=500,ymax=1450), color="blue", fill=NA,linewidth=.25)+
  facet_grid(cols = vars(speakerGroup), rows = vars(clauseType))  
SU_F_p




