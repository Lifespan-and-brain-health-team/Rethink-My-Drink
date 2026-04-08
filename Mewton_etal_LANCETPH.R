library(haven)
library(tidyverse)
library(lme4)
library(lmerTest)
library(sjPlot)
library(sjmisc)
library(ggplot2)
library(emmeans)
library(dplyr)
library(tidyr)
library(flextable)
library(officer)

setwd("*******")

#Pull in data (wide format)
RMD<-read_sav("Final RMD Complete Dataset_20250520_Blinded.sav",
col_select = c("Participant_ID","Group_numeric", "AUDIT_TOTAL", "Age", "Sex", "Ethnicity", "T1_TLFB_ALL", "T1_TLFB_WK", "T2_TLFB_ALL", "T2_TLFB_WK", "T3_TLFB_ALL", "T3_TLFB_WK", "T1_TLFB_DRDAYS", "T2_TLFB_DRDAYS", "T3_TLFB_DRDAYS", "T1_TLFB_AVEDAY", "T2_TLFB_AVEDAY", "T3_TLFB_AVEDAY", "T1_TLFB_5DAYS", "T2_TLFB_5DAYS", "T3_TLFB_5DAYS", "T1_TLFB_4DAYS",  "T2_TLFB_4DAYS", "T3_TLFB_4DAYS", "T1_ABOM", "T2_ABOM", "T3_ABOM", "T1_SIP", "T2_SIP", "T3_SIP", "T1_WHODAS", "T2_WHODAS", "T3_WHODAS", "T1_SCC", "T2_SCC", "T3_SCC", "T1_ZDMSPCAD", "T1_ZRVPA", "T1_ZSOCPSMMT", "T1_ZSWMS", "T1_ZPALTEA", "T2_ZDMSPCAD", "T2_ZPALTEA", "T2_ZRVPA", "T2_ZSWMS", "T2_ZSOCPSMMT", "T3_ZDMSPCAD", "T3_ZPALTEA", "T3_ZRVPA", "T3_ZSWMS", "T3_ZSOCPSMMT", "T2_ZSWMS_inverse", "T2_ZPALTEA_inverse", "T3_ZSWMS_inverse", "T3_ZPALTEA_inverse", "ZT1_CogComposite", "ZT1_CogComp_all", "ZT2_CogComp_all", "ZT3_CogComp_all", "ZT2_CogComposite", "ZT3_CogComposite", "T2_INCL", "T3_INCL", "urban", "T2_Totaltime4wk", "T2_Countsessions4wk", "T2_Countdays4wk", "T2_Countlessons4wk", "T2_Totalnumberofclicks", "T2_Numberofuniquedays", "T3_AdditionalSpprt1_materials", "T3_AdditionalSpprt2_healthprof"))

RMD$Participant_ID <-as.factor(RMD$Participant_ID)
RMD$Group_numeric <-as.factor(RMD$Group_numeric)
RMD$Sex <-as.factor(RMD$Sex)
RMD$Ethnicity <-as.factor(RMD$Ethnicity)
RMD$T2_INCL <-as.factor(RMD$T2_INCL)
RMD$T3_INCL <-as.factor(RMD$T3_INCL)
RMD$urban <-as.factor(RMD$urban)
RMD$T3_AdditionalSpprt1_materials <-as.factor(RMD$T3_AdditionalSpprt1_materials)
RMD$T3_AdditionalSpprt2_healthprof <-as.factor (RMD$T3_AdditionalSpprt2_healthprof)

#Numbers reported in text
# Possible dependence on AUDIT
#number
sum((RMD$Sex == "2" & RMD$AUDIT_TOTAL > 13) | 
      (RMD$Sex == "1" & RMD$AUDIT_TOTAL > 15)) 
#proportion
sum((RMD$Sex == "2" & RMD$AUDIT_TOTAL > 13) | 
              (RMD$Sex == "1" & RMD$AUDIT_TOTAL > 15)) / nrow(RMD)

mean(RMD$AUDIT_TOTAL)
SD(RMD$AUDIT_TOTAL)
summary(RMD$Sex)

mean(RMD$Age)
SD(RMD$Age)
summary(RMD$Ethnicity)

#subset into treatment groups to get n's for completing outcome data (CONSORT)
RMD.1 <- subset(RMD, Group_numeric == 1)
RMD.2 <- subset(RMD, Group_numeric == 2)

mean(RMD.1$AUDIT_TOTAL)
mean(RMD.2$AUDIT_TOTAL)
SD(RMD.1$AUDIT_TOTAL)
SD(RMD.2$AUDIT_TOTAL)

summary(RMD.1$T1_TLFB_ALL)
summary(RMD.2$T1_TLFB_ALL)

summary(RMD.1$T2_TLFB_ALL)
summary(RMD.2$T2_TLFB_ALL)
summary(RMD.1$ZT2_CogComp_all)
summary(RMD.2$ZT2_CogComp_all)

summary(RMD.1$T3_TLFB_ALL)
summary(RMD.2$T3_TLFB_ALL)
summary(RMD.1$ZT3_CogComp_all)
summary(RMD.2$ZT3_CogComp_all)

# Calculate n and percent
result_table <- RMD.1 %>%
  count(Ethnicity) %>% # Counts occurrences (n)
  mutate(percent = n / sum(n) * 100) # Calculates the percentage

# Calculate n and percent
result_table <- RMD.2 %>%
  count(Ethnicity) %>% # Counts occurrences (n)
  mutate(percent = n / sum(n) * 100) # Calculates the percentage

#Getting proportion of those who sought additional treatment
RMD$T3_AdditionalSpprt1_materials[RMD$T3_AdditionalSpprt1_materials == "888"] <- NA
RMD$T3_AdditionalSpprt2_healthprof[RMD$T3_AdditionalSpprt2_healthprof == "888"] <- NA

#Descriptives table
# Define the order
var_order <- c("CogComposite", "TLFB_ALL", "TLFB_4DAYS", "TLFB_AVEDAY", 
                "ABOM", "SIP", "SCC", "WHODAS")

# Create descriptives with 95% CI
desc_table <- RMD_long %>%
  select(wave, Group_numeric, all_of(var_order)) %>%
  pivot_longer(cols = -c(wave, Group_numeric), names_to = "Variable", values_to = "Value") %>%
  mutate(Variable = factor(Variable, levels = var_order)) %>%
  group_by(wave, Group_numeric, Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    N = sum(!is.na(Value)),
    .groups = 'drop'
  ) %>%
  mutate(
    SE = SD / sqrt(N),
    CI_lower = Mean - 1.96 * SE,
    CI_upper = Mean + 1.96 * SE,
    MeanCI = paste0(round(Mean, 2), " (", round(CI_lower, 2), "-", round(CI_upper, 2), ")")
  ) %>%
  select(Variable, wave, Group_numeric, MeanCI) %>%
  pivot_wider(names_from = Group_numeric, 
              values_from = MeanCI,
              names_glue = "Group_{Group_numeric}") %>%
  mutate(wave = paste("Wave", wave)) %>%
  arrange(Variable, wave) %>%
  mutate(Variable = as.character(Variable)) %>%
  rename(Control = Group_1, Treatment = Group_2)

# Create flextable
ft <- flextable(desc_table) %>%
  set_header_labels(
    Variable = "Variable",
    wave = "Time",
    Control = "Control",
    Treatment = "Treatment"
  ) %>%
  merge_v(j = "Variable") %>%
  autofit() %>%
  theme_vanilla()

# Save to Word
doc <- read_docx() %>%
  body_add_flextable(ft)

print(doc, target = "descriptives_table.docx")

#Convert to long format for mixed model analysis

# Define stable variables (do NOT pivot these)
stable_vars <- c(
  "Participant_ID", "Group_numeric", "AUDIT_TOTAL", "Age", "Sex",
  "T2_INCL", "T3_INCL", "urban", "Ethnicity", 
  "T2_Totaltime4wk", "T2_Countsessions4wk", "T2_Countdays4wk",
  "T2_Countlessons4wk", "T2_Totalnumberofclicks", "T2_Numberofuniquedays",
  "T3_AdditionalSpprt1_materials", "T3_AdditionalSpprt2_healthprof"
)

RMD_long <- RMD %>%
  pivot_longer(
    cols = -all_of(stable_vars),  # pivot everything except stable vars
    names_to = "variable",
    values_to = "value"
  ) %>%
  mutate(
    wave = case_when(
      str_detect(variable, "^ZT1_|^T1_") ~ "T1",
      str_detect(variable, "^ZT2_|^T2_") ~ "T2",
      str_detect(variable, "^ZT3_|^T3_") ~ "T3"
    ),
    variable = str_remove(variable, "^ZT[123]_|^T[123]_"),
    # Preserve Z prefix for cognitive composite variables
    variable = case_when(
      str_detect(variable, "^CogComp") ~ paste0("Z", variable),
      TRUE ~ variable
    )
  ) %>%
  pivot_wider(
    names_from = variable,
    values_from = value
  )

glimpse(RMD_long)

#RMD_long <- read_sav("RMD_long.sav")
RMD_long$Participant_ID <-as.factor(RMD_long$Participant_ID)
RMD_long$Group_numeric <-as.factor(RMD_long$Group_numeric)
RMD_long$Sex <-as.factor(RMD_long$Sex)
RMD_long$Ethnicity <-as.factor(RMD_long$Ethnicity)
RMD_long$wave <-as.factor(RMD_long$wave)
RMD_long$urban <-as.factor(RMD_long$urban)
RMD_long$T2_INCL <-as.factor(RMD_long$T2_INCL)
RMD_long$T3_INCL <-as.factor(RMD_long$T3_INCL)
RMD_long$TLFB_ALL <- lapply(RMD_long$TLFB_ALL, as.integer) 
RMD_long$TLFB_ALL <-as.numeric(RMD_long$TLFB_ALL)

#Total number of drinks in past month
TLFB_ALL <- glmer(TLFB_ALL ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson", control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
summary(TLFB_ALL)
icc(TLFB_ALL, ci = 0.95)

#Pairwise comparisons
# Get estimated marginal means
emm <- emmeans(TLFB_ALL, ~ wave * Group_numeric, type = "response")
emm_linear <- regrid(emm)

# Difference-in-differences between groups over time
# (Group1_wave3 - Group1_wave1) - (Group2_wave3 - Group2_wave1)
# = Group1_wave3 - Group1_wave1 - Group2_wave3 + Group2_wave1
# Weights: [G1W1]  [G1W2]  [G1W3]  [G2W1]  [G2W2]  [G2W3]
#            -1      0       +1      +1       0      -1

contrast_list <- list(
  "Group 1 vs Group 2 improvement (wave3-wave1)" = c(-1, 0, 1, 1, 0, -1)
)

result <- contrast(emm_linear, contrast_list)
summary(result, infer = TRUE)
confint(result)

#Within group comparisons over time
count_contrasts <- contrast(emm_linear, "pairwise", adjust = "none")
summary(count_contrasts, infer = TRUE)

# Get the predictions
emm <- emmeans(TLFB_ALL, ~ wave * Group_numeric, type = "response")
emm_df <- as.data.frame(emm)

# Create position dodge
pd <- position_dodge(width = 0.3)

# Create the plot with error bars (no caps)
p1 <- ggplot(emm_df, aes(x = wave, y = rate, 
                   color = factor(Group_numeric),
                   shape = factor(Group_numeric),
                   group = Group_numeric)) +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), 
                position = pd, width = 0, size = 0.5) +
  geom_point(position = pd, size = 3) +
  scale_color_manual(name = "Treatment group",
                     values = c("1" = "#F8766D", "2" = "#00BFC4"),
                     labels = c("Control", "Treatment")) +
  scale_shape_manual(name = "Treatment group",
                     values = c("1" = 16, "2" = 17),  # circle and triangle
                     labels = c("Control", "Treatment")) +
  scale_x_discrete(labels = c("Baseline", "4-week", "12-month")) +
  theme_classic() +
  labs(x = "Wave", y = "Past month number of standard drinks") +
  theme(legend.position = "right")

#Average number of drinks per day
#as this is non-integer data needed to use Gamma distribution - Gamma can't deal with zeroes so added 1 to each value
RMD_long$TLFB_AVEDAY1 <- (RMD_long$TLFB_AVEDAY+1)
TLFBAVEDAY <- glmer(TLFB_AVEDAY1 ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), data = RMD_long, family = Gamma(link = "log"))
summary(TLFBAVEDAY)
p <- plot_model(TLFBAVEDAY, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#Binge drinking - 4 or more per drinking occasion
TLFB_4DAYS <- glmer(TLFB_4DAYS ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson")
summary(TLFB_4DAYS)
p <- plot_model(TLFB_4DAYS, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#Pairwise comparisons
# Get estimated marginal means
emm <- emmeans(TLFB_4DAYS, ~ wave * Group_numeric, type = "response")
emm_linear <- regrid(emm)

# Difference-in-differences between groups over time
# (Group1_wave3 - Group1_wave1) - (Group2_wave3 - Group2_wave1)
# = Group1_wave3 - Group1_wave1 - Group2_wave3 + Group2_wave1
# Weights: [G1W1]  [G1W2]  [G1W3]  [G2W1]  [G2W2]  [G2W3]
#            -1      0       +1      +1       0      -1

contrast_list <- list(
  "Group 1 vs Group 2 improvement (wave3-wave1)" = c(-1, 0, 1, 1, 0, -1)
)

result <- contrast(emm_linear, contrast_list)
summary(result, infer = TRUE)
confint(result)

# Create position dodge
pd <- position_dodge(width = 0.3)

# Create the plot with error bars (no caps)
p3 <- ggplot(emm_df, aes(x = wave, y = rate, 
                   color = factor(Group_numeric),
                   shape = factor(Group_numeric),
                   group = Group_numeric)) +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), 
                position = pd, width = 0, size = 0.5) +
  geom_point(position = pd, size = 3) +
  scale_color_manual(name = "Treatment group",
                     values = c("1" = "#F8766D", "2" = "#00BFC4"),
                     labels = c("Control", "Treatment")) +
  scale_shape_manual(name = "Treatment group",
                     values = c("1" = 16, "2" = 17),  # circle and triangle
                     labels = c("Control", "Treatment")) +
  scale_x_discrete(labels = c("Baseline", "4-week", "12-month")) +
  theme_classic() +
  labs(x = "Wave", y = "Past month high-risk drinking days") +
  theme(legend.position = "right")

#Alcohol-related black outs - ABOM
ABOM <- glmer(ABOM ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson", control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
summary(ABOM)
p <- plot_model(ABOM, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#Alcohol-related problems - SIP
SIP <- glmer(SIP ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson", control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
summary(SIP)
p <- plot_model(SIP, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#Quality of life - WHODAS
WHODAS <- glmer(WHODAS ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson", control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
summary(WHODAS)
p <- plot_model(WHODAS, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#subjective cognitive complaints
SCC <- glmer(SCC ~ wave*Group_numeric + Group_numeric + wave + (1 | Participant_ID) , data = RMD_long, family = "poisson", control=glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
summary(SCC)
p <- plot_model(SCC, type = "pred", terms = c("wave", "Group_numeric"))
p$data

#Cognitive composite
CogComp <- lmer(CogComposite ~ wave*Group_numeric + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(CogComp)

icc(CogComp, ci = 0.95)

#Pairwise comparisons
# Get estimated marginal means
emm <- emmeans(CogComp, ~ wave * Group_numeric, type = "response")
emm_linear <- regrid(emm)

# Difference-in-differences between groups over time
# (Group1_wave3 - Group1_wave1) - (Group2_wave3 - Group2_wave1)
# = Group1_wave3 - Group1_wave1 - Group2_wave3 + Group2_wave1
# Weights: [G1W1]  [G1W2]  [G1W3]  [G2W1]  [G2W2]  [G2W3]
#            -1      0       +1      +1       0      -1

contrast_list <- list(
  "Group 1 vs Group 2 improvement (wave3-wave1)" = c(-1, 0, 1, 1, 0, -1)
)

result <- contrast(emm_linear, contrast_list)
summary(result, infer = TRUE)
confint(result)

#Within group comparisons over time
count_contrasts <- contrast(emm_linear, "pairwise", adjust = "none")
summary(count_contrasts, infer = TRUE)

# Get the predictions for linear model
emm <- emmeans(CogComp, ~ wave * Group_numeric)
emm_df <- as.data.frame(emm)

# Create position dodge
pd <- position_dodge(width = 0.3)

# Create the plot with error bars (no caps)
p2 <- ggplot(emm_df, aes(x = wave, y = emmean, 
                   color = factor(Group_numeric),
                   shape = factor(Group_numeric),
                   group = Group_numeric)) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), 
                position = pd, width = 0, size = 0.5) +
  geom_point(position = pd, size = 3) +
  scale_color_manual(name = "Treatment group",
                     values = c("1" = "#F8766D", "2" = "#00BFC4"),
                     labels = c("Control", "Treatment")) +
  scale_shape_manual(name = "Treatment group",
                     values = c("1" = 16, "2" = 17),  # circle and triangle
                     labels = c("Control", "Treatment")) +
  scale_x_discrete(labels = c("Baseline", "4-week", "12-month")) +
  theme_classic() +
  labs(x = "Wave", y = "Cognitive composite z-score") +
  theme(legend.position = "right")


#Combine plots
library(patchwork)

# Combine the plots with labels
combined <- p1 + p2 + p3 + 
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = 'a')

combined

ggsave("combined_plots.pdf", plot = combined, 
       width = 12, height = 4, units = "in", dpi = 300)

#Individual cognitive tasks
DMS <- lmer(DMS ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(DMS)

RVPA <- lmer(RVPA ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(RVPA)

PALTEA <- lmer(PALTEA ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(PALTEA)

SWMS <- lmer(SWMS ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(SWMS)

SOCS <- lmer(SOCS ~ wave*Group_numeric + Group_numeric + wave + (1|Participant_ID), control = lmerControl(optimizer ="bobyqa"), RMD_long)
summary(SOCS)

#Engagement data
#Number of link clicks in control group
summary(RMD[,c("T2_Totalnumberofclicks")])

attach(RMD)
table(Group_numeric,T2_Totalnumberofclicks) # A will be rows, B will be columns
mytable # print table

#Replace NAs with true value of 0
RMD.2 <- RMD.2 %>% mutate(T2_Totaltime4wk = ifelse(is.na(T2_Totaltime4wk), 0, T2_Totaltime4wk))
RMD.2 <- RMD.2 %>% mutate(T2_Countlessons4wk = ifelse(is.na(T2_Countlessons4wk), 0, T2_Countlessons4wk))
RMD.2 <- RMD.2 %>% mutate(T2_Countdays4wk = ifelse(is.na(T2_Countdays4wk), 0, T2_Countdays4wk))
RMD.2 <- RMD.2 %>% mutate(T2_Countsessions4wk = ifelse(is.na(T2_Countsessions4wk), 0, T2_Countsessions4wk))

#Recode total time into minutes
RMD.2$T2_Totaltime4wk <- RMD.2$T2_Totaltime4wk / 60

#Get numbers of participants who engaged with website at all
mytable <- table(RMD.2$T2_Countsessions4wk)
mytable

#Get numbers of participants who completed intervention
mytable <- table(RMD.2$T2_Countlessons4wk)
mytable

summary(RMD.2[,c("T2_Totaltime4wk", "T2_Countlessons4wk", "T2_Countsessions4wk", "T2_Countdays4wk")])
std.error(RMD.2$T2_Totaltime4wk)
std.error(RMD.2$T2_Countlessons4wk)
std.error(RMD.2$T2_Countsessions4wk)
std.error(RMD.2$T2_Countdays4wk)

#Engagement analysis of T2 data
CogComp <- lm(ZT2_CogComposite ~ T2_Totaltime4wk + ZT1_CogComposite, data = RMD.2)
summary(CogComp)
CogComp <- lm(ZT2_CogComposite ~ T2_Countlessons4wk + ZT1_CogComposite, data = RMD.2)
summary(CogComp)
CogComp <- lm(ZT2_CogComposite ~ T2_Countsessions4wk + ZT1_CogComposite, data = RMD.2)
summary(CogComp)
CogComp <- lm(ZT2_CogComposite ~ T2_Countdays4wk + ZT1_CogComposite, data = RMD.2)
summary(CogComp)

TLFB_ALL <- glm(T2_TLFB_ALL ~ T2_Totaltime4wk + T1_TLFB_ALL, family = "poisson", data = RMD.2)
summary(TLFB_ALL)
TLFB_ALL <- glm(T2_TLFB_ALL ~ T2_Countlessons4wk + T1_TLFB_ALL, family = "poisson", data = RMD.2)
summary(TLFB_ALL)
TLFB_ALL <- glm(T2_TLFB_ALL ~ T2_Countsessions4wk + T1_TLFB_ALL, family = "poisson", data = RMD.2)
summary(TLFB_ALL)
TLFB_ALL <- glm(T2_TLFB_ALL ~ T2_Countdays4wk + T1_TLFB_ALL, family = "poisson", data = RMD.2)
summary(TLFB_ALL)

TLFB_4DAYS <- glm(T2_TLFB_4DAYS ~ T2_Totaltime4wk + T1_TLFB_4DAYS, family = "poisson", data = RMD.2)
summary(TLFB_4DAYS)
TLFB_4DAYS <- glm(T2_TLFB_4DAYS ~ T2_Countlessons4wk + T1_TLFB_4DAYS, family = "poisson", data = RMD.2)
summary(TLFB_4DAYS)
TLFB_4DAYS <- glm(T2_TLFB_4DAYS ~ T2_Countsessions4wk + T1_TLFB_4DAYS, family = "poisson", data = RMD.2)
summary(TLFB_4DAYS)
TLFB_4DAYS <- glm(T2_TLFB_4DAYS ~ T2_Countdays4wk + T1_TLFB_4DAYS, family = "poisson", data = RMD.2)
summary(TLFB_4DAYS)

RMD.2$T2_TLFB_AVEDAY1 <- (RMD.2$T2_TLFB_AVEDAY+1)
TLFB_AVEDAY <- glm(T2_TLFB_AVEDAY1 ~ T2_Totaltime4wk + T1_TLFB_AVEDAY, family = Gamma(link = "log"), data = RMD.2)
summary(TLFB_AVEDAY)
TLFB_AVEDAY <- glm(T2_TLFB_AVEDAY1 ~ T2_Countlessons4wk + T1_TLFB_AVEDAY, family = Gamma(link = "log"), data = RMD.2)
summary(TLFB_AVEDAY)
TLFB_AVEDAY <- glm(T2_TLFB_AVEDAY1 ~ T2_Countsessions4wk + T1_TLFB_AVEDAY, family = Gamma(link = "log"), data = RMD.2)
summary(TLFB_AVEDAY)
TLFB_AVEDAY <- glm(T2_TLFB_AVEDAY1 ~ T2_Countdays4wk + T1_TLFB_AVEDAY, family = Gamma(link = "log"), data = RMD.2)
summary(TLFB_AVEDAY)

TLFB_DRDAYS <- glm(T2_TLFB_DRDAYS ~ T2_Totaltime4wk + T1_TLFB_DRDAYS, family = "poisson", data = RMD.2)
summary(TLFB_DRDAYS)
TLFB_DRDAYS <- glm(T2_TLFB_DRDAYS ~ T2_Countlessons4wk + T1_TLFB_DRDAYS, family = "poisson", data = RMD.2)
summary(TLFB_DRDAYS)
TLFB_DRDAYS <- glm(T2_TLFB_DRDAYS ~ T2_Countsessions4wk + T1_TLFB_DRDAYS, family = "poisson", data = RMD.2)
summary(TLFB_DRDAYS)
TLFB_DRDAYS <- glm(T2_TLFB_DRDAYS ~ T2_Countdays4wk + T1_TLFB_DRDAYS, family = "poisson", data = RMD.2)
summary(TLFB_DRDAYS)

WHODAS <- glm(T2_WHODAS ~ T2_Totaltime4wk + T1_WHODAS, family = "poisson", data = RMD.2)
summary(WHODAS)
WHODAS <- glm(T2_WHODAS ~ T2_Countlessons4wk + T1_WHODAS, family = "poisson", data = RMD.2)
summary(WHODAS)
WHODAS <- glm(T2_WHODAS ~ T2_Countsessions4wk + T1_WHODAS, family = "poisson", data = RMD.2)
summary(WHODAS)
WHODAS <- glm(T2_WHODAS ~ T2_Countdays4wk + T1_WHODAS, family = "poisson", data = RMD.2)
summary(WHODAS)

ABOM <- glm(T2_ABOM ~ T2_Totaltime4wk + T1_ABOM, family = "poisson", data = RMD.2)
summary(ABOM)
ABOM <- glm(T2_ABOM ~ T2_Countlessons4wk + T1_ABOM, family = "poisson", data = RMD.2)
summary(ABOM)
ABOM <- glm(T2_ABOM ~ T2_Countsessions4wk + T1_ABOM, family = "poisson", data = RMD.2)
summary(ABOM)
ABOM <- glm(T2_ABOM ~ T2_Countdays4wk + T1_ABOM, family = "poisson", data = RMD.2)
summary(ABOM)

SIP <- glm(T2_SIP ~ T2_Totaltime4wk + T1_SIP, family = "poisson", data = RMD.2)
summary(SIP)
SIP <- glm(T2_SIP ~ T2_Countlessons4wk + T1_SIP, family = "poisson", data = RMD.2)
summary(SIP)
SIP <- glm(T2_SIP ~ T2_Countsessions4wk + T1_SIP, family = "poisson", data = RMD.2)
summary(SIP)
SIP <- glm(T2_SIP ~ T2_Countdays4wk + T1_SIP, family = "poisson", data = RMD.2)
summary(SIP)

SCC <- glm(T2_SCC ~ T2_Totaltime4wk + T1_SCC, family = "poisson", data = RMD.2)
summary(SCC)
SCC <- glm(T2_SCC ~ T2_Countlessons4wk + T1_SCC, family = "poisson", data = RMD.2)
summary(SCC)
SCC <- glm(T2_SCC ~ T2_Countsessions4wk + T1_SCC, family = "poisson", data = RMD.2)
summary(SCC)
SCC <- glm(T2_SCC ~ T2_Countdays4wk + T1_SCC, family = "poisson", data = RMD.2)
summary(SCC)
