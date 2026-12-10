#Plot western blot data and run statistical tests
#M L Mair
#For Botas lab use
#12/10/26

library(ggplot2)
library(dplyr)
####enter your data

#use this to load your data via the clipboard. Just copy and paste your formatted western blot data!
#requires clipr package
wb_data<-clipr::read_clip_tbl()
#Note: Must include a column called "Genotype" (your test condition) 
#and "Normalized Signal" (your signal normalized to control)

#If you don't want to load it via the clipboard, use this and fill in the info:
wb_data <- data.frame(
  Genotype = c("ctl","ctl","ctl",
               "Genotype1","Genotype1","Genotype1",
               "Genotype2","Genotype2","Genotype2"),
  Normalized.Signal = c(4.514285714, 4.468085106, 4.098360656,
             3.351800554, 3.465346535, 3.086053412,
             2.585635359, 2.008438819, 3.896296296
             )
)


####Plot graph 
# Plots standard deviation.
#To plot SEM:
#Change fun.data = mean_sdl to fun.data = mean_se
ggplot(wb_data, aes(x = Genotype, y = Normalized.Signal)) +
  stat_summary(fun = mean, geom = "col", fill = "gray70", color = "black", width = 0.7) +
  stat_summary(fun.data = mean_sdl, geom = "errorbar", width = 0.2) +
  geom_jitter(width = 0.1, size = 2) +
  theme_classic() +
  labs(
    title = "Western Blot Quantification",
    y = "Avg. Signal",
    x = "Genotype"
  )

#Format data and calculate SEM
summary_data <- wb_data %>%
  group_by(Genotype) %>%
  summarise(
    mean = mean(Normalized.Signal),
    sem = sd(Normalized.Signal)/sqrt(n()),
    sd = sd(Normalized.Signal)
  )
summary_data

####Stat testing
#Run statistical test (Tukey's HSD). Appropriate for multiple comparisons
#Get ANOVA
fit <- aov(Normalized.Signal ~ Genotype, data = wb_data)
summary(fit)

#Run Tukey's HSD test on the ANOVA object
tukey_test <- TukeyHSD(fit, conf.level = 0.95)
print(tukey_test)