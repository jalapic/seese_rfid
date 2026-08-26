library(tidyverse)
library(lme4)
library(gridExtra)
library(grid)
library(ggplot2)
library(lattice)

#####Preparing necessary data

l1out <- l1 %>% 
  bind_rows(.id = "mouse")
l3out <- l3 %>% 
  bind_rows(.id = "mouse")
l5out <- l5 %>% 
  bind_rows(.id = "mouse")
l7out <- l7 %>% 
  bind_rows(.id = "mouse")
l9out <- l9 %>% 
  bind_rows(.id = "mouse")
zone.cagesetup1.3 <- function(df){
  df$row <- 1:nrow(df)
  
  zone1 <- df %>% 
    filter(trans=="1-1:1-1" | trans=="1-2:1-1")
  d1 <- df %>%
    filter(trans=="2-1:1-2")
  
  zone2 <- df %>% 
    filter(trans=="1-2:1-2" | trans=="2-1:2-1" | trans=="1-1:1-2" | trans=="2-2:2-1")
  d2 <- df %>%
    filter(trans=="3-1:2-2" | trans=="8-1:2-2")
  t2 <- df %>%
    filter(trans=="2-1:1-2" | trans=="1-2:2-1")
  
  zone3 <- df %>% 
    filter(trans=="2-2:2-2" | trans=="2-1:2-2" | trans=="8-1:8-1" | trans=="8-2:8-1" | trans=="3-1:3-1" | trans=="3-2:3-1")
  d3 <- df %>%
    filter(trans=="1-2:2-1" | trans=="9-1:8-2" | trans=="4-1:3-2")
  t3 <- df %>%
    filter(trans=="3-1:2-2" | trans=="8-1:2-2" | trans=="2-2:3-1" | trans=="8-1:3-1" | trans=="2-2:8-1" | trans=="3-1:8-1")
  
  zone4 <- df %>% 
    filter(trans=="3-2:3-2" | trans=="4-1:4-1" | trans=="4-2:4-1" | trans=="3-1:3-2")
  d4 <- df %>%
    filter(trans=="9-2:4-2" | trans=="2-2:3-1" | trans=="8-1:3-1")
  t4 <- df %>%
    filter(trans=="4-1:3-2" | trans=="3-2:4-1")
  
  zone5 <- df %>% 
    filter(trans=="4-2:4-2" | trans=="9-2:9-2" | trans=="4-1:4-2" | trans=="9-1:9-2")
  d5 <- df %>%
    filter(trans=="3-2:4-1" | trans=="8-2:9-1")
  t5 <- df %>%
    filter(trans=="9-2:4-2" | trans=="4-2:9-2")
  
  zone6 <- df %>% 
    filter(trans=="9-1:9-1" | trans=="8-2:8-2" | trans=="9-2:9-1" | trans=="8-1:8-2")
  d6 <- df %>%
    filter(trans=="2-2:8-1" | trans=="3-1:8-1" | trans=="4-2:9-2")
  t6 <- df %>%
    filter(trans=="9-1:8-2" | trans=="8-2:9-1")
  
  zone1$zone = "1"
  d1$zone = "d1"
  zone2$zone = "2"
  d2$zone = "d2"
  t2$zone = "t2"
  zone3$zone = "3"
  d3$zone = "d3"
  t3$zone = "t3"
  zone4$zone = "4"
  d4$zone = "d4"
  t4$zone = "t4"
  zone5$zone = "5"
  d5$zone = "d5"
  t5$zone = "t5"
  zone6$zone = "6"
  d6$zone = "d6"
  t6$zone = "t6"
  
  zone_df <- rbind(zone1, d1, zone2, d2, t2, zone3, d3, t3, zone4, d4, t4, zone5, d5, t5, zone6, d6, t6)
  zone_df <- arrange(zone_df, row)
  
  x <- zone_df$zone
  x1 <- sort(unique(c(length(x) - cumsum(rle(rev(x))$lengths) + 1, cumsum(rle(x)$lengths) )))
  x1 <- unlist(x1)
  
  zone_df <- zone_df[x1,]
}

c1.act <- zone.cagesetup1.3(l1out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 1)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh1 <- c1.act
zonesanddomcoh1$hourinday <- as.numeric(substr(zonesanddomcoh1$time, start = 1, stop = 2))
zonesanddomcoh1$light <- ifelse(zonesanddomcoh1$hourinday < 23 & zonesanddomcoh1$hourinday > 10, "red", "white")
table(zonesanddomcoh1$hourinday,zonesanddomcoh1$light)
act1.sumplot <- zonesanddomcoh1 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act1.sumplot.dom <- left_join(act1.sumplot,ds_proc)

c3.act <- zone.cagesetup1.3(l3out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 3)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh3 <- c3.act
zonesanddomcoh3$hourinday <- as.numeric(substr(zonesanddomcoh3$time, start = 1, stop = 2))
zonesanddomcoh3$light <- ifelse(zonesanddomcoh3$hourinday < 23 & zonesanddomcoh3$hourinday > 10, "red", "white")
table(zonesanddomcoh3$hourinday,zonesanddomcoh3$light)
act3.sumplot <- zonesanddomcoh3 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act3.sumplot.dom <- left_join(act3.sumplot,ds_proc)

c5.act <- zone.cagesetup1.3(l5out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 5)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh5 <- c5.act
zonesanddomcoh5$hourinday <- as.numeric(substr(zonesanddomcoh5$time, start = 1, stop = 2))
zonesanddomcoh5$light <- ifelse(zonesanddomcoh5$hourinday < 22 & zonesanddomcoh5$hourinday > 9, "red", "white")
table(zonesanddomcoh5$hourinday,zonesanddomcoh5$light)
act5.sumplot <- zonesanddomcoh5 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act5.sumplot.dom <- left_join(act5.sumplot,ds_proc)

c7.act <- zone.cagesetup1.3(l7out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 7)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh7 <- c7.act
zonesanddomcoh7$hourinday <- as.numeric(substr(zonesanddomcoh7$time, start = 1, stop = 2))
zonesanddomcoh7$light <- ifelse(zonesanddomcoh7$hourinday < 22 & zonesanddomcoh7$hourinday > 9, "red", "white")
table(zonesanddomcoh7$hourinday,zonesanddomcoh7$light)
act7.sumplot <- zonesanddomcoh7 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act7.sumplot.dom <- left_join(act7.sumplot,ds_proc)

c9.act <- zone.cagesetup1.3(l9out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 9)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh9 <- c9.act
zonesanddomcoh9$hourinday <- as.numeric(substr(zonesanddomcoh9$time, start = 1, stop = 2))
zonesanddomcoh9$light <- ifelse(zonesanddomcoh9$hourinday < 22 & zonesanddomcoh9$hourinday > 9, "red", "white")
table(zonesanddomcoh9$hourinday,zonesanddomcoh9$light)
act9.sumplot <- zonesanddomcoh9 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act9.sumplot.dom <- left_join(act9.sumplot,ds_proc)


#Cage Setup 2 Cohorts 

l2out <- l2 %>% 
  bind_rows(.id = "mouse")
l4out <- l4 %>% 
  bind_rows(.id = "mouse")
l8out <- l8 %>% 
  bind_rows(.id = "mouse")
l10out <- l10 %>% 
  bind_rows(.id = "mouse")


zone.cagesetup2.3 <- function(df){
  df$row <- 1:nrow(df)
  
  zone1 <- df %>% 
    filter(trans=="19-1:19-1" | trans=="19-2:19-1")
  d1 <- df %>%
    filter(trans=="18-1:19-2")
  
  zone2 <- df %>% 
    filter(trans=="19-2:19-2" | trans=="18-1:18-1" | trans=="19-1:19-2" | trans=="18-2:18-1")
  d2 <- df %>%
    filter(trans=="17-1:18-2" | trans=="21-2:18-2")
  t2 <- df %>%
    filter(trans=="18-1:19-2" | trans=="19-2:18-1")
  
  zone3 <- df %>% 
    filter(trans=="18-2:18-2" | trans=="17-1:17-1" | trans=="21-2:21-2" | trans=="18-1:18-2" | trans=="17-2:17-1" | trans=="21-1:21-2")
  d3 <- df %>%
    filter(trans=="19-2:18-1" | trans=="16-1:17-2" | trans=="20-2:21-1")
  t3 <- df %>%
    filter(trans=="17-1:18-2" | trans=="21-2:18-2" | trans=="18-2:17-1" | trans=="21-2:17-1" | trans=="18-2:21-2" | trans=="17-1:21-2")
  
  zone4 <- df %>% 
    filter(trans=="17-2:17-2" | trans=="16-1:16-1" | trans=="16-2:16-1" | trans=="17-1:17-2")
  d4 <- df %>%
    filter(trans=="18-2:17-1" | trans=="21-2:17-1" | trans=="20-1:16-2")
  t4 <- df %>%
    filter(trans=="16-1:17-2" | trans=="17-2:16-1")
  
  zone5 <- df %>% 
    filter(trans=="16-2:16-2" | trans=="20-1:20-1" | trans=="16-1:16-2" | trans=="20-2:20-1")
  d5 <- df %>%
    filter(trans=="17-2:16-1" | trans=="21-1:20-2")
  t5 <- df %>%
    filter(trans=="20-1:16-2" | trans=="16-2:20-1")
  
  zone6 <- df %>% 
    filter(trans=="20-2:20-2" | trans=="21-1:21-1" | trans=="20-1:20-2" | trans=="21-2:21-1")
  d6 <- df %>%
    filter(trans=="18-2:21-2" | trans=="17-1:21-2" | trans=="16-2:20-1")
  t6 <- df %>%
    filter(trans=="20-2:21-1" | trans=="21-1:20-2")
  
  zone1$zone = "1"
  d1$zone = "d1"
  zone2$zone = "2"
  d2$zone = "d2"
  t2$zone = "t2"
  zone3$zone = "3"
  d3$zone = "d3"
  t3$zone = "t3"
  zone4$zone = "4"
  d4$zone = "d4"
  t4$zone = "t4"
  zone5$zone = "5"
  d5$zone = "d5"
  t5$zone = "t5"
  zone6$zone = "6"
  d6$zone = "d6"
  t6$zone = "t6"
  
  zone_df <- rbind(zone1, d1, zone2, d2, t2, zone3, d3, t3, zone4, d4, t4, zone5, d5, t5, zone6, d6, t6)
  zone_df <- arrange(zone_df, row)
  
  x <- zone_df$zone
  x1 <- sort(unique(c(length(x) - cumsum(rle(rev(x))$lengths) + 1, cumsum(rle(x)$lengths) )))
  x1 <- unlist(x1)
  
  zone_df <- zone_df[x1,]
}

c2.act <- zone.cagesetup2.3(l2out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 2)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh2 <- c2.act
zonesanddomcoh2$hourinday <- as.numeric(substr(zonesanddomcoh2$time, start = 1, stop = 2))
zonesanddomcoh2$light <- ifelse(zonesanddomcoh2$hourinday < 23 & zonesanddomcoh2$hourinday > 10, "red", "white")
table(zonesanddomcoh2$hourinday,zonesanddomcoh2$light)
act2.sumplot <- zonesanddomcoh2 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act2.sumplot.dom <- left_join(act2.sumplot,ds_proc)

c4.act <- zone.cagesetup2.3(l4out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 4)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh4 <- c4.act
zonesanddomcoh4$hourinday <- as.numeric(substr(zonesanddomcoh4$time, start = 1, stop = 2))
zonesanddomcoh4$light <- ifelse(zonesanddomcoh4$hourinday < 23 & zonesanddomcoh4$hourinday > 10, "red", "white")
table(zonesanddomcoh4$hourinday,zonesanddomcoh4$light)
act4.sumplot <- zonesanddomcoh4 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act4.sumplot.dom <- left_join(act4.sumplot,ds_proc)

c8.act <- zone.cagesetup2.3(l8out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 8)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh8 <- c8.act
zonesanddomcoh8$hourinday <- as.numeric(substr(zonesanddomcoh8$time, start = 1, stop = 2))
zonesanddomcoh8$light <- ifelse(zonesanddomcoh8$hourinday < 22 & zonesanddomcoh8$hourinday > 9, "red", "white")
table(zonesanddomcoh8$hourinday,zonesanddomcoh8$light)
act8.sumplot <- zonesanddomcoh8 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act8.sumplot.dom <- left_join(act8.sumplot,ds_proc)

c10.act <- zone.cagesetup2.3(l10out)
ds_proc <- followranks_nonnorm %>%
  filter(cohort == 10)
ds_proc$mouse <- as.character(ds_proc$mouse)
zonesanddomcoh10 <- c10.act
zonesanddomcoh10$hourinday <- as.numeric(substr(zonesanddomcoh10$time, start = 1, stop = 2))
zonesanddomcoh10$light <- ifelse(zonesanddomcoh10$hourinday < 22 & zonesanddomcoh10$hourinday > 9, "red", "white")
table(zonesanddomcoh10$hourinday,zonesanddomcoh10$light)
act10.sumplot <- zonesanddomcoh10 %>%
  group_by(mouse,zone,light) %>%
  summarize(counts <- n())
act10.sumplot.dom <- left_join(act10.sumplot,ds_proc)

act.doms.all.nocounts <- rbind(zonesanddomcoh1,zonesanddomcoh2,zonesanddomcoh3,zonesanddomcoh4,zonesanddomcoh5,
                               zonesanddomcoh7,zonesanddomcoh8,zonesanddomcoh9,zonesanddomcoh10)

act.doms.all <- rbind(act1.sumplot.dom,act2.sumplot.dom,act3.sumplot.dom,act4.sumplot.dom,act5.sumplot.dom,
                      act7.sumplot.dom,act8.sumplot.dom,act9.sumplot.dom,act10.sumplot.dom)

#transitions in red light vs. white light
act.doms.all %>%
  group_by(rank,mouse,cohort,light) %>%
  summarize(transitions = sum(`counts <- n()`)) %>%
  pivot_wider(names_from = light, values_from = transitions) %>%
  mutate(redprop = red/(red+white)) %>%
  ungroup() %>%
  group_by(rank) %>%
  summarize(mean = mean(redprop),
            se = sd(redprop)/sqrt(n())) %>%
  ggplot(aes(x = factor(rank, levels = c("alpha","beta","gamma","delta","epsilon","zeta")), y = mean)) + geom_point() + 
  geom_errorbar(aes(ymin = mean-se, ymax = mean+se)) + ylab("Average Proportion Transitions in Red Light") +
  xlab("Automated Rank") +  theme_single()

transitions <- act.doms.all %>%
  filter(zone %in% c(1:6)) %>%
  group_by(mouse,cohort,light) %>%
  summarize(transitions = sum(`counts <- n()`)) %>%
  pivot_wider(names_from = light, values_from = transitions)

#follow ranks by cohort and mouse with ds determined by automated follows (from QuickRun file)
followranks
#fight ranks by cohort and mouse with ds determined by automated follows (from QuickRun file)
fightranks

#source
#rank data
followranks$followdom <- ifelse(followranks$rank == "alpha", "Dominant", "Subdominant")
colnames(followranks) <- c("follow_ds","mouse","cohort","rank","followdom")
fightranks$fightdom <- ifelse(fightranks$fightrank == "alpha", "Dominant", "Subdominant")

allranks <- left_join(followranks,fightranks)

#metabolic hormone data 
m <- read_csv("metabolic.csv")
head(m)

substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}
# get cohort and mouse ids
m$time <- ifelse(grepl("pre",m$ID), "Pre", "Post")
m$cohort  <-  as.numeric(gsub(".*?([0-9]+).*", "\\1", m$ID))
m$mouse <- as.character(substrRight(m$ID,1))

m$Secretin <- as.numeric(regmatches(m$Secretin,regexpr("[[:digit:]]+\\.[[:digit:]]+",m$Secretin)))

#join rank data
#we didn't have plasma for C10M5 - one last dominant mouse
mdf <- m %>% left_join(allranks) %>% filter(ID != "C10M5")
head(mdf)

mdf <- mdf[!(mdf$cohort == 6),]

m.long <-mdf %>% pivot_longer(cols = 2:11, names_to="analyte") 
m.long$ID <- substr(m.long$ID, 5,9)
m.long$ID <- gsub("_", "", m.long$ID)

m.long$time <- factor(m.long$time, levels = c("Pre", "Post"))

m.long_noepsilon <- m.long %>%
  filter(!rank == "epsilon") %>%
  filter(!fightrank == "epsilon")#there's only one epsilon from follow classifications so I am removing

#pre data 

pre<- mdf %>% filter(time == "Pre") 
head(pre)

pre <- pre[!(pre$cohort == 6),]

pre.long <- pre %>% pivot_longer(cols = 2:11, names_to="analyte") 
pre.long1 <- pre.long %>% filter(analyte !='Cpeptide2')%>% filter(analyte !='Insulin')%>% filter(analyte !='Leptin')

ci <- pre.long %>% filter(analyte !='Amylin')%>% filter(analyte !='IL6')%>% filter(analyte !='Ghrelin')%>% 
  filter(analyte !='MCP1_CCL2') %>% filter(analyte !="PYY") %>% filter(analyte !="TNFa") %>% filter(analyte !="Secretin") 

m_noepsilon <- mdf %>%
  filter(!fightrank == "epsilon") %>%
  filter(!rank == "epsilon")

pre<- m_noepsilon %>% filter(time == "Pre") 
head(pre)

pre <- pre[!(pre$cohort == 6),]

pre.long <- pre %>% pivot_longer(cols = 2:11, names_to="analyte") 
pre.long1 <- pre.long %>% filter(analyte !='Cpeptide2')%>% filter(analyte !='Insulin')%>% filter(analyte !='Leptin')

ci <- pre.long %>% filter(analyte !='Amylin')%>% filter(analyte !='IL6')%>% filter(analyte !='Ghrelin')%>% 
  filter(analyte !='MCP1_CCL2') %>% filter(analyte !="PYY") %>% filter(analyte !="TNFa") %>% filter(analyte !="Secretin") 

followglick$mouse <- as.character(followglick$Player) #dataset I want to use
m <- read_csv("metabolic.csv")
head(m)

substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}
# get cohort and mouse ids
m$time <- ifelse(grepl("pre",m$ID), "Pre", "Post")
m$cohort  <-  as.numeric(gsub(".*?([0-9]+).*", "\\1", m$ID))
m$mouse <- as.character(substrRight(m$ID,1))

m$Secretin <- as.numeric(regmatches(m$Secretin,regexpr("[[:digit:]]+\\.[[:digit:]]+",m$Secretin)))

#join rank data
#we didn't have plasma for C10M5 - one last dominant mouse
mdf <- m %>% left_join(followglick) %>% filter(ID != "C10M5")
head(mdf)
mdf <- mdf[!(mdf$cohort == 6),]

post_wep<- mdf %>% filter(time == "Post") 
head(post_wep)
post_wep <- post_wep[!(post_wep$cohort == 6),]
pre_wep<- mdf %>% filter(time == "Pre") 
head(pre_wep)
pre_wep <- pre_wep[!(pre_wep$cohort == 6),]
pre_wep.long <- pre_wep %>% pivot_longer(cols = 2:11, names_to="analyte") 
post_wep.long <- post_wep %>% pivot_longer(cols = 2:11, names_to="analyte") 
post_wep.long$prevalue <- pre_wep.long$value
post_wep.long$squaredvalue <- (post_wep.long$value)^2

mdf_fight <- m %>% left_join(fightglick) %>% filter(ID != "C10M5")
head(mdf_fight)
mdf_fight <- mdf_fight[!(mdf_fight$cohort == 6),]

post_wep_fight<- mdf_fight %>% filter(time == "Post") 
head(post_wep_fight)
post_wep_fight <- post_wep_fight[!(post_wep_fight$cohort == 6),]
pre_wep_fight<- mdf_fight %>% filter(time == "Pre") 
head(pre_wep_fight)
pre_wep_fight <- pre_wep_fight[!(pre_wep_fight$cohort == 6),]
pre_wep_fight.long <- pre_wep_fight %>% pivot_longer(cols = 2:11, names_to="analyte") 
post_wep_fight.long <- post_wep_fight %>% pivot_longer(cols = 2:11, names_to="analyte") 
post_wep_fight.long$prevalue <- pre_wep_fight.long$value

transithormones <- left_join(post_wep.long, transitions)
transithormones$redprop <- transithormones$red/(transithormones$red+transithormones$white)
transithormones$total <- transithormones$red+transithormones$white

transithormones_fight <- left_join(post_wep_fight.long, transitions)
transithormones_fight$redprop <- transithormones_fight$red/(transithormones_fight$white+transithormones_fight$red)
transithormones_fight$total <- transithormones_fight$red+transithormones_fight$white

#####Checking normality of the outcome variable

#if right skewed, exclusively positive data, Gamma(link = "log")
#for left skewed, exclusively positive data, square then use gaussian in lmer

library(e1071)
library("ggpubr")
library(lmerTest)

checkingnorm <- function(hormone, dataset) {
  save <- dataset %>%
    filter(analyte == hormone)
  factordiv <- 10^unique(min(floor(log10(save$value))))
  z1 <- ggplot(dataset[dataset$analyte==hormone,], aes(x = value/factordiv)) + geom_freqpoly(binwidth = 3)
  z2 <- ggqqplot(dataset[dataset$analyte==hormone,]$value)
  print(ggarrange(z1,z2, ncol = 2))
  print(skewness(dataset[dataset$analyte==hormone,]$value))
  print(shapiro.test(dataset[dataset$analyte==hormone,]$value))
}

###Pre GH hormone normality checks
checkingnorm("Cpeptide2", pre_wep.long)
#cpeptide is right skewed
checkingnorm("Insulin", pre_wep.long)
#insulin is slightly right skewed but likely normal
checkingnorm("Leptin", pre_wep.long)
#leptin is right skewed
checkingnorm("Ghrelin", pre_wep.long)
#ghrelin is likely normally distributed 
checkingnorm("IL6", pre_wep.long)
#il6 right skewed
checkingnorm("MCP1_CCL2", pre_wep.long)
#MCP1_CCL2 is likely normally distributed 
checkingnorm("Secretin", pre_wep.long)
#Secretin is right skewed
checkingnorm("PYY", pre_wep.long)
#PYY is right skewed
checkingnorm("TNFa", pre_wep.long)
#TNFa is likely normally distributed 
checkingnorm("Amylin", pre_wep.long)
#Amylin is likely normally distributed 


###Post GH hormone normality checks
checkingnorm("Cpeptide2", post_wep.long)
#cpeptide is slightly right skewed but likely normal
checkingnorm("Insulin", post_wep.long)
#insulin is slightly right skewed but likely normal
checkingnorm("Leptin", post_wep.long)
#leptin is likely normally distributed 
checkingnorm("Ghrelin", post_wep.long)
#ghrelin is likely normally distributed 
checkingnorm("IL6", post_wep.long)
#il6 right skewed
checkingnorm("MCP1_CCL2", post_wep.long)
#MCP1_CCL2 is likely normally distributed 
checkingnorm("Secretin", post_wep.long)
#Secretin is right skewed
checkingnorm("PYY", post_wep.long)
#PYY is right skewed
checkingnorm("TNFa", post_wep.long)
#TNFa is likely normally distributed 
checkingnorm("Amylin", post_wep.long)
#Amylin is likely normally distributed 



#####Investigate if post hormone is predicted by prehormone

###CHECK SCALING
cpep_post_pre <- lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Cpeptide2",])
#Warning message:
#Some predictor variables are on very different scales: consider rescaling 
post_wep.long %>%
  filter(analyte == "Cpeptide2") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
cpep_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Cpeptide2",])
summary(cpep_post_pre) #preGH concentration doesn't significantly predict postGH hormone concentration in Cpeptide
fods_cpep<-ggplot(post_wep.long[post_wep.long$analyte == "Cpeptide2",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Cpeptide")
fods_cpep_scale<-ggplot(post_wep.long[post_wep.long$analyte == "Cpeptide2",], aes(x = scale(prevalue), y = scale(value))) + geom_smooth(method = "lm") + geom_point() + ylab("Cpeptide")

ggplot(post_wep.long[post_wep.long$analyte == "Cpeptide2",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 500)
#most values decreased after group housing, outlier of drop?

#remove the outlier?
inssave <- post_wep.long[post_wep.long$analyte == "Cpeptide2",]
inssave$prevaluescale <- inssave$prevalue/1000
inssave$postvaluescale <- inssave$value/1000
inssave <- inssave %>%
  filter((prevalue - mean(prevalue))/sd(prevalue) < 2.5)
cpep_post_pre_noout <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(cpep_post_pre_noout) #preGH concentration does not significantly predicts postGH hormone concentration in Cpeptide when removing outlier
cpep_post_pre_noout <- lmerTest::lmer(value~prevalue+(1|cohort),data = inssave)
summary(cpep_post_pre_noout) #preGH concentration does not significantly predicts postGH hormone concentration in Cpeptide when removing outlier
fods_lep_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("C-Peptide")


###CHECK SCALING
insulin_post_pre <- lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Insulin",])
#Warning message:
#Some predictor variables are on very different scales: consider rescaling 
post_wep.long %>%
  filter(analyte == "Insulin") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
insulin_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Insulin",])
inssave <- post_wep.long[post_wep.long$analyte == "Insulin",]
inssave$prevaluescale <- inssave$prevalue/1000
inssave$postvaluescale <- inssave$value/1000
insulin_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(insulin_post_pre) #preGH concentration doesn't significantly predict postGH hormone concentration in Insulin
fods_ins<-ggplot(post_wep.long[post_wep.long$analyte == "Insulin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Insulin")
fods_ins_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Insulin")


leptin_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Leptin",])
#boundary (singular) fit: see help('isSingular') #low influence of random effects
post_wep.long %>%
  filter(analyte == "Leptin") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
leptin_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Leptin",])
inssave <- post_wep.long[post_wep.long$analyte == "Leptin",]
inssave$prevaluescale <- inssave$prevalue/1000
inssave$postvaluescale <- inssave$value/1000
leptin_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(leptin_post_pre) #preGH concentration significantly predicts postGH hormone concentration in Leptin
fods_lep<-ggplot(post_wep.long[post_wep.long$analyte == "Leptin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Leptin")
fods_lep_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Leptin")

ggplot(post_wep.long[post_wep.long$analyte == "Leptin",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 500)
#most values decreased after group housing, such a dramatic drop in one sample suggests that we should potentially remove the outlier? 
#removing that outlier below

inssave <- post_wep.long[post_wep.long$analyte == "Leptin",]
inssave$prevaluescale <- inssave$prevalue/1000
inssave$postvaluescale <- inssave$value/1000
inssave <- inssave %>%
  filter((prevalue - mean(prevalue))/sd(prevalue) < 3)
leptin_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(leptin_post_pre) #preGH concentration marginally significantly predicts postGH hormone concentration in Leptin when removing the outlier
leptin_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = inssave)
summary(leptin_post_pre) #preGH concentration marginally significantly predicts postGH hormone concentration in Leptin when removing the outlier
fods_lep_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Leptin")


ghrelin_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Ghrelin",])
#no error messages
post_wep.long %>%
  filter(analyte == "Ghrelin") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
ghrelin_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Ghrelin",])
inssave <- post_wep.long[post_wep.long$analyte == "Ghrelin",]
inssave$prevaluescale <- inssave$prevalue/1000
inssave$postvaluescale <- inssave$value/1000
ghrelin_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(ghrelin_post_pre) #preGH concentration significantly predicts postGH hormone concentration in Ghrelin
fods_ghr<-ggplot(post_wep.long[post_wep.long$analyte == "Ghrelin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Ghrelin")
fods_ghr_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Ghrelin")

ggplot(post_wep.long[post_wep.long$analyte == "Ghrelin",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 100)


il6_post_pre <- glmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "IL6",], family = Gamma(link = "log"))
#Warning message:
#In checkConv(attr(opt, "derivs"), opt$par, ctrl = control$checkConv,  :
#               Model is nearly unidentifiable: very large eigenvalue
#             - Rescale variables?
post_wep.long %>%
  filter(analyte == "IL6") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
inssave <- post_wep.long[post_wep.long$analyte == "IL6",]
inssave$prevaluescale <- inssave$prevalue/100
inssave$postvaluescale <- inssave$value/100
il6_post_pre <- glmer(postvaluescale~prevaluescale+(1|cohort),data = inssave, family = Gamma(link = "log"))
summary(il6_post_pre) #preGH concentration significantly predicts postGH hormone concentration in IL6
fods_ghr<-ggplot(post_wep.long[post_wep.long$analyte == "IL6",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("IL6")
fods_ghr_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("IL6")

ggplot(post_wep.long[post_wep.long$analyte == "IL6",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 100)


MCP1CCL2_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "MCP1_CCL2",])
#no error messages
post_wep.long %>%
  filter(analyte == "MCP1_CCL2") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 500)
MCP1CCL2_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "MCP1_CCL2",])
inssave <- post_wep.long[post_wep.long$analyte == "MCP1_CCL2",]
inssave$prevaluescale <- inssave$prevalue/100
inssave$postvaluescale <- inssave$value/100
MCP1CCL2_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(MCP1CCL2_post_pre) #preGH concentration significantly predicts postGH hormone concentration in MCP1_CCL2
fods_mcp<-ggplot(post_wep.long[post_wep.long$analyte == "MCP1_CCL2",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("MCP1_CCL2")
fods_mcp_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("MCP1_CCL2")

ggplot(post_wep.long[post_wep.long$analyte == "MCP1_CCL2",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 100)


sec_post_pre <- glmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Secretin",], family = Gamma(link = "log"))
#no error messages
post_wep.long %>%
  filter(analyte == "Secretin") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 10)
inssave <- post_wep.long[post_wep.long$analyte == "Secretin",]
inssave$prevaluescale <- inssave$prevalue/10
inssave$postvaluescale <- inssave$value/10
sec_post_pre <- glmer(postvaluescale~prevaluescale+(1|cohort),data = inssave, family = Gamma(link = "log"))
summary(sec_post_pre) #preGH concentration does not predict postGH hormone concentration in Secretin
fods_ghr<-ggplot(post_wep.long[post_wep.long$analyte == "Secretin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Secretin")
fods_ghr_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Secretin")

ggplot(post_wep.long[post_wep.long$analyte == "Secretin",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 100)


pyy_post_pre <- glmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "PYY",], family = Gamma(link = "log"))
#Warning message:
#In checkConv(attr(opt, "derivs"), opt$par, ctrl = control$checkConv,  :
#               Model is nearly unidentifiable: very large eigenvalue
#             - Rescale variables?
post_wep.long %>%
  filter(analyte == "PYY") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x =  value, color = name)) + geom_freqpoly(binwidth = 100)
inssave <- post_wep.long[post_wep.long$analyte == "PYY",]
inssave$prevaluescale <- inssave$prevalue/100
inssave$postvaluescale <- inssave$value/100
pyy_post_pre <- glmer(postvaluescale~prevaluescale+(1|cohort),data = inssave, family = Gamma(link = "log"))
summary(pyy_post_pre) #preGH concentration significantly predicts postGH hormone concentration in PYY
fods_pyy<-ggplot(post_wep.long[post_wep.long$analyte == "PYY",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("PYY")
fods_pyy_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("PYY")

ggplot(post_wep.long[post_wep.long$analyte == "PYY",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 100)


TNFa_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "TNFa",])
#no error messages
post_wep.long %>%
  filter(analyte == "TNFa") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 10)
TNFa_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "TNFa",])
inssave <- post_wep.long[post_wep.long$analyte == "TNFa",]
inssave$prevaluescale <- inssave$prevalue/10
inssave$postvaluescale <- inssave$value/10
TNFa_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(TNFa_post_pre) #preGH concentration marginally significantly predicts postGH hormone concentration in TNFa
fods_tna<-ggplot(post_wep.long[post_wep.long$analyte == "TNFa",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("TNFa")
fods_tna_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("TNFa")

ggplot(post_wep.long[post_wep.long$analyte == "TNFa",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 5)


amylin_post_pre <- lmerTest::lmer(value~prevalue+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Amylin",])
#no error messages
post_wep.long %>%
  filter(analyte == "Amylin") %>%
  pivot_longer(cols = c("value","prevalue")) %>%
  ggplot(aes(x = value, color = name)) + geom_freqpoly(binwidth = 40)
amylin_post_pre <- lmerTest::lmer(scale(value)~scale(prevalue)+(1|cohort),data = post_wep.long[post_wep.long$analyte == "Amylin",])
inssave <- post_wep.long[post_wep.long$analyte == "Amylin",]
inssave$prevaluescale <- inssave$prevalue/10
inssave$postvaluescale <- inssave$value/10
amylin_post_pre <- lmerTest::lmer(postvaluescale~prevaluescale+(1|cohort),data = inssave)
summary(amylin_post_pre) #preGH concentration marginally significantly predicts postGH hormone concentration in Amylin
fods_amy<-ggplot(post_wep.long[post_wep.long$analyte == "Amylin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() + ylab("Amylin")
fods_amy_scale<-ggplot(inssave, aes(x = prevaluescale, y = postvaluescale)) + geom_smooth(method = "lm") + geom_point() + ylab("Amylin")

ggplot(post_wep.long[post_wep.long$analyte == "Amylin",], aes(x = value-prevalue)) + geom_freqpoly(binwidth = 30)

#plotting hormone pre-post relationships (red <= 0.05, orange >0.05 & <0.1, blue > 0.1)
z1<-ggplot(transithormones[transithormones$analyte == "Cpeptide2",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() +  ylab("Post-Group Housing Cpeptide2") +   xlab("Pre-Group Housing Cpeptide2")+ theme_bw()
z2<-ggplot(transithormones[transithormones$analyte == "Insulin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() +    ylab("Post-Group Housing Insulin") +     xlab("Pre-Group Housing Insulin")+ theme_bw()
z3<-ggplot(transithormones[transithormones$analyte == "Leptin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +     ylab("Post-Group Housing Leptin") +      xlab("Pre-Group Housing Leptin")+ theme_bw()   #p = 0.05
z4<-ggplot(transithormones[transithormones$analyte == "Ghrelin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +    ylab("Post-Group Housing Ghrelin") +     xlab("Pre-Group Housing Ghrelin")+ theme_bw()  #p = 0.007
z5<-ggplot(transithormones[transithormones$analyte == "IL6",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +        ylab("Post-Group Housing IL6") +         xlab("Pre-Group Housing IL6")+ theme_bw()      #p = 0.01
z6<-ggplot(transithormones[transithormones$analyte == "MCP1_CCL2",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +  ylab("Post-Group Housing MCP1_CCL2") +   xlab("Pre-Group Housing MCP1_CCL2")+ theme_bw()#p = 0.03
z7<-ggplot(transithormones[transithormones$analyte == "Secretin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm") + geom_point() +   ylab("Post-Group Housing Secretin") +    xlab("Pre-Group Housing Secretin")+ theme_bw()
z8<-ggplot(transithormones[transithormones$analyte == "PYY",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +        ylab("Post-Group Housing PYY") +         xlab("Pre-Group Housing PYY")+ theme_bw()      #p = 0.007
z9<-ggplot(transithormones[transithormones$analyte == "TNFa",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#FF8C00") + geom_point() +       ylab("Post-Group Housing TNFa") +        xlab("Pre-Group Housing TNFa")+ theme_bw()     #p = 0.095
z10<-ggplot(transithormones[transithormones$analyte == "Amylin",], aes(x = prevalue, y = value)) + geom_smooth(method = "lm", color = "#8B0000") + geom_point() +    ylab("Post-Group Housing Amylin") +      xlab("Pre-Group Housing Amylin")+ theme_bw()   #p = 0.002
ggarrange(z1,z2,z3,z4,z5,
          z6,z7,z8,z9,z10,ncol = 5, nrow = 2)

#####Investigating how pre-group housing status relates (if at all) to pre GH hormone level
id_inf <- read.csv("reference_files/id_data.csv")
id_inf$mouse <- as.character(id_inf$mouse)
transithormones$glick_scale <- (transithormones$Rating)/100
transithormones_fight$glick_scale <- (transithormones_fight$Rating)/100
transitprerank <- left_join(transithormones, id_inf)
#checking if the prevalue levels are normally distributed
checkingnorm_pre <- function(hormone, dataset) {
  save <- dataset %>%
    filter(analyte == hormone)
  factordiv <- 10^unique(min(floor(log10(save$prevalue))))
  z1 <- ggplot(dataset[dataset$analyte==hormone,], aes(x = prevalue/factordiv)) + geom_freqpoly(binwidth = 3)
  z2 <- ggqqplot(dataset[dataset$analyte==hormone,]$prevalue)
  print(ggarrange(z1,z2, ncol = 2))
  print(skewness(dataset[dataset$analyte==hormone,]$prevalue))
  print(shapiro.test(dataset[dataset$analyte==hormone,]$prevalue))
}

checkingnorm_pre("Cpeptide2",transitprerank)
#cpep nonnorm right skew
checkingnorm_pre("Insulin",transitprerank)
checkingnorm_pre("Leptin",transitprerank)
#leptin nonnorm right skew
checkingnorm_pre("Ghrelin",transitprerank)
checkingnorm_pre("IL6",transitprerank)
checkingnorm_pre("MCP1_CCL2",transitprerank)
checkingnorm_pre("Secretin",transitprerank)
#secretin nonnorm right skew
checkingnorm_pre("PYY",transitprerank)
#PYY nonnorm right skew
checkingnorm_pre("TNFa",transitprerank)
checkingnorm_pre("Amylin",transitprerank)

##Cpeptide2
summary(glmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Cpeptide2",], family = Gamma(link = "log")))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Cpeptide2",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Cpeptide2",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Cpeptide2",]$prevalue)
##Insulin
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Insulin",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Insulin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Insulin",]$prevalue)
#nonnorm
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Insulin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Insulin",]$prevalue)
wilcox.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Insulin",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Insulin",]$prevalue)
##Leptin
summary(glmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Leptin",], family = Gamma(link = "log")))
#marginally significant relationship between prerank and preGH hormone
#non-norm S dist
transitprerankplot <- transitprerank %>%
  filter(analyte == "Leptin") %>%
  group_by(pre_rank) %>%
  summarize(n = n(),
            avg = mean(prevalue),
            sds = sd(prevalue),
            ses = sds/sqrt(n),
            cis = 1.96*ses)
ggplot(transitprerankplot, aes(x = pre_rank, y = avg)) + geom_point() + geom_errorbar(aes(ymin = avg-cis, ymax = avg+cis))+ ylab("Average Leptin Concentration Pre GH") + xlab("Pair Housing Status") + theme_single()
#slightly lower values of Leptin in dominants than subordinates
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Leptin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Leptin",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Leptin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Leptin",]$prevalue)
#nonnorm
wilcox.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Leptin",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Leptin",]$prevalue)
#non significant
##Ghrelin
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Ghrelin",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Ghrelin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Ghrelin",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Ghrelin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Ghrelin",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Ghrelin",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Ghrelin",]$prevalue)
##IL6
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "IL6",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "IL6",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "IL6",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "IL6",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "IL6",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "IL6",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "IL6",]$prevalue)
##MCP1_CCL2
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "MCP1_CCL2",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "MCP1_CCL2",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "MCP1_CCL2",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "MCP1_CCL2",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "MCP1_CCL2",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "MCP1_CCL2",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "MCP1_CCL2",]$prevalue)
##Secretin
summary(glmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Secretin",], family = Gamma(link = "log")))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Secretin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Secretin",]$prevalue)
#non-norm
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Secretin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Secretin",]$prevalue)
wilcox.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Secretin",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Secretin",]$prevalue)
##PYY
summary(glmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "PYY",], family = Gamma(link = "log")))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "PYY",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "PYY",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "PYY",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "PYY",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "PYY",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "PYY",]$prevalue)
##TNFa
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "TNFa",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "TNFa",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "TNFa",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "TNFa",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "TNFa",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "TNFa",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "TNFa",]$prevalue)
##Amylin
summary(lmerTest::lmer(prevalue~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Amylin",]))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$prevalue)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Amylin",]$prevalue)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Amylin",]$prevalue)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$prevalue, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Amylin",]$prevalue)
###NO RELATIONSHIPS ARE SIGNIFICANT BETWEEN PRE RANK AND PRE-HORMONE VALUE

#####Investigating how pre-group housing status relates (if at all) to proportion of activity in the red light
##Cpeptide2 (this would apply to all hormone profiles)
summary(glmer(redprop~pre_rank+(1|cohort), data = transitprerank[transitprerank$analyte == "Cpeptide2",], family = Gamma(link = "log")))
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$redprop)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$redprop)
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Cpeptide2",]$redprop)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Cpeptide2",]$redprop)
t.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Cpeptide2",]$redprop, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Cpeptide2",]$redprop)
###NO RELATIONSHIPS ARE SIGNIFICANT BETWEEN POST GH RANK AND RED PROP

#####Checking if Glicko Ratings (as determined by follows) in GH are predicted by D or S pre-rank
ggqqplot(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$glick_scale)
shapiro.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$glick_scale)
#nonnorm
ggqqplot(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Amylin",]$glick_scale)
shapiro.test(transitprerank[transitprerank$pre_rank == "S" & transitprerank$analyte == "Amylin",]$glick_scale)
#nonnorm
wilcox.test(transitprerank[transitprerank$pre_rank == "D" & transitprerank$analyte == "Amylin",]$glick_scale, transitprerank[transitprerank$pre_rank == "S"& transitprerank$analyte == "Amylin",]$glick_scale)
transitprerankplot2 <- transitprerank %>%
  filter(analyte == "Amylin") %>%
  group_by(pre_rank) %>%
  summarize(n = n(),
            avg = mean(glick_scale),
            sds = sd(glick_scale),
            ses = sds/sqrt(n),
            cis = 1.96*ses)
ggplot(transitprerankplot2, aes(x = pre_rank, y = avg)) + geom_point() + geom_errorbar(aes(ymin = avg-cis, ymax = avg+cis))+ ylab("Group Housing Glicko Rating") + xlab("Pair Housing Status") + theme_single()
#while it appears that glicko ratings are often higher in dominants than subordinates, they are not significantly different
transitprerankplot2 <- transitprerank %>%
  filter(analyte == "Amylin") %>%
  group_by(pre_rank) %>%
  summarize(n = n(),
            avg = mean(Rating),
            sds = sd(Rating),
            ses = sds/sqrt(n),
            cis = 1.96*ses)
ggplot(transitprerankplot2, aes(x = pre_rank, y = avg)) + geom_point() + geom_errorbar(aes(ymin = avg-cis, ymax = avg+cis))+ ylab("Group Housing Glicko Rating") + xlab("Pair Housing Status") + theme_single()
#comparing two groups above then assessing with mixed model below
ggqqplot(transitprerank[transitprerank$analyte == "Amylin",]$glick_scale)
shapiro.test(transitprerank[transitprerank$analyte == "Amylin",]$glick_scale)
#clearly this is a binomial distribution (with the higher ranks and lower ranks being split)
norepeatstransitprerank<- transitprerank[transitprerank$analyte == "Amylin",]
scale_values <- function(x){(x-min(x))/(max(x)-min(x))}
norepeatstransitprerank$glick_scale_zeroto1 <- scale_values(norepeatstransitprerank$Rating)
summary(glmer(glick_scale_zeroto1~pre_rank + (1|cohort), data = norepeatstransitprerank, family = binomial(link = "logit")))
#appropriate to use a binomial distribution? Maybe I should binarize the glicko ratings?
norepeatstransitprerank$glick_bin <- ifelse(norepeatstransitprerank$glick_scale_zeroto1>0.5,1,0)
norepeatstransitprerank$prerank_bin <- ifelse(norepeatstransitprerank$pre_rank=="D",1,0)
summary(glmer(glick_bin~prerank_bin + (1|cohort), data = norepeatstransitprerank, family = binomial(link = "logit")))
#When binarized, there is predictability of pre rank with post rank
norepeatstransitprerank$postGHisadom <- ifelse(norepeatstransitprerank$glick_bin == 1, "dom", "sub")
norepeatstransitprerank$change <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin, "change","stay")
norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin > norepeatstransitprerank$prerank_bin, "ASC",NA)
norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin < norepeatstransitprerank$prerank_bin, "DES",norepeatstransitprerank$typechange)
norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin, "NC",norepeatstransitprerank$typechange)
#plotting <- norepeatstransitprerank %>%
#  pivot_longer(cols = c(35,36),
#               names_to = "preorpost",
#               values_to = "domornot")
#plotting$preorpost <- ifelse(plotting$preorpost == "prerank_bin", "preGH", "postGH")
#ggplot(plotting, aes(x = factor(preorpost, levels=c("preGH", "postGH")), y = domornot, group = ID, color = postGHisadom)) + geom_jitter(width = 0.1, height = 0.1) + geom_path(position=position_jitter(w=0.1, h=0.1)) + xlab("Time Point") + ylab("0 = Not Dominant, 1 = Dominant") + theme_single()
#isolating individuals that changed rank
lookingatvar <- norepeatstransitprerank %>%
  group_by(typechange, analyte) %>%
  summarize(n = n(),
            avg = mean(value),
            sds = sd(value),
            ses = sds/sqrt(n),
            cis = 1.96*ses)
ggplot(lookingatvar, aes(x = typechange, y = avg)) + geom_point() + geom_errorbar(aes(ymin = avg-cis, ymax = avg+cis)) + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + ylab("Hormone Concentration (pg/ml)")
ggplot(norepeatstransitprerank, aes(x = typechange, y = value, color = despotism_follow)) + geom_boxplot() + geom_jitter(alpha = 0.5, height = 0, width = 0.1) + scale_color_gradient(low = "grey", high = "firebrick") + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + ylab("Hormone Concentration (pg/ml)")

changes <- function(hormone, colorby = FALSE) {
  norepeatstransitprerank<- transitprerank[transitprerank$analyte == hormone,]
  scale_values <- function(x){(x-min(x))/(max(x)-min(x))}
  norepeatstransitprerank$glick_scale_zeroto1 <- scale_values(norepeatstransitprerank$Rating)
  norepeatstransitprerank$glick_bin <- ifelse(norepeatstransitprerank$glick_scale_zeroto1>0.5,1,0)
  norepeatstransitprerank$prerank_bin <- ifelse(norepeatstransitprerank$pre_rank=="D",1,0)
  norepeatstransitprerank$postGHisadom <- ifelse(norepeatstransitprerank$glick_bin == 1, "dom", "sub")
  norepeatstransitprerank$change <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin, "change","stay")
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin > norepeatstransitprerank$prerank_bin, "ASC",NA)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin < norepeatstransitprerank$prerank_bin, "DES",norepeatstransitprerank$typechange)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin & norepeatstransitprerank$glick_bin == 1, "NC_D",norepeatstransitprerank$typechange)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin & norepeatstransitprerank$glick_bin == 0, "NC_S",norepeatstransitprerank$typechange)
  lookingatvar <- norepeatstransitprerank %>%
    group_by(typechange, analyte) %>%
    summarize(n = n(),
              avg = mean(value),
              sds = sd(value),
              ses = sds/sqrt(n),
              cis = 1.96*ses)
  plottitle <- paste0(hormone, " concentration (pg/ml)")
  v1 <- ggplot(lookingatvar, aes(x = typechange, y = avg)) + geom_point() + geom_errorbar(aes(ymin = avg-cis, ymax = avg+cis)) + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + ylab(plottitle)
  v2 <- ggplot(norepeatstransitprerank, aes(x = typechange, y = value)) + geom_boxplot() + geom_jitter(alpha = 0.2, height = 0, width = 0.1) + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + ylab(plottitle)
  if(colorby == "despotism") {
    v2 <- ggplot(norepeatstransitprerank, aes(x = typechange, y = value, color = despotism_follow)) + geom_boxplot() + geom_jitter(alpha = 0.5, height = 0, width = 0.1) + scale_color_gradient(low = "grey", high = "firebrick") + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + labs(color = "despotism") + ylab(plottitle)
  }
  if(colorby == "activity") {
    v2 <- ggplot(norepeatstransitprerank, aes(x = typechange, y = value, color = total/10000)) + geom_boxplot() + geom_jitter(alpha = 0.5, height = 0, width = 0.1) + scale_color_gradient(low = "grey", high = "firebrick") + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + labs(color = "transitions scaled") + ylab(plottitle)
  }
  if(colorby == "RL_activity") {
    v2 <- ggplot(norepeatstransitprerank, aes(x = typechange, y = value, color = red/1000)) + geom_boxplot() + geom_jitter(alpha = 0.5, height = 0, width = 0.1) + scale_color_gradient(low = "grey", high = "firebrick") + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + labs(color = "red light transitions scaled") + ylab(plottitle)
  }
  if(colorby == "redprop_activity") {
    v2 <- ggplot(norepeatstransitprerank, aes(x = typechange, y = value, color = redprop)) + geom_boxplot() + geom_jitter(alpha = 0.5, height = 0, width = 0.1) + scale_color_gradient(low = "grey", high = "firebrick") + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + labs(color = "proportion of RL transitions") + ylab(plottitle)
  }
  ggarrange(v1, v2)
}
changes("Cpeptide2")
#if interested in coloring by other qualifiers 
changes("Cpeptide2","despotism")
changes("Cpeptide2","activity")
changes("Insulin") # this is interesting
changes("Insulin","despotism")
changes("Insulin","activity")
changes("Leptin")
changes("Ghrelin")
changes("IL6")
changes("MCP1_CCL2")
changes("Secretin")
changes("Secretin","activity")
changes("Secretin","RL_activity")
changes("Secretin","redprop_activity")
changes("PYY")
changes("TNFa")
changes("Amylin")
#for all hormones
makeplot <- function(q) {
  norepeatstransitprerank<- transitprerank[transitprerank$analyte == q,]
  scale_values <- function(x){(x-min(x))/(max(x)-min(x))}
  norepeatstransitprerank$glick_scale_zeroto1 <- scale_values(norepeatstransitprerank$Rating)
  norepeatstransitprerank$glick_bin <- ifelse(norepeatstransitprerank$glick_scale_zeroto1>0.5,1,0)
  norepeatstransitprerank$prerank_bin <- ifelse(norepeatstransitprerank$pre_rank=="D",1,0)
  norepeatstransitprerank$postGHisadom <- ifelse(norepeatstransitprerank$glick_bin == 1, "dom", "sub")
  norepeatstransitprerank$change <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin, "change","stay")
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin > norepeatstransitprerank$prerank_bin, "ASC",NA)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin < norepeatstransitprerank$prerank_bin, "DES",norepeatstransitprerank$typechange)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin & norepeatstransitprerank$glick_bin == 1, "NC_D",norepeatstransitprerank$typechange)
  norepeatstransitprerank$typechange <- ifelse(norepeatstransitprerank$glick_bin == norepeatstransitprerank$prerank_bin & norepeatstransitprerank$glick_bin == 0, "NC_S",norepeatstransitprerank$typechange)
  save<-ggplot(norepeatstransitprerank, aes(x = typechange, y = value)) + geom_boxplot() + geom_jitter(alpha = 0.2, height = 0, width = 0.1) + facet_grid(~analyte) + xlab("Rank Change After Group Housing") + ylab("Hormone Concentration (pg/ml)")
}
my.s<-c("Cpeptide2", "Insulin",
        "Leptin", "Ghrelin",
        "IL6", "MCP1_CCL2",
        "Secretin", "PYY",
        "TNFa", "Amylin")
do.call("grid.arrange",
        c(lapply(my.s, makeplot), ncol = 5, nrow = 2))

#####Checking independence of predictor variables (follows)
ggplot(transithormones, aes(x = Rating, y = redprop)) + geom_point() + geom_smooth(method = "lm")
#might want to change the scale of Rating because of the split
transithormones$glick_scale <- (transithormones$Rating)/100
ggplot(transithormones, aes(x = glick_scale, y = redprop)) + geom_point() + geom_smooth(method = "lm")
shapiro.test(transithormones$redprop)
shapiro.test(transithormones$glick_scale)
cor.test(transithormones$redprop, transithormones$glick_scale, method = "spearman")
#  Cannot compute exact p-value with ties
#N.S. relationship between Rating and redprop
ggplot(transithormones, aes(x = glick_scale, y = prevalue)) + facet_wrap(~analyte, scales = "free") + geom_point() + geom_smooth(method = "lm")
shapiro.test(transithormones[transithormones$analyte == "Cpeptide2",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Cpeptide2",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Cpeptide2",]$prevalue, transithormones[transithormones$analyte == "Cpeptide2",]$glick_scale,method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Insulin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Insulin",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Insulin",]$prevalue, transithormones[transithormones$analyte == "Insulin",]$glick_scale,method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Leptin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Leptin",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Leptin",]$prevalue, transithormones[transithormones$analyte == "Leptin",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Ghrelin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Ghrelin",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Ghrelin",]$prevalue, transithormones[transithormones$analyte == "Ghrelin",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "IL6",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "IL6",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "IL6",]$prevalue, transithormones[transithormones$analyte == "IL6",]$glick_scale, method = "spearman")
#NS 
shapiro.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$prevalue, transithormones[transithormones$analyte == "MCP1_CCL2",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Secretin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Secretin",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Secretin",]$prevalue, transithormones[transithormones$analyte == "Secretin",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "PYY",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "PYY",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "PYY",]$prevalue, transithormones[transithormones$analyte == "PYY",]$glick_scale, method = "spearman")
#marg. sig -- need to test pre value and glick-scale separately?
shapiro.test(transithormones[transithormones$analyte == "TNFa",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "TNFa",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "TNFa",]$prevalue, transithormones[transithormones$analyte == "TNFa",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Amylin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Amylin",]$glick_scale)
cor.test(transithormones[transithormones$analyte == "Amylin",]$prevalue, transithormones[transithormones$analyte == "Amylin",]$glick_scale, method = "spearman")
#NS
shapiro.test(transithormones$prevalue)
shapiro.test(transithormones$glick_scale)
cor.test(transithormones$prevalue, transithormones$glick_scale, method = "spearman")
#all hormones
#no hormones are significantly related to rating, but some relationships approach significance
ggplot(transithormones, aes(x = redprop, y = prevalue)) + facet_wrap(~analyte, scales = "free") + geom_point() + geom_smooth(method = "lm")
shapiro.test(transithormones[transithormones$analyte == "Cpeptide2",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Cpeptide2",]$redprop)
cor.test(transithormones[transithormones$analyte == "Cpeptide2",]$prevalue, transithormones[transithormones$analyte == "Cpeptide2",]$redprop, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Insulin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Insulin",]$redprop)
cor.test(transithormones[transithormones$analyte == "Insulin",]$prevalue, transithormones[transithormones$analyte == "Insulin",]$redprop)
#NS
shapiro.test(transithormones[transithormones$analyte == "Leptin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Leptin",]$redprop)
cor.test(transithormones[transithormones$analyte == "Leptin",]$prevalue, transithormones[transithormones$analyte == "Leptin",]$redprop, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "Ghrelin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Ghrelin",]$redprop)
cor.test(transithormones[transithormones$analyte == "Ghrelin",]$prevalue, transithormones[transithormones$analyte == "Ghrelin",]$redprop)
#NS
shapiro.test(transithormones[transithormones$analyte == "IL6",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "IL6",]$redprop)
cor.test(transithormones[transithormones$analyte == "IL6",]$prevalue, transithormones[transithormones$analyte == "IL6",]$redprop)
#NS
shapiro.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$redprop)
cor.test(transithormones[transithormones$analyte == "MCP1_CCL2",]$prevalue, transithormones[transithormones$analyte == "MCP1_CCL2",]$redprop)
#NS
shapiro.test(transithormones[transithormones$analyte == "Secretin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Secretin",]$redprop)
cor.test(transithormones[transithormones$analyte == "Secretin",]$prevalue, transithormones[transithormones$analyte == "Secretin",]$redprop, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "PYY",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "PYY",]$redprop)
cor.test(transithormones[transithormones$analyte == "PYY",]$prevalue, transithormones[transithormones$analyte == "PYY",]$redprop, method = "spearman")
#NS
shapiro.test(transithormones[transithormones$analyte == "TNFa",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "TNFa",]$redprop)
cor.test(transithormones[transithormones$analyte == "TNFa",]$prevalue, transithormones[transithormones$analyte == "TNFa",]$redprop)
#NS
shapiro.test(transithormones[transithormones$analyte == "Amylin",]$prevalue)
shapiro.test(transithormones[transithormones$analyte == "Amylin",]$redprop)
cor.test(transithormones[transithormones$analyte == "Amylin",]$prevalue, transithormones[transithormones$analyte == "Amylin",]$redprop)
#NS
shapiro.test(transithormones$prevalue)
shapiro.test(transithormones$redprop)
cor.test(transithormones$prevalue, transithormones$glick_scale, method = "spearman")
#all hormones
#no hormones are significantly related to redprop

#####Building model (redprop + scaled glicko from follows + scaled prevalue)
#prevalue can be scaled by taking floor(log10(prevalue)) to find the factor of 10 that the hormone values fall into
#then divide by that factor to get values that are in the ones to tens (closer to redprop and glick_sclae)
scalehormones <- function(hormone) {
  save <- transithormones %>%
    filter(analyte == hormone)
  factordiv <- 10^unique(min(floor(log10(save$prevalue))))
  save$scalepostgh <- save$value/factordiv
  save$scalepregh <- save$prevalue/factordiv
  str <- paste0(hormone,".rds")
  saveRDS(save, str)
  readRDS(str)
}
scalehormones_pre <- function(hormone) {
  save <- transitprerank %>%
    filter(analyte == hormone)
  scale_values <- function(x){(x-min(x))/(max(x)-min(x))}
  save$glick_scale_zeroto1 <- scale_values(save$Rating)
  save$glick_bin <- ifelse(save$glick_scale_zeroto1>0.5,1,0)
  save$prerank_bin <- ifelse(save$pre_rank=="D",1,0)
  save$postGHisadom <- ifelse(save$glick_bin == 1, "dom", "sub")
  save$change <- ifelse(save$glick_bin == save$prerank_bin, "stay","change")
  save$typechange <- ifelse(save$glick_bin > save$prerank_bin, "ASC",NA)
  save$typechange <- ifelse(save$glick_bin < save$prerank_bin, "DES",save$typechange)
  save$typechange <- ifelse(save$glick_bin == save$prerank_bin, "NC",save$typechange)
  factordiv <- 10^unique(min(floor(log10(save$prevalue))))
  save$scalepostgh <- save$value/factordiv
  save$scalepregh <- save$prevalue/factordiv
  str <- paste0(hormone,".rds")
  saveRDS(save, str)
  readRDS(str)
}
scalehormones_fight <- function(hormone) {
  save <- transithormones_fight %>%
    filter(analyte == hormone)
  factordiv <- 10^unique(min(floor(log10(save$prevalue))))
  save$scalepostgh <- save$value/factordiv
  save$scalepregh <- save$prevalue/factordiv
  str <- paste0(hormone,".rds")
  saveRDS(save, str)
  readRDS(str)
}

rundat <- scalehormones("Cpeptide2")
#rundat <- scalehormones_fight("Cpeptide2")
cpep_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre)
cpep_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre_noglick)
cpep_post_pre_onevar<- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_onevar) 
cpep_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(cpep_post_pre_onevar) 
cpep_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre_onevar) 
#no variables significant for C-Peptide

rundat <- scalehormones("Insulin")
#rundat <- scalehormones_fight("Insulin")
ins_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre)
ins_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre_noglick)
ins_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(ins_post_pre_onevar) 
ins_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(ins_post_pre_onevar) 
ins_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre_onevar) 
#no variables significant for Insulin

rundat <- scalehormones("Leptin")
#rundat <- scalehormones_fight("Leptin")
lep_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(lep_post_pre) 
lep_post_pre_noredprop <- lmerTest::lmer(scalepostgh~glick_scale+scalepregh+(1|cohort),data = rundat)
summary(lep_post_pre_noredprop)
lep_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(lep_post_pre_onevar) 
lep_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(lep_post_pre_onevar) 
lep_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(lep_post_pre_onevar) 
#only prevalue significant for Leptin

rundat <- scalehormones("Ghrelin")
#rundat <- scalehormones_fight("Ghrelin")
ghr_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre)
ghr_post_pre_noredprop <- lmerTest::lmer(scalepostgh~glick_scale+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_noredprop)
ghr_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_noglick)
ghr_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(ghr_post_pre_onevar) 
ghr_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(ghr_post_pre_onevar) 
ghr_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_onevar) 
#only prevalue significant for Ghrelin


rundat <- scalehormones("IL6")
#rundat <- scalehormones_fight("IL6")
#il6_post_pre <- glmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
#summary(il6_post_pre) #can't do this model, prevalue and glick_scale non-independent
il6_post_pre_noglick <- glmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_noglick)
il6_post_pre_onevar <- glmer(scalepostgh~redprop+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_onevar) 
il6_post_pre_onevar <- glmer(scalepostgh~glick_scale+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_onevar) 
il6_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(il6_post_pre_onevar) 
#only prevalue marginally significant for IL6

rundat <- scalehormones("MCP1_CCL2")
#rundat <- scalehormones_fight("MCP1_CCL2")
mcp_post_pre <- lmerTest::lmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat)
summary(mcp_post_pre)
mcp_post_pre_noredprop <- lmerTest::lmer(scalepostgh~glick_scale+scalepregh+(1|cohort),data = rundat)
summary(mcp_post_pre_noredprop)
mcp_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(mcp_post_pre_noglick)
mcp_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(mcp_post_pre_onevar) 
mcp_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(mcp_post_pre_onevar) 
mcp_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(mcp_post_pre_onevar) 
#only prevalue marginally significant for MCP1_CCL2

rundat <- scalehormones("Secretin")
#rundat <- scalehormones_fight("Secretin")
#sec_post_pre <- glmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
#summary(sec_post_pre) #can't do this model, prevalue and glick_scale non-independent
sec_post_pre_noglick <- glmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre_noglick) #just redprop significant when controlling for prevalue
sec_post_pre_onevar <- glmer(scalepostgh~redprop+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre_onevar) #marginally significant redprop when not controlling for prevalue
sec_post_pre_onevar <- glmer(scalepostgh~glick_scale+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre_onevar) 
sec_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(sec_post_pre_onevar) 
#only redprop marginally significant for Secretin

rundat <- scalehormones("PYY")
#rundat <- scalehormones_fight("PYY")
#pyy_post_pre <- glmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
#summary(pyy_post_pre) #can't do this model, prevalue and glick_scale non-independent
pyy_post_pre_noglick <- glmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_noglick)
pyy_post_pre_nopre <- glmer(scalepostgh~redprop+glick_scale+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_nopre)
#pyy_post_pre_noredprop <- glmer(scalepostgh~scalepregh+glick_scale+(1|cohort),data = rundat, family = Gamma(link = "log"))
#summary(pyy_post_pre_noredprop)
#pyy_post_pre_prerand <- glmer(scalepostgh~redprop+glick_scale+(1|cohort)+(1|cohort:scalepregh),data = rundat, family = Gamma(link = "log")) #model fails to converge if including prevalue as a random effect
pyy_post_pre_noprevalnoredprop <- glmer(scalepostgh~glick_scale+(1|cohort),data = rundat, family = Gamma(link = "log"))
pyy_post_pre_noglicknoredprop <- glmer(scalepostgh~scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
pyy_post_pre_noprevalnoglick <- glmer(scalepostgh~redprop+(1|cohort),data = rundat, family = Gamma(link = "log"))
anova(pyy_post_pre_noglick,pyy_post_pre_noglicknoredprop) #model worse when removing redprop in model of redprop and prevalue
anova(pyy_post_pre_nopre,  pyy_post_pre_noprevalnoredprop)   #model non significantly but SLIGHTLY worse when removing redprop in model of red prop and glick
anova(pyy_post_pre_nopre,pyy_post_pre_noprevalnoglick) #model worse when removing glick
#anova(pyy_post_pre,pyy_post_pre_noglick)
#anova(pyy_post_pre,pyy_post_pre_nopre)
#anova(pyy_post_pre,pyy_post_pre_noredprop)
#all predictors significantly predict Peptide Y after group housing

rundat <- scalehormones("TNFa")
#rundat <- scalehormones_fight("TNFa")
tnf_post_pre <- lmerTest::lmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat)
summary(tnf_post_pre)
tnf_post_pre_noredprop <- lmerTest::lmer(scalepostgh~glick_scale+scalepregh+(1|cohort),data = rundat)
summary(tnf_post_pre_noredprop)
tnf_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(tnf_post_pre_noglick)
tnf_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(tnf_post_pre_onevar) 
tnf_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(tnf_post_pre_onevar)
tnf_post_pre_onevar <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(tnf_post_pre_onevar) 
#only prevalue marginally significant for Tumor Necrosis Factor Alpha

rundat <- scalehormones("Amylin")
#rundat <- scalehormones_fight("Amylin")
amy_post_pre <- lmerTest::lmer(scalepostgh~glick_scale+redprop+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre)
amy_post_pre_noredprop <- lmerTest::lmer(scalepostgh~glick_scale+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_noredprop)
amy_post_pre_noglick <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_noglick)
amy_post_pre_onevar <- lmerTest::lmer(scalepostgh~redprop+(1|cohort),data = rundat)
summary(amy_post_pre_onevar) #marginally significant redprop when not controlling for prevalue
amy_post_pre_onevar <- lmerTest::lmer(scalepostgh~glick_scale+(1|cohort),data = rundat)
summary(amy_post_pre_onevar) 
#only prevalue significant for Amylin


#ALL FULL MODELS (often don't converge)
rundat <- scalehormones("Cpeptide2")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
cpep_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre) #prevalue sig
cpep_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre_bestmodel)

rundat <- scalehormones("Insulin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
ins_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre) #prevalue sig
ins_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre_bestmodel)

rundat <- scalehormones("Leptin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
leptin_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(leptin_post_pre) #prevalue sig
leptin_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(leptin_post_pre_bestmodel)

rundat <- scalehormones("Ghrelin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
ghrelin_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(ghrelin_post_pre) #prevalue sig
ghrelin_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(ghrelin_post_pre_bestmodel)

rundat <- scalehormones("IL6")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
il6_post_pre <- glmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre) #prevalue sig
il6_post_pre_oneint <- glmer(scalepostgh~redprop*glick_scale+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_oneint)
il6_post_pre_secint <- glmer(scalepostgh~redprop+glick_scale*scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_secint)

rundat <- scalehormones("MCP1_CCL2")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
MCP1CCL2_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(MCP1CCL2_post_pre) #prevalue marg sig
MCP1CCL2_post_pre <- lmerTest::lmer(scalepostgh~redprop*glick_scale*scalepregh+(1|cohort),data = rundat)
summary(MCP1CCL2_post_pre) #triple interaction all sig
MCP1CCL2_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(MCP1CCL2_post_pre_bestmodel)

rundat <- scalehormones("Secretin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
sec_post_pre <- glmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre) #redprop marg sig
sec_post_pre_bestmodel <- glmer(scalepostgh~redprop+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre_bestmodel)

rundat <- scalehormones("PYY")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
pyy_post_pre <- glmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre) #all sig

rundat <- scalehormones("TNFa")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
TNFa_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(TNFa_post_pre)
TNFa_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(TNFa_post_pre_bestmodel) #prevalue marg sig

rundat <- scalehormones("Amylin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
amylin_post_pre <- lmerTest::lmer(scalepostgh~redprop+glick_scale+scalepregh+(1|cohort),data = rundat)
summary(amylin_post_pre) #prevalue sig
amylin_post_pre_fullint <- lmerTest::lmer(scalepostgh~redprop*glick_scale*scalepregh+(1|cohort),data = rundat)
summary(amylin_post_pre_fullint) #triple interaction all sig
amylin_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(amylin_post_pre_bestmodel) 


######BINARIZING RANK
rundat <- scalehormones_pre("Cpeptide2")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
cpep_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(cpep_post_pre) #pre-rank sig
cpep_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+(1|cohort),data = rundat)
summary(cpep_post_pre_bestmodel) 
#no interaction terms significant
dom1 <- ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter_noout() + 
  ylab("C-Peptide 2 Post-GH Concentration") + xlab("Pre-GH Dominance Rank") +
  theme_single()
prescale1 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T) + geom_point() + 
  ylab("C-Peptide 2 Post-GH Concentration") + xlab("C-Peptide 2 Pre-GH Concentration") +
  theme_single()


rundat <- scalehormones_pre("Insulin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
ins_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(ins_post_pre)
ins_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+(1|cohort),data = rundat)
summary(ins_post_pre_bestmodel) #pre-rank sig
#no interaction terms significant
dom2 <- ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter_noout() + 
  ylab("Insulin Post-GH Concentration") + xlab("Pre-GH Dominance Rank") +
  theme_single()
prescale2 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T) + geom_point() + 
  ylab("Insulin Post-GH Concentration") + xlab("Insulin Pre-GH Concentration") +
  theme_single()


ggarrange(dom1, dom2)


rundat <- scalehormones_pre("Leptin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
lep_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(lep_post_pre) #prevalue sig
lep_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(lep_post_pre_bestmodel)
#no interaction terms significant
prescale3 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("Leptin Post-GH Concentration") + xlab("Leptin Pre-GH Concentration") +
  theme_single()


rundat <- scalehormones_pre("Ghrelin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
ghr_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre) #prevalue sig
ghr_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_bestmodel) 
ghr_post_pre_red <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_red) 
anova(ghr_post_pre_bestmodel,ghr_post_pre_red) #slightly better fitting with pre-rank included (but not sig better)
#no interaction terms significant
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
prescale4 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("Ghrelin Post-GH Concentration") + xlab("Ghrelin Pre-GH Concentration") +
  theme_single()
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("IL6")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
il6_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(il6_post_pre) #prevalue marg sig
il6_post_pre2 <- lmerTest::lmer(scalepostgh~redprop*pre_rank+scalepregh+(1|cohort),data = rundat)
summary(il6_post_pre2) #int sig
anova(il6_post_pre2,il6_post_pre)
il6_post_pre3 <- lmerTest::lmer(scalepostgh~redprop*pre_rank+(1|cohort),data = rundat)
summary(il6_post_pre3) #int sig
anova(il6_post_pre2,il6_post_pre3)
il6_post_pre <- glmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre) #prevalue sig
il6_post_pre_bestmodel <- glmer(scalepostgh~redprop*pre_rank+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_bestmodel) #int sig
anova(il6_post_pre_bestmodel,il6_post_pre) #much better fit with the interaction term
il6_post_pre_noint <- glmer(scalepostgh~scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_noint)
anova(il6_post_pre_noint,il6_post_pre_bestmodel) #much worse fit without interaction
prescale5 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("IL6 Post-GH Concentration") + xlab("IL6 Pre-GH Concentration") +
  theme_single()
redpropdomint1 <- ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank) + 
  ylab("IL6 Post-GH Concentration") + xlab("Proportion of Activity in Red Light") +
  theme_single()


rundat <- scalehormones_pre("MCP1_CCL2")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
mcpccl_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(mcpccl_post_pre) #prevalue sig
mcpccl_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~redprop*pre_rank+scalepregh+(1|cohort),data = rundat)
summary(mcpccl_post_pre_bestmodel) #valuable interaction with redprop and prerank
mcpccl_post_pre_bestmodel_red <- lmerTest::lmer(scalepostgh~redprop*pre_rank+(1|cohort),data = rundat)
summary(mcpccl_post_pre_bestmodel_red)
mcpccl_post_pre_red <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(mcpccl_post_pre_red) 
anova(mcpccl_post_pre,mcpccl_post_pre_bestmodel) #much better fitting to include the interaction
anova(mcpccl_post_pre_bestmodel_red,mcpccl_post_pre_bestmodel) #better to include pre group housing hormone values with interaction term
prescale6 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("MCP1-CCL2 Post-GH Concentration") + xlab("MCP1-CCL2 Pre-GH Concentration") +
  theme_single()
redpropdomint2 <- ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank) + 
  ylab("MCP1-CCL2 Post-GH Concentration") + xlab("Proportion of Activity in Red Light") +
  theme_single()


ggarrange(redpropdomint1, redpropdomint2)


rundat <- scalehormones_pre("Secretin")
ggqqplot(rundat$scalepostgh)
#for Poisson distribution making all whole number data
rundat$scalepostgh <- round(rundat$scalepostgh, digits = 0)
rundat$scalepregh <- round(rundat$scalepregh, digits = 0)
rundat$redprop <- round(rundat$redprop*100, digits = 0)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
sec_post_pre_bestmodel <- glmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat, family = poisson())
summary(sec_post_pre_bestmodel) #all predictors significant
#problematic to include interaction terms in the poisson mixed effect matrix
sec_post_pre_red <- glmer(scalepostgh~redprop+pre_rank+(1|cohort),data = rundat, family = poisson())
summary(sec_post_pre_red) #redprop and pre-rank significant
anova(sec_post_pre_bestmodel,sec_post_pre_red) #marginally significantly better to include pre-GH hormone value for fit
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
rundat <- scalehormones_pre("Secretin")
prescale7 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", color = "orange", se = T) + geom_point() + 
  ylab("Secretin Post-GH Concentration") + xlab("Secretin Pre-GH Concentration") +
  theme_single()
dom3 <- ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter_noout() + 
  ylab("Secretin Post-GH Concentration") + xlab("Pre-GH Dominance Rank") +
  theme_single()


ggarrange(dom1,dom2,dom3)


rundat <- scalehormones_pre("PYY")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
#minimal normality violation, more appropriate to use normal assumption
pyy_post_pre_noint <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(pyy_post_pre_noint) #redprop and preGH hormone significant
pyy_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+pre_rank*redprop+(1|cohort),data = rundat)
summary(pyy_post_pre_bestmodel)
pyy_post_pre_triint <- lmerTest::lmer(scalepostgh~scalepregh*pre_rank*redprop+(1|cohort),data = rundat)
summary(pyy_post_pre_triint)
anova(pyy_post_pre_noint,pyy_post_pre_bestmodel)
anova(pyy_post_pre_triint,pyy_post_pre_bestmodel) #best to include a triple interaction?
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~redpropbin)
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
prescale8 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("Peptide Y Post-GH Concentration") + xlab("Peptide Y Pre-GH Concentration") +
  theme_single()


rundat <- scalehormones_pre("TNFa")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
tnfa_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(tnfa_post_pre) #no predictors valuable
tnfa_post_pre_red <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+(1|cohort),data = rundat)
summary(tnfa_post_pre_red) 
tnfa_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(tnfa_post_pre_bestmodel) #marginally significant pre GH hormone levels
tnfa_post_pre_empty <- lmerTest::lmer(scalepostgh~(1|cohort),data = rundat)
anova(tnfa_post_pre_bestmodel,tnfa_post_pre_empty) 
#no interaction terms significant
prescale9 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "orange") + geom_point() + 
  ylab("TNF-alpha Post-GH Concentration") + xlab("TNF-alpha Pre-GH Concentration") +
  theme_single()


rundat <- scalehormones_pre("Amylin")
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
amy_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre) #only pre-gh hormone levels valuable
amy_post_pre_red <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_red) 
amy_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_bestmodel) #highly significant pre GH hormone levels
amy_post_pre_empty <- lmerTest::lmer(scalepostgh~(1|cohort),data = rundat)
anova(amy_post_pre_bestmodel,amy_post_pre_empty) 
#no interaction terms significant
prescale10 <- ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm", se = T, color = "firebrick") + geom_point() + 
  ylab("Amylin Post-GH Concentration") + xlab("Amylin Pre-GH Concentration") +
  theme_single()


ggarrange(prescale1, prescale2, prescale3, prescale4, prescale5, prescale6, 
          prescale7, prescale8, prescale9, prescale10,ncol = 5, nrow = 2)


###NOT POWERED TO RUN THIS ANALYSIS!
######ADDING CHANGE PRE-POST GROUP HOUSING
#checking independence (hormone independent)
rundat <- scalehormones_pre("Cpeptide2")
ggqqplot(rundat$redprop)
shapiro.test(rundat$redprop)
t.test(rundat[rundat$change == "change",]$redprop,rundat[rundat$change == "stay",]$redprop)
#no relationship
#don't need to test pre-rank with change because same number of dominance changes happened in D as S
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
rundat <- scalehormones_pre("Cpeptide2")
cpep_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(cpep_post_pre) #pre-value and change/no change significant
cpep_post_pre_red <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(cpep_post_pre_red) #when removing red prop now only prerank and change significant
cpep_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+change+(1|cohort),data = rundat)
summary(cpep_post_pre_bestmodel) #only prerank and change significant
#redprop and pre-rank significant interaction term w/ change included as predictor
#same with change/stay
#INCLUDE BOTH INTERACTION TERMS OR JUST STRONGER REDPROP/PRE-RANK?
cpep_post_pre_int1 <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+change*redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_int1) 
cpep_post_pre_int2 <- lmerTest::lmer(scalepostgh~scalepregh+change+pre_rank*redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_int2)
anova(cpep_post_pre_int1,cpep_post_pre_int2) #second interaction term providing more value
cpep_post_pre_intboth <- lmerTest::lmer(scalepostgh~scalepregh+change*redprop+pre_rank*redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_intboth)
anova(cpep_post_pre_intboth,cpep_post_pre_int2) #including both interaction terms muddies the model fit
#but not significantly
cpep_post_pre_int2_red <- lmerTest::lmer(scalepostgh~change+pre_rank*redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_int2_red)
anova(cpep_post_pre_int2_red,cpep_post_pre_int2) #removing pre-value slightly beneficial for model fit
cpep_post_pre_int2_morered <- lmerTest::lmer(scalepostgh~pre_rank*redprop+(1|cohort),data = rundat)
summary(cpep_post_pre_int2_morered)
anova(cpep_post_pre_int2_morered,cpep_post_pre_int2_red) #better to include "change" in model
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~change)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange1 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "C-Peptide") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("Insulin")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
ins_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(ins_post_pre) #pre-rank and change/no change significant
ins_post_pre_red <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(ins_post_pre_red) #when removing red prop only prerank and change significant
ins_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+change+(1|cohort),data = rundat)
summary(ins_post_pre_bestmodel) #only prerank and change significant
#redprop and pre-rank significant interaction term w/ change included as predictor
#same with change/stay
#INCLUDE BOTH INTERACTION TERMS OR JUST STRONGER REDPROP/PRE-RANK?
ins_post_pre_int1 <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+change*redprop+(1|cohort),data = rundat)
summary(ins_post_pre_int1) 
ins_post_pre_int2 <- lmerTest::lmer(scalepostgh~scalepregh+change+pre_rank*redprop+(1|cohort),data = rundat)
summary(ins_post_pre_int2)
anova(ins_post_pre_int1,ins_post_pre_int2) #second interaction term providing more value
ins_post_pre_intboth <- lmerTest::lmer(scalepostgh~scalepregh+change*redprop+pre_rank*redprop+(1|cohort),data = rundat)
summary(ins_post_pre_intboth)
anova(ins_post_pre_intboth,ins_post_pre_int2) #including both interaction terms muddies the model fit
#but not significantly
ins_post_pre_int2_red <- lmerTest::lmer(scalepostgh~change+pre_rank*redprop+(1|cohort),data = rundat)
summary(ins_post_pre_int2_red)
anova(ins_post_pre_int2_red,ins_post_pre_int2) #removing pre-value slightly beneficial for model fit
ins_post_pre_int2_morered <- lmerTest::lmer(scalepostgh~pre_rank*redprop+(1|cohort),data = rundat)
summary(ins_post_pre_int2_morered)
anova(ins_post_pre_int2_morered,ins_post_pre_int2_red) #better to include "change" in model
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange2 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Insulin") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("Leptin")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
wilcox.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#some relationship between change/stay and pre value hormones in leptin
ggplot(rundat, aes(x = change, y = scalepregh)) + geom_boxjitter()
#higher levels of leptin prior to group housing in mice who changed rank than mice who stayed consistent in rank
typechange3 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Leptin") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
w1 <- ggplot(rundat, aes(x = typechange, y = weight_PD1)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Weight (g)")  + labs(title = "Pair Housing Day 1") + theme(plot.title = element_text(face = "bold", size = 18))
w2 <- ggplot(rundat, aes(x = typechange, y = weight_PD6)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Weight (g)")  + labs(title = "Pair Housing Day 6") + theme(plot.title = element_text(face = "bold", size = 18))
w3 <- ggplot(rundat, aes(x = typechange, y = weight_GD1)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Weight (g)")  + labs(title = "Group Housing Day 1") + theme(plot.title = element_text(face = "bold", size = 18))
#highest in ascenders (but lower weight than NC and DES)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxplot() + geom_point()
ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxplot() + geom_point()
w4 <- ggplot(rundat, aes(x = typechange, y = weight_GH10)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Weight (g)")  + labs(title = "Group Housing Day 10") + theme(plot.title = element_text(face = "bold", size = 18))
ggarrange(w1,w2,w3,w4, ncol = 2, nrow = 2)
#underpowered to detect relationship between ASC/DES vs NC with post GH hormone levels
#but appears as though DES have lower leptin post GH than ASC and NC
#but ASC and DES still have lower weight
#replacing pre-GH hormone value to check relationships
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
lep_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+change+(1|cohort),data = rundat)
summary(lep_post_pre) #no value in change
#no interaction terms significant, keep the original method above of using pre-GH hormone as a predictor
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()


rundat <- scalehormones_pre("Ghrelin")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
ghr_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(ghr_post_pre) #pre-rank and pre-GH hormones significant and change is marginally significant
ghr_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(ghr_post_pre_bestmodel) 
ghr_post_pre_red <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+(1|cohort),data = rundat)
summary(ghr_post_pre_red) 
anova(ghr_post_pre_bestmodel,ghr_post_pre_red) #better fitting with change included (but not sig better)
#no interaction terms significant
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange4 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Ghrelin") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("IL6")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
il6_post_pre <- glmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre) #prevalue sig
il6_post_pre_red <- glmer(scalepostgh~scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_red) #only prevalue sig
il6_post_pre_int1 <- glmer(scalepostgh~redprop*pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_int1) #int sig
il6_post_pre_int2 <- glmer(scalepostgh~pre_rank+scalepregh+change*redprop+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_int2) #int sig
il6_post_pre_both <- glmer(scalepostgh~pre_rank+scalepregh+change*redprop+redprop*pre_rank+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_both) #too many terms error
anova(il6_post_pre_int1,il6_post_pre_int2) #redprop and pre-rank significantly more valuable interaction
il6_post_pre_bestmodel <- glmer(scalepostgh~redprop*pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_bestmodel)
il6_post_pre_intred <- glmer(scalepostgh~redprop*pre_rank+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(il6_post_pre_intred)
anova(il6_post_pre_intred,il6_post_pre_bestmodel) #significantly worse fit to remove any predictors (including change)
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~change)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange5 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "IL6") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()
ggplot(rundat, aes(x = Loss, y = scalepostgh, color = pre_rank)) + geom_point() + geom_smooth(method = "lm", se = F) + theme_single() + ylab("Post-GH Serum Concentration") + xlab("Number of Challenge Losses") + theme(legend.position = "right")+ labs(title = "IL-6")
ggplot(rundat, aes(x = Win, y = scalepostgh, color = pre_rank)) + geom_point() + geom_smooth(method = "lm", se = F) + theme_single() + ylab("Post-GH Serum Concentration") + xlab("Number of Challenge Wins") + theme(legend.position = "right")+ labs(title = "IL-6")


rundat <- scalehormones_pre("MCP1_CCL2")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
mcpccl_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(mcpccl_post_pre) #no predictors significant
mcpccl_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~redprop*pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(mcpccl_post_pre_bestmodel) #valuable interaction with redprop and prerank
mcpccl_post_pre_bestmodel_red <- lmerTest::lmer(scalepostgh~redprop*pre_rank+scalepregh+(1|cohort),data = rundat)
summary(mcpccl_post_pre_bestmodel_red)
anova(mcpccl_post_pre_bestmodel,mcpccl_post_pre_bestmodel_red) #better to include change with the interaction term
anova(mcpccl_post_pre_bestmodel,mcpccl_post_pre) #much better fitting to include the interaction
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~change)
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point() + facet_grid(~pre_rank)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange6 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "MCP-CCL2") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()
ggplot(rundat, aes(x = Loss, y = scalepostgh, color = pre_rank)) + geom_point() + geom_smooth(method = "lm", se = F) + theme_single() + ylab("Post-GH Serum Concentration") + xlab("Number of Challenge Losses") + theme(legend.position = "right")+ labs(title = "MCP-CCL2")
ggplot(rundat, aes(x = Win, y = scalepostgh, color = pre_rank)) + geom_point() + geom_smooth(method = "lm", se = F) + theme_single() + ylab("Post-GH Serum Concentration") + xlab("Number of Challenge Wins") + theme(legend.position = "right")+ labs(title = "MCP-CCL2")


rundat <- scalehormones_pre("Secretin")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
wilcox.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
sec_post_pre <- glmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre) #throws a scaling error... scaling more strongly
rundat$scalepregh <- rundat$prevalue/100
range(rundat$scalepregh)
rundat$scalepostgh <- rundat$value/100
range(rundat$scalepostgh)
sec_post_pre <- glmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_pre) #no more scaling error, all predictors significant
sec_post_int <- glmer(scalepostgh~redprop+pre_rank*scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_int) #int significant between pre-rank and pregh hormone
anova(sec_post_pre,sec_post_int) #model without the interaction term performs better
sec_post_red <- glmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(sec_post_red) 
anova(sec_post_pre,sec_post_red) #better to include change
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
ggplot(rundat, aes(x = redprop, y = scalepostgh)) + geom_smooth(method="lm") + geom_point()
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange7 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Secretin") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("PYY")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
wilcox.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
skewness(rundat$scalepostgh)
pyy_post_pre_bestmodel <- glmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_bestmodel) #all predictors significant
pyy_post_pre_bestmodel_withint1 <- glmer(scalepostgh~redprop+pre_rank*scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_bestmodel_withint1) #scaling error
pyy_post_pre_bestmodel_withint2 <- glmer(scalepostgh~redprop*scalepregh+pre_rank+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_bestmodel_withint2) #scaling error
rundat$scalepregh <- rundat$prevalue/100
range(rundat$scalepregh)
rundat$scalepostgh <- rundat$value/100
range(rundat$scalepostgh)
pyy_post_pre_bestmodel_withint1 <- glmer(scalepostgh~redprop+pre_rank*scalepregh+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_bestmodel_withint1) #no more scaling error, interaction still significant
pyy_post_pre_bestmodel_withint2 <- glmer(scalepostgh~redprop*scalepregh+pre_rank+change+(1|cohort),data = rundat, family = Gamma(link = "log"))
summary(pyy_post_pre_bestmodel_withint2) #no more scaling error, interaction still significant
anova(pyy_post_pre_bestmodel_withint1,pyy_post_pre_bestmodel)
anova(pyy_post_pre_bestmodel_withint2,pyy_post_pre_bestmodel)
anova(pyy_post_pre_bestmodel_withint2,pyy_post_pre_bestmodel_withint1)
#red prop and pregh hormone value has stronger significant interaction than pre-rank and scale pre gh
rundat$redpropbin <- ifelse(rundat$redprop>0.65, ">65% active", "<65% active")
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_boxjitter() + facet_grid(~ redpropbin)
ggplot(rundat, aes(x = scalepregh, y = scalepostgh)) + geom_smooth(method = "lm") + geom_point() + facet_grid(~ redpropbin)
ggplot(rundat, aes(x = scalepregh, y = scalepostgh, color = change)) + geom_smooth(method = "lm") + geom_point() + facet_grid(~ redpropbin)
ggplot(rundat, aes(x = change, y = scalepostgh)) + geom_boxjitter()
typechange8 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Peptide Y") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))
ggplot(rundat, aes(x = pre_rank, y = scalepostgh)) + geom_boxjitter()


rundat <- scalehormones_pre("TNFa")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
tnfa_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(tnfa_post_pre) #no predictors valuable
tnfa_post_pre_red <- lmerTest::lmer(scalepostgh~redprop+scalepregh+change+(1|cohort),data = rundat)
summary(tnfa_post_pre_red)
tnfa_post_pre_red2 <- lmerTest::lmer(scalepostgh~redprop+scalepregh+(1|cohort),data = rundat)
summary(tnfa_post_pre_red2) 
tnfa_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(tnfa_post_pre_bestmodel) #marginally significant pre GH hormone levels
tnfa_post_pre_empty <- lmerTest::lmer(scalepostgh~(1|cohort),data = rundat)
anova(tnfa_post_pre_bestmodel,tnfa_post_pre_empty) 
#no interaction terms significant and change isn't necessary to include
typechange9 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "TNFa") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))


rundat <- scalehormones_pre("Amylin")
ggqqplot(rundat$scalepregh)
shapiro.test(rundat$scalepregh)
t.test(rundat[rundat$change == "change",]$scalepregh,rundat[rundat$change == "stay",]$scalepregh)
#no relationship (re-run for all hormones to confirm)
ggqqplot(rundat$scalepostgh)
shapiro.test(rundat$scalepostgh)
amy_post_pre <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+change+(1|cohort),data = rundat)
summary(amy_post_pre) #only pre-gh hormone levels valuable
amy_post_pre_red <- lmerTest::lmer(scalepostgh~redprop+pre_rank+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_red) 
anova(amy_post_pre,amy_post_pre_red) #better to remove change
amy_post_pre_red2 <- lmerTest::lmer(scalepostgh~pre_rank+scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_red2) 
amy_post_pre_bestmodel <- lmerTest::lmer(scalepostgh~scalepregh+(1|cohort),data = rundat)
summary(amy_post_pre_bestmodel) #significant pre GH hormone levels
amy_post_pre_empty <- lmerTest::lmer(scalepostgh~(1|cohort),data = rundat)
anova(amy_post_pre_bestmodel,amy_post_pre_empty) 
#no interaction terms significant
typechange10 <- ggplot(rundat, aes(x = typechange, y = scalepostgh)) + geom_boxjitter() + 
  theme_single() + xlab("Rank Change From Pair to Group Housing") +
  ylab("Post-GH Serum Concentration (pg/ml)")  + labs(title = "Amylin") + theme(plot.title = element_text(hjust = 0, vjust = 1.5, face = "bold", size = 18))


ggarrange(typechange1, typechange2, typechange3, typechange4, typechange5,
          typechange6, typechange7, typechange8, typechange9, typechange10,
          ncol = 5, nrow = 2)


#difference between pre and post correlated with pre value?
#splitting plots by housing system
#showing the activity level in the visualization of insulin and cpeptide 
#Z scores as predictor or outcome / ranking as predictor or outcome (rank of hormone level?)
#Better to plot the change for all members (get an idea of how the pre level changes )
#likelihood of staying high in concentration relative to the group average (prelevel higher then postlevel higher average?)
