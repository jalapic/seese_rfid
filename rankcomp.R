#run this after sourcing quickrun file

cohort1 <- as.data.frame(as.numeric(follow_mat_vecs[[1]]))
cohort1$names <- names(follow_mat_vecs[[1]])
colnames(cohort1) <- c("ds", "mouse")
cohort1$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort1 <- cohort1[order(-cohort1$ds),]
cohort1$cohort <- rep(1, nrow(cohort1))

cohort2 <- as.data.frame(as.numeric(follow_mat_vecs[[2]]))
cohort2$names <- names(follow_mat_vecs[[2]])
colnames(cohort2) <- c("ds", "mouse")
cohort2$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort2 <- cohort2[order(-cohort2$ds),]
cohort2$cohort <- rep(2, nrow(cohort2))

cohort3 <- as.data.frame(as.numeric(follow_mat_vecs[[3]]))
cohort3$names <- names(follow_mat_vecs[[3]])
colnames(cohort3) <- c("ds", "mouse")
cohort3$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort3 <- cohort3[order(-cohort3$ds),]
cohort3$cohort <- rep(3, nrow(cohort3))

cohort4 <- as.data.frame(as.numeric(follow_mat_vecs[[4]]))
cohort4$names <- names(follow_mat_vecs[[4]])
colnames(cohort4) <- c("ds", "mouse")
cohort4$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort4 <- cohort4[order(-cohort4$ds),]
cohort4$cohort <- rep(4, nrow(cohort4))

cohort5 <- as.data.frame(as.numeric(follow_mat_vecs[[5]]))
cohort5$names <- names(follow_mat_vecs[[5]])
colnames(cohort5) <- c("ds", "mouse")
cohort5$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort5 <- cohort5[order(-cohort5$ds),]
cohort5$cohort <- rep(5, nrow(cohort5))

cohort7 <- as.data.frame(as.numeric(follow_mat_vecs[[7]]))
cohort7$names <- names(follow_mat_vecs[[7]])
colnames(cohort7) <- c("ds", "mouse")
cohort7$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort7 <- cohort7[order(-cohort7$ds),]
cohort7$cohort <- rep(7, nrow(cohort7))

cohort8 <- as.data.frame(as.numeric(follow_mat_vecs[[8]]))
cohort8$names <- names(follow_mat_vecs[[8]])
colnames(cohort8) <- c("ds", "mouse")
cohort8$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort8 <- cohort8[order(-cohort8$ds),]
cohort8$cohort <- rep(8, nrow(cohort8))

cohort9 <- as.data.frame(as.numeric(follow_mat_vecs[[9]]))
cohort9$names <- names(follow_mat_vecs[[9]])
colnames(cohort9) <- c("ds", "mouse")
cohort9$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort9 <- cohort9[order(-cohort9$ds),]
cohort9$cohort <- rep(9, nrow(cohort9))

cohort10 <- as.data.frame(as.numeric(follow_mat_vecs[[10]]))
cohort10$names <- names(follow_mat_vecs[[10]])
colnames(cohort10) <- c("ds", "mouse")
cohort10$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort10 <- cohort10[order(-cohort10$ds),]
cohort10$cohort <- rep(10, nrow(cohort10))

all_ds_follow <- rbind(cohort1,cohort2,cohort3,cohort4,cohort5,cohort7,cohort8,cohort9,cohort10)
all_ds_follow$method <- rep("follow", nrow(all_ds_follow))

cohort1 <- as.data.frame(as.numeric(fight_mat_vecs[[1]]))
cohort1$names <- names(fight_mat_vecs[[1]])
colnames(cohort1) <- c("ds", "mouse")
cohort1$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort1 <- cohort1[order(-cohort1$ds),]
cohort1$cohort <- rep(1, nrow(cohort1))

cohort2 <- as.data.frame(as.numeric(fight_mat_vecs[[2]]))
cohort2$names <- names(fight_mat_vecs[[2]])
colnames(cohort2) <- c("ds", "mouse")
cohort2$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort2 <- cohort2[order(-cohort2$ds),]
cohort2$cohort <- rep(2, nrow(cohort2))

cohort3 <- as.data.frame(as.numeric(fight_mat_vecs[[3]]))
cohort3$names <- names(fight_mat_vecs[[3]])
colnames(cohort3) <- c("ds", "mouse")
cohort3$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort3 <- cohort3[order(-cohort3$ds),]
cohort3$cohort <- rep(3, nrow(cohort3))

cohort4 <- as.data.frame(as.numeric(fight_mat_vecs[[4]]))
cohort4$names <- names(fight_mat_vecs[[4]])
colnames(cohort4) <- c("ds", "mouse")
cohort4$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort4 <- cohort4[order(-cohort4$ds),]
cohort4$cohort <- rep(4, nrow(cohort4))

cohort5 <- as.data.frame(as.numeric(fight_mat_vecs[[5]]))
cohort5$names <- names(fight_mat_vecs[[5]])
colnames(cohort5) <- c("ds", "mouse")
cohort5$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort5 <- cohort5[order(-cohort5$ds),]
cohort5$cohort <- rep(5, nrow(cohort5))

cohort7 <- as.data.frame(as.numeric(fight_mat_vecs[[7]]))
cohort7$names <- names(fight_mat_vecs[[7]])
colnames(cohort7) <- c("ds", "mouse")
cohort7$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort7 <- cohort7[order(-cohort7$ds),]
cohort7$cohort <- rep(7, nrow(cohort7))

cohort8 <- as.data.frame(as.numeric(fight_mat_vecs[[8]]))
cohort8$names <- names(fight_mat_vecs[[8]])
colnames(cohort8) <- c("ds", "mouse")
cohort8$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort8 <- cohort8[order(-cohort8$ds),]
cohort8$cohort <- rep(8, nrow(cohort8))

cohort9 <- as.data.frame(as.numeric(fight_mat_vecs[[9]]))
cohort9$names <- names(fight_mat_vecs[[9]])
colnames(cohort9) <- c("ds", "mouse")
cohort9$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort9 <- cohort9[order(-cohort9$ds),]
cohort9$cohort <- rep(9, nrow(cohort9))

cohort10 <- as.data.frame(as.numeric(fight_mat_vecs[[10]]))
cohort10$names <- names(fight_mat_vecs[[10]])
colnames(cohort10) <- c("ds", "mouse")
cohort10$rank <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
cohort10 <- cohort10[order(-cohort10$ds),]
cohort10$cohort <- rep(10, nrow(cohort10))

all_ds_fight <- rbind(cohort1,cohort2,cohort3,cohort4,cohort5,cohort7,cohort8,cohort9,cohort10)
all_ds_fight$method <- rep("fight", nrow(all_ds_fight))

all_ds <- rbind(all_ds_follow, all_ds_fight)

all_ds_proc <- all_ds %>% pivot_wider(names_from = method, values_from = ds)

all_ds_proc <- left_join(followranks, fightranks)

#General regression
reg<-lm(follow_ds ~ fight_ds, data = all_ds_proc)
r2 = format(summary(reg)$r.squared, digits = 3)

#Cohort specific regression lines
all_ds_proc_1 <- all_ds_proc %>%
  filter(cohort == 1)
all_ds_proc_2 <- all_ds_proc %>%
  filter(cohort == 2)
all_ds_proc_3 <- all_ds_proc %>%
  filter(cohort == 3)
all_ds_proc_4 <- all_ds_proc %>%
  filter(cohort == 4)
all_ds_proc_5 <- all_ds_proc %>%
  filter(cohort == 5)
all_ds_proc_7 <- all_ds_proc %>%
  filter(cohort == 7)
all_ds_proc_8 <- all_ds_proc %>%
  filter(cohort == 8)
all_ds_proc_9 <- all_ds_proc %>%
  filter(cohort == 9)
all_ds_proc_10 <- all_ds_proc %>%
  filter(cohort == 10)

reg1<-lm(follow_ds ~ fight_ds, data = all_ds_proc_1)
r12 = format(summary(reg1)$r.squared, digits = 3)
reg2<-lm(follow_ds ~ fight_ds, data = all_ds_proc_2)
r22 = format(summary(reg2)$r.squared, digits = 3)
reg3<-lm(follow_ds ~ fight_ds, data = all_ds_proc_3)
r32 = format(summary(reg3)$r.squared, digits = 3)
reg4<-lm(follow_ds ~ fight_ds, data = all_ds_proc_4)
r42 = format(summary(reg4)$r.squared, digits = 3)
reg5<-lm(follow_ds ~ fight_ds, data = all_ds_proc_5)
r52 = format(summary(reg5)$r.squared, digits = 3)
reg7<-lm(follow_ds ~ fight_ds, data = all_ds_proc_7)
r72 = format(summary(reg7)$r.squared, digits = 3)
reg8<-lm(follow_ds ~ fight_ds, data = all_ds_proc_8)
r82 = format(summary(reg8)$r.squared, digits = 3)
reg9<-lm(follow_ds ~ fight_ds, data = all_ds_proc_9)
r92 = format(summary(reg9)$r.squared, digits = 3)
reg10<-lm(follow_ds ~ fight_ds, data = all_ds_proc_10)
r102 = format(summary(reg10)$r.squared, digits = 3)

eq1 = paste0("y = ", round(reg1$coefficients[2],1), "*x + ", round(reg1$coefficients[1],1), ", r2 = ", r12)
eq2 = paste0("y = ", round(reg2$coefficients[2],1), "*x + ", round(reg2$coefficients[1],1), ", r2 = ", r22)
eq3 = paste0("y = ", round(reg3$coefficients[2],1), "*x + ", round(reg3$coefficients[1],1), ", r2 = ", r32)
eq4 = paste0("y = ", round(reg4$coefficients[2],1), "*x + ", round(reg4$coefficients[1],1), ", r2 = ", r42)
eq5 = paste0("y = ", round(reg5$coefficients[2],1), "*x + ", round(reg5$coefficients[1],1), ", r2 = ", r52)
eq7 = paste0("y = ", round(reg7$coefficients[2],1), "*x + ", round(reg7$coefficients[1],1), ", r2 = ", r72)
eq8 = paste0("y = ", round(reg8$coefficients[2],1), "*x + ", round(reg8$coefficients[1],1), ", r2 = ", r82)
eq9 = paste0("y = ", round(reg9$coefficients[2],1), "*x + ", round(reg9$coefficients[1],1), ", r2 = ", r92)
eq10 = paste0("y = ", round(reg10$coefficients[2],1), "*x + ", round(reg10$coefficients[1],1), ", r2 = ", r102)

custom_colors <- c("alpha" = "red", "beta" = "turquoise", "gamma" = "black", 
                   "delta" = "black", "epsilon" = "black", "zeta" = "brown")

ggplot(all_ds_proc, aes(x = fight_ds, y = follow_ds, color = rank)) + 
  geom_abline(intercept = reg1$coefficients[1], slope = reg1$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg2$coefficients[1], slope = reg2$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg3$coefficients[1], slope = reg3$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg4$coefficients[1], slope = reg4$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg5$coefficients[1], slope = reg5$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg7$coefficients[1], slope = reg7$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg8$coefficients[1], slope = reg8$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg9$coefficients[1], slope = reg9$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg10$coefficients[1], slope = reg10$coefficients[2], color = "grey")+ 
  geom_point(size = 3) +
  scale_color_manual(values = custom_colors) + ggtitle("All Cohorts David's Score Relationship") + xlab("Dominance Observation David's Score") + ylab("Automated Follow Counts David's Score") + theme_bw()

custom_colors <- c("alpha" = "firebrick", "beta" = "mediumblue", "gamma" = "black", 
                   "delta" = "black", "epsilon" = "black", "zeta" = "darkgreen")

ggplot(all_ds_proc, aes(x = fight_ds, y = follow_ds, color = rank)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4, label = eq, color = "black") +   scale_color_manual(values = custom_colors) + ggtitle("All Cohorts David's Score Relationship") + xlab("Dominance Observation David's Score") + ylab("Automated Follow Counts David's Score") + theme_bw()

all_ds_proc <- left_join(followranks, fightranks)

desired_order <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")

# Convert rank and fightrank to factors with the specified order
all_ds_proc <- all_ds_proc %>%
  mutate(rank = factor(rank, levels = desired_order),
         fightrank = factor(fightrank, levels = desired_order))

ggplot(all_ds_proc, aes(x = fight_ds, y = follow_ds, color = rank, shape = fightrank)) + geom_point(size = 3) + geom_text(x = 1.5, y = 4, label = eq, color = "black") +   scale_color_manual(values = custom_colors) + ggtitle("All Cohorts David's Score Relationship - 250ms") + xlab("Dominance Observation David's Score") + ylab("Automated Follow Counts David's Score") + theme_bw() + 
  geom_abline(intercept = reg1$coefficients[1], slope = reg1$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg2$coefficients[1], slope = reg2$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg3$coefficients[1], slope = reg3$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg4$coefficients[1], slope = reg4$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg5$coefficients[1], slope = reg5$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg7$coefficients[1], slope = reg7$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg8$coefficients[1], slope = reg8$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg9$coefficients[1], slope = reg9$coefficients[2], color = "grey")+ 
  geom_abline(intercept = reg10$coefficients[1], slope = reg10$coefficients[2], color = "grey")+
  theme(panel.grid.major = element_blank(), plot.title = element_text(size = 20, face = "bold"),
        axis.text.x = element_text(size=15),axis.text.y = element_text(size=15),
        axis.title.x = element_text(size = 15),axis.title.y = element_text(size = 15))