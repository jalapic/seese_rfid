###Transitions Plot, All Cohorts
trns <- c("tt","ta","tb","tr","tab")
followranks$mouse <- as.numeric(followranks$mouse)

dfl1pre <- bind_rows(l1)
dfl1 <- left_join(dfl1pre, followranks)
sum_dfl1 <- dfl1 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl1$cohort <- 1

dfl2pre <- bind_rows(l2)
dfl2 <- left_join(dfl2pre, followranks)
sum_dfl2 <- dfl2 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl2$cohort <- 2

dfl3pre <- bind_rows(l3)
dfl3 <- left_join(dfl3pre, followranks)
sum_dfl3 <- dfl3 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl3$cohort <- 3

dfl4pre <- bind_rows(l4)
dfl4 <- left_join(dfl4pre, followranks)
sum_dfl4 <- dfl4 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl4$cohort <- 4

dfl5pre <- bind_rows(l5)
dfl5 <- left_join(dfl5pre, followranks)
sum_dfl5 <- dfl5 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl5$cohort <- 5

dfl7pre <- bind_rows(l7)
dfl7 <- left_join(dfl7pre, followranks)
sum_dfl7 <- dfl7 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl7$cohort <- 7

dfl8pre <- bind_rows(l8)
dfl8 <- left_join(dfl8pre, followranks)
sum_dfl8 <- dfl8 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl8$cohort <- 8

dfl9pre <- bind_rows(l9)
dfl9 <- left_join(dfl9pre, followranks)
sum_dfl9 <- dfl9 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl9$cohort <- 9

dfl10pre <- bind_rows(l10)
dfl10 <- left_join(dfl10pre, followranks)
sum_dfl10 <- dfl10 %>%
  filter(type %in% trns) %>%
  group_by(rank) %>%
  arrange(ms)%>%
  mutate(trns = row_number())
sum_dfl10$cohort <- 10

sum_alldfl <- rbind(sum_dfl1,sum_dfl2,sum_dfl3,sum_dfl4,sum_dfl5,sum_dfl7,sum_dfl8,sum_dfl9,sum_dfl10)
sum_alldfl$indID <- paste0(sum_alldfl$cohort, " - ", sum_alldfl$mouse)

#custom_colors <- c("red", "darkorange", "orange", "gold", "darkgrey", "black")

custom_colors <- c("alpha" = "red", "beta" = "darkorange", "gamma" = "orange", "delta" = "gold", "epsilon" = "darkgrey", "zeta" = "black")
custom_colors <- c("alpha" = "#fe8888", "beta" = "#fea888", "gamma" = "#febe88", "delta" = "#fed888", "epsilon" = "lightgrey", "zeta" = "#8e8b87")

ggplot(sum_alldfl, aes(x = ms/3.6e+6, y = trns)) +
  geom_line(aes(group = indID, color = rank), alpha = 0.25) +
  geom_smooth(aes(color = rank), se = FALSE, size = 2) +
  theme_bw() +
  ylab("# Tube Transitions") +
  xlab("Hours") +
  scale_color_manual(values = custom_colors,name = "Rank", limits = c("alpha","beta","gamma","delta","epsilon","zeta"))
