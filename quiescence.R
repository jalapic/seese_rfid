###Quiescent Periods

load("batchA_clean.RData")
load("batchB_clean.RData")
load("batchC_clean.RData")
load("batchD_clean.RData")
load("batchE_clean.RData")

axis_title <- 16
title_size <- 18
axis_text_size <- 14
legend_text <- 14
line_size <- 1

#if user does not yet have the "compete" package installed
#devtools::install_github('jalapic/compete')

#if user does not yet have the "vegan" package installed
#install.packages("vegan")

#CHANGE PATH TO BE APPROPRIATE FOR USER'S REFERENCE FILES
source("C:/Users/basso/Desktop/stable_rfid/reference_files/plotglicko.R", echo=TRUE)

#CHANGE PATH TO BE APPROPRIATE FOR USER'S REFERENCE FILES
source("C:/Users/basso/Desktop/stable_rfid/reference_files/compete_extra.R", echo=TRUE)

source("C:/Users/basso/Downloads/geom_boxjitter.R", echo=TRUE)

# function to get back tags in time order
make_df  <- function(df){
  df %>% 
    arrange(ms) %>% 
    filter(tag=="back_tag") %>%
    mutate(id = paste(deviceid,antennaID,sep="-")) %>%
    mutate(idlag = lag(id)) %>%
    mutate(trans = paste(idlag, id, sep=":"))
}

#function to add in transition type
add_type <- function(dfdf){
  dfdf$type <- ddf$type[match(dfdf$trans, ddf$Var1)]
  return(dfdf)
}

theme_single <- function(){ 
  theme_bw() %+replace%    #replace elements we want to change
    
    theme(
      
      #grid elements
      panel.spacing.x = unit(1, "lines"),
      
      #text elements
      plot.title = element_text(size = title_size),
      axis.text = element_text(size = axis_text_size - 2),
      axis.title = element_text(size = axis_title),
      legend.text = element_text(size = legend_text),
      strip.text = element_text(size = axis_title - 5, 
                                margin = margin(1.5, 1.5, 2, 1.5)),
      legend.position = "none"
    )
}

#need a step to discard empty elements in this list.
drop_els <- function(lst, ind) {
  if (is.null(ind) || length(ind) == 0) {
    return(lst)
  }
  # Filter out elements at specified indices
  rem <- setdiff(seq_along(lst), ind)
  return(lst[rem])
}




# Types of tube transitions
tubetrans <- c("9-1:9-2", "9-2:9-1",
               "1-1:1-2", "1-2:1-1",
               "2-1:2-2", "2-2:2-1",
               "3-1:3-2", "3-2:3-1",
               "4-1:4-2", "4-2:4-1",
               "8-1:8-2", "8-2:8-1"
)

tubetrans

tubetrans2 <- c("19-1:19-2", "19-2:19-1",
                "16-1:16-2", "16-2:16-1",
                "21-1:21-2", "21-2:21-1",
                "20-1:20-2", "20-2:20-1",
                "17-1:17-2", "17-2:17-1",
                "18-1:18-2", "18-2:18-1"
)


## Find Pairs in vectors of times
find_pairs <- function(vecs, window_size) {
  pairs <- list()
  n <- length(vecs)
  
  # Iterate over all combinations of pairs of vectors
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      vec1 <- vecs[[i]]
      vec2 <- vecs[[j]]
      
      # Iterate over all combinations of values from different vectors
      for (k in 1:length(vec1)) {
        for (l in 1:length(vec2)) {
          if (abs(vec1[k] - vec2[l]) <= window_size) {
            pairs[[paste0("pair_", length(pairs) + 1)]] <- list(
              value1 = vec1[k],
              value2 = vec2[l],
              vector1 = paste0("vec", i),
              vector2 = paste0("vec", j)
            )
          }
        }
      }
    }
  }
  
  return(pairs)
}

### Put all into one function
find_pairs1 <- function(x, w){
  pairs <- find_pairs(x,w)
  pairs_df <- do.call(rbind, pairs)
  pairs_df <- as.data.frame.matrix(pairs_df)
  pairs_df <- as.data.frame(lapply(pairs_df, function(x) unlist(x)))
  
  out <- data.frame(
    value1 = pmin(pairs_df$value1, pairs_df$value2), 
    value2 = pmax(pairs_df$value1, pairs_df$value2),
    vector1 = ifelse(pairs_df$value1 <= pairs_df$value2, pairs_df$vector1, pairs_df$vector2),
    vector2 = ifelse(pairs_df$value1 <= pairs_df$value2, pairs_df$vector2, pairs_df$vector1))
  
  return(out)
}

### Put above into one function (more generalizeable):
get_pairs_df <- function(ll,tt,win=500){
  vecs <- map(ll, ~ .x %>% filter(trans == tt) %>% pull(ms))
  vecs0 <- which(unlist(lapply(vecs, length))==0)
  vecs1 <- drop_els(vecs, vecs0)
  outdf <- find_pairs1(vecs1, w=win)# find pairs
  matchdf <- data.frame(vector = paste0('vec',1:length(vecs1)),
                        mouseid = names(vecs1)
  )
  outdf$vector1<- matchdf$mouseid[match(outdf$vector1, matchdf$vector)]
  outdf$vector2<- matchdf$mouseid[match(outdf$vector2, matchdf$vector)]
  return(outdf)
}

geom_boxjitter <- function(mapping = NULL, data = NULL,
                           stat = "BoxJitter", position = "dodge",
                           ...,
                           outlier.colour = NULL,
                           outlier.color = NULL,
                           outlier.fill = NULL,
                           outlier.shape = 19,
                           outlier.size = 1.5,
                           outlier.stroke = 0.5,
                           outlier.alpha = NULL,
                           jitter.colour = NULL,
                           jitter.color = NULL,
                           jitter.fill = NULL,
                           jitter.shape = 19,
                           jitter.size = 1.5,
                           jitter.stroke = 0.5,
                           jitter.alpha = 0.4,
                           jitter.width = NULL,
                           jitter.height = NULL,
                           jitter.seed = NULL,
                           notch = FALSE,
                           notchwidth = 0.5,
                           varwidth = FALSE,
                           errorbar.draw = FALSE,
                           errorbar.length = 0.5,
                           na.rm = FALSE,
                           show.legend = NA,
                           inherit.aes = TRUE) {
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomBoxJitter,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      outlier.colour = outlier.color %||% outlier.colour,
      outlier.fill = outlier.fill,
      outlier.shape = outlier.shape,
      outlier.size = outlier.size,
      outlier.stroke = outlier.stroke,
      outlier.alpha = outlier.alpha,
      jitter.colour = jitter.color %||% jitter.colour,
      jitter.fill = jitter.fill,
      jitter.shape = jitter.shape,
      jitter.size = jitter.size,
      jitter.stroke = jitter.stroke,
      jitter.alpha = jitter.alpha,
      jitter.width = jitter.width,
      jitter.height = jitter.height,
      jitter.seed = jitter.seed,
      notch = notch,
      notchwidth = notchwidth,
      varwidth = varwidth,
      errorbar.draw = errorbar.draw,
      errorbar.length = errorbar.length,
      na.rm = na.rm,
      ...
    )
  )
}

source("C:/Users/basso/Desktop/stable_rfid/reference_files/compete_extra.R", echo=TRUE)
source("C:/Users/basso/Desktop/stable_rfid/reference_files/plotglicko.R", echo=TRUE)

follow_mat_vecs <- list ()
fight_mat_vecs <- list()
despscore_follow <- list()
despscore_fight <- list()
nonnorm_follow_mat_vecs <- list()
nonnorm_fight_mat_vecs <- list()
dc_fight <- list()
dc_phi_fight <- list()
dc_follow <- list()
dc_phi_follow <- list()
dc_follow_allinfo <- list()
dc_fight_allinfo <- list()

library(tidyverse)
library(lubridate)
library(compete)
library(chron)
library(lme4)

batchA_clean$date <- format(as.POSIXct(batchA_clean$datetimestamp,format="%d.%m.%Y %H:%M:%S:%OS"),"%m.%d.%Y")
batchA_clean$time <- sub("^\\S+\\s+", '', batchA_clean$datetimestamp)
xx <- strsplit(batchA_clean$time, split=":")
xxx <- matrix(unlist(xx), ncol = 4, byrow = TRUE)
batchA_clean$dailyms<-
  (3600000 * as.numeric(xxx[,1])) +
  (60000 * as.numeric(xxx[,2])) +
  (1000 * as.numeric(xxx[,3])) +
  (1 * as.numeric(xxx[,4]))
startday_batchA <- unique(batchA_clean$date)[1]
batchA_clean$ms <- ifelse(batchA_clean$date == startday_batchA, batchA_clean$dailyms, batchA_clean$dailyms+(8.64e+7*(as.numeric(as.Date((batchA_clean$date), "%m.%d.%Y")-min(as.Date(unique(batchA_clean$date), "%m.%d.%Y"))))))

batchB_clean$date <- format(as.POSIXct(batchB_clean$datetimestamp,format="%d.%m.%Y %H:%M:%S:%OS"),"%m.%d.%Y")
batchB_clean$time <- sub("^\\S+\\s+", '', batchB_clean$datetimestamp)
xx <- strsplit(batchB_clean$time, split=":")
xxx <- matrix(unlist(xx), ncol = 4, byrow = TRUE)
batchB_clean$dailyms<-
  (3600000 * as.numeric(xxx[,1])) +
  (60000 * as.numeric(xxx[,2])) +
  (1000 * as.numeric(xxx[,3])) +
  (1 * as.numeric(xxx[,4]))
startday_batchB <- unique(batchB_clean$date)[1]
batchB_clean$ms <- ifelse(batchB_clean$date == startday_batchB, batchB_clean$dailyms, batchB_clean$dailyms+(8.64e+7*(as.numeric(as.Date((batchB_clean$date), "%m.%d.%Y")-min(as.Date(unique(batchB_clean$date), "%m.%d.%Y"))))))

batchC_clean$date <- format(as.POSIXct(batchC_clean$datetimestamp,format="%d.%m.%Y %H:%M:%S:%OS"),"%m.%d.%Y")
batchC_clean$time <- sub("^\\S+\\s+", '', batchC_clean$datetimestamp)
xx <- strsplit(batchC_clean$time, split=":")
xxx <- matrix(unlist(xx), ncol = 4, byrow = TRUE)
batchC_clean$dailyms<-
  (3600000 * as.numeric(xxx[,1])) +
  (60000 * as.numeric(xxx[,2])) +
  (1000 * as.numeric(xxx[,3])) +
  (1 * as.numeric(xxx[,4]))
startday_batchC <- unique(batchC_clean$date)[1]
batchC_clean$ms <- ifelse(batchC_clean$date == startday_batchC, batchC_clean$dailyms, batchC_clean$dailyms+(8.64e+7*(as.numeric(as.Date((batchC_clean$date), "%m.%d.%Y")-min(as.Date(unique(batchC_clean$date), "%m.%d.%Y"))))))

batchD_clean$date <- format(as.POSIXct(batchD_clean$datetimestamp,format="%d.%m.%Y %H:%M:%S:%OS"),"%m.%d.%Y")
batchD_clean$time <- sub("^\\S+\\s+", '', batchD_clean$datetimestamp)
xx <- strsplit(batchD_clean$time, split=":")
xxx <- matrix(unlist(xx), ncol = 4, byrow = TRUE)
batchD_clean$dailyms<-
  (3600000 * as.numeric(xxx[,1])) +
  (60000 * as.numeric(xxx[,2])) +
  (1000 * as.numeric(xxx[,3])) +
  (1 * as.numeric(xxx[,4]))
startday_batchD <- unique(batchD_clean$date)[1]
batchD_clean$ms <- ifelse(batchD_clean$date == startday_batchD, batchD_clean$dailyms, batchD_clean$dailyms+(8.64e+7*(as.numeric(as.Date((batchD_clean$date), "%m.%d.%Y")-min(as.Date(unique(batchD_clean$date), "%m.%d.%Y"))))))

batchE_clean$date <- format(as.POSIXct(batchE_clean$datetimestamp,format="%d.%m.%Y %H:%M:%S:%OS"),"%m.%d.%Y")
batchE_clean$time <- sub("^\\S+\\s+", '', batchE_clean$datetimestamp)
xx <- strsplit(batchE_clean$time, split=":")
xxx <- matrix(unlist(xx), ncol = 4, byrow = TRUE)
batchE_clean$dailyms<-
  (3600000 * as.numeric(xxx[,1])) +
  (60000 * as.numeric(xxx[,2])) +
  (1000 * as.numeric(xxx[,3])) +
  (1 * as.numeric(xxx[,4]))
startday_batchE <- unique(batchE_clean$date)[1]
batchE_clean$ms <- ifelse(batchE_clean$date == startday_batchE, batchE_clean$dailyms, batchE_clean$dailyms+(8.64e+7*(as.numeric(as.Date((batchE_clean$date), "%m.%d.%Y")-min(as.Date(unique(batchE_clean$date), "%m.%d.%Y")))))) #544708


allcohorts <- rbind(batchA_clean, batchB_clean, batchC_clean, batchD_clean, batchE_clean)

table(allcohorts$batch, allcohorts$tag)

batchA_clean <- batchA_clean %>%
  filter(tag == "back_tag")
batchB_clean <- batchB_clean %>%
  filter(tag == "back_tag")
batchC_clean <- batchC_clean %>%
  filter(tag == "back_tag")
batchD_clean <- batchD_clean %>%
  filter(tag == "back_tag")
batchE_clean <- batchE_clean %>%
  filter(tag == "back_tag") #295238

#checking that the ms look good 
save <- batchA_clean[batchA_clean$cohort == 1,]
plot(save$ms) #looks good
save <- batchA_clean[batchA_clean$cohort == 2,]
plot(save$ms) #looks good
save <- batchB_clean[batchB_clean$cohort == 3,]
plot(save$ms) #looks good
save <- batchB_clean[batchB_clean$cohort == 4,]
plot(save$ms) #looks good
save <- batchC_clean[batchC_clean$cohort == 5,]
plot(save$ms) #looks good
save <- batchD_clean[batchD_clean$cohort == 7,]
plot(save$ms) #way more rows here for some reason? but looks good
save <- batchD_clean[batchD_clean$cohort == 8,]
plot(save$ms) #looks good
save <- batchE_clean[batchE_clean$cohort == 9,]
plot(save$ms) #something is weird with this one, 6 resets
save <- batchE_clean[batchE_clean$cohort == 10,]
plot(save$ms) #same problem / num resets as cohort 9

df<-batchE_clean %>%
  filter(cohort == 9) 
df$ms2 <- df$ms-lag(df$ms)
which(df$ms2<0)

df[17785:17795,] #randomly jumps 10 days back in time (mouse 1 -> mouse 2)
df[22253:22263,] #randomly jumps 10 days back in time (mouse 2 -> mouse 4)
df[37725:37735,] #randomly jumps 10 days back in time (mouse 4 -> mouse 5)
df[62024:62034,] #randomly jumps 10 days back in time (mouse 5 -> mouse 7)
df[78199:78209,] #randomly jumps 10 days back in time (mouse 7 -> mouse 8)

#looks like it's doing this because the dates/times aren't continuous, instead the mice are how the data is grouped, let me rearrange

batchE_clean_nine <- batchE_clean %>%
  filter(cohort == 9) %>%
  arrange(ms)

plot(batchE_clean_nine$ms) #looks better --- TRY TO FIGURE OUT WHY BATCH E IS GROUPING DIFFERENTLY IN ABOVE CODE

df <- batchE_clean_nine
df$ms2 <- df$ms-lag(df$ms)
which(df$ms2<0) #no more jumps

batchE_clean_ten <- batchE_clean %>%
  filter(cohort == 10) %>%
  arrange(ms)

plot(batchE_clean_ten$ms) #looks better

df <- batchE_clean_ten
df$ms2 <- df$ms-lag(df$ms)
which(df$ms2<0) #no more jumps

batchE_clean <- rbind(batchE_clean_nine, batchE_clean_ten)

save <- batchE_clean[batchE_clean$cohort == 9,]
plot(save$ms) #this is better
save <- batchE_clean[batchE_clean$cohort == 10,]
plot(save$ms) #this is better

## read in transition types csv
ddf <- read_csv("reference_files/transitions.csv")

# cohort 1
coh1 <- batchA_clean %>% filter(cohort==1)

convert_ms_to_hours_and_days <- function(ms_column) {
  # Convert milliseconds to hours
  ztime <- ms_column-min(ms_column)
  
  hours <- ztime / (1000 * 60 * 60)
  
  # Classify hours into days (1-10)
  days <- ceiling(hours / 24)
  
  return(list(hours = hours, days = days))
}

cohtemp <- convert_ms_to_hours_and_days(coh1$ms)
coh1$day <- cohtemp$days
coh1$hours <- cohtemp$hours
coh1$dailyhours <- coh1$hours
coh1[coh1$day > 1,]$dailyhours <- coh1[coh1$day > 1,]$hours - (coh1[coh1$day > 1,]$day-1)*24
coh1$light <- ifelse(coh1$dailyhours > 12, "white","red")

l1 <- split(coh1, coh1$mouse)
l1 <- lapply(l1, make_df)
l1 <- lapply(l1, add_type)

#recording how many transitions have happened in in each light phase
trns <- c("tt","ta","tb","tr","tab")
dfl1 <- bind_rows(l1)
sum_dfl1_qui <- dfl1 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl1_qui$cohort <- 1

#filtering within white light period
sum_dfl1_qui_plot <- sum_dfl1_qui %>%
  filter(ms_diff<43200000) %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl1_byday_qui <- dfl1 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl1_byday_qui$cohort <- 1

sum_dfl1_byday_qui_plot <- sum_dfl1_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl1_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl1_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Light Phase")

sum_dfl1_byday_qui_plot$cohort <- 1

maxqui_coh1 <- sum_dfl1_byday_qui_plot

#cohort 2
coh2 <- batchA_clean %>% filter(cohort==2)

cohtemp <- convert_ms_to_hours_and_days(coh2$ms)
coh2$day <- cohtemp$days
coh2$hours <- cohtemp$hours
coh2$dailyhours <- coh2$hours
coh2[coh2$day > 1,]$dailyhours <- coh2[coh2$day > 1,]$hours - (coh2[coh2$day > 1,]$day-1)*24
coh2$light <- ifelse(coh2$dailyhours > 12, "white","red")

l2 <- split(coh2, coh2$mouse)
l2 <- lapply(l2, make_df)
l2 <- lapply(l2, add_type)

#recording how many transitions have happened in in each light phase
dfl2 <- bind_rows(l2)
sum_dfl2_qui <- dfl2 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl2_qui$cohort <- 2

sum_dfl2_qui_plot <- sum_dfl2_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl2_byday_qui <- dfl2 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl2_byday_qui$cohort <- 2

sum_dfl2_byday_qui_plot <- sum_dfl2_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl2_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl2_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl2_byday_qui_plot$cohort <- 2

maxqui_coh2 <- sum_dfl2_byday_qui_plot 

#cohort 3
coh3 <- batchB_clean %>% filter(cohort==3)

cohtemp <- convert_ms_to_hours_and_days(coh3$ms)
coh3$day <- cohtemp$days
coh3$hours <- cohtemp$hours
coh3$dailyhours <- coh3$hours
coh3[coh3$day > 1,]$dailyhours <- coh3[coh3$day > 1,]$hours - (coh3[coh3$day > 1,]$day-1)*24
coh3$light <- ifelse(coh3$dailyhours > 12, "white","red")


l3 <- split(coh3, coh3$mouse)
l3 <- lapply(l3, make_df)
l3 <- lapply(l3, add_type)

#recording how many transitions have happened in in each light phase
dfl3 <- bind_rows(l3)
sum_dfl3_qui <- dfl3 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl3_qui$cohort <- 3

sum_dfl3_qui_plot <- sum_dfl3_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl3_byday_qui <- dfl3 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl3_byday_qui$cohort <- 3

sum_dfl3_byday_qui_plot <- sum_dfl3_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl3_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl3_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl3_byday_qui_plot$cohort <- 3

maxqui_coh3 <- sum_dfl3_byday_qui_plot 

#cohort 4
coh4 <- batchB_clean %>% filter(cohort==4)

cohtemp <- convert_ms_to_hours_and_days(coh4$ms)
coh4$day <- cohtemp$days
coh4$hours <- cohtemp$hours
coh4$dailyhours <- coh4$hours
coh4[coh4$day > 1,]$dailyhours <- coh4[coh4$day > 1,]$hours - (coh4[coh4$day > 1,]$day-1)*24
coh4$light <- ifelse(coh4$dailyhours > 12, "white","red")


l4 <- split(coh4, coh4$mouse)
l4 <- lapply(l4, make_df)
l4 <- lapply(l4, add_type)

#recording how many transitions have happened in in each light phase
dfl4 <- bind_rows(l4)
sum_dfl4_qui <- dfl4 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl4_qui$cohort <- 4

sum_dfl4_qui_plot <- sum_dfl4_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl4_byday_qui <- dfl4 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl4_byday_qui$cohort <- 4

sum_dfl4_byday_qui_plot <- sum_dfl4_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl4_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl4_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl4_byday_qui_plot$cohort <- 4

maxqui_coh4 <- sum_dfl4_byday_qui_plot 

#cohort 5
coh5 <- batchC_clean %>% filter(cohort==5)

cohtemp <- convert_ms_to_hours_and_days(coh5$ms)
coh5$day <- cohtemp$days
coh5$hours <- cohtemp$hours
coh5$dailyhours <- coh5$hours
coh5[coh5$day > 1,]$dailyhours <- coh5[coh5$day > 1,]$hours - (coh5[coh5$day > 1,]$day-1)*24
coh5$light <- ifelse(coh5$dailyhours > 12, "white","red")

l5 <- split(coh5, coh5$mouse)
l5 <- lapply(l5, make_df)
l5 <- lapply(l5, add_type)

#recording how many transitions have happened in in each light phase
dfl5 <- bind_rows(l5)
sum_dfl5_qui <- dfl5 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl5_qui$cohort <- 5

sum_dfl5_qui_plot <- sum_dfl5_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl5_byday_qui <- dfl5 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl5_byday_qui$cohort <- 5

sum_dfl5_byday_qui_plot <- sum_dfl5_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl5_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl5_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl5_byday_qui_plot$cohort <- 5

maxqui_coh5 <- sum_dfl5_byday_qui_plot 

#cohort 7
coh7 <- batchD_clean %>% filter(cohort==7)

cohtemp <- convert_ms_to_hours_and_days(coh7$ms)
coh7$day <- cohtemp$days
coh7$hours <- cohtemp$hours
coh7$dailyhours <- coh7$hours
coh7[coh7$day > 1,]$dailyhours <- coh7[coh7$day > 1,]$hours - (coh7[coh7$day > 1,]$day-1)*24
coh7$light <- ifelse(coh7$dailyhours > 12, "white","red")

l7 <- split(coh7, coh7$mouse)
l7 <- lapply(l7, make_df)
l7 <- lapply(l7, add_type)

#recording how many transitions have happened in in each light phase
dfl7 <- bind_rows(l7)
sum_dfl7_qui <- dfl7 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl7_qui$cohort <- 7

sum_dfl7_qui_plot <- sum_dfl7_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl7_byday_qui <- dfl7 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl7_byday_qui$cohort <- 7

sum_dfl7_byday_qui_plot <- sum_dfl7_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl7_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl7_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl7_byday_qui_plot$cohort <- 7

sum_dfl7_qui_plot$mouse <- as.character(sum_dfl7_qui_plot$mouse)

sum_dfl7_qui_plot_withrank <- left_join(sum_dfl7_qui_plot, followranks[followranks$cohort == 7,])

cohort7maxquiplot_byrank <- ggplot(sum_dfl7_qui_plot_withrank, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_point() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing") + geom_text(aes(label = rank),vjust = -0.5, hjust = 0.5) + ggtitle("Cohort 7") + ylim(12,21)

maxqui_coh7 <- sum_dfl7_byday_qui_plot 

#cohort 8
coh8 <- batchD_clean %>% filter(cohort==8)

cohtemp <- convert_ms_to_hours_and_days(coh8$ms)
coh8$day <- cohtemp$days
coh8$hours <- cohtemp$hours
coh8$dailyhours <- coh8$hours
coh8[coh8$day > 1,]$dailyhours <- coh8[coh8$day > 1,]$hours - (coh8[coh8$day > 1,]$day-1)*24
coh8$light <- ifelse(coh8$dailyhours > 12, "white","red")

l8 <- split(coh8, coh8$mouse)
l8 <- lapply(l8, make_df)
l8 <- lapply(l8, add_type)

#recording how many transitions have happened in in each light phase
dfl8 <- bind_rows(l8)
sum_dfl8_qui <- dfl8 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl8_qui$cohort <- 8

sum_dfl8_qui_plot <- sum_dfl8_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl8_byday_qui <- dfl8 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl8_byday_qui$cohort <- 8

sum_dfl8_byday_qui_plot <- sum_dfl8_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl8_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl8_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl8_byday_qui_plot$cohort <- 8


sum_dfl8_qui_plot$mouse <- as.character(sum_dfl8_qui_plot$mouse)

sum_dfl8_qui_plot_withrank <- left_join(sum_dfl8_qui_plot, followranks[followranks$cohort == 8,])

cohort8maxquiplot_byrank <- ggplot(sum_dfl8_qui_plot_withrank, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_point() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing") + geom_text(aes(label = rank),vjust = -0.5, hjust = 0.5) + ylim(13,15.5) + ggtitle("Cohort 8")


maxqui_coh8 <- sum_dfl8_byday_qui_plot 

#cohort 9
coh9 <- batchE_clean %>% filter(cohort==9)

cohtemp <- convert_ms_to_hours_and_days(coh9$ms)
coh9$day <- cohtemp$days
coh9$hours <- cohtemp$hours
coh9$dailyhours <- coh9$hours
coh9[coh9$day > 1,]$dailyhours <- coh9[coh9$day > 1,]$hours - (coh9[coh9$day > 1,]$day-1)*24
coh9$light <- ifelse(coh9$dailyhours > 12, "white","red")

l9 <- split(coh9, coh9$mouse)
l9 <- lapply(l9, make_df)
l9 <- lapply(l9, add_type)

#recording how many transitions have happened in in each light phase
dfl9 <- bind_rows(l9)

sum_dfl9 <- dfl9 %>%
  filter(type %in% trns) %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(trns = row_number())

ggplot(sum_dfl9, aes(x = ms/3.6e+6, y = trns)) +
  geom_line(aes(group = mouse, color = light)) +
  theme_bw() +
  ylab("# Tube Transitions") +
  xlab("Hours") #looks like subordinates are performing most of their transitions during white light... 

sum_dfl9_qui <- dfl9 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl9_qui$cohort <- 9

sum_dfl9_qui_plot <- sum_dfl9_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl9_byday_qui <- dfl9 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl9_byday_qui$cohort <- 9

sum_dfl9_byday_qui_plot <- sum_dfl9_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl9_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl9_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl9_qui_plot$mouse <- as.character(sum_dfl9_qui_plot$mouse)

sum_dfl9_qui_plot_withrank <- left_join(sum_dfl9_qui_plot, followranks[followranks$cohort == 9,])

cohort9maxquiplot_byrank <- ggplot(sum_dfl9_qui_plot_withrank, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_point() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing") + geom_text(aes(label = rank),vjust = -0.5, hjust = 0.5) + ylim(12,17.5) + ggtitle("Cohort 9")

sum_dfl9_byday_qui_plot$cohort <- 9

maxqui_coh9 <- sum_dfl9_byday_qui_plot

#cohort 10
coh10 <- batchE_clean %>% filter(cohort==10)

cohtemp <- convert_ms_to_hours_and_days(coh10$ms)
coh10$day <- cohtemp$days
coh10$hours <- cohtemp$hours
coh10$dailyhours <- coh10$hours
coh10[coh10$day > 1,]$dailyhours <- coh10[coh10$day > 1,]$hours - (coh10[coh10$day > 1,]$day-1)*24
coh10$light <- ifelse(coh10$dailyhours > 12, "white","red")

l10 <- split(coh10, coh10$mouse)
l10 <- lapply(l10, make_df)
l10 <- lapply(l10, add_type)

#recording how many transitions have happened in in each light phase
dfl10 <- bind_rows(l10)
sum_dfl10_qui <- dfl10 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl10_qui$cohort <- 10

sum_dfl10_qui_plot <- sum_dfl10_qui %>%
  group_by(mouse,light) %>%
  summarize(maxqui = max(ms_diff))

sum_dfl10_byday_qui <- dfl10 %>%
  filter(type %in% trns) %>%
  filter(!day == 11) %>%
  filter(!day == 0) %>%
  group_by(mouse, day, light) %>%
  arrange(ms)%>%
  mutate(ms_diff = ms - lag(ms)) %>%
  filter(!is.na(ms_diff)) %>%
  ungroup()
sum_dfl10_byday_qui$cohort <- 10

sum_dfl10_byday_qui_plot <- sum_dfl10_byday_qui %>%
  group_by(mouse, day, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(sum_dfl10_byday_qui_plot, aes(x = as.factor(day), y = maxqui/3.6e+6)) + geom_boxjitter() + facet_wrap(~light) + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")
ggplot(sum_dfl10_qui_plot, aes(x = as.factor(light), y = maxqui/3.6e+6)) + geom_boxjitter() + theme_bw() + ylab("Maximum Quiescence in Hours") + xlab("Day in Group Housing")

sum_dfl10_byday_qui_plot$cohort <- 10

maxqui_coh10 <- sum_dfl10_byday_qui_plot 

maxquidaily <- rbind(maxqui_coh1,maxqui_coh2,maxqui_coh3,
                     maxqui_coh4,maxqui_coh5,maxqui_coh7,
                     maxqui_coh8,maxqui_coh9,maxqui_coh10)

circadiantrans_qui <- rbind(sum_dfl1_qui,sum_dfl2_qui,sum_dfl3_qui,sum_dfl4_qui,sum_dfl5_qui,sum_dfl7_qui,sum_dfl8_qui,sum_dfl9_qui,sum_dfl10_qui)

circadiantrans_byday_qui <- rbind(sum_dfl1_byday_qui,sum_dfl2_byday_qui,sum_dfl3_byday_qui,sum_dfl4_byday_qui,sum_dfl5_byday_qui,sum_dfl7_byday_qui,sum_dfl8_byday_qui,sum_dfl9_byday_qui,sum_dfl10_byday_qui)

circadiantrans_qui$mouse <- as.character(circadiantrans_qui$mouse)
plottingcircadian_qui <- left_join(circadiantrans_qui, followranks)

circadiantrans_byday_qui$mouse <- as.character(circadiantrans_byday_qui$mouse)
plottingcircadian_byday_qui <- left_join(circadiantrans_byday_qui, followranks)

plottingcircadian_qui <- plottingcircadian_qui[,c(8,10,13,15,23,24,25)]
plottingcircadian_byday_qui <- plottingcircadian_byday_qui[,c(8,10,13,15,16,23,24,25)]

colnames(plottingcircadian_qui) <- c("mouse","cohort","ms","light","ms_diff","ds","rank")
colnames(plottingcircadian_byday_qui) <- c("mouse","cohort","ms","light","day","ms_diff","ds","rank")

#keep in mind that day 1 is the day that they are introduced in the red light (so will have higher prop of red) and 
#day 11 is the day that they are removed in the white light (so will have much lower prop of red)

plottingcircadian_qui_plot <- plottingcircadian_qui %>%
  group_by(cohort, rank, light) %>%
  summarize(maxqui = max(ms_diff))

ggplot(plottingcircadian_qui_plot, aes(x = rank, y = maxqui/3.6e+6))+geom_boxjitter_noout() + ylab("Maximum Quiescence in Hours")+xlab("Social Rank from Automated Follows")+theme_bw() +theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")) +theme_single()

ggplot(plottingcircadian_qui_plot[plottingcircadian_qui_plot$maxqui/3.6e+6 < 12,], aes(x = rank, y = maxqui/3.6e+6))+geom_boxjitter_noout() +facet_wrap(~light, ncol = 2)+ ylab("Maximum Quiescence in Hours")+xlab("Social Rank from Automated Follows")+theme_bw() +theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")) +theme_single()

plottingcircadian_byday_qui_plot <- plottingcircadian_byday_qui %>%
  group_by(cohort, rank, day, light) %>%
  summarize(maxqui = max(ms_diff)) %>%
  filter(maxqui/3.6e+6 < 12)

ggplot(plottingcircadian_byday_qui_plot, aes(x = rank, y = maxqui/3.6e+6))+geom_boxjitter_noout() + facet_grid(cols = vars(light), rows = vars(day))+ ylab("Maximum Quiescence in Hours")+xlab("Social Rank from Automated Follows")+theme_bw() +theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")) +theme_single()
#if we need by day by rank by light
ggplot(plottingcircadian_byday_qui_plot, aes(x = rank, y = maxqui/3.6e+6, color = light))+geom_boxjitter_noout() +ylab("Maximum Quiescence in Hours")+xlab("Social Rank from Automated Follows")+facet_wrap(~day, ncol = 2)+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")) + theme_single()

sumstatsqui <- plottingcircadian_byday_qui %>%
  group_by(rank, light) %>%
  summarize(avg = mean(ms_diff),
            med = median(ms_diff),
            iqr = IQR(ms_diff))

library(ggplot2)
library(dplyr)
library(tidyverse)

formatted_sumstatsqui <- plottingcircadian_byday_qui %>%
  group_by(rank, light) %>%
  summarize(avg = mean(ms_diff) / 1000,
            med = median(ms_diff) / 1000,
            iqr = IQR(ms_diff) / 1000) %>%
  mutate(avg = round(avg, 2),
         med = round(med, 2),
         iqr = round(iqr, 2)) %>%
  pivot_longer(cols = avg:iqr, names_to = "stat", values_to = "value")

formatted_sumstatsqui_nonpivot <- plottingcircadian_byday_qui %>%
  group_by(rank, light) %>%
  summarize(avg = mean(ms_diff) / 1000 / 60,
            med = median(ms_diff) / 1000 / 60,
            iqr = IQR(ms_diff) / 1000 / 60) %>%
  mutate(avg = round(avg, 2),
         med = round(med, 2),
         iqr = round(iqr, 2))

# Set the order of the 'rank' column
formatted_sumstatsqui$rank <- factor(formatted_sumstatsqui$rank, levels = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta"))

# Create the table-like plot using geom_tile and geom_text, with flipped y-axis
table_plot <- ggplot(formatted_sumstatsqui, aes(x = stat, y = rank, fill = light)) +
  geom_tile(color = "gray90", fill = "white") +  # Create the tile structure
  geom_text(aes(label = value), size = 5, fontface = "bold") +  # Add the text inside tiles
  facet_wrap(~ light) +  # Separate facets for "red" and "white"
  scale_y_discrete(limits = rev(levels(formatted_sumstatsqui$rank))) +  # Flip the y-axis so alpha is on top
  theme_minimal() +
  theme(
    axis.title.x = element_blank(),  # Remove x-axis title
    axis.title.y = element_blank(),  # Remove y-axis title
    axis.text.x = element_text(size = 12, face = "bold"),  # Increase x-axis label size
    axis.text.y = element_text(size = 12, face = "bold"),  # Increase y-axis label size
    strip.text = element_text(size = 14, face = "bold"),  # Make facet labels larger and bold
    panel.grid = element_blank(),  # Remove gridlines for a clean look
    panel.background = element_rect(fill = "white", color = NA),  # Set background to white
    axis.ticks = element_blank()  # Remove axis ticks for cleaner look
  ) 
table_plot

sumstatsqui_noalpha <- plottingcircadian_byday_qui %>%
  filter(!rank == "alpha") %>%
  group_by(light) %>%
  summarize(avg = mean(ms_diff),
            med = median(ms_diff),
            iqr = IQR(ms_diff))

1089+7838.   #beta     
1278+7517    #beta     
1130+8672    #delta    
1611+9401    #delta    
1312+10284   #epsilon  
1573+9888.   #epsilon  
1108+9064    #gamma    
1509+9114.   #gamma   
1409+10376.  #zeta    
1639+7568.   #zeta    

quinolight <- glmer(maxqui~as.factor(rank)*day+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log"))
summary(quinolight)

quinolight <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log"))
summary(quinolight)
#rank and day and light significantly affects max qui

quinolight1 <- glmer(maxqui~as.factor(rank)+light+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log"))
quinolight2 <- glmer(maxqui~as.factor(rank)+day+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log"))

#investigating the value of day
anova(quinolight,quinolight1)

#investigating the value of light
anova(quinolight,quinolight2)

ggplot(plottingcircadian_byday_qui_plot, aes(x = day, y = maxqui/3.6e+6)) + geom_point() + geom_smooth(method = "lm")
#slight increase in max qui with each day in housing setup

#seeing if beta mice have significantly different max qui than other ranks
plottingcircadian_qui_beta <- plottingcircadian_byday_qui_plot
plottingcircadian_qui_beta$rank <- relevel(as.factor(plottingcircadian_qui_beta$rank), ref = "beta")

quinolight_beta <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_qui_beta, family = Gamma(link = "log"))
summary(quinolight_beta)
#beta approaches significant difference from zeta (p = 0.08.), significantly different from alpha

#gamma mice
plottingcircadian_qui_gamma <- plottingcircadian_byday_qui_plot
plottingcircadian_qui_gamma$rank <- relevel(as.factor(plottingcircadian_qui_gamma$rank), ref = "gamma")

quinolight_gamma <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_qui_gamma, family = Gamma(link = "log"))
summary(quinolight_gamma)
#only sig difference is alpha

#delta mice
plottingcircadian_qui_delta <- plottingcircadian_byday_qui_plot
plottingcircadian_qui_delta$rank <- relevel(as.factor(plottingcircadian_qui_delta$rank), ref = "delta")

quinolight_delta <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_qui_delta, family = Gamma(link = "log"))
summary(quinolight_delta)
#only sig difference is alpha

#epsilon mice
plottingcircadian_qui_epsilon <- plottingcircadian_byday_qui_plot
plottingcircadian_qui_epsilon$rank <- relevel(as.factor(plottingcircadian_qui_epsilon$rank), ref = "epsilon")

quinolight_epsilon <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_qui_epsilon, family = Gamma(link = "log"))
summary(quinolight_epsilon)
#only sig difference is alpha

#zeta mice
plottingcircadian_qui_zeta <- plottingcircadian_byday_qui_plot
plottingcircadian_qui_zeta$rank <- relevel(as.factor(plottingcircadian_qui_zeta$rank), ref = "zeta")

quinolight_zeta <- glmer(maxqui~as.factor(rank)+day+light+(1|cohort), data = plottingcircadian_qui_zeta, family = Gamma(link = "log"))
summary(quinolight_zeta)
#only sig difference is alpha and approach sig beta


anova(glmer(maxqui~as.factor(rank)*day+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log")),
      glmer(maxqui~as.factor(rank)+day+(1|cohort), data = plottingcircadian_byday_qui_plot, family = Gamma(link = "log")))

step(lm(maxqui~as.factor(rank)*day, data = plottingcircadian_byday_qui_plot))
#best model does not include the interaction term 

ggplot(plottingcircadian_byday_qui_plot, aes(x = day, y = maxqui/3.6e+6)) + geom_point() + geom_smooth(method = "lm")

plottingcircadian_byday_qui_plot_nofirstlast <- plottingcircadian_byday_qui_plot

ggplot(plottingcircadian_byday_qui_plot_nofirstlast, aes(x = rank, y = maxqui/3.6e+6, color = light))+geom_boxjitter() + ylab("Maximum Quiescence in Hours")+xlab("Social Rank from Automated Follows")+facet_wrap(~day, ncol = 3)+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta"))
ggplot(plottingcircadian_byday_qui_plot_nofirstlast[plottingcircadian_byday_qui_plot_nofirstlast$light == "red",], aes(x = day, y = maxqui/3.6e+6)) + geom_point() + geom_smooth(method = "lm") + ylab("Maximum Quiescence in Red Light Hours") + xlab("Day")

plottingcircadian_qui_plot_ds <- left_join(plottingcircadian_qui_plot, followranks)
redlightquiall <- ggplot(plottingcircadian_qui_plot_ds[plottingcircadian_qui_plot_ds$light == "red",], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point() + geom_smooth(method = "lm") + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,23)
whitelightquiall <- ggplot(plottingcircadian_qui_plot_ds[plottingcircadian_qui_plot_ds$light == "white",], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point() + geom_smooth(method = "lm") + ylab("Maximum Quiescence in White Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ ylim(0,23)
ggarrange(redlightquiall,whitelightquiall)

plottingcircadian_byday_qui_plot_nofirstlast_ds <- left_join(plottingcircadian_byday_qui_plot_nofirstlast, followranks)
redlightquiall <- ggplot(plottingcircadian_byday_qui_plot_nofirstlast_ds[plottingcircadian_byday_qui_plot_nofirstlast_ds$light == "red",], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 2) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,23)
whitelightquiall <- ggplot(plottingcircadian_byday_qui_plot_nofirstlast_ds[plottingcircadian_byday_qui_plot_nofirstlast_ds$light == "white",], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 2) + ylab("Maximum Quiescence in White Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20))+ ylim(0,23)
ggarrange(redlightquiall,whitelightquiall)

plottingcircadian_byday_qui_plot_ds <- left_join(plottingcircadian_byday_qui_plot, followranks)
redlightquiall_day1 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 1,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 1")
redlightquiall_day2 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 2,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 2")
redlightquiall_day3 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 3,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 3")
redlightquiall_day4 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 4,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 4")
redlightquiall_day5 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 5,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 5")
redlightquiall_day6 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 6,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 6")
redlightquiall_day7 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 7,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 7")
redlightquiall_day8 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 8,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 8")
redlightquiall_day9 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 9,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 9")
redlightquiall_day10 <- ggplot(plottingcircadian_byday_qui_plot_ds[plottingcircadian_byday_qui_plot_ds$light == "red" & plottingcircadian_byday_qui_plot_ds$day == 10,], aes(x = follow_ds, y = maxqui/3.6e+6)) + geom_point(color = "lightgrey") + geom_smooth(aes(group = day), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 1) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,10) + ggtitle("Day 10")
ggarrange(redlightquiall_day1,redlightquiall_day2,redlightquiall_day3,redlightquiall_day4,redlightquiall_day5,redlightquiall_day6,redlightquiall_day7,redlightquiall_day8,redlightquiall_day9,redlightquiall_day10, ncol = 5, nrow = 2)

plottingcircadian_byday_qui_plot_ds_nolast_red <- plottingcircadian_byday_qui_plot_ds %>%
  filter(!day == 11) %>%
  filter(light == "red")

ggplot(plottingcircadian_byday_qui_plot_ds_nolast_red[plottingcircadian_byday_qui_plot_ds_nolast_red$light == "red",], aes(x = follow_ds, y = maxqui/3.6e+6)) + facet_wrap(~day, ncol = 5)+ geom_point(color = "lightgrey") + geom_smooth(aes(group = cohort), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 2) + ylab("Maximum Quiescence in Red Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,6)

ggplot(plottingcircadian_byday_qui_plot_ds_nolast_red[plottingcircadian_byday_qui_plot_ds_nolast_red$light == "red",], aes(x = as.factor(day), y = maxqui/3.6e+6))+ geom_boxjitter()+ ylab("Maximum Quiescence in Red Light Hours") + xlab("Day")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,7.5)


anova(lmer(maxqui~follow_ds*day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red),
      lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red))

anova(lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red),
      lmer(maxqui~day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red))

anova(lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red),
      lmer(maxqui~follow_ds+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nolast_red))

ggplot(plottingcircadian_byday_qui_plot_ds_nofirstlast_white[plottingcircadian_byday_qui_plot_ds_nofirstlast_white$light == "white",], aes(x = follow_ds, y = maxqui/3.6e+6)) + facet_wrap(~day, ncol = 5)+ geom_point(color = "lightgrey") + geom_smooth(aes(group = cohort), method = "lm",color = "lightgrey", se = FALSE) +
  geom_smooth(method = "lm", color = "red", se = FALSE, size = 2) + ylab("Maximum Quiescence in White Light Hours") + xlab("David's Score as Determined by Automated Follows")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,23)

ggplot(plottingcircadian_byday_qui_plot_ds_nofirstlast_white[plottingcircadian_byday_qui_plot_ds_nofirstlast_white$light == "white",], aes(x = as.factor(day), y = maxqui/3.6e+6))+ geom_boxjitter()+ ylab("Maximum Quiescence in White Light Hours") + xlab("Day")+theme_bw()+theme(axis.text.x=element_text(size=15),axis.text.y = element_text(size=15), axis.title.x = element_text(size = 20),axis.title.y = element_text(size = 20)) + ylim(0,23)

plottingcircadian_byday_qui_plot_ds_nofirstlast_white <- plottingcircadian_byday_qui_plot_ds %>%
  filter(light == "white")

anova(lmer(maxqui~follow_ds*day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white),
      lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white))

anova(lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white),
      lmer(maxqui~day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white))

anova(lmer(maxqui~follow_ds+day+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white),
      lmer(maxqui~follow_ds+(1|cohort), data = plottingcircadian_byday_qui_plot_ds_nofirstlast_white))
#include david's core and day for best model fit
