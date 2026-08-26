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

source("C:/Users/basso/Desktop/stable_rfid/reference_files/geom_boxjitter.R", echo=TRUE)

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

plot(batchE_clean_nine$ms) #looks better 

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

# get vectors of tube transitions per mouse
l1 <- split(coh1, coh1$mouse)
l1 <- lapply(l1, make_df)
l1 <- lapply(l1, add_type)
unlist(lapply(l1, function(x) sum(is.na(x$type)))) #
lapply(l1, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans, ~ get_pairs_df(l1, tt = .x, win = 250), .id = "tubetrans")
out  

cohort1out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save1 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

compete::ds(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[1]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[1]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[1]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh1 <- glicko(glick.df, history=T, cval=2)
glcoh1$ratings$cohort <- 1
glcoh1 <- glcoh1$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 1)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi_fight <- compete::isi13(compete::get_wl_matrix(chdfall))
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

wlmat <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
isi <- compete::isi13(compete::get_wl_matrix(out[c(5,4)]))
isisave1 <- isi
coh1matplot <- matrixplot_newest1(wlmat, mylevs=isi$best_order)
coh1matplot_i <- matrixplot0_newer(wlmat, mylevs=isi$best_order)
coh1matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi_fight$best_order)
coh1matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi_fight$best_order)

dc_fight[[1]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[1]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[1]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh1_fight <- glicko(glick.df, history=T, cval=2)
glcoh1_fight$ratings$cohort <- 1
glcoh1_fight<- glcoh1_fight$ratings

library(ggpubr)
ggarrange(coh1matplot,coh1matplot_fight)

follow_mat_coh1 <- follow_mat_coh
fight_mat_coh1 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[1]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[1]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh)) 

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[1]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[1]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[1]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[1]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1, y = 4, label = eq) + ggtitle("Cohort 1 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings <- data.frame(follow_mat_vec)
followrankings$mouse <- rownames(followrankings)
followrankings$cohort <- 1
followrankings <- followrankings[order(-follow_mat_vec),]
followrankings$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings) <- c(1,2,3,4,5,6)


followrankings_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings_nonnnorm$mouse <- rownames(followrankings_nonnnorm)
followrankings_nonnnorm$cohort <- 1
followrankings_nonnnorm <- followrankings_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings_nonnnorm) <- c(1,2,3,4,5,6)

# cohort 2
coh2 <- batchA_clean %>% filter(cohort==2)

# get vectors of tube transitions per mouse
l2 <- split(coh2, coh2$mouse)
l2 <- lapply(l2, make_df)
l2 <- lapply(l2, add_type)
unlist(lapply(l2, function(x) sum(is.na(x$type)))) #
lapply(l2, function(x) table(x$type))  

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans2, ~ get_pairs_df(l2, tt = .x, win = 250), .id = "tubetrans")
out  

cohort2out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save2 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))


compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

compete::ds(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[2]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[2]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[2]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))


library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh2 <- glicko(glick.df, history=T, cval=2)
glcoh2$ratings$cohort <- 2
glcoh2 <- glcoh2$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 2)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave2 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[2]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[2]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[2]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh2_fight <- glicko(glick.df, history=T, cval=2)
glcoh2_fight$ratings$cohort <- 2
glcoh2_fight<- glcoh2_fight$ratings

coh2matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh2matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh2matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh2matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh2 <- follow_mat_coh
fight_mat_coh2 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[2]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[2]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh))

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[2]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[2]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[2]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[2]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4.5, label = eq) + ggtitle("Cohort 2 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings2 <- data.frame(follow_mat_vec)
followrankings2$mouse <- rownames(followrankings2)
followrankings2$cohort <- 2
followrankings2 <- followrankings2[order(-follow_mat_vec),]
followrankings2$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings2) <- c(1,2,3,4,5,6)

followrankings2_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings2_nonnnorm$mouse <- rownames(followrankings2_nonnnorm)
followrankings2_nonnnorm$cohort <- 2
followrankings2_nonnnorm <- followrankings2_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings2_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings2_nonnnorm) <- c(1,2,3,4,5,6)

# cohort 3
coh3 <- batchB_clean %>% filter(cohort==3)

# get vectors of tube transitions per mouse
l3 <- split(coh3, coh3$mouse)
l3 <- lapply(l3, make_df)
l3 <- lapply(l3, add_type)
unlist(lapply(l3, function(x) sum(is.na(x$type)))) #
lapply(l3, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans, ~ get_pairs_df(l3, tt = .x, win = 250), .id = "tubetrans")
out  

cohort3out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')

save3 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[3]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[3]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[3]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh3 <- glicko(glick.df, history=T, cval=2)
glcoh3$ratings$cohort <- 3
glcoh3 <- glcoh3$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 3)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave3 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[3]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[3]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[3]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh3_fight <- glicko(glick.df, history=T, cval=2)
glcoh3_fight$ratings$cohort <- 3
glcoh3_fight<- glcoh3_fight$ratings

coh3matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh3matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh3matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh3matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh3 <- follow_mat_coh
fight_mat_coh3 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[3]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[3]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh)) 

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[3]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[3]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[3]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[3]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4.25, label = eq) + ggtitle("Cohort 3 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings3 <- data.frame(follow_mat_vec)
followrankings3$mouse <- rownames(followrankings3)
followrankings3$cohort <- 3
followrankings3 <- followrankings3[order(-follow_mat_vec),]
followrankings3$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings3) <- c(1,2,3,4,5,6)

followrankings3_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings3_nonnnorm$mouse <- rownames(followrankings3_nonnnorm)
followrankings3_nonnnorm$cohort <- 3
followrankings3_nonnnorm <- followrankings3_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings3_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings3_nonnnorm) <- c(1,2,3,4,5,6)

coh4 <- batchB_clean %>% filter(cohort==4)

# get vectors of tube transitions per mouse
l4 <- split(coh4, coh4$mouse)
l4 <- lapply(l4, make_df)
l4 <- lapply(l4, add_type)
unlist(lapply(l4, function(x) sum(is.na(x$type)))) #
lapply(l4, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans2, ~ get_pairs_df(l4, tt = .x, win = 250), .id = "tubetrans")
out  

cohort4out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save4 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[4]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[4]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[4]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))


library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh4 <- glicko(glick.df, history=T, cval=2)
glcoh4$ratings$cohort <- 4
glcoh4 <- glcoh4$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 4)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave4 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[4]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[4]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[4]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh4_fight <- glicko(glick.df, history=T, cval=2)
glcoh4_fight$ratings$cohort <- 4
glcoh4_fight<- glcoh4_fight$ratings

coh4matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh4matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh4matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh4matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh4 <- follow_mat_coh
fight_mat_coh4 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[4]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[4]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh)) 

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[4]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[4]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[4]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[4]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4.25, label = eq) + ggtitle("Cohort 4 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings4 <- data.frame(follow_mat_vec)
followrankings4$mouse <- rownames(followrankings4)
followrankings4$cohort <- 4
followrankings4 <- followrankings4[order(-follow_mat_vec),]
followrankings4$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings4) <- c(1,2,3,4,5,6)

followrankings4_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings4_nonnnorm$mouse <- rownames(followrankings4_nonnnorm)
followrankings4_nonnnorm$cohort <- 4
followrankings4_nonnnorm <- followrankings4_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings4_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings4_nonnnorm) <- c(1,2,3,4,5,6)


# cohort 5
coh5 <- batchC_clean %>% filter(cohort==5)

# get vectors of tube transitions per mouse
l5 <- split(coh5, coh5$mouse)
l5 <- lapply(l5, make_df)
l5 <- lapply(l5, add_type)
unlist(lapply(l5, function(x) sum(is.na(x$type)))) #
lapply(l5, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans, ~ get_pairs_df(l5, tt = .x, win = 250), .id = "tubetrans")
out  

cohort5out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save5 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[5]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[5]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[5]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh5 <- glicko(glick.df, history=T, cval=2)
glcoh5$ratings$cohort <- 5
glcoh5<- glcoh5$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 5)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave5 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[5]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[5]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[5]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh5_fight <- glicko(glick.df, history=T, cval=2)
glcoh5_fight$ratings$cohort <- 5
glcoh5_fight<- glcoh5_fight$ratings

coh5matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh5matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh5matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh5matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh5 <- follow_mat_coh
fight_mat_coh5 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[5]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[5]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh))

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[5]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[5]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[5]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[5]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4.25, label = eq) + ggtitle("Cohort 5 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()


followrankings5 <- data.frame(follow_mat_vec)
followrankings5$mouse <- rownames(followrankings5)
followrankings5$cohort <- 5
followrankings5 <- followrankings5[order(-follow_mat_vec),]
followrankings5$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings5) <- c(1,2,3,4,5,6)

followrankings5_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings5_nonnnorm$mouse <- rownames(followrankings5_nonnnorm)
followrankings5_nonnnorm$cohort <- 5
followrankings5_nonnnorm <- followrankings5_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings5_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings5_nonnnorm) <- c(1,2,3,4,5,6)

# cohort 7
coh7 <- batchD_clean %>% filter(cohort==7)

# get vectors of tube transitions per mouse
l7 <- split(coh7, coh7$mouse)
l7 <- lapply(l7, make_df)
l7 <- lapply(l7, add_type)
unlist(lapply(l7, function(x) sum(is.na(x$type)))) #
lapply(l7, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans, ~ get_pairs_df(l7, tt = .x, win = 250), .id = "tubetrans")
out  

cohort7out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save7 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[7]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[7]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[7]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh7 <- glicko(glick.df, history=T, cval=2)
glcoh7$ratings$cohort <- 7
glcoh7<- glcoh7$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 7)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave7 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[7]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[7]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[7]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh7_fight <- glicko(glick.df, history=T, cval=2)
glcoh7_fight$ratings$cohort <- 7
glcoh7_fight<- glcoh7_fight$ratings

coh7matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh7matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh7matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh7matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh7 <- follow_mat_coh
fight_mat_coh7 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[7]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[7]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh)) 

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[7]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[7]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[7]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[7]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4.5, label = eq) + ggtitle("Cohort 7 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings7 <- data.frame(follow_mat_vec)
followrankings7$mouse <- rownames(followrankings7)
followrankings7$cohort <- 7
followrankings7 <- followrankings7[order(-follow_mat_vec),]
followrankings7$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings7) <- c(1,2,3,4,5,6)

followrankings7_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings7_nonnnorm$mouse <- rownames(followrankings7_nonnnorm)
followrankings7_nonnnorm$cohort <- 7
followrankings7_nonnnorm <- followrankings7_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings7_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings7_nonnnorm) <- c(1,2,3,4,5,6)

# cohort 8
coh8 <- batchD_clean %>% filter(cohort==8)

# get vectors of tube transitions per mouse
l8 <- split(coh8, coh8$mouse)
l8 <- lapply(l8, make_df)
l8 <- lapply(l8, add_type)
unlist(lapply(l8, function(x) sum(is.na(x$type)))) #
lapply(l8, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans2, ~ get_pairs_df(l8, tt = .x, win = 250), .id = "tubetrans")
out 

cohort8out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save8 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

compete::ds(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[8]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[8]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[8]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh8 <- glicko(glick.df, history=T, cval=2)
glcoh8$ratings$cohort <- 8
glcoh8<- glcoh8$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 8)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave8 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[8]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[8]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[8]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh8_fight <- glicko(glick.df, history=T, cval=2)
glcoh8_fight$ratings$cohort <- 8
glcoh8_fight<- glcoh8_fight$ratings

coh8matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh8matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh8matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh8matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh8 <- follow_mat_coh
fight_mat_coh8 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[8]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[8]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh))

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[8]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[8]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[8]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[8]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.5, y = 4, label = eq) + ggtitle("Cohort 8 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()

followrankings8 <- data.frame(follow_mat_vec)
followrankings8$mouse <- rownames(followrankings8)
followrankings8$cohort <- 8
followrankings8 <- followrankings8[order(-follow_mat_vec),]
followrankings8$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings8) <- c(1,2,3,4,5,6)

followrankings8_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings8_nonnnorm$mouse <- rownames(followrankings8_nonnnorm)
followrankings8_nonnnorm$cohort <- 8
followrankings8_nonnnorm <- followrankings8_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings8_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings8_nonnnorm) <- c(1,2,3,4,5,6)


# cohort 9
coh9 <- batchE_clean %>% filter(cohort==9)

# get vectors of tube transitions per mouse
l9 <- split(coh9, coh9$mouse)
l9 <- lapply(l9, make_df)
l9 <- lapply(l9, add_type)
unlist(lapply(l9, function(x) sum(is.na(x$type)))) #
lapply(l9, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans, ~ get_pairs_df(l9, tt = .x, win = 250), .id = "tubetrans")
out  

cohort9out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save9 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

compete::ds(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[9]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[9]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[9]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh9 <- glicko(glick.df, history=T, cval=2)
glcoh9$ratings$cohort <- 9
glcoh9<- glcoh9$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 9)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave9 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[9]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[9]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[9]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh9_fight <- glicko(glick.df, history=T, cval=2)
glcoh9_fight$ratings$cohort <- 9
glcoh9_fight<- glcoh9_fight$ratings

coh9matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh9matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh9matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh9matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh9 <- follow_mat_coh
fight_mat_coh9 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[9]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[9]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh)) 

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[9]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[9]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[9]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[9]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.75, y = 4, label = eq) + ggtitle("Cohort 9 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()


followrankings9 <- data.frame(follow_mat_vec)
followrankings9$mouse <- rownames(followrankings9)
followrankings9$cohort <- 9
followrankings9 <- followrankings9[order(-follow_mat_vec),]
followrankings9$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings9) <- c(1,2,3,4,5,6)

followrankings9_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings9_nonnnorm$mouse <- rownames(followrankings9_nonnnorm)
followrankings9_nonnnorm$cohort <- 9
followrankings9_nonnnorm <- followrankings9_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings9_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings9_nonnnorm) <- c(1,2,3,4,5,6)


# cohort 10
coh10 <- batchE_clean %>% filter(cohort==10)

# get vectors of tube transitions per mouse
l10 <- split(coh10, coh10$mouse)
l10 <- lapply(l10, make_df)
l10 <- lapply(l10, add_type)
unlist(lapply(l10, function(x) sum(is.na(x$type)))) #
lapply(l10, function(x) table(x$type))  # 

# get pairs of tube transitions within a window
out <- map_dfr(tubetrans2, ~ get_pairs_df(l10, tt = .x, win = 250), .id = "tubetrans")
out  

cohort10out <- out

colnames(out) <- c("tubetrans","value1","value2","Recipient","Actor")

# hierarchy dynamics
follow_mat_coh <- compete::org_matrix(compete::get_wl_matrix(out[c(5,4)]),method='ds')
save10 <- compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))

compete::get_di_matrix(compete::isi13(compete::org_matrix(compete::get_wl_matrix(out[c(5,4)])))$best_matrix)

compete::devries(compete::get_wl_matrix(out[c(5,4)]))

compete::ttri_test(compete::get_wl_matrix(out[c(5,4)]))

compete::ds(compete::get_wl_matrix(out[c(5,4)]))

#directional consistency
#coh10_all11_0.5s <- compete::dc_test(compete::get_wl_matrix(out[c(5,4)]))

dc_follow[[10]] <- dci(compete::get_wl_matrix(out[c(5,4)]))
dc_phi_follow[[10]] <- phi(dci(compete::get_wl_matrix(out[c(5,4)])))
dc_follow_allinfo[[10]] <- dc_test(compete::get_wl_matrix(out[c(5,4)]))

library(PlayerRatings)
outord <- out[order(out$value1),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(6,5,4,7)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh10 <- glicko(glick.df, history=T, cval=2)
glcoh10$ratings$cohort <- 10
glcoh10<- glcoh10$ratings

fightdata <- read.csv("reference_files/WL_data.csv")

obs_dom_coh <- fightdata %>%
  filter(cohort == 10)

chdfall <- data.frame(winner=obs_dom_coh[,3],loser = obs_dom_coh[,4])
colnames(chdfall) <- c("Actor", "Recipient")
isi <- compete::isi13(compete::get_wl_matrix(chdfall))
isisave10 <- isi
fight_mat_coh <- compete::org_matrix(compete::get_wl_matrix(chdfall), method = 'ds')

dc_fight[[10]] <- dci(compete::get_wl_matrix(chdfall))
dc_phi_fight[[10]] <- phi(compete::get_wl_matrix(chdfall))
dc_fight_allinfo[[10]] <- dc_test(compete::get_wl_matrix(chdfall))

library(PlayerRatings)
outord <- obs_dom_coh[order(obs_dom_coh$ts),] #ensure in time order
outord$event <- 1:nrow(outord)
outord$score <- 1

glick.df <- outord[, c(7,3,4,5)] #need event, actor, recipient, score
colnames(glick.df) <- c("event","actor","recipient","score")
glcoh10_fight <- glicko(glick.df, history=T, cval=2)
glcoh10_fight$ratings$cohort <- 10
glcoh10_fight<- glcoh10_fight$ratings

coh10matplot <- matrixplot_newest1(follow_mat_coh, mylevs=isi$best_order)
coh10matplot_i <- matrixplot0_newer(follow_mat_coh, mylevs=isi$best_order)
coh10matplot_fight <- matrixplot_newest2(fight_mat_coh, mylevs=isi$best_order)
coh10matplot_fight_i <- matrixplot0_newer(fight_mat_coh, mylevs=isi$best_order)

follow_mat_coh10 <- follow_mat_coh
fight_mat_coh10 <- fight_mat_coh

print(follow_mat_coh)

print(fight_mat_coh)

sums_follow <- rowSums(follow_mat_coh)
despotism_follow <- as.numeric(sums_follow[1]/sum(sums_follow))
despscore_follow[[10]] <- despotism_follow

sums_fight <- rowSums(fight_mat_coh)
despotism_fight <- as.numeric(sums_fight[1]/sum(sums_fight))
despscore_fight[[10]] <- despotism_fight

#rank correlation
print(cor.test(1:6,match(rownames(fight_mat_coh),rownames(follow_mat_coh)),method='s'))

#making the order of both matrices the same
levs1 <- isi$best_order
follow_mat_coh <- follow_mat_coh[levs1,levs1]
fight_mat_coh <- fight_mat_coh[levs1,levs1]

print(vegan::mantel(follow_mat_coh,fight_mat_coh))

#matrix correlation
print(cor.test(follow_mat_coh, fight_mat_coh))

follow_mat_vec <- compete::ds(follow_mat_coh, norm=T)
follow_mat_vecs[[10]] <- follow_mat_vec
fight_mat_vec <- compete::ds(fight_mat_coh, norm=T)
fight_mat_vecs[[10]] <- fight_mat_vec

nonnorm_follow_mat_vec <- compete::ds(follow_mat_coh, norm=F)
nonnorm_follow_mat_vecs[[10]] <- nonnorm_follow_mat_vec
nonnorm_fight_mat_vec <- compete::ds(fight_mat_coh, norm=F)
nonnorm_fight_mat_vecs[[10]] <- nonnorm_fight_mat_vec

print(cor.test(follow_mat_vec, fight_mat_vec))

davidscores <- as.data.frame(cbind(fight_mat_vec, follow_mat_vec))

reg<-lm(follow_mat_vec ~ fight_mat_vec, data = davidscores)
r2 = format(summary(reg)$r.squared, digits = 3)

eq = paste0("y = ", round(reg$coefficients[2],1), "*x + ", round(reg$coefficients[1],1), ", r2 = ", r2)

ggplot(davidscores, aes(x = fight_mat_vec, y = follow_mat_vec)) + geom_point(size = 3) + geom_abline(intercept = reg$coefficients[1], slope = reg$coefficients[2])+ geom_text(x = 1.2, y = 4, label = eq) + ggtitle("Cohort 10 (250ms)") + xlab("Dominance Observation David Score") + ylab("Automated Follow Counts David Score") + theme_bw()


followrankings10 <- data.frame(follow_mat_vec)
followrankings10$mouse <- rownames(followrankings10)
followrankings10$cohort <- 10
followrankings10 <- followrankings10[order(-follow_mat_vec),]
followrankings10$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings10) <- c(1,2,3,4,5,6)

followrankings10_nonnnorm <- data.frame(nonnorm_follow_mat_vec)
followrankings10_nonnnorm$mouse <- rownames(followrankings10_nonnnorm)
followrankings10_nonnnorm$cohort <- 10
followrankings10_nonnnorm <- followrankings10_nonnnorm[order(-nonnorm_follow_mat_vec),]
followrankings10_nonnnorm$rank <- c("alpha","beta","gamma","delta","epsilon","zeta")
rownames(followrankings10_nonnnorm) <- c(1,2,3,4,5,6)

followranks <- rbind(followrankings,followrankings2,followrankings3,followrankings4,followrankings5,followrankings7,
                     followrankings8,followrankings9,followrankings10)

followranks_nonnorm <- rbind(followrankings_nonnnorm,followrankings2_nonnnorm,followrankings3_nonnnorm,followrankings4_nonnnorm,followrankings5_nonnnorm,followrankings7_nonnnorm,
                             followrankings8_nonnnorm,followrankings9_nonnnorm,followrankings10_nonnnorm)


nonnorm_fight_mat_vecs_ranks <- bind_rows(nonnorm_fight_mat_vecs, .id = "cohort")
nonnorm_follow_mat_vecs_ranks <- bind_rows(nonnorm_follow_mat_vecs, .id = "cohort")

nonnorm_fight_mat_vecs_ranks_result_df <- data.frame(matrix(ncol = 6, nrow = nrow(nonnorm_fight_mat_vecs_ranks)))
colnames(nonnorm_fight_mat_vecs_ranks_result_df) <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
nonnorm_fight_mat_vecs_ranks <- nonnorm_fight_mat_vecs_ranks[,2:9]

# Loop over each row of the dataframe
for (i in 1:nrow(nonnorm_fight_mat_vecs_ranks)) {
  # Get the current row, ignoring NA values
  row_values <- nonnorm_fight_mat_vecs_ranks[i, ]
  row_values <- row_values[!is.na(row_values)]
  
  # Sort values in descending order
  sorted_vals <- sort(as.numeric(row_values), decreasing = TRUE)
  
  # Assign the sorted values to the result dataframe
  nonnorm_fight_mat_vecs_ranks_result_df[i, ] <- c(sorted_vals[-length(sorted_vals)], sorted_vals[length(sorted_vals)])
}

nonnorm_fight_mat_vecs_ranks_result_df$cohort <- c(1,2,3,4,5,7,8,9,10)

long_nonnorm_fight_mat_vecs_ranks_result_df <- pivot_longer(
  nonnorm_fight_mat_vecs_ranks_result_df,
  cols = c(1:6),     # Pivot all columns
  names_to = "rank",       # New column name for the rank
  values_to = "ds"         # New column name for the values
)

ggplot(long_nonnorm_fight_mat_vecs_ranks_result_df, aes(x = rank, y = ds)) + geom_boxjitter_noout() + 
  scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta"))+ 
  ylab("David's Score") + xlab("Observer Coded Social Rank") + theme_single()

nonnorm_follow_mat_vecs_ranks_result_df <- data.frame(matrix(ncol = 6, nrow = nrow(nonnorm_follow_mat_vecs_ranks)))
colnames(nonnorm_follow_mat_vecs_ranks_result_df) <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")
nonnorm_follow_mat_vecs_ranks <- nonnorm_follow_mat_vecs_ranks[,2:9]

# Loop over each row of the dataframe
for (i in 1:nrow(nonnorm_follow_mat_vecs_ranks)) {
  # Get the current row, ignoring NA values
  row_values <- nonnorm_follow_mat_vecs_ranks[i, ]
  row_values <- row_values[!is.na(row_values)]
  
  # Sort values in descending order
  sorted_vals <- sort(as.numeric(row_values), decreasing = TRUE)
  
  # Assign the sorted values to the result dataframe
  nonnorm_follow_mat_vecs_ranks_result_df[i, ] <- c(sorted_vals[-length(sorted_vals)], sorted_vals[length(sorted_vals)])
}

nonnorm_follow_mat_vecs_ranks_result_df$cohort <- c(1,2,3,4,5,7,8,9,10)

long_nonnorm_follow_mat_vecs_ranks_result_df <- pivot_longer(
  nonnorm_follow_mat_vecs_ranks_result_df,
  cols = c(1:6),     # Pivot all columns
  names_to = "rank",       # New column name for the rank
  values_to = "ds"         # New column name for the values
)

ggplot(long_nonnorm_follow_mat_vecs_ranks_result_df, aes(x = rank, y = ds)) + geom_boxjitter_noout() + 
  scale_x_discrete(limits = c("alpha", "beta", "gamma", "delta", "epsilon", "zeta"))+ 
  ylab("David's Score") + xlab("Automated Follow Social Rank") + theme_single()


library(gridExtra)
grid.arrange(coh1matplot, coh2matplot, coh3matplot, coh4matplot, coh5matplot, coh7matplot, coh8matplot, coh9matplot, coh10matplot, ncol = 3, nrow = 3)
grid.arrange(coh1matplot_i, coh2matplot_i, coh3matplot_i, coh4matplot_i, coh5matplot_i, coh7matplot_i, coh8matplot_i, coh9matplot_i, coh10matplot_i, ncol = 3, nrow = 3)
grid.arrange(coh1matplot_fight, coh2matplot_fight, coh3matplot_fight, coh4matplot_fight, coh5matplot_fight, coh7matplot_fight, coh8matplot_fight, coh9matplot_fight, coh10matplot_fight, ncol = 3, nrow = 3)
grid.arrange(coh1matplot_fight_i, coh2matplot_fight_i, coh3matplot_fight_i, coh4matplot_fight_i, coh5matplot_fight_i, coh7matplot_fight_i, coh8matplot_fight_i, coh9matplot_fight_i, coh10matplot_fight_i, ncol = 3, nrow = 3)

colnames(followranks) <- c("follow_ds","mouse","cohort","rank")
rownames(followranks) <- c(1:nrow(followranks))

colnames(followranks_nonnorm) <- c("follow_ds","mouse","cohort","rank")
rownames(followranks_nonnorm) <- c(1:nrow(followranks_nonnorm))

fightrank <- bind_rows(fight_mat_vecs, .id = "cohort")
fightrank$cohort <- as.numeric(fightrank$cohort)
fightrank$cohort <- ifelse(fightrank$cohort > 5, fightrank$cohort+1, fightrank$cohort)
fightranks <- fightrank %>%
  pivot_longer(cols = 2:9, names_to = "mouse") %>%
  filter(!is.na(value))

fightranks_list <- split(fightranks, f = fightranks$cohort)   

ranks <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")

# Function to sort and add rank
sort_and_add_rank <- function(df) {
  df %>%
    arrange(desc(value)) %>%
    mutate(rank = ranks)
}

# Apply the function to each tibble in the list
sorted_list <- lapply(fightranks_list, sort_and_add_rank)

fightranks <- bind_rows(sorted_list)

colnames(fightranks) <- c("cohort","mouse","fight_ds","fightrank")

fightranks <- data.frame(fightranks)


fightrank_nonnorm <- bind_rows(nonnorm_fight_mat_vecs, .id = "cohort")
fightrank_nonnorm$cohort <- as.numeric(fightrank_nonnorm$cohort)
fightrank_nonnorm$cohort <- ifelse(fightrank_nonnorm$cohort > 5, fightrank_nonnorm$cohort+1, fightrank_nonnorm$cohort)
fightranks_nonnorm <- fightrank_nonnorm %>%
  pivot_longer(cols = 2:9, names_to = "mouse") %>%
  filter(!is.na(value))

fightranks_list_nonnorm <- split(fightranks_nonnorm, f = fightranks_nonnorm$cohort)   

ranks <- c("alpha", "beta", "gamma", "delta", "epsilon", "zeta")

# Function to sort and add rank
sort_and_add_rank <- function(df) {
  df %>%
    arrange(desc(value)) %>%
    mutate(rank = ranks)
}

# Apply the function to each tibble in the list
sorted_list_nonnorm <- lapply(fightranks_list_nonnorm, sort_and_add_rank)

fightranks_nonnorm <- bind_rows(sorted_list_nonnorm)

colnames(fightranks_nonnorm) <- c("cohort","mouse","fight_ds","fightrank")

fightranks_nonnorm <- data.frame(fightranks_nonnorm)


#plotting dc values for all cohorts 
dc_follow_df <- do.call(rbind, lapply(seq_along(dc_follow), function(i) {
  value <- dc_follow[[i]]
  data.frame(cohort = i, value = ifelse(is.null(value), NA, value))
}))

colnames(dc_follow_df) <- c("cohort","follow_dc")

dc_fight_df <- do.call(rbind, lapply(seq_along(dc_fight), function(i) {
  value <- dc_fight[[i]]
  data.frame(cohort = i, value = ifelse(is.null(value), NA, value))
}))

colnames(dc_fight_df) <- c("cohort","fight_dc")

dc_df <- left_join(dc_follow_df,dc_fight_df)
dc_df <- dc_df %>% 
  filter(!is.na(follow_dc))

dc_df_long <- pivot_longer(dc_df,cols = c(2:3),
                           names_to = "type", 
                           values_to = "dc")



ggplot(dc_df_long, aes(x = type, y = dc)) + geom_boxjitter_noout() + 
  ylab("Direcitonal Consistency") + xlab("Method of Calculation") + theme_bw() +
  scale_x_discrete(labels = c("fight_dc" = "Observed", "follow_dc" = "Automated")) + scale_y_continuous(limits = c(0.4, 1), breaks = seq(0.4, 1, by = 0.1)) + 
  geom_hline(color = "red", yintercept = 0.5,linetype='dashed') + theme_single()

#plotting glicko scores over time

library(ggplot2)
library(ggrepel)
library(dplyr)
library(PlayerRatings)
library(compete)

source("C:/Users/basso/Desktop/stable_rfid/reference_files/compete_extra.R", echo=TRUE)
source("C:/Users/basso/Desktop/stable_rfid/reference_files/plotglicko.R", echo=TRUE)

arcoh1out <- cohort1out %>%
  arrange(value1)
head(arcoh1out)
redcoh1out <- data.frame(time = 1:nrow(arcoh1out))
redcoh1out$winner <- arcoh1out$vector2
redcoh1out$loser <- arcoh1out$vector1
redcoh1out$result <- 1
Cohort1Glicko_follows <- plotglicko(redcoh1out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 1)
redcoh1fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh1fight$winner <- obs_dom_coh[,3]
redcoh1fight$loser <- obs_dom_coh[,4]
redcoh1fight$result <- 1
Cohort1Glicko_fights <- plotglicko(redcoh1fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12),axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh2out <- cohort2out %>%
  arrange(value1)
head(arcoh2out)
redcoh2out <- data.frame(time = 1:nrow(arcoh2out))
redcoh2out$winner <- arcoh2out$vector2
redcoh2out$loser <- arcoh2out$vector1
redcoh2out$result <- 1
Cohort2Glicko_follows <- plotglicko(redcoh2out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))


fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 2)
redcoh2fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh2fight$winner <- obs_dom_coh[,3]
redcoh2fight$loser <- obs_dom_coh[,4]
redcoh2fight$result <- 1
Cohort2Glicko_fights <- plotglicko(redcoh2fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh3out <- cohort3out %>%
  arrange(value1)
head(arcoh3out)
redcoh3out <- data.frame(time = 1:nrow(arcoh3out))
redcoh3out$winner <- arcoh3out$vector2
redcoh3out$loser <- arcoh3out$vector1
redcoh3out$result <- 1
Cohort3Glicko_follows <- plotglicko(redcoh3out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 3)
redcoh3fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh3fight$winner <- obs_dom_coh[,3]
redcoh3fight$loser <- obs_dom_coh[,4]
redcoh3fight$result <- 1
Cohort3Glicko_fights <- plotglicko(redcoh3fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh4out <- cohort4out %>%
  arrange(value1)
head(arcoh4out)
redcoh4out <- data.frame(time = 1:nrow(arcoh4out))
redcoh4out$winner <- arcoh4out$vector2
redcoh4out$loser <- arcoh4out$vector1
redcoh4out$result <- 1
Cohort4Glicko_follows <- plotglicko(redcoh4out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12),axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 4)
redcoh4fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh4fight$winner <- obs_dom_coh[,3]
redcoh4fight$loser <- obs_dom_coh[,4]
redcoh4fight$result <- 1
Cohort4Glicko_fights <- plotglicko(redcoh4fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12),axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh5out <- cohort5out %>%
  arrange(value1)
head(arcoh5out)
redcoh5out <- data.frame(time = 1:nrow(arcoh5out))
redcoh5out$winner <- arcoh5out$vector2
redcoh5out$loser <- arcoh5out$vector1
redcoh5out$result <- 1
Cohort5Glicko_follows <- plotglicko(redcoh5out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12),axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 5)
redcoh5fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh5fight$winner <- obs_dom_coh[,3]
redcoh5fight$loser <- obs_dom_coh[,4]
redcoh5fight$result <- 1
Cohort5Glicko_fights <- plotglicko(redcoh5fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12),axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh7out <- cohort7out %>%
  arrange(value1)
head(arcoh7out)
redcoh7out <- data.frame(time = 1:nrow(arcoh7out))
redcoh7out$winner <- arcoh7out$vector2
redcoh7out$loser <- arcoh7out$vector1
redcoh7out$result <- 1
Cohort7Glicko_follows <- plotglicko(redcoh7out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 7)
redcoh7fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh7fight$winner <- obs_dom_coh[,3]
redcoh7fight$loser <- obs_dom_coh[,4]
redcoh7fight$result <- 1
Cohort7Glicko_fights <- plotglicko(redcoh7fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh8out <- cohort8out %>%
  arrange(value1)
head(arcoh8out)
redcoh8out <- data.frame(time = 1:nrow(arcoh8out))
redcoh8out$winner <- arcoh8out$vector2
redcoh8out$loser <- arcoh8out$vector1
redcoh8out$result <- 1
Cohort8Glicko_follows <- plotglicko(redcoh8out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 8)
redcoh8fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh8fight$winner <- obs_dom_coh[,3]
redcoh8fight$loser <- obs_dom_coh[,4]
redcoh8fight$result <- 1
Cohort8Glicko_fights <- plotglicko(redcoh8fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh9out <- cohort9out %>%
  arrange(value1)
head(arcoh9out)
redcoh9out <- data.frame(time = 1:nrow(arcoh9out))
redcoh9out$winner <- arcoh9out$vector2
redcoh9out$loser <- arcoh9out$vector1
redcoh9out$result <- 1
Cohort9Glicko_follows <- plotglicko(redcoh9out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 9)
redcoh9fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh9fight$winner <- obs_dom_coh[,3]
redcoh9fight$loser <- obs_dom_coh[,4]
redcoh9fight$result <- 1
Cohort9Glicko_fights <- plotglicko(redcoh9fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

arcoh10out <- cohort10out %>%
  arrange(value1)
head(arcoh10out)
redcoh10out <- data.frame(time = 1:nrow(arcoh10out))
redcoh10out$winner <- arcoh10out$vector2
redcoh10out$loser <- arcoh10out$vector1
redcoh10out$result <- 1
Cohort10Glicko_follows <- plotglicko(redcoh10out,cval=2, ylim1=1500, ylim2=3000, thetitle="Auto-Tracked Follows",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

fightdata <- read.csv("reference_files/WL_data.csv")
obs_dom_coh <- fightdata %>%
  filter(cohort == 10)
redcoh10fight <- data.frame(time = 1:nrow(obs_dom_coh))
redcoh10fight$winner <- obs_dom_coh[,3]
redcoh10fight$loser <- obs_dom_coh[,4]
redcoh10fight$result <- 1
Cohort10Glicko_fights <- plotglicko(redcoh10fight,cval=2, ylim1=1500, ylim2=3000, thetitle="Observer-Coded Fights",linewd=1) + theme_bw() + theme(legend.position = "none") + theme(title=element_text(size=12), axis.title=element_text(size=12),axis.text = element_text(color="#3C3C3C", size=rel(1.1)))

#ggarrange(Cohort1Glicko_follows, Cohort2Glicko_follows, Cohort3Glicko_follows, Cohort4Glicko_follows, Cohort5Glicko_follows, Cohort7Glicko_follows, Cohort8Glicko_follows, Cohort9Glicko_follows, Cohort10Glicko_follows, ncol = 3, nrow = 3)

#plots <- c(Cohort1Glicko_follows, Cohort2Glicko_follows, Cohort3Glicko_follows, Cohort4Glicko_follows, Cohort5Glicko_follows, Cohort7Glicko_follows, Cohort8Glicko_follows, Cohort9Glicko_follows, Cohort10Glicko_follows, Cohort1Glicko_fights, Cohort2Glicko_fights, Cohort3Glicko_fights, Cohort4Glicko_fights, Cohort5Glicko_fights, Cohort7Glicko_fights, Cohort8Glicko_fights, Cohort9Glicko_fights, Cohort10Glicko_fights)

library(patchwork); library(purrr); library(grid)

#wrap_plots(plotlist = plots, ncol = 2, nrow = 9) 

#ggarrange(Cohort1Glicko_follows, Cohort1Glicko_fights, Cohort2Glicko_follows, Cohort2Glicko_fights, Cohort3Glicko_follows, Cohort3Glicko_fights, Cohort4Glicko_follows, Cohort4Glicko_fights, Cohort5Glicko_follows, Cohort5Glicko_fights, Cohort7Glicko_follows, Cohort7Glicko_fights, Cohort8Glicko_follows, Cohort8Glicko_fights, Cohort9Glicko_follows, Cohort9Glicko_fights, Cohort10Glicko_follows,Cohort10Glicko_fights, ncol = 2, nrow = 9)

Cohort1GlickoPlot <- ggarrange(Cohort1Glicko_follows, Cohort1Glicko_fights)
Cohort2GlickoPlot <- ggarrange(Cohort2Glicko_follows, Cohort2Glicko_fights)
Cohort3GlickoPlot <- ggarrange(Cohort3Glicko_follows, Cohort3Glicko_fights)
Cohort4GlickoPlot <- ggarrange(Cohort4Glicko_follows, Cohort4Glicko_fights)
Cohort5GlickoPlot <- ggarrange(Cohort5Glicko_follows, Cohort5Glicko_fights)
Cohort7GlickoPlot <- ggarrange(Cohort7Glicko_follows, Cohort7Glicko_fights)
Cohort8GlickoPlot <- ggarrange(Cohort8Glicko_follows, Cohort8Glicko_fights)
Cohort9GlickoPlot <- ggarrange(Cohort9Glicko_follows, Cohort9Glicko_fights)
Cohort10GlickoPlot <- ggarrange(Cohort10Glicko_follows,Cohort10Glicko_fights)

annotate_figure(Cohort1GlickoPlot, top = text_grob("Cohort A", face = "bold", size = 18))
annotate_figure(Cohort2GlickoPlot, top = text_grob("Cohort B", face = "bold", size = 18))
annotate_figure(Cohort3GlickoPlot, top = text_grob("Cohort C", face = "bold", size = 18))
annotate_figure(Cohort4GlickoPlot, top = text_grob("Cohort D", face = "bold", size = 18))
annotate_figure(Cohort5GlickoPlot, top = text_grob("Cohort E", face = "bold", size = 18))
annotate_figure(Cohort7GlickoPlot, top = text_grob("Cohort F", face = "bold", size = 18))
annotate_figure(Cohort8GlickoPlot, top = text_grob("Cohort G", face = "bold", size = 18))
annotate_figure(Cohort9GlickoPlot, top = text_grob("Cohort H", face = "bold", size = 18))
annotate_figure(Cohort10GlickoPlot, top = text_grob("Cohort I", face = "bold", size = 18))

#DC Values

DC_values_follow <- sapply(dc_follow_allinfo, function(x) if(!is.null(x)) x$DC else NA)
#ignoring the 6th list item because it's an na
DC_values_follow <- DC_values_follow[c(1:5,7:10)]

median(DC_values_follow)
result <- t.test(DC_values_follow)
result$conf.int

DC_pvalues_follow  <- sapply(dc_follow_allinfo, function(x) if(!is.null(x)) x$DC.pvalue else NA)
#ignoring the 6th list item because it's an na
DC_pvalues_follow <- DC_pvalues_follow[c(1:5,7:10)]

DC_values_fight <- sapply(dc_fight_allinfo, function(x) if(!is.null(x)) x$DC else NA)
#ignoring the 6th list item because it's an na
DC_values_fight <- DC_values_fight[c(1:5,7:10)]

median(DC_values_fight)
result <- t.test(DC_values_fight)
result$conf.int

DC_pvalues_fight  <- sapply(dc_fight_allinfo, function(x) if(!is.null(x)) x$DC.pvalue else NA)
#ignoring the 6th list item because it's an na
DC_pvalues_fight <- DC_pvalues_fight[c(1:5,7:10)]

#are the fights vs follows dc values significantly different?
t.test(DC_values_follow,DC_values_fight)

followglick <- rbind(glcoh1,glcoh2,glcoh3,glcoh4,
                     glcoh5,glcoh7,glcoh8,glcoh9,glcoh10)

fightglick <- rbind(glcoh1_fight,glcoh2_fight,glcoh3_fight,glcoh4_fight,
                    glcoh5_fight,glcoh7_fight,glcoh8_fight,glcoh9_fight,glcoh10_fight)