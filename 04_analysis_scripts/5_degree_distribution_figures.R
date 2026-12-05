setwd("~/Desktop/research/SC_inj_net_dynamics/scripts")
library(car)
library(ggplot2)
library(lmtest)
library(tidyverse)
library(psycho)
library(reshape2)

#degree_bins <- read.csv("degreebincounts.csv", header = FALSE)
degree_bins$key <- 1:(nrow(degree_bins))

#length(unique(total_data_A3$key))
#length(unique(degree_bins$key))

trial <- degree_bins[total_data_A3$key,]

#unique(trial$key)
#length(intersect(total_data_A3$key, trial$key))

trial$key <- NULL
trial$seed <- 1:nrow(trial)
colnames(trial) <- c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, "seed")
#trial$"0" <- 0

# ____________________________________________________________________________________________________________________
# ____________________________________________________________________________________________________________________

####### RR preprocessing 

# ____________________________________________________________________________________________________________________
# General distribution

degree_bins <- read.table("~/Desktop/pphc/sc.net.dynamics/scripts/RRtesting/results_15/edgelists/RR_degree_dist_check.csv", 
                          header=FALSE, fill=TRUE, sep=",",
                          col.names = paste0("V",seq_len(63)))

which(degree_bins[,1]>1)
length(which(degree_bins[,1]>1))
which(total_data_A3$cumulative_incidence<=1)
length(which(total_data_A3$cumulative_incidence<=1))

degree_bins <- degree_bins[,c(2:63)]
degree_bins <- degree_bins[which(degree_bins[,1]==0),]
trial <- degree_bins
trial$seed <- 1:nrow(trial)
colnames(trial) <- c(0:61, "seed")
trial[is.na(trial)] <- 0


observed.df <- data.frame(c(0, 180, 62, 33, 25, 20, 19,  12, 8, 14, 7, 4, 7, 6, 3, 2, 4, 0,
            2, 0, 2, 0, 2, 0, 0, 2, 0, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1,
            0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 1))

observed.df$variable <- c(0:56)
colnames(observed.df) <- c("value", "variable")


mm = melt(trial, id=c('seed'))
#mo = melt(observed_sd, id=c('run'))
mm$variable=as.numeric(levels(mm$variable))[mm$variable]

ggplot() + geom_line(data = mm, aes(x = variable, y = value, group=as.factor(as.numeric(seed)), color = "grey"), alpha = 0.1) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = c(.69, .747), 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Realized degree", y = "Number of individuals") +
  xlim(0, 60) +
  ylim(0, 200)

# ____________________________________________________________________________________________________________________
# Sex only distribution

degree_bins <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRtesting/results_15/edgelists/RR_degree_dist_check_sex.csv", 
                          header=FALSE, fill=TRUE, sep=",",
                          col.names = paste0("V",seq_len(6)))
degree_bins <- degree_bins[,c(2:6)]
trial <- degree_bins
trial[is.na(trial)] <- 0
trial$seed <- 1:nrow(trial)
colnames(trial) <- c(0:4, "seed")


observed.df <- data.frame(c(280, 58, 18, 2, 2))

observed.df$variable <- c(0:4)
colnames(observed.df) <- c("value", "variable")


mm = melt(trial, id=c('seed'))
#mo = melt(observed_sd, id=c('run'))
mm$variable=as.numeric(levels(mm$variable))[mm$variable]

ggplot() + geom_line(data = mm, aes(x = variable, y = value, group=as.factor(as.numeric(seed)), color = "grey"), alpha = 0.05) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = c(.69, .747), 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Realized degree of sexual ties", y = "Number of individuals", title = "") +
  xlim(0, 4.5) +
  ylim(0, 400)

# ____________________________________________________________________________________________________________________
# IDU only distribution

degree_bins <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRtesting/results_15/edgelists/RR_degree_dist_check_idu.csv", 
                          header=FALSE, fill=TRUE, sep=",",
                          col.names = paste0("V",seq_len(56)))
degree_bins <- degree_bins[,c(2:56)]
trial <- degree_bins
trial[is.na(trial)] <- 0
trial$seed <- 1:nrow(trial)
colnames(trial) <- c(0:54, "seed")


observed.df <- data.frame(c(35, 119, 62, 25, 28, 12, 14, 13, 7, 8, 5, 4, 5, 5, 3, 0, 2, 2, 1, 1, 0, 
                            2, 1, 0, 0, 0, 1, 1, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 2,
                            0))

observed.df$variable <- c(0:50)
colnames(observed.df) <- c("value", "variable")


mm = melt(trial, id=c('seed'))
#mo = melt(observed_sd, id=c('run'))
mm$variable=as.numeric(levels(mm$variable))[mm$variable]

ggplot() + geom_line(data = mm, aes(x = variable, y = value, group=as.factor(as.numeric(seed)), color = "grey"), alpha = 0.05) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = c(.69, .747), 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Realized degree of injection ties", y = "Number of individuals", title="") +
  xlim(0, 55) +
  ylim(0, 150)

# ____________________________________________________________________________________________________________________
# Sex+IDU both distribution

degree_bins <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRtesting/results_15/edgelists/RR_degree_dist_check_sexidu.csv", 
                          header=FALSE, fill=TRUE, sep=",",
                          col.names = paste0("V",seq_len(10)))
degree_bins <- degree_bins[,c(2:10)]
trial <- degree_bins
trial[is.na(trial)] <- 0
trial$seed <- 1:nrow(trial)
colnames(trial) <- c(0:8, "seed")


observed.df <- data.frame(c(209, 119, 19, 9, 2, 0, 1, 0, 1))

observed.df$variable <- c(0:8)
colnames(observed.df) <- c("value", "variable")


mm = melt(trial, id=c('seed'))
#mo = melt(observed_sd, id=c('run'))
mm$variable=as.numeric(levels(mm$variable))[mm$variable]

ggplot() + geom_line(data = mm, aes(x = variable, y = value, group=as.factor(as.numeric(seed)), color = "grey"), alpha = 0.05) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = c(.69, .747), 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Realized degree of sexual-injection ties", y = "Number of individuals", title = "") +
  xlim(0, 8) +
  ylim(0, 250)

