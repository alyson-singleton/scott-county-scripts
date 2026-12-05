setwd("~/Desktop/research/sc.net.dynamics/scripts/")
setwd("~/Desktop/research/sc.net.dynamics/scripts/RRtesting/results_7/")

library(car)
library(ggplot2)
library(lmtest)
library(tidyverse)
library(psycho)
library(reshape2)


## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________

## Load data and names columns appropriately

# Simulated data
all_data <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRTesting/results_15/edgelists/TITAN_network_metrics_output_RR_results_15.txt")
colnames(all_data) <- c("run", "avg_degree_HIV_infected_nodes", "max_degree_HIV_infected_nodes", "betweenness_centrality", "ii_betweenness_centrality", "ii_random_walk_betweenness_centrality", "ii_closeness_centrality", "ii_eigenvector_centrality", "component_size", "number_connected_components", "component_density", "totalnodecount", "totaledgecount", "CCnodescount", "CCedgescount", "geodesic_dist", "ii_geodesic_distance","centralization", "prop_2_cores", "transitivity", "diameter", "ii_flag")
#density condition  
all_data <- all_data[which(all_data$totaledgecount<1004 & all_data$totaledgecount>820),]
#number of nodes condition
all_data <- all_data[which(all_data$totalnodecount<462 & all_data$totalnodecount>378),]
#reduce to 1000 if too many
all_data <- all_data[1:1000,]

# Observed data
#change to match appropriate set of simulations
observed <- read.table("~/Desktop/research/sc.net.dynamics/scripts/observed_SC_network_metrics_output.txt")
observed <- observed[1,]
observed <- observed[,2:10]
colnames(observed) <- c("betweenness_centrality", "random_walk_betweenness_centrality", "component_size", "component_density", "geodesic_dist", "centralization", "prop_2_cores", "transitivity", "diameter")

# To store data with headers
write.csv(all_data, file = "SC2_random_network_metrics_RSET.csv")
write.csv(observed, file = "observed_SC_network_metrics_RSET.csv")

# If previously stored, can just open these csv files 
all_data <- read.csv("SC2_random_network_metrics_RSET.csv")
observed <- read.csv("observed_SC_network_metrics_RSET.csv")


## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________

# Calculate summary statistics of 1000 randomly generated networks and calculated standardized measures

# summary
summary(all_data$betweenness_centrality)
# standard deviation
sd(all_data$betweenness_centrality)
# empiric cumulative distribution function
ecdf(all_data$betweenness_centrality)(observed$betweenness_centrality)
# store standardized simulated values in new column
all_data$sd_bc <- (all_data$betweenness_centrality - mean(all_data$betweenness_centrality)) / sd(all_data$betweenness_centrality)
# store standardized observed value in new column
observed$sd_bc <- (observed$betweenness_centrality - mean(all_data$betweenness_centrality)) / sd(all_data$betweenness_centrality)
# calculate number of standard deviations in between observed value and simulated mean
(observed$betweenness_centrality - mean(all_data$betweenness_centrality)) / sd(all_data$betweenness_centrality)

summary(all_data$random_walk_betweenness_centrality)
sd(all_data$random_walk_betweenness_centrality)
ecdf(all_data$random_walk_betweenness_centrality)(observed$random_walk_betweenness_centrality)
all_data$sd_rwbc <- (all_data$random_walk_betweenness_centrality - mean(all_data$random_walk_betweenness_centrality)) / sd(all_data$random_walk_betweenness_centrality)
observed$sd_rwbc <- (observed$random_walk_betweenness_centrality - mean(all_data$random_walk_betweenness_centrality)) / sd(all_data$random_walk_betweenness_centrality)
(all_data$random_walk_betweenness_centrality - mean(all_data$random_walk_betweenness_centrality)) / sd(all_data$random_walk_betweenness_centrality)

summary(all_data$component_size)
sd(all_data$component_size)
ecdf(all_data$component_size)(observed$component_size)
all_data$sd_cs <- (all_data$component_size - mean(all_data$component_size)) / sd(all_data$component_size)
observed$sd_cs <- (observed$component_size - mean(all_data$component_size)) / sd(all_data$component_size)
(observed$component_size - mean(all_data$component_size)) / sd(all_data$component_size)

summary(all_data$component_density)
sd(all_data$component_density)
ecdf(all_data$component_density)(observed$component_density)
all_data$sd_cd <- (all_data$component_density - mean(all_data$component_density)) / sd(all_data$component_density)
observed$sd_cd <- (observed$component_density - mean(all_data$component_density)) / sd(all_data$component_density)
(observed$component_density - mean(all_data$component_density)) / sd(all_data$component_density)

summary(all_data$number_connected_components)
sd(all_data$number_connected_components)
ecdf(all_data$number_connected_components)(observed$number_connected_components)
all_data$sd_ncc <- (all_data$number_connected_components - mean(all_data$number_connected_components)) / sd(all_data$number_connected_components)
observed$sd_ncc <- (4 - mean(all_data$number_connected_components)) / sd(all_data$number_connected_components)
(4 - mean(all_data$number_connected_components)) / sd(all_data$number_connected_components)

summary(all_data$geodesic_dist)
sd(all_data$geodesic_dist)
ecdf(all_data$geodesic_dist)(observed$geodesic_dist)
all_data$sd_gd <- (all_data$geodesic_dist - mean(all_data$geodesic_dist)) / sd(all_data$geodesic_dist)
observed$sd_gd <- (observed$geodesic_dist - mean(all_data$geodesic_dist)) / sd(all_data$geodesic_dist)
(observed$geodesic_dist - mean(all_data$geodesic_dist)) / sd(all_data$geodesic_dist)

summary(all_data$centralization)
sd(all_data$centralization)
ecdf(all_data$centralization)(observed$centralization)
all_data$sd_cent <- (all_data$centralization - mean(all_data$centralization)) / sd(all_data$centralization)
observed$sd_cent <- (observed$centralization - mean(all_data$centralization)) / sd(all_data$centralization)
(observed$centralization - mean(all_data$centralization)) / sd(all_data$centralization)

summary(all_data$prop_2_cores)
sd(all_data$prop_2_cores)
ecdf(all_data$prop_2_cores)(observed$prop_2_cores)
all_data$sd_p2c <- (all_data$prop_2_cores - mean(all_data$prop_2_cores)) / sd(all_data$prop_2_cores)
observed$sd_p2c <- (observed$prop_2_cores - mean(all_data$prop_2_cores)) / sd(all_data$prop_2_cores)
(observed$prop_2_cores - mean(all_data$prop_2_cores)) / sd(all_data$prop_2_cores)

summary(all_data$transitivity)
sd(all_data$transitivity)
ecdf(all_data$transitivity)(observed$transitivity)
all_data$sd_trans <- (all_data$transitivity - mean(all_data$transitivity)) / sd(all_data$transitivity)
observed$sd_trans <- (observed$transitivity - mean(all_data$transitivity)) / sd(all_data$transitivity)
(observed$transitivity - mean(all_data$transitivity)) / sd(all_data$transitivity)

summary(all_data$diameter)
sd(all_data$diameter)
ecdf(all_data$diameter)(observed$diameter)
all_data$sd_diam <- (all_data$diameter - mean(all_data$diameter)) / sd(all_data$diameter)
observed$sd_diam <- (observed$diameter - mean(all_data$diameter)) / sd(all_data$diameter)
(observed$diameter - mean(all_data$diameter)) / sd(all_data$diameter)


## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________

# Build merged standardized data boxplot figure

# Pull standardized data from simulated networks
all_sd_data <- all_data[,23:31]
all_sd_data$run <- seq.int(nrow(all_sd_data))
colnames(all_sd_data) <- c("ABC", "MCS", "Density", "NCC", "AGD", "Centralization", "Prop 2 Cores", "Transitivity", "Diameter", "run")
colnames(all_sd_data) <- c("Average\nbetweenness\ncentrality", "Size of\nmain\ncomponent", "Density", "Number of\nconnected\ncomponents", "Average\ngeodesic\ndistance", "Centralization", "Porportion of\nagents in\n2-cores", "Transitivity", "Diameter", "run")

# Pull standardized data from observed network
observed_sd <- observed[,c(10, 12:19)]
observed_sd$run <- seq.int(nrow(observed_sd))
colnames(observed_sd) <- c("ABC", "MCS", "Density", "NCC", "AGD", "Centralization", "Prop 2 Cores", "Transitivity", "Diameter", "run")
colnames(observed_sd) <- c("Average\nbetweenness\ncentrality", "Size of\nmain\ncomponent", "Density", "Number of\nconnected\ncomponents", "Average\ngeodesic\ndistance", "Centralization", "Porportion of\nagents in\n2-cores", "Transitivity", "Diameter", "run")

# Remove transitivity (skews other boxplots) and ARWBC (we have decided to forgoe that guy)

all_sd_data$Transitivity <- NULL
observed_sd$Transitivity <- NULL
all_sd_data$ARWBC <- NULL
observed_sd$ARWBC <- NULL

mm = melt(all_sd_data, id=c('run'))
mo = melt(observed_sd, id=c('run'))
ggplot()+geom_boxplot(data = mm, aes(x=paste(variable,sep="_"), y=value)) + geom_point(data = mo, aes(x=paste(variable,sep="_"), y=value), col="black", fill="lightblue", size=5, stroke = 0.8, shape=21, show.legend=TRUE) +
  labs(x= "Standardized Network Measures", y = "Value") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.2),
        legend.title= element_text(size=4),#element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

#pretty colors
ggplot()+geom_boxplot(aes(x=paste(mm$variable,sep="_"), y=mm$value), fill="lightgrey") + 
  geom_point(aes(x=paste(mo$variable,sep="_"), y=mo$value), col="black", fill="#5DADE2", size=5, stroke = 0.7, shape=21, show.legend=TRUE) +
  labs(x= "Network Measures", y = "Standardized Value") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.2),
        legend.title= element_text(size=4),#element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

# Centralization and transitivity only visual, remove all other measurements

all_sd_data$ABC <- NULL
observed_sd$ABC <- NULL
all_sd_data$ARWBC <- NULL
observed_sd$ARWBC <- NULL
all_sd_data$NCC <- NULL
observed_sd$NCC <- NULL
all_sd_data$Density <- NULL
observed_sd$Density <- NULL
all_sd_data$MCS <- NULL
observed_sd$MCS <- NULL
all_sd_data$AGD <- NULL
observed_sd$AGD <- NULL
all_sd_data$`Prop 2 Cores` <- NULL
observed_sd$`Prop 2 Cores` <- NULL
all_sd_data$Diameter <- NULL
observed_sd$Diameter <- NULL

mm = melt(all_sd_data, id=c('run'))
mo = melt(observed_sd, id=c('run'))
ggplot()+geom_boxplot(data = mm, aes(x=paste(variable,sep="_"), y=value)) + geom_point(data = mo, aes(x=paste(variable,sep="_"), y=value), col="black", fill="#608BF7", size=5, stroke = 0.8, shape=21, show.legend=TRUE) +
  labs(x= "Standardized Network Measures", y = "Value") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.2),
        legend.title= element_text(size=4),#element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________

## Individual, non-standardized boxplots

ggplot(all_data, aes(x = "", y = all_data$sd_bc)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_bc, color = "Observed Scott County")) +
  labs(x= "", y = "Average betweenness centrality in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = random_walk_betweenness_centrality)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$random_walk_betweenness_centrality, color = "Observed Scott County")) +
  labs(x= "", y = "Average random walk betweenness centrality in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = component_size)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$component_size, color = "Observed Scott County")) +
  labs(x= "", y = "Number of individuals in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = component_density)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$component_density, color = "Observed Scott County")) +
  labs(x= "", y = "Component density of the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = number_connected_components)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = 4, color = "Observed Scott County")) +
  labs(x= "", y = "Number of connected components") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = geodesic_dist)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$geodesic_dist, color = "Observed Scott County")) +
  labs(x= "", y = "Average geodesic distance in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = centralization)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$centralization, color = "Observed Scott County")) +
  labs(x= "", y = "Average centralization in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = prop_2_cores)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$prop_2_cores, color = "Observed Scott County")) +
  labs(x= "", y = "Proportion of individuals located in 2-Cores in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = transitivity)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$transitivity, color = "Observed Scott County")) +
  labs(x= "", y = "Transitivity in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = diameter)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$diameter, color = "Observed Scott County")) +
  labs(x= "", y = "Diameter of the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))


## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________
## _____________________________________________________________________________________________________________________________

## Individual, standardized boxplots

ggplot(all_data, aes(x = "", y = all_data$sd_bc)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_bc, color = "Observed Scott County")) +
  labs(x= "", y = "Average betweenness centrality in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_rwbc)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_rwbc, color = "Observed Scott County")) +
  labs(x= "", y = "Average random walk betweenness centrality in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_ncc)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_ncc, color = "Observed Scott County")) +
  labs(x= "", y = "Number of connected components") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_gd)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_gd, color = "Observed Scott County")) +
  labs(x= "", y = "Average geodesic distance in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_cent)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_cent, color = "Observed Scott County")) +
  labs(x= "", y = "Average centralization in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_p2c)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_p2c, color = "Observed Scott County")) +
  labs(x= "", y = "Proportion of individuals located in 2-Cores in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_trans)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_trans, color = "Observed Scott County")) +
  labs(x= "", y = "Transitivity in the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

ggplot(all_data, aes(x = "", y = all_data$sd_diam)) + 
  geom_boxplot(outlier.color="black", outlier.shape=16, 
               outlier.size=2, notch=FALSE) +
  geom_point(aes(x = "", y = observed$sd_diam, color = "Observed Scott County")) +
  labs(x= "", y = "Diameter of the main component") +
  theme(plot.title=element_text(family="Times New Roman", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=12), 
        axis.text.y=element_text(size=12),
        axis.title.x=element_text(size=15),
        axis.title.y=element_text(size=15),
        axis.line=element_line(colour="black"),
        legend.title=element_blank(),
        legend.text=element_text(size=8),
        legend.background = element_rect(fill="white", 
                                         size=0.5, linetype="solid", colour ="black"),
        legend.position=c(0.2, 0.87))

