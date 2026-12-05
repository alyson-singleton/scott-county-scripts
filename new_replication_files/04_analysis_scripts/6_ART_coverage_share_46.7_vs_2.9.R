
library(dplyr)
basic.report <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRtesting/results_15/basicReport.txt", header = T)
basic.report$run_id <- substr(basic.report$run_id, 2, 8)

incidence.data <- read.table("~/Desktop/research/sc.net.dynamics/scripts/RRTesting/results_15/RR_incidence_check.csv", header=FALSE, fill=TRUE, sep=",")
colnames(incidence.data) <- c("run_id", "cumulative_incidence")
incidence.data$run_id <- substr(incidence.data$run_id, 2, 8)

basic.report <- inner_join(basic.report, incidence.data)
basic.report$run_id <- as.factor(basic.report$run_id)
basic.report$incidence_flag <- ifelse(basic.report$cumulative_incidence>=20, "large", "small")
basic.report <- basic.report[which(basic.report$run_id %in% total_data_A3$run),]
table(basic.report$incidence_flag)/(61*4)


basic.report.diag <- basic.report %>%
  group_by(run_id, t) %>%
  summarize(total.dx = sum(Dx),
            total.hiv = sum(HIV),
            prop.diag = total.dx / total.hiv,
            incidence_flag = unique(incidence_flag))

basic.report.diag <- basic.report.diag[which(basic.report.diag$incidence_flag=='large'),]


ggplot() + geom_line(data = basic.report.diag, aes(x = t, y = prop.diag, group=as.factor(as.numeric(run_id)), color=incidence_flag), alpha = 0.1) +#alpha = 0.05) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  #geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        #legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = "right", 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  #scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Time", y = "Diagnosed / HIV") #+
#xlim(0, 60) +
#ylim(0, 200)


basic.report.treat <- basic.report %>%
  group_by(run_id, t) %>%
  summarize(total.art = sum(ART),
            total.hiv = sum(HIV),
            prop.art = total.art / total.hiv,
            incidence_flag = unique(incidence_flag))

basic.report.treat <- basic.report.treat[which(basic.report.treat$incidence_flag=='small'),]

only.small <- basic.report.treat[which(basic.report.treat$incidence_flag=='small'),]
length(which(only.small$prop.art>=0.5))/length(only.small$prop.art)
only.large <- basic.report.treat[which(basic.report.treat$incidence_flag=='large'),]
length(which(only.large$prop.art>=0.5))/length(only.large$prop.art)

ggplot() + geom_line(data = basic.report.treat, aes(x = t, y = prop.art, group=as.factor(as.numeric(run_id)), color=incidence_flag), alpha = 0.1) +#alpha = 0.05) +
  #geom_line(data = No_Intervention_Infections_Summary, aes(x = t, y = Mean), color = "darkslategrey", size = 0.75) +
  #geom_line(data = observed.df, aes(x = variable, y = value, color = "#5DADE2"), size = 0.85) +
  theme(plot.title=element_text(family="", size=20, face="bold", hjust = 0.5),
        axis.text.x=element_text(size=14), 
        axis.text.y=element_text(size=14),
        axis.title.x=element_text(size=18),
        axis.title.y=element_text(size=18),
        axis.line=element_line(colour="black"),
        panel.background = element_blank(),
        panel.grid = element_line(colour="lightgrey", size=0.3),
        legend.key = element_blank(), 
        #legend.background = element_rect(colour="slategrey", fill = 'white'), 
        legend.position = "right", 
        legend.title = element_blank(),
        legend.box.just = "left",
        legend.text = element_text(size = 14)) +
  #scale_color_manual(values=c("#5DADE2","grey"), labels=c("Empirical Distribution", "Realized Simulation Distributions")) +
  labs(x = "Time", y = "Treatment / HIV") #+
#xlim(0, 60) +
#ylim(0, 200)

table(basic.report$ART[which(basic.report$incidence_flag=="no")]==basic.report$Dx[which(basic.report$incidence_flag=="no")])
table(basic.report$ART[which(basic.report$incidence_flag=="yes")]==basic.report$Dx[which(basic.report$incidence_flag=="yes")])
table(basic.report.treat$prop.art[which(basic.report.treat$incidence_flag=="no")]==basic.report.diag$prop.diag[which(basic.report.diag$incidence_flag=="no")])
table(basic.report.treat$prop.art[which(basic.report.treat$incidence_flag=="yes")]==basic.report.diag$prop.diag[which(basic.report.diag$incidence_flag=="yes")])
