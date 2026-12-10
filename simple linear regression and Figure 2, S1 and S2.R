###The following workflow is to run simple linear regression analysis and 
###produce Figure 2, Figure S1 and Figure S2

# Load libraries
library(readxl)
library(ggplot2)
library(ggpubr)
library(scales)
library(grid)

#load in your Data to the environment
Data <- read_excel("Data_location_on_your_device")
View(Data) 

###Simple linear regressions evaluating relationships between plant N uptake and
###each soil N metric.

##PLEASE NOTE: Each variable was assigned a numerical label (in no particular 
#order) to keep model summaries and coefficients separated

##Abbreviations used in this workflow and (numerical labels)
#PlantN<- Plant N uptake
#PRS<_ Plant Root Simulators (2)
#Hydro<- Hydrolysable N (3)
#SoilN<- Total soil N (4)
#Anamin<- Anaerobic mineralisation (5)
#Dehydro<- Dehydrogenase activity (6)
#Kcl<- Kcl-extractable soil mineral N (7)
#texture<- soil texture (clay and silt combined content) (8)
#OM<- total combustable soil organic matter (9)
#EC<- electrical conductivity (10)
#CEC<- cation exchange capacity (11)
#WHC<- water holding capcity (12)
#CNratio<- C:N ratio (13)
#pH<- pH (14)
#FLF_N<- nitrogen content of free and lightly occluded light fraction of 
#organic matter (15)
#FLF_mg<- mass of free and lightly occluded light fraction of organic matter(15)
#sand<- soil texture (sand content) (17)

#Exporting each plot as .svg
ggsave(filename = "filename.svg",
       plot = plotname,
       width = 10.5,        # width in cm
       height = 8,       # height in cm 
       units = "cm")


##Plant Root Simulator (PRS (2))
# Fit the linear regression model
model2<- lm(log10(plantN) ~log10(PRS) , data = Data)
#view model summary to record results for supplementary tables
summary(model2)

# Get the summary of the linear model
model_summary2<- summary(model2)

# Extract relevant statistics and format them to 3 significant figures
adj_r22<- format(model_summary2$adj.r.squared, digits = 2)
p_value2<- format(model_summary2$coefficients[2, 4], digits = 2)
f_stat2<- format(model_summary2$fstatistic[1], digits = 2)
std_error2<- format(model_summary2$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line
#(with variable suffix)
pred_data2 <- data.frame(
  PRS = seq(min(Data$PRS),
            max(Data$PRS),
            length.out = 100)
)
pred2 <- predict(
  model2,
  newdata = pred_data2,
  interval = "confidence"
)
pred_data2$fit <- 10^pred2[, "fit"]
pred_data2$lwr <- 10^pred2[, "lwr"]
pred_data2$upr <- 10^pred2[, "upr"]

#Plot for Figure 2
#plotting the graph
PRS <- ggplot(Data, aes(x = PRS , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data2,
    aes(x = PRS, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data2,
    aes(x = PRS, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$PRS ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r22),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$PRS ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error2),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$PRS ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value2),
           parse=TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$PRS ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat2),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("PRS N (mg N kg"^-1*" dry soil"^-1*"33 days) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Hydrolysable N (Hydro(3))
# Fit the linear regression model
model3<- lm(log10(plantN) ~log10(Hydro) , data = Data)
#view model summary to record results for supplementary tables
summary(model3)

# Get the summary of the linear model
model_summary3<- summary(model3)

# Extract relevant statistics and format them to 3 significant figures
adj_r23<- format(model_summary3$adj.r.squared, digits = 2)
p_value3<- format(model_summary3$coefficients[2, 4], digits = 2)
f_stat3<- format(model_summary3$fstatistic[1], digits = 2)
std_error3<- format(model_summary3$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data3 <- data.frame(
  Hydro = seq(min(Data$Hydro),
              max(Data$Hydro),
              length.out = 100)
)
pred3 <- predict(
  model3,
  newdata = pred_data3,
  interval = "confidence"
)
pred_data3$fit <- 10^pred3[, "fit"]
pred_data3$lwr <- 10^pred3[, "lwr"]
pred_data3$upr <- 10^pred3[, "upr"]

#plotting the graph
Hydro <- ggplot(Data, aes(x = Hydro , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data3,
    aes(x = Hydro, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data3,
    aes(x = Hydro, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$Hydro ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r23),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$ Hydro ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error3),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$ Hydro ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value3),
           parse=TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$ Hydro ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat3),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Hydrolysable N (mg N kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Total soil N (SoilN (4))
# Fit the linear regression model
model4<- lm(log10(plantN) ~log10(SoilN) , data = Data)
#view model summary to record results for supplementary tables
summary(model4)

# Get the summary of the linear model
model_summary4<- summary(model4)

# Extract relevant statistics and format them to 3 significant figures
adj_r24<- format(model_summary4$adj.r.squared, digits = 2)
p_value4<- format(model_summary4$coefficients[2, 4], digits = 2)
f_stat4<- format(model_summary4$fstatistic[1], digits = 2)
std_error4<- format(model_summary4$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data4 <- data.frame(
  SoilN = seq(min(Data$SoilN),
              max(Data$ SoilN),
              length.out = 100)
)
pred4 <- predict(
  model4,
  newdata = pred_data4,
  interval = "confidence"
)
pred_data4$fit <- 10^pred4[, "fit"]
pred_data4$lwr <- 10^pred4[, "lwr"]
pred_data4$upr <- 10^pred4[, "upr"]

#plotting the graph
SoilN <- ggplot(Data, aes(x = SoilN , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data4,
    aes(x = SoilN, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data4,
    aes(x = SoilN, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$SoilN ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r24),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$SoilN ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error4),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$SoilN ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value4),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$SoilN ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat4),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Total soil N (mg N kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(ylim = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Anaerobic mineralisaiton (Anamin(5))
# Fit the linear regression model
model5<- lm(log10(plantN) ~log10(Anamin) , data = Data)
#view model summary to record results for supplementary tables
summary(model5)

# Get the summary of the linear model
model_summary5<- summary(model5)

# Extract relevant statistics and format them to 3 significant figures
adj_r25<- format(model_summary5$adj.r.squared, digits = 2)
p_value5<- format(model_summary5$coefficients[2, 4], digits = 2)
f_stat5<- format(model_summary5$fstatistic[1], digits = 2)
std_error5<- format(model_summary5$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data5 <- data.frame(
  Anamin = seq(min(Data$ Anamin),
               max(Data$ Anamin),
               length.out = 100)
)
pred5 <- predict(
  model5,
  newdata = pred_data5,
  interval = "confidence"
)
pred_data5$fit <- 10^pred5[, "fit"]
pred_data5$lwr <- 10^pred5[, "lwr"]
pred_data5$upr <- 10^pred5[, "upr"]

#plotting the graph
Anamin <- ggplot(Data, aes(x = Anamin , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data5,
    aes(x = Anamin, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data5,
    aes(x = Anamin, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$Anamin ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r25),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$Anamin ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error5),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$Anamin ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value5),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$Anamin ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat5),
           parse = TRUE, size =  3.5, hjust = 0) +
xlab(expression("Mineralisation assay (mg N kg"^-1*"dry soil"^-1*"33 days)"))+
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)"))+ 
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(ylim = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Dehydrogenase activity (Dehydro(6))
# Fit the linear regression model
model6<- lm(log10(plantN) ~log10(Dehydro) , data = Data)
#view model summary to record results for supplementary tables
summary(model6)

# Get the summary of the linear model
model_summary6<- summary(model6)

# Extract relevant statistics and format them to 3 significant figures
adj_r26<- format(model_summary6$adj.r.squared, digits = 2)
p_value6<- format(model_summary6$coefficients[2, 4], digits = 2)
f_stat6<- format(model_summary6$fstatistic[1], digits = 2)
std_error6<- format(model_summary6$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data6 <- data.frame(
  Dehydro = seq(min(Data$Dehydro),
                max(Data$Dehydro),
                length.out = 100)
)
pred6 <- predict(
  model6,
  newdata = pred_data6,
  interval = "confidence"
)
pred_data6$fit <- 10^pred6[, "fit"]
pred_data6$lwr <- 10^pred6[, "lwr"]
pred_data6$upr <- 10^pred6[, "upr"]

#plotting the graph
Dehydro <- ggplot(Data, aes(x = Dehydro , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data6,
    aes(x = Dehydro, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data6,
    aes(x = Dehydro, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$Dehydro ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r26),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$Dehydro ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error6),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$Dehydro ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value6),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$Dehydro ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat6),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Dehydrogenase activity (mg INTf kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##KCl-extractable SMN (KCl(7))
# Fit the linear regression model
model7<- lm(log10(plantN) ~log10(KCl) , data = Data)
#view model summary to record results for supplementary tables
summary(model7)

# Get the summary of the linear model
model_summary7<- summary(model7)

# Extract relevant statistics and format them to 3 significant figures
adj_r27<- format(model_summary7$adj.r.squared, digits = 2)
p_value7<- format(model_summary7$coefficients[2, 4], digits = 2)
f_stat7<- format(model_summary7$fstatistic[1], digits = 2)
std_error7<- format(model_summary7$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data7 <- data.frame(
  KCl = seq(min(Data$KCl),
            max(Data$KCl),
            length.out = 100)
)
pred7 <- predict(
  model7,
  newdata = pred_data7,
  interval = "confidence"
)
pred_data7$fit <- 10^pred7[, "fit"]
pred_data7$lwr <- 10^pred7[, "lwr"]
pred_data7$upr <- 10^pred7[, "upr"]

#plotting the graph
KCl <- ggplot(Data, aes(x = KCl , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data7,
    aes(x = KCl, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data7,
    aes(x = KCl, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$KCl ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r27),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$KCl ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error7),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$KCl ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value7),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$KCl ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat7),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("KCl extraction (mg N kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Soil texture (clay and silt) (texture (8))
# Fit the linear regression model
model8<- lm(log10(plantN) ~log10(texture) , data = Data)
#view model summary to record results for supplementary tables
summary(model8)

# Get the summary of the linear model
model_summary8<- summary(model8)

# Extract relevant statistics and format them to 3 significant figures
adj_r28<- format(model_summary8$adj.r.squared, digits = 2)
p_value8<- format(model_summary8$coefficients[2, 4], digits = 2)
f_stat8<- format(model_summary8$fstatistic[1], digits = 2)
std_error8<- format(model_summary8$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data8 <- data.frame(
  texture = seq(min(Data$texture),
                max(Data$texture),
                length.out = 100)
)
pred8 <- predict(
  model8,
  newdata = pred_data8,
  interval = "confidence"
)
pred_data8$fit <- 10^pred8[, "fit"]
pred_data8$lwr <- 10^pred8[, "lwr"]
pred_data8$upr <- 10^pred8[, "upr"]

#plotting the graph
texture <- ggplot(Data, aes(x = texture , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data8,
    aes(x = texture, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data8,
    aes(x = texture, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$texture ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r28),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$texture ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error8),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$texture ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value8),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$texture ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat8),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("% clay and silt content")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(ylim = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Combustable organic matter (OM (9))
# Fit the linear regression model
model9<- lm(log10(plantN) ~log10(OM) , data = Data)
#view model summary to record results for supplementary tables
summary(model9)

# Get the summary of the linear model
model_summary9<- summary(model9)

# Extract relevant statistics and format them to 3 significant figures
adj_r29<- format(model_summary9$adj.r.squared, digits = 2)
p_value9<- format(model_summary9$coefficients[2, 4], digits = 2)
f_stat9<- format(model_summary9$fstatistic[1], digits = 2)
std_error9<- format(model_summary9$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data9 <- data.frame(
  OM = seq(min(Data$OM),
           max(Data$OM),
           length.out = 100)
)
pred9 <- predict(
  model9,
  newdata = pred_data9,
  interval = "confidence"
)
pred_data9$fit <- 10^pred9[, "fit"]
pred_data9$lwr <- 10^pred9[, "lwr"]
pred_data9$upr <- 10^pred9[, "upr"]

#plotting the graph
OM <- ggplot(Data, aes(x = OM , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data9,
    aes(x = OM, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data9,
    aes(x = OM, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$OM ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r29),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$OM ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error9),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$OM ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value9),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$OM ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat9),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Total organic matter (mg N kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Electrical conductivity (EC (10))
# Fit the linear regression model
model10<- lm(log10(plantN) ~log10(EC) , data = Data)
#view model summary to record results for supplementary tables
summary(model10)

# Get the summary of the linear model
model_summary10<- summary(model10)

# Extract relevant statistics and format them to 3 significant figures
adj_r210<- format(model_summary10$adj.r.squared, digits = 2)
p_value10<- format(model_summary10$coefficients[2, 4], digits = 2)
f_stat10<- format(model_summary10$fstatistic[1], digits = 2)
std_error10<- format(model_summary10$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data10 <- data.frame(
  EC = seq(min(Data$EC),
           max(Data$EC),
           length.out = 100)
)
pred10 <- predict(
  model10,
  newdata = pred_data10,
  interval = "confidence"
)
pred_data10$fit <- 10^pred10[, "fit"]
pred_data10$lwr <- 10^pred10[, "lwr"]
pred_data10$upr <- 10^pred10[, "upr"]

#plotting the graph
EC <- ggplot(Data, aes(x = EC , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data10,
    aes(x = EC, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data10,
    aes(x = EC, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$EC ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r210),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$EC ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error10),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$EC ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value10),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$EC ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat10),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Electrical conductivity (mS"^-1*" cm) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)"))+
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(ylim = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Cation exchange capacity (EC (11))
# Fit the linear regression model
model11<- lm(log10(plantN) ~log10(CEC) , data = Data)
#view model summary to record results for supplementary tables
summary(model11)

# Get the summary of the linear model
model_summary11<- summary(model11)

# Extract relevant statistics and format them to 3 significant figures
adj_r211<- format(model_summary11$adj.r.squared, digits = 2)
p_value11<- format(model_summary11$coefficients[2, 4], digits = 2)
f_stat11<- format(model_summary11$fstatistic[1], digits = 2)
std_error11<- format(model_summary11$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data11 <- data.frame(
  CEC = seq(min(Data$CEC),
            max(Data$CEC),
            length.out = 100)
)
pred11 <- predict(
  model11,
  newdata = pred_data11,
  interval = "confidence"
)
pred_data11$fit <- 10^pred11[, "fit"]
pred_data11$lwr <- 10^pred11[, "lwr"]
pred_data11$upr <- 10^pred11[, "upr"]

#plotting the graph
CEC <- ggplot(Data, aes(x = CEC , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data11,
    aes(x = CEC, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data11,
    aes(x = CEC, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$CEC ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r211),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$CEC ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error11),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$CEC ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value11),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$CEC ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat11),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Cation exchange capacity (meq"^-1*"100g) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Water holding capcity (WHC (12))
# Fit the linear regression model
model12<- lm(log10(plantN) ~log10(WHC) , data = Data)
#view model summary to record results for supplementary tables
summary(model12)

# Get the summary of the linear model
model_summary12<- summary(model12)

# Extract relevant statistics and format them to 3 significant figures
adj_r212<- format(model_summary12$adj.r.squared, digits = 2)
p_value12<- format(model_summary12$coefficients[2, 4], digits = 2)
f_stat12<- format(model_summary12$fstatistic[1], digits = 2)
std_error12<- format(model_summary12$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data12 <- data.frame(
  WHC = seq(min(Data$WHC),
            max(Data$WHC),
            length.out = 100)
)
pred12 <- predict(
  model12,
  newdata = pred_data12,
  interval = "confidence"
)
pred_data12$fit <- 10^pred12[, "fit"]
pred_data12$lwr <- 10^pred12[, "lwr"]
pred_data12$upr <- 10^pred12[, "upr"]

#plotting the graph
WHC <- ggplot(Data, aes(x = WHC , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data12,
    aes(x = WHC, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data12,
    aes(x = WHC, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$WHC ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r212),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$WHC ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error12),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$WHC ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value12),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$WHC ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat12),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("Water holding capacity (g H"[2]*"O g"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##C:N ratio (CNratio(13))

# Fit the linear regression model
model13<- lm(log10(plantN) ~log10(CNratio) , data = Data)
#view model summary to record results for supplementary tables
summary(model13)

# Get the summary of the linear model
model_summary13<- summary(model13)

# Extract relevant statistics and format them to 3 significant figures
adj_r213<- format(model_summary13$adj.r.squared, digits = 2)
p_value13<- format(model_summary13$coefficients[2, 4], digits = 2)
f_stat13<- format(model_summary13$fstatistic[1], digits = 2)
std_error13<- format(model_summary13$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data13 <- data.frame(
  CNratio = seq(min(Data$CNratio),
                max(Data$CNratio),
                length.out = 100)
)
pred13 <- predict(
  model13,
  newdata = pred_data13,
  interval = "confidence"
)
pred_data13$fit <- 10^pred13[, "fit"]
pred_data13$lwr <- 10^pred13[, "lwr"]
pred_data13$upr <- 10^pred13[, "upr"]

#plotting the graph
CNratio <- ggplot(Data, aes(x = CNratio , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data13,
    aes(x = CNratio, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data13,
    aes(x = CNratio, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$CNratio ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r213),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$CNratio ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error13),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$CNratio ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value13),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$CNratio ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat13),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("C:N ratio")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)"))+ 
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(ylim = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##pH (pH(14))
# Fit the linear regression model
model14<- lm(log10(plantN) ~log10(pH) , data = Data)
#view model summary to record results for supplementary tables
summary(model14)

# Get the summary of the linear model
model_summary14<- summary(model14)

# Extract relevant statistics and format them to 3 significant figures
adj_r214<- format(model_summary14$adj.r.squared, digits = 2)
p_value14<- format(model_summary14$coefficients[2, 4], digits = 2)
f_stat14<- format(model_summary14$fstatistic[1], digits = 2)
std_error14<- format(model_summary14$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data14 <- data.frame(
  pH = seq(min(Data$pH),
           max(Data$pH),
           length.out = 100)
)
pred14 <- predict(
  model14,
  newdata = pred_data14,
  interval = "confidence"
)
pred_data14$fit <- 10^pred14[, "fit"]
pred_data14$lwr <- 10^pred14[, "lwr"]
pred_data14$upr <- 10^pred14[, "upr"]

#plotting the graph
pH <- ggplot(Data, aes(x = pH , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data14,
    aes(x = pH, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data14,
    aes(x = pH, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$pH ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r214),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$pH ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error14),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$pH ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value14),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$pH ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat14),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("pH")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##N content of free and lightly occluded light fraction of OM (FLF_N (15))
# Fit the linear regression model
model15<- lm(log10(plantN) ~log10(FLF_N) , data = Data)
#view model summary to record results for supplementary tables
summary(model15)

# Get the summary of the linear model
model_summary15<- summary(model15)

# Extract relevant statistics and format them to 3 significant figures
adj_r215<- format(model_summary15$adj.r.squared, digits = 2)
p_value15<- format(model_summary15$coefficients[2, 4], digits = 2)
f_stat15<- format(model_summary15$fstatistic[1], digits = 2)
std_error15<- format(model_summary15$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data15 <- data.frame(
  FLF_N = seq(min(Data$FLF_N),
              max(Data$FLF_N),
              length.out = 100)
)
pred15 <- predict(
  model15,
  newdata = pred_data15,
  interval = "confidence"
)
pred_data15$fit <- 10^pred15[, "fit"]
pred_data15$lwr <- 10^pred15[, "lwr"]
pred_data15$upr <- 10^pred15[, "upr"]

#plotting the graph
FLF_N <- ggplot(Data, aes(x = FLF_N , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data15,
    aes(x = FLF_N, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data15,
    aes(x = FLF_N, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$FLF_N ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r215),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_N ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error15),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_N ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value15),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_N ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat15),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("FLOLF-N (mg N kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks= seq(0,1800, by=450),limits = c(0, 2000))+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Free and lightly occluded light fraction of OM mass (FLF_mg (16))
# Fit the linear regression model
model16<- lm(log10(plantN) ~log10(FLF_mg) , data = Data)
#view model summary to record results for supplementary tables
summary(model16)

# Get the summary of the linear model
model_summary16<- summary(model16)

# Extract relevant statistics and format them to 3 significant figures
adj_r216<- format(model_summary16$adj.r.squared, digits = 2)
p_value16<- format(model_summary16$coefficients[2, 4], digits = 2)
f_stat16<- format(model_summary16$fstatistic[1], digits = 2)
std_error16<- format(model_summary16$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data16 <- data.frame(
  FLF_mg = seq(min(Data$FLF_mg),
               max(Data$FLF_mg),
               length.out = 100)
)
pred16 <- predict(
  model16,
  newdata = pred_data16,
  interval = "confidence"
)
pred_data16$fit <- 10^pred16[, "fit"]
pred_data16$lwr <- 10^pred16[, "lwr"]
pred_data16$upr <- 10^pred16[, "upr"]

#plotting the graph
FLF_mg <- ggplot(Data, aes(x = FLF_mg , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data16,
    aes(x = FLF_mg, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data16,
    aes(x = FLF_mg, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$FLF_mg ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r216),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_mg ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error16),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_mg ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value16),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$FLF_mg ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat16),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("FLOLF fraction (mg OM kg"^-1*" dry soil) ")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks= seq(0,100000, by=25000),limits = c(0, 120000))+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##Soil texture (sand content (sand (19)))
# Fit the linear regression model
model19<- lm(log10(plantN) ~log10(sand) , data = Data)
#view model summary to record results for supplementary tables
summary(model19)

# Get the summary of the linear model
model_summary19<- summary(model19)

# Extract relevant statistics and format them to 3 significant figures
adj_r219<- format(model_summary19$adj.r.squared, digits = 2)
p_value19<- format(model_summary19$coefficients[2, 4], digits = 2)
f_stat19<- format(model_summary19$fstatistic[1], digits = 2)
std_error19<- format(model_summary19$sigma, digits = 2)

#back transform the confidence intervals and predict the lm line 
#(with variable suffix)
pred_data19 <- data.frame(
  sand = seq(min(Data$sand),
             max(Data$sand),
             length.out = 100)
)
pred19 <- predict(
  model19,
  newdata = pred_data19,
  interval = "confidence"
)
pred_data19$fit <- 10^pred19[, "fit"]
pred_data19$lwr <- 10^pred19[, "lwr"]
pred_data19$upr <- 10^pred19[, "upr"]

#plotting the graph
sand <- ggplot(Data, aes(x = sand , y = plantN, shape = location)) +
  geom_point(size =3) +
  geom_ribbon(
    data = pred_data19,
    aes(x = sand, ymin = lwr, ymax = upr),
    inherit.aes = FALSE,
    alpha = 0.2,
    fill = "grey70"
  ) +
  geom_line(
    data = pred_data19,
    aes(x = sand, y = fit),
    inherit.aes = FALSE,
    colour = "red"
  ) +
  scale_shape_manual(values = c(16, 17, 15, 18, 1)) +
  theme_pubr() +
  annotate("text", x = min(Data$sand ), y = max(Data$plantN) + 9,
           label = paste0("'Adj. ' * italic(R)^2 == ", adj_r219),
           parse = TRUE, size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$sand ), y = max(Data$plantN) + 7,
           label = paste("SE =", std_error19),
           size =  3.5, hjust = 0) +
  annotate("text", x = min(Data$sand ), y = max(Data$plantN) + 5,
           label = paste0("italic(p) == ", p_value19),
           parse=TRUE, size = 3.5, hjust = 0) +
  annotate("text", x = min(Data$sand ), y = max(Data$plantN) + 3,
           label = paste0("italic(F) == ", f_stat19),
           parse = TRUE, size =  3.5, hjust = 0) +
  xlab(expression("% sand content")) +
  ylab(expression("Plant N uptake (mg N kg"^-1*" dry soil)")) +
  scale_x_continuous(breaks=pretty_breaks() )+
  scale_y_continuous(breaks= seq(0,30, by=5),limits = c(0, 30))+
  theme(
    axis.text = element_text(size = font_size),
    axis.title = element_text(size = font_size),
    plot.title = element_text(size = font_size),
    plot.subtitle = element_text(size = font_size),
    legend.position = "none")

##To retrieve the legend for 'location' do the following
#re-produce the any plot and replace:
legend.position = "none"
#with
legend.position = "bottom"
#and resize to:
ggsave(filename = "filename_legend.svg",
       plot = plotname,
       width = 14.5,    # width in cm
       height = 8,     # height in cm
       units = "cm")

