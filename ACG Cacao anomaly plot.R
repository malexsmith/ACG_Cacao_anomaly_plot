## R routine for making the anomaly plots for site temperature measurements archived at Smith, Alexander, 2023, "Temperature, precipitation and soil characteristics of Volcan Cacao - Area de Conservacion Guanacaste (ACG), Costa Rica", https://doi.org/10.5683/SP3/LQYQJZ, Borealis, V2, UNF:6:tBxW5aqQ9mNDdyIsHRxwvw== [fileUNF]

## In this example, a single site (the cloud forest at 1500m on Volcan Cacao - La Cima) has been selected. 


rm(list=ls())

library(ggplot2)
library(ggridges)
library(gridExtra) 
library(tidyverse)
library(viridis)
library(lubridate)
library(animation)
library(tidyr)
library(dplyr)
library(RColorBrewer)
library(data.table)
library(xts)
library(rcartocolor)
library(here)

lacima <- read.csv(here("lacimadata_from_260129.csv"))

lacima_2014 <- lacima %>% 
  filter(lacima$year == 2013:2014)
head(lacima_2014)
lacima_2014_avg_temp = mean(lacima_2014$Temp)
lacima_2014_avg_temp # 17.15707

x_lacima=lacima %>%
  group_by(DATES) %>%
  dplyr::summarise( average = mean(Temp), maximum = max(Temp), minimum = min(Temp))
x_lacima


x_lacima$difto2014 = x_lacima$average-lacima_2014_avg_temp
head(x_lacima)



theme_strip <- theme_minimal()+
  theme(axis.text.y = element_blank(),
        axis.line.y = element_blank(),
        axis.title = element_blank(),
        panel.grid.major=element_blank(),
        legend.title = element_blank(),
        axis.text.x=element_text(vjust=3),
        panel.grid.minor=element_blank(),
        plot.title=element_text(size=14,face="bold")
  )


col_strip = c("#CF597EFF", "#E88471FF","#EEB479FF", "#E9E29CFF","#9CCB86FF","#39B185FF","#009392FF")

x_lacima$date  <- as.Date(x_lacima$DATES)

final=ggplot(x_lacima, aes(x=date, y=difto2014, fill=difto2014)) + 
  geom_bar(stat="identity")+ 
  scale_y_continuous(expand=c(0,0))+
  scale_fill_gradientn(colors=rev(col_strip))+
  geom_smooth(method = "lm", se = TRUE) +
  ylab("Temperature change relative to 2014 average in °C")
final

limit <- max(abs(x_lacima$difto2014)) * c(-1, 1)

final = final + 
  scale_fill_carto_c(palette = 'Temps', limit = limit) 

anomaly_lacima=ggplot(x_lacima,aes(x=date,y=1,fill=difto2014))+
  geom_tile()+
  scale_fill_gradientn(colors=rev(col_strip))+
  guides(fill=guide_colorbar(barwidth = 1))+
  scale_y_continuous(labels = NULL) + # Hides the tick labels/values
  labs(title="La Cima Anomaly of Daily Average Temperature (as per 2014 avg)")
anomaly_lacima


pdf("lacima_anomaly_plots_260129.pdf", width = 12, height = 8) # Open a new pdf file
final
anomaly_lacima
dev.off()



