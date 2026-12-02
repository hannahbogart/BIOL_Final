##PAR file for Hannah
##using 2025 compiled PAR data

#set working directory
#setwd("/Users/natalielounsbury/Library/CloudStorage/OneDrive-USNH 2/AgroecologyLab/ROLO/ROLO_Analyses/")

library(dplyr)
library(tidyverse)
library(lubridate)
library(ggplot2)

#read in file using tidyverse and read_csv (vs. base R) because it cleans up commas
#and automatically recognizes time columns
par.dat <- read_csv("PAR_compiled_2025.csv")
str(par.dat)

##if you want to create new columns (e.g. light getting through or interception, do it here while dataset is still wide)
#this would be for fraction of light getting through canopy
#par.dat<-par.dat %>%
#mutate(B1_EWpct=B1_EW/Ambient)%>%
#mutate(B1_NSpct=B1_NS/Ambient)%>%
#mutate(B2_EWpct=B2_EW/Ambient)%>%
#mutate(B2_NSpct=B2_NS/Ambient)%>%
#mutate(B3_EWpct=B3_EW/Ambient)%>%
#mutate(B3_NSpct=B3_NS/Ambient)

#create a long (vs. wide) dataset 
par_long.dat<-pivot_longer(par.dat, cols="B1_EW_INT":"Ambient_Amb_Amb", names_to="logger", values_to = "par", values_drop_na = TRUE)

##separate out column for block and orientation
#recognize date; need to separate out time zone from datasheet in excel
par_long.dat$Date<-as.Date(par_long.dat$Date,"%m/%d/%y")
#add column for datetime
par_long.dat$datetime <- with(par_long.dat, ymd(par_long.dat$Date) + hms(par_long.dat$Time))
#add column for hour so can be averaged by hour
par_long.dat$hour<-hour(par_long.dat$Time)
#check structure
str(par_long.dat)
#separate block and orientation from one column to two
par_long.dat<- par_long.dat%>% 
  separate_wider_delim(logger, "_", names = c("Block", "Orientation", "Trt"))
#eliminate any outliers (should inspect first... )
#par_long.dat_filter<-par_long.dat%>%filter(par < 2000) #can use hobolink to visualize data
#and see if there are outliers

##Summarize weekly data by hour
parweek1.dat<-
  par_long.dat %>% filter(between(Date, as.Date('2025-07-03'), as.Date('2025-07-10')))

summary1.dat <- parweek1.dat%>% 
  group_by(Orientation,Trt, hour) %>% 
  summarise(mean_par=mean(par))

##plot 
parweek1.plot <- ggplot(data=summary1.dat, aes(x=hour, y=mean_par, group=Orientation)) + 
  geom_point(aes(color=Orientation))+
  geom_line(aes(color=Orientation))+
  ylim(0,2000)+
  facet_grid(~Trt)
parweek1.plot

##etc. for subsequent weeks or time periods


# Cumulative light --------------------------------------------------------

##separate cumulative analysis
par_longCS.dat<-par_long.dat %>% group_by(Block, Orientation, Trt) %>% mutate(CS = cumsum(par))
##sort by data on 9/21 only 
par_9_21_25.dat<-par.dat_long_cum %>%filter(datetime=="2025-09-21 00:05:00")%>% filter(Trt!="Amb")
