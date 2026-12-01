library(suncalc)


dates <- seq(as.Date("2026-1-1"), as.Date("2026-12-31"), by = "day")
rawTimes<-getSunlightTimes(date=dates,
  lat= 44.5646,
                 lon=-123.2620,
                 keep=c("solarNoon", "sunrise", "sunset","night"),
  tz= "America/Los_Angeles")


library(lubridate)
View(rawTimes)

sunsetMin<-hour(as_datetime(rawTimes$sunset))*60+minute(as_datetime(rawTimes$sunset))
sunsetMin<-data.frame(day=1:365, sunsetMin)

library(ggplot2)

sunsetMin |> 
  filter(diff < 10) |> 
  filter(diff > -10) |> 
  ggplot(aes(day, sunsetMin, colour=diff))+geom_point()+
  geom_vline(xintercept = 45, linetype = "dashed", color = "red")+
  geom_vline(xintercept = 304, linetype = "dashed", color = "red")+
  geom_hline(yintercept=1168, linetype = "dashed", colour="blue")+
  scale_colour_viridis_c()
  

library(dplyr)
sunsetMin<-sunsetMin |> 
  mutate(diff = G)
G<-sunsetMin$sunsetMin[-1] - sunsetMin$sunsetMin[-nrow(sunsetMin)]
G<-append(G, 1, after=364)

max(sunsetMin$sunsetMin)
