#this is the code to make amazing animations with ggplot2
#these animations render on the CPU NOT THE GPU
library(gganimate)
library(ggplot2)
library(lubridate)

#here is the basic example from the readme
ggplot(mtcars, aes(factor(cyl), mpg)) +
  geom_boxplot() +
  # Here comes the gganimate code
  transition_states(
    gear,
    transition_length = 2,
    state_length = 1
  ) +
  enter_fade() +
  exit_shrink() +
  ease_aes('sine-in-out')

#lets make a scatterplot swarm with some data we know with distict transition states
#some music data would be great, lets prep the material

year2k<-hot_long |> filter(year(ymd(hot_long$WeekID)) == 2000)

#also lets add what week of the year it was
year2k<-year2k |> mutate(week = week(ymd(WeekID)))

#step one make a scatterplot
#lets get songs only that were in the top 5

year2k |> filter(Week.Position <2) |> 
  ggplot(aes(Weeks.on.Chart, Previous.Week.Position, colour=Song))+geom_point()

#that was neat, lets add our animation code
#every song in the top 10
year2k |> filter(Week.Position <10) |> 
  ggplot(aes(danceability, energy, colour=tempo))+
  #we need to encode data in the GEOMS
  geom_text(aes(label=Song))+
  #because the colors actually have a big spread...
  scale_color_viridis_c()+
  transition_states(
    #groups by weeks
    week,
    transition_length = 2,
    state_length = 1
  ) +
  enter_fade() +
  exit_shrink() +
  ease_aes('sine-in-out')


#lets encode more discrete space; watch songs EXIT on the right
year2k |> filter(Week.Position <10) |> 
  ggplot(aes(Week.Position, Weeks.on.Chart, colour=tempo))+
  #we need to encode data in the GEOMS
  geom_text(aes(label=Song))+
  #because the colors actually have a big spread...
  scale_color_viridis_c()+
  transition_states(
    #groups by weeks
    week,
    transition_length = 2,
    #longer states
    state_length = 3
  ) +
  enter_fade() +
  exit_shrink() +
  ease_aes('sine-in-out')



year2k |> filter(Week.Position <10) |> 
  ggplot(aes(Week.Position, Weeks.on.Chart, colour=tempo))+
  #we need to encode data in the GEOMS
  geom_text(aes(label=Song))+
  #because the colors actually have a big spread...
  scale_color_viridis_c()+
  transition_states(
    #groups by weeks
    week,
    transition_length = 2,
    #longer states
    state_length = 3
  ) +
  enter_fade() +
  exit_fade() +
  ease_aes('linear')+view_step()


#lets store this
anim1 <- ggplot(year2k, aes(Week.Position, Weeks.on.Chart, colour=Peak.Position)) +
  geom_text(aes(label=Song)) +scale_color_gradient(low = "black", high = "#FFCC80")+
  labs(title = "{closest_state}") +
  transition_states(week, transition_length = 3, state_length = 3) +
  enter_fade() +
  exit_fade()
anim1

#for your consideration from the readme

library(gapminder)

ggplot(gapminder, aes(gdpPercap, lifeExp, size = pop, colour = country)) +
  geom_point(alpha = 0.7, show.legend = FALSE) +
  scale_colour_manual(values = country_colors) +
  scale_size(range = c(2, 12)) +
  scale_x_log10() +
  facet_wrap(~continent) +
  # Here comes the gganimate specific bits
  labs(title = 'Year: {frame_time}', x = 'GDP per capita', y = 'life expectancy') +
  transition_time(year) +
  ease_aes('linear')

#lets do a graphic like this with planes...

library(nycflights23)
flights |> group_by(flight) |> count() |> arrange(desc(n))
glimpse(flights)

#what if we want to see the delay on each side each day by airport with a carrier by month?
#WARNING this might over tax your resoures
flights |> ggplot(aes(dep_delay, arr_delay, colour=carrier))+ geom_density_2d(na.rm = TRUE)+
  #many little animations
  facet_grid(carrier~origin)+
  transition_states(month, transition_length = 3, state_length = 3) +
  labs(title = "{closest_state}")+
  ease_aes("sine-in-out")

#or this extremely complex number

flights |> mutate(yearday = yday(ymd_hms(time_hour))) |> ggplot(aes(dep_delay, arr_delay, colour=distance))+ geom_text(aes(label=carrier))+
  #many little animations
  facet_grid(carrier~origin)+
  transition_states(yearday, transition_length = 3, state_length = 3) +
  labs(title = "{closest_state}")+
  ease_aes("sine-in-out")
