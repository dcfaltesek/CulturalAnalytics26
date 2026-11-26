#to run this code you need an API key for GOOGlE - they give you a ton of free runs but want a credit card on file
(map <- get_googlemap("los angeles", zoom = 12))

ggmap(map)

#lets see some maps
get_googlemap("minneapolis, minnesota", zoom = 12, maptype = "satellite") |> ggmap()
get_googlemap("minneapolis, minnesota", zoom = 12, maptype = "hybrid") |> ggmap()
get_googlemap("minneapolis, minnesota", zoom = 12, maptype = "roadmap") |> ggmap()
get_googlemap("portland, oregon", zoom = 12, maptype = "satellite") |> ggmap()
get_googlemap("portland, oregon", zoom = 12, maptype = "hybrid") |> ggmap()
get_googlemap("portland, oregon", zoom = 12, maptype = "roadmap") |> ggmap()

#lets get some locations to map in porland
#there is a dataset called map_data
map_data

#slightly alternative method in the current version of ggmap for adding dots

#method for mapping with a stable map call
pdx<-get_googlemap("portland, oregon", zoom = 12, maptype = "roadmap")

#open the pipe with the underlying map so we don't need to call google agan and again
pdx |> ggmap()+
  #now we are adding our points in a normal GGPLOT like way but IN the GEOM itself
geom_point(
  aes(lon, lat, colour=Name), data = map_data, 
  shape = 21)

#lets do this with a bunch of locations around New York City
#lets set our sig figs to be a ton. 
options(pillar.sigfig = 12)

#here are some great spots in NYC
NYC <- c(
  "Katz Delicatessen NYC",
  "Peter Luger on Broadway New York",
  "Union Square Cafe near NYU",
  "Momofuku Noodle Bar East Village NYC"
)
NYC_locations<-geocode(NYC, output = "more")
NYC_locations

nyc_basemap<-get_googlemap("manhattan new york city", zoom = 12, maptype = "roadmap")

#lets have a look
nyc_basemap |> ggmap()

#before we make our map, lets make a more complet dataset
nyc_complete<-bind_cols(NYC_locations, NYC)
#slight error in the column name, clean that up
colnames(nyc_complete)[10]<-"name"

#now we add our dots
nyc_basemap |> ggmap()+geom_point(aes(lon, lat, colour=name), data=nyc_complete)

#how about a little BASE R to get two places to compare
A<-nyc_complete[1,10]
B<-nyc_complete[2, 10]

#this function wants STRINGS so lets manage the DATA TYPE
distance<-mapdist(from = as.character(A), to = as.character(B))

#now what if we really like to party?
#provided by the corvallis police department crime analytics division
#lets start with 1000
short_noise<-corvallis_noise |> sample_n(1000)
corvegas<-geocode(short_noise$ADDRESS)
#about 5% of the addresses failed to look up. Again, this is older data.
#took about two minutes to get all the addresses

#lets have a look
glimpse(corvegas)
#so the errors populated as NA

#lets rejoin the data in order
corvallis_party<-bind_cols(corvegas, short_noise)

#before we get our map, lets calculate the zoom we need
calc_zoom(lon, lat, data=corvallis_party)

#system recommends 4
corvallis_basemap<-get_googlemap("corvallis oregon", zoom = 4, maptype = "roadmap")

corvallis_basemap |> ggmap() + 
  geom_point(aes(lon, lat, colour=NATURE.CODE), data=corvallis_party)

#oops, the addrss information ended up in all kinds of random places. Bad google bad. 
#lets see what we got in town at least
corvallis_basemap<-get_googlemap("corvallis oregon", zoom = 13, maptype = "roadmap")
corvallis_basemap |> ggmap() + 
  geom_point(aes(lon, lat, colour=NATURE.CODE), data=corvallis_party)
