#load packages  --------

library(tidyverse)
library(here)
library(ggbeeswarm)
library(RColorBrewer)
library(magick)
library(beepr)


#set our favourite plot theme ------
theme_set(theme_classic())

#read in cleanbeaches_new data

plotbeaches <- read_csv(here("data", "cleanbeaches_new.csv"))

# plot buglevels

plotbeaches %>%
  ggplot(aes(x = year, y = beachbugs)) +
  geom_point()

# summarise how many obs per year

plotbeaches %>%
  group_by(year) %>%
  summarise(obs = n())

# replotting bug levels by year using jitter

plotbeaches %>%
  ggplot(aes(x = year, y = beachbugs)) +
  geom_jitter()

plotbeaches %>%
  ggplot(aes(x = year, y = beachbugs)) +
  geom_quasirandom()

# plot bug levels by site

plotbeaches %>%
  na.omit() %>%
  ggplot(aes(x = site, y = beachbugs, color = year)) +
  geom_jitter() +
  coord_flip()

glimpse(plotbeaches)

# coerce year to be factor, not integer
plotbeaches$year <- as.factor(plotbeaches$year)

#glimpse to check

glimpse(plotbeaches)


# facet wrap ----------

plotbeaches %>%
  na.omit() %>%
  ggplot (aes(x = year, y = beachbugs, colour = site)) +
  geom_jitter() +
  facet_wrap(~ site)

# combine filter and ggplot

plotbeaches %>%
  na.omit() %>%
  filter(beachbugs < 1000) %>%
  ggplot(aes(x = year, y = beachbugs, color = site)) +
  geom_jitter() +
  facet_wrap(~ site)

plotbeaches %>%
  na.omit() %>%
  filter(beachbugs <1000) %>%
  filter (site %in% c("Coogee Beach", "Bondi Beach")) %>%
  ggplot(aes(x = year, y = beachbugs, color = site)) +
  geom_jitter() +
  facet_wrap(~ site)

# how to get ggplots out of R --------
# you can export image from the plots quadrant

ggsave(here("output", "coogeebondi.png"))

# boxes and violins -----
plotbeaches %>%
  na.omit() %>%
  ggplot( aes(x = site, y = logbeachbugs)) +
  geom_boxplot() +
  coord_flip()

plotbeaches %>%
  na.omit() %>%
  filter(buggier_site == TRUE) %>%
  ggplot(aes(x = year, y = logbeachbugs, color = year, fill = year)) +
  geom_violin() +
  facet_wrap(~ site)
 

#histogram -----

hist(plotbeaches$beachbugs)

plotbeaches %>%
  na.omit() %>%
  filter(site == "Clovelly Beach",
         year == "2018",
         logbeachbugs > 0) %>%
  ggplot(aes(x = logbeachbugs)) +
  geom_histogram(binwidth = 0.5)

# combination point

plotbeaches %>%
  na.omit() %>%
  filter(buggier_site == TRUE) %>%
  ggplot(aes(x = site, y = logbeachbugs)) +
  geom_boxplot() +
  geom_point(aes(color = year)) +
  coord_flip()

plotbeaches %>%
  na.omit() %>%
  filter(site == "Clovelly Beach") %>%
  ggplot(aes(x = year, y = logbeachbugs)) +
  geom_violin() +
  geom_quasirandom(aes(color = buggier_site))


# bar and column plots -----

# use geom_bar for freq/count data
plotbeaches %>%
  na.omit() %>%
  ggplot(aes(x = year)) +
  geom_bar() +
  facet_wrap(~ site)

# use geom_col for plotting a summary stat (default is sum)
plotbeaches %>%
  na.omit() %>%
  ggplot(aes(x = year, y = beachbugs)) +
  geom_col()

#checking what the geom_col is plotting
plotbeaches %>%
  na.omit() %>%
  group_by(year) %>%
  summarise(totalbugs = sum(beachbugs))

plotbeaches %>%
  na.omit() %>%
  group_by(year, site) %>%
  summarise(meanbugs = mean(beachbugs)) %>%
  ggplot(aes(x = year, y = meanbugs)) +
  geom_col() +
  facet_wrap(~site)

# error bars -----

plotbeaches %>%
  na.omit() %>%
  group_by(site) %>%
  summarise (mean = mean(beachbugs),
             sd = sd(beachbugs),
             n = n(),
             stderr = sd/sqrt(n)) %>%
  ggplot(aes(x = site, y = mean)) +
  geom_col() +
  coord_flip() +
  geom_errorbar(aes(x = site, ymin = mean-stderr, ymax = mean+stderr))



# correlation/scatter plots

raintemp <- read_csv(here("data", "rain_temp_beachbugs.csv"))

raintemp %>%
  na.omit() %>%
  filter(beachbugs > 500) %>%
  ggplot(aes(x = rain_mm, y = beachbugs, color = temp_airport)) +
  geom_point() +
  geom_smooth()


# changing things ----------

# get rid of grey and gridlines

raintemp %>%
  na.omit() %>%
  filter(beachbugs > 500) %>%
  ggplot(aes(x = rain_mm, y = beachbugs, color = temp_airport)) +
  geom_point() +
  geom_smooth() +
  theme_classic()


# change colour so it reflects cool is blue, hot is red

raintemp %>%
  na.omit() %>%
  filter(beachbugs > 500) %>%
  ggplot(aes(x = rain_mm, y = beachbugs, color = temp_airport)) +
  geom_point() +
  geom_smooth() +
  theme_classic() +
  scale_colour_gradient(low = "blue", high = "red")

#use palette for colours

display.brewer.all()

raintemp %>%
  na.omit() %>%
  filter(beachbugs > 500) %>%
  ggplot(aes(x = rain_mm, y = beachbugs, color = temp_airport)) +
  geom_point() +
  geom_smooth() +
  theme_classic() +
  scale_colour_distiller(palette = "RdYlBu")

# add titles and change axis labels ----

raintemp %>%
  na.omit() %>%
  filter(beachbugs > 500) %>%
  ggplot(aes(x = rain_mm, y = beachbugs, color = temp_airport)) +
  geom_point() +
  geom_smooth() +
  theme_classic() +
  scale_colour_distiller(name = "Temp (C)", palette = "RdYlBu") +
  labs(title = "Mean enterococci bacteria levels at Eastern suburbs \nbeaches as a function of rainfall and temperature",
       subtitle = "only day > 500",
       caption = "data from environment.nsw.gov.au",
       x = "Rainfall (mm)",
       y = "Mean enterococci levels")




