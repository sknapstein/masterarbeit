library(ggplot2)
library(lubridate)
library(ggrepel)
library(here)

#daten bestimmen

dates.tb <-
  data.frame(what = c("Taliban comes to power", "Poppy ban announced", "End of last poppy harvest season"),
             when = ymd(c("2021-08-15", "2022-04-03", "2022-07-31")),
             series = "Events")

#perioden bestimmen

periods.tb <-
  data.frame(Periods = c("poppy\nharvest\nseason",
                         "poppy\nharvest\nseason"),
             start = ymd(c("2022-04-01", "2023-04-01")),
             end = ymd(c("2022-07-31", "2023-07-31")),
             series = "Events")



#erster plot

ggplot(dates.tb, aes(x = when, y = event.type, label = what)) +
  geom_line(data = dates.tb,
            aes(x = when, y = series, group = series)) +
  geom_point(data = dates.tb,
             aes(x = when, y = series)) +
  geom_text(hjust = -0.3, angle = 45) +
  scale_x_date(name = "", date_breaks = "3 months") +
  scale_y_discrete(name = "") +
  theme_minimal() +
  theme(legend.position = "top")

#zweiter schöner plot

timeline <- ggplot(dates.tb, aes(x = when, y = series)) +
  geom_line() +
  geom_segment(data = periods.tb,
               mapping = aes(x = start, xend = end,
                             y = series, yend = series,
                             colour = Periods),
               linewidth = 2) +
  geom_point() +
  geom_text_repel(aes(label = what),
                  direction = "y",
                  point.padding = 0.5,
                  hjust = 0,
                  box.padding = 1,
                  seed = 123) +
  scale_x_date(name = "", date_breaks = "3 months", date_labels = "%d %B",
               expand = expansion(mult = c(0.12, 0.12))) +
  scale_y_discrete(name = "") +
  theme_minimal() +
  theme(legend.position = "top")

timeline

ggsave(here("output", "poppy_events_timeline"), plot = timeline, width = 10, height = 5, dpi = 300)




