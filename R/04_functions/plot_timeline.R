library(ggplot2)
library(lubridate)
library(ggrepel)
library(here)

#daten bestimmen

dates.tb <-
  data.frame(what = c("Taliban Takeover", "Poppy Ban declared", "End of grace period", "Start of new \n Sowing Season"),
             when = ymd(c("2021-08-15", "2022-04-03", "2022-06-03", "2022-10-15")),
             series = "Events")

#perioden bestimmen

periods.tb <-
  data.frame(Periods = c("poppy\nharvest\nseason",
                         "poppy\nharvest\nseason"),
             start = ymd(c("2022-04-01", "2023-04-01")),
             end = ymd(c("2022-07-31", "2023-07-31")),
             series = "Events")

#schöner plot

Sys.setlocale("LC_TIME", "en_US.UTF-8")


timeline <- ggplot(dates.tb, aes(x = when, y = series)) +
  geom_line() +
  geom_segment(data = periods.tb,
               mapping = aes(x = start, xend = end,
                             y = series, yend = series,
                             colour = Periods),
               linewidth = 2) +  scale_color_manual(values = c("poppy\nharvest\nseason" = "darkgreen")) +
  #das sind vertikale linien
  geom_vline(
    xintercept = as.numeric(ymd(c( "2022-04-01", "2023-04-01"))),
    linetype = "dashed",
    color = "red",
    linewidth = 0.6) +
  geom_point() +
  geom_text_repel(aes(label = what),
                  direction = "y",
                  point.padding = 0.5,
                  hjust = 0,
                  box.padding = 1,
                  seed = 123) +
  scale_x_date(name = "",
               breaks = ymd(c("2021-08-15", "2022-04-03", "2022-06-03", "2022-10-15","2023-04-01")),
               date_labels = "%B %y",
               expand = expansion(mult = c(0.12, 0.12)),
               limits = c(ymd("2021-07-01"), ymd("2023-10-01"))
               ) +
  scale_y_discrete(name = "") +
  theme_minimal() +
  theme(legend.position = "top")

timeline

ggsave(here("output", "poppy_events_timeline.png"), plot = timeline, width = 8, height = 3, dpi = 300)


#timeline vereinfacht für event study 2022

dates.tb <-
  data.frame(what = c("Taliban come to power", "Poppy Ban declared", "End of grace period"),
             when = ymd(c("2021-08-15", "2022-04-03", "2022-06-03")),
             series = "Events")

#perioden bestimmen

periods.tb <-
  data.frame(Periods = c("poppy\nharvest\nseason",
                         "poppy\nharvest\nseason"),
             start = ymd(c("2022-04-01", "2023-04-01")),
             end = ymd(c("2022-07-31", "2023-07-31")),
             series = "Events")

#schöner plot

timeline_22 <- ggplot(dates.tb, aes(x = when, y = series)) +
  geom_line() +
  geom_segment(data = periods.tb,
               mapping = aes(x = start, xend = end,
                             y = series, yend = series,
                             colour = Periods),
               linewidth = 2) +  scale_color_manual(values = c("poppy\nharvest\nseason" = "darkgreen")) +
  #das sind vertikale linien
  geom_vline(
    xintercept = as.numeric(ymd(c( "2022-04-01"))),
    linetype = "dashed",
    color = "red",
    linewidth = 0.6) +
  geom_point() +
  geom_text_repel(aes(label = what),
                  direction = "y",
                  point.padding = 0.5,
                  hjust = 0,
                  box.padding = 1,
                  seed = 123) +
  scale_x_date(name = "",
               breaks = ymd(c("2021-08-15", "2022-04-03", "2022-06-03", "2022-10-15","2023-04-01")),
               date_labels = "%B %y",
               expand = expansion(mult = c(0.12, 0.12)),
               limits = c(ymd("2021-07-01"), ymd("2023-10-01"))
  ) +
  scale_y_discrete(name = "") +
  theme_minimal() +
  theme(legend.position = "top")



ggsave(here("output", "poppy_events_timeline_22.png"), plot = timeline_22, width = 8, height = 3, dpi = 300)









#timeline mit quarters


#hier jetzt noch quarters einfügen
periods_q.tb <-
  data.frame(Periods = c("poppy\nharvest\nseason","poppy\nharvest\nseason",
                         "1", "2", "3","4"),
             start = ymd(c("2022-04-01", "2023-04-01",
                           "2021-01-01", "2021-04-01", "2021-07-01", "2021-10-01")),
             end = ymd(c("2022-07-31", "2023-07-31",
                         "2021-03-31", "2021-06-30", "2021-09-30", "2021-12-31")),
             series = c(rep("Poppy season", 2), rep("Quarters", 4)))

#zweiter schöner plot

timeline_q <- ggplot(dates.tb, aes(x = when, y = series)) +
  geom_line() +
  geom_segment(data = periods_q.tb,
               mapping = aes(x = start, xend = end,
                             y = series, yend = series,
                             colour = Periods),
               linewidth = 2) +  scale_color_manual(values = c("poppy\nharvest\nseason" = "darkgreen", "1" = "red", "2"="blue", "3"="darkgreen", "4"="purple")) +
  #das sind vertikale linien
  geom_vline(
    xintercept = as.numeric(ymd(c( "2022-04-01", "2023-04-01"))),
    linetype = "dashed",
    color = "black",
    linewidth = 0.6) +
  geom_point() +
  geom_text_repel(aes(label = what),
                  direction = "y",
                  point.padding = 0.5,
                  hjust = 0,
                  box.padding = 1,
                  seed = 123) +
  scale_x_date(name = "", date_breaks = "3 months", date_labels = "%B %y",
               expand = expansion(mult = c(0.12, 0.12)),
               limits = c(ymd("2021-07-01"), ymd("2023-10-01"))
  ) +
  scale_y_discrete(name = "") +
  theme_minimal() +
  theme(legend.position = "top")

timeline_q

ggsave(here("output", "poppy_events_timeline_q.png"), plot = timeline, width = 8, height = 3, dpi = 300)


