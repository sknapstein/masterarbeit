library(ggplot2)
library(lubridate)
library(ggrepel)
library(here)

quarters.poppyseason <- data.frame(Periods = c("1", "2", "3","4", "most poppies are planted",
                                             "main planting season north-east and minor season south","main planting season north-east and minor season south", "harvest season"),
                                 start = ymd(c("2021-01-01", "2021-04-01", "2021-07-01", "2021-10-01", "2021-10-15", "2021-12-01", "2021-01-01","2021-04-01")),
                                 end = ymd(c("2021-03-31", "2021-06-30", "2021-09-30", "2021-12-31", "2021-11-30", "2021-12-31", "2021-03-31","2021-07-31")),
                                 event.type = c(rep("Quarters", 4), rep("Poppy season", 4)))

seasons.tl <- ggplot() + geom_segment(data = quarters.poppyseason,
                                    mapping = aes(x = start, xend = end,
                                                  y = event.type, yend = event.type,
                                                  colour = Periods),
                                    linewidth = 2) +  scale_color_manual(values = c("1" = "red", "2"="blue", "3"="darkgreen", "4"="purple", "most poppies are planted" = "lightblue" , "main planting season north-east and minor season south" = "lightgreen", "harvest season" = "orange"))  +
  scale_y_discrete(name = "",
                   expand = expansion(mult = c(1, 0.5))) +
    scale_x_date(name = "", date_breaks = "3 months", date_labels = "%B") +
  theme_minimal()
  
seasons.tl

ggsave(here("output", "seasons_timeline.png"), plot = seasons.tl, width = 10, height = 2.5, dpi = 300)

