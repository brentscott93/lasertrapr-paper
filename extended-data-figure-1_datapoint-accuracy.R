library(data.table)
library(ggplot2)
library(cowplot)

basesize <- 8
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))


td  <- fread("data/simulated-data/single-molecule-datapoint-accuracy/trap-data.csv")

me <- fread("data/simulated-data/single-molecule-datapoint-accuracy/measured-events.csv")



rle_obj <- do.call('cbind', rle(td$state))
rle_df <- as.data.table(rle_obj)

rle_df[, cumsum2 := cumsum(lengths)]

event_minus1 <- head(rle_df, -1)
event_starts <- event_minus1[values == 1, .(true_start = cumsum2+1)]
event_stops <- rle_df[values == 2, .(true_stop = cumsum2+1)]

true_event_starts <- cbind(event_starts, event_stops)
event_comparison <- cbind(true_event_starts,
                          app_start = me$cp_event_start_dp,
                          app_stop = me$cp_event_stop_dp)
event_comparison[, `:=`(start_diff = app_start - true_start,
                        stop_diff = app_stop - true_stop)]
#}

## ec1 <-
##   ggplot(event_comparison)+
##   geom_histogram(aes(start_diff/5000*1000),
##                  fill = "green",
##                  color = "black",
##                  bins = 50)+
##   #stat_ecdf(aes(start_diff))+
##   xlab("Time (ms)")+
##   ggtitle("Start of Event Misalignment")+
##   theme_linedraw()+
##   scale_y_continuous(expand = expansion(c(0, 0.15)))+
##   theme(
##     panel.grid = element_blank(),

##   )


ec2 <-
  ggplot(event_comparison)+
  # geom_histogram(aes(start_diff/5000),
  #                fill = "green",
  #                color = "black",
  #                bins = 50)+
  stat_ecdf(aes(start_diff/5000*1000), color = "green")+
  geom_vline(aes(xintercept = 0), linetype = "dashed")+
  annotate("text", x = 0, y = 0.5, label = "True event start", hjust = -0.5, size = 3)+
  annotate("segment", x = 0.6, y = 0.5, xend = 0.1, yend = 0.5,
         arrow = arrow(type = "closed", length = unit(0.02, "npc")))+
  scale_x_continuous(breaks = seq(-5, 5, by = 1))+
  ylab("Cumulative Probability")+
  xlab("Milliseconds of misalignment")+
  ggtitle("Start of event")

  ## theme_linedraw(8)+
  ## theme(
  ##   panel.border = element_blank()
  ## )

## ec_start <-
##   ggdraw(ec1)+
##   draw_plot(ec2, 0.3, 0.25, 0.5, 0.6)


## ec3 <-
##   ggplot(event_comparison)+
##   geom_histogram(aes(stop_diff/5000*1000),
##                  fill = "red",
##                  color = "black",
##                  bins = 50)+
##   xlab("Time (ms)")+
##   ggtitle("End of Event Misalignment")+
##   theme_linedraw()+
##   scale_y_continuous(expand = expansion(c(0, 0.15)))+
##   theme(
##     panel.grid = element_blank(),
##   )

ec4 <- 
  ggplot(event_comparison)+
  # geom_histogram(aes(start_diff/5000),
  #                fill = "green",
  #                color = "black",
  #                bins = 50)+
  stat_ecdf(aes(stop_diff/5000*1000), color = "red")+
  geom_vline(aes(xintercept = 0), linetype = "dashed")+
  annotate("text", x = 0, y = 0.5, label = "True event end", hjust = -0.5, size = 3)+
  annotate("segment", x = 0.6, y = 0.5, xend = 0.1, yend = 0.5,
         arrow = arrow(type = "closed", length = unit(0.02, "npc")))+
  scale_x_continuous(breaks = seq(-5, 5, by = 1))+
  ylab("Cumulative Probability")+
  xlab("Milliseconds of misalignment")+
  ggtitle("End of event")

  ## theme_linedraw(8)+
  ## theme(
  ##   panel.border = element_blank()
  ## )


ec_stop <-
  ggdraw(ec3)+
  draw_plot(ec4, 0.3, 0.25, 0.5, 0.6)


ec_table <- event_comparison[, .(start_miss_avg = mean(start_diff),
                     start_miss_median = median(start_diff),
                     stop_miss_avg = mean(stop_diff),
                     stop_miss_median = median(stop_diff))]

## ec_table <- ggpubr::ggtexttable(ec_table, rows = NULL, theme = ttheme("minimal"))

## plot_grid(ec_start, ec_stop, ncol = 1, rel_heights = c(1, 1, 0.5), labels = "auto")

png(filename = "img/extended-data-figure-1.png", width = 180, height = 60, units = "mm", res = 200)
plot_grid(ec2, ec4, labels = c("a", "b"), label_size = 10)
dev.off()
