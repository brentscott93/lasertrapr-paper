library(data.table)
library(ggplot2)
library(cowplot)
library(ggtext)
library(RColorBrewer)

basesize <- 9
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))

colorz <- c("#894ceb", "#2d941e")


trace75 <- fread("data/mini-ensemble/75_ug-mL_obs-01_trap-data.csv")
trace75$time_dp <- 1:nrow(trace75)
trace75 <- trace75[(23.57*5000):(24.31*5000)]



trace75_events <- fread("data/mini-ensemble/75_ug-mL_obs-01_mini-measured-events.csv")
trace75_events <- trace75_events[event_start >= trace75$time_dp[1] & event_stop <= tail(trace75$time_dp, 1)]

(
gganalysis <-
ggplot()+
  geom_point(data = trace75,
             aes(x = time_dp,
                 y = processed_bead),
             alpha = 0.5,
             shape = 16,
             color = "grey60")+
  geom_line(data = trace75,
            aes(x = time_dp,
                y = run_mean_overlay),
                color = "black",
            linewidth = 1)+
  geom_line(aes(x = trace75$time_dp, y = 8),
            linetype = "dashed",
            color = "black",
            linewidth = 1)+
  annotate("point",
           x = trace75_events$event_start[1],
           y = 8,
           shape = 24,
           fill = "green3",
           size = 3)+
  annotate("point",
           x = trace75_events$event_stop[1],
           y = 8,
           shape = 25,
           fill = "red3",
           size = 3)+
  annotate("point",
           x = trace75_events$peak_nm_index[1],
           y = trace75_events$displacement_nm,
           shape = 25,
           fill = "gold",
           size = 2.5)+
  xlab("Time (Datapoints)")+
  ylab("Displacement (nm)")+
  scale_y_continuous(breaks = seq(0, 250, by = 50))+
  theme_linedraw(basesize)+
  theme(
    panel.border = element_rect(color = "black", linetype = "dashed", fill = NA, size = 0.75)
  )
)





ylim1 <- c(-100, 300)
mini_trace_75 <- readRDS("data/mini-ensemble/75_ug-ml_2023-08-16_obs-01_23.5767-28.6171.rds")+
  coord_cartesian(ylim = ylim1)+
  ggtitle("75 &micro;g/mL")+
  annotate("rect", xmin = 0, xmax = 3900, ymin = -50, ymax = 300, color = "black", fill = NA, linetype = "dashed")+
  theme(
    plot.title = element_markdown(hjust = 0.5, size = 7, face = "bold")
  )
mini_trace_75
## mini_trace_75 <- readRDS("data/mini-ensemble/75_ug-ml_2023-08-16_obs-11_10.9012-13.3541.rds")


mini_trace_25<- readRDS("data/mini-ensemble/25_ug-ml_2022-02-22_obs-06_1.0516-3.31.rds")+
  coord_cartesian(ylim = ylim1)+
  ggtitle("25 &micro;g/mL")+
  theme(
    plot.title = element_markdown(hjust = 0.5, size = 7, face = "bold")
  )
## mini_trace_25<- readRDS("data/mini-ensemble/25_ug-ml_2022-02-22_obs-14_27.3778-29.5887.rds")
## mini_trace_25

raw_traces <- plot_grid(mini_trace_25, mini_trace_75, nrow = 1, labels = letters, label_size = basesize)

## ggforce_box <- readRDS("data/mini-ensemble/2023-11-01_mini-force-box-plot.rds")

mini_events <- fread("data/mini-ensemble/2023-11-01_project_lasertrapr-paper_mini-ensemble_all-measured-events.csv")

mini_events$conditions <- sub(pattern = "_ug-ml", replacement = "  <br>&micro;g/mL", mini_events$conditions)



(
  ggforce_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions,
                   y = force,
                   fill = conditions),
               outlier.size = 0.5
               ## width = 0.5
               )+
    xlab("")+
    ylab("Force (pN)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none",
    axis.text.x = element_markdown(size = 6.5)
    )
)


(
  ggforce_ecdf <-
  ggplot(mini_events)+
  stat_ecdf(aes(   x = force,
                   color = conditions),
            linewidth = 1, pad = F)+
    xlab("Force (pN)")+
    ylab("Probability")+
    ggtitle("Peak Forces")+
    ## scale_y_log10()+
    coord_cartesian(xlim = c(0, NA))+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
)

ggforce <-
  ggdraw(ggforce_ecdf)+
  draw_plot(ggforce_box, x = 0.4, y = 0.12, width = 0.5, height = 0.7)

(
  ggtime_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions,
                   y = time_on_ms,
                   fill = conditions),
               outlier.size = 0.5
               ## width = 0.5
               )+
    xlab("")+
    ylab("Time (ms)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none",
    axis.text.x = element_markdown(size = 6.5)
    )
)


(
  ggtime_ecdf <-
  ggplot(mini_events)+
  stat_ecdf(aes(   x = time_on_ms,
                   color = conditions),
            linewidth = 1, pad = F)+
    xlab("Time (ms)")+
    ylab("Probability")+
    ggtitle("Total Attachment Durations")+
    ## scale_y_log10()+
    coord_cartesian(xlim = c(0, 1000))+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
)


(ggtime <-
  ggdraw(ggtime_ecdf)+
  draw_plot(ggtime_box, x = 0.4, y = 0.12, width = 0.5, height = 0.7)
  )



## (
##   ggforcetime <-
##   ggplot(mini_events)+
##   geom_point(aes(x = force, y = time_on_ms, color = conditions), alpha = 0.5, size = 1, shape = 16)+
##     ylab("Time (ms)")+
##     xlab("Force (pN)")+
##     facet_wrap(~conditions)+
##     scale_color_manual(values = colorz)+
##     theme(
##     legend.position = "none",
##     strip.background = element_rect(fill = "white"),
##     strip.text = element_text(face = "bold")
##     )
## )


bottom <- plot_grid(gganalysis,
                    ggforce,
                    ggtime,
                    ## ggforcetime,
                    nrow = 1,
                    rel_widths = c(1, 1, 1),
                    labels = c("c", "d", "e"),
                    label_size = basesize)
plot_grid(raw_traces, bottom, nrow = 2)



mini_events[, time_to_peak := (peak_nm_index-event_start)/5]
mini_events[, velocity := displacement_nm/time_to_peak]


(
ggt2p_ecdf <-
  ggplot(mini_events)+
  stat_ecdf(aes(time_to_peak, color = conditions), pad = F, size = 1)+
  coord_cartesian(xlim = c(0, 1000))+
  scale_color_manual(values = colorz)+
    xlab("Time (ms)")+
    ylab("Probability")+
  ggtitle("Time to Peak Force")+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
  )


(
  ggt2p_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions,
                   y = velocity,
                   fill = conditions),
               outlier.size = 0.5
               ## width = 0.5
               )+
    xlab("")+
    ylab("Time (ms)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none",
    axis.text.x = element_markdown(size = 6.5)
    )
)


(ggt2p <-
  ggdraw(ggt2p_ecdf)+
  draw_plot(ggt2p_box, x = 0.4, y = 0.12, width = 0.5, height = 0.7)
  )







(
ggvelocity_ecdf <-
  ggplot(mini_events)+
  stat_ecdf(aes(velocity, color = conditions), pad = F, size = 1)+
  coord_cartesian(xlim = c(0, 25))+
  scale_color_manual(values = colorz)+
    xlab("Velocity (nm/ms)")+
    ylab("Probability")+
  ggtitle("Velocity to Peak Force")+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
  )


(
  ggvelocity_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions,
                   y = velocity,
                   fill = conditions),
               outlier.size = 0.5
               ## width = 0.5
               )+
    xlab("")+
    ylab("Velocity (nm/ms)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none",
    axis.text.x = element_markdown(size = 6.5)
    )
)


(ggvelocity <-
  ggdraw(ggvelocity_ecdf)+
  draw_plot(ggvelocity_box, x = 0.4, y = 0.12, width = 0.5, height = 0.7)
  )




mini_events[, time_at_peak := (event_stop-peak_nm_index)/5]

(
ggtimeatpeak_ecdf <-
  ggplot(mini_events)+
  stat_ecdf(aes(time_at_peak, color = conditions), pad = F, size = 1)+
  coord_cartesian(xlim = c(0, 500))+
  scale_color_manual(values = colorz)+
    xlab("Time (ms)")+
    ylab("Probability")+
  ggtitle("Time from Peak Force to Detachment")+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
  )


(
  ggtimeatpeak_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions,
                   y = time_at_peak,
                   fill = conditions),
               outlier.size = 0.5
               ## width = 0.5
               )+
    xlab("")+
    ylab("Time (ms)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none",
    axis.text.x = element_markdown(size = 6.5)
    )
)


(ggtimeatpeak <-
  ggdraw(ggtimeatpeak_ecdf)+
  draw_plot(ggtimeatpeak_box, x = 0.4, y = 0.12, width = 0.5, height = 0.7)
  )

bottom2 <- plot_grid(ggt2p, ggvelocity, ggtimeatpeak, nrow = 1, labels = c("f", "g", "h"), label_size = basesize)

plot_grid(raw_traces, bottom, bottom2, nrow = 3)




png(filename = "img/figure-4-new.png", width = 180, height = 150, units = "mm", res = 200)
plot_grid(raw_traces, bottom, bottom2, nrow = 3)
dev.off()
