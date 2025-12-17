library(data.table)
library(ggplot2)
library(cowplot)
library(ggtext)
library(RColorBrewer)

basesize <- 6
theme_set(theme_cowplot(basesize)+theme(plot.title = element_text(hjust = 0.5, size = 7)))

colorz <- c("#894ceb", "#2d941e")

ylim1 <- c(-100, 300)
mini_trace_75 <- readRDS("data/mini-ensemble/75_ug-ml_2023-08-16_obs-01_23.5767-28.6171.rds")+
  coord_cartesian(ylim = ylim1)+
  ggtitle("75 &micro;g/mL")+
  theme(
    plot.title = element_markdown(hjust = 0.5, size = 7, face = "bold")
  )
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



(
  ggforce_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions, y = force, fill = conditions))+
    xlab("")+
    ylab("Force (pN)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
)



(
  ggtime_box <-
  ggplot(mini_events)+
  geom_boxplot(aes(x = conditions, y = time_on_ms, fill = conditions))+
    xlab("")+
    ylab("Time (ms)")+
    scale_y_log10()+
    scale_fill_manual(values = colorz)+
    theme(
    legend.position = "none"
    )
)




(
  ggforcetime <-
  ggplot(mini_events)+
  geom_point(aes(x = force, y = time_on_ms, color = conditions), alpha = 0.5, size = 1, shape = 16)+
    ylab("Time (ms)")+
    xlab("Force (pN)")+
    facet_wrap(~conditions)+
    scale_color_manual(values = colorz)+
    theme(
    legend.position = "none",
    strip.background = element_rect(fill = "white"),
    strip.text = element_text(face = "bold")
    )
)


bottom <- plot_grid(ggforce_box, ggtime_box, ggforcetime, nrow = 1, rel_widths = c(1, 1, 2), labels = c("c", "d", "e"), label_size = basesize)

plot_grid(raw_traces, bottom, nrow = 2)
