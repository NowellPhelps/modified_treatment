rm(list = ls())
library(tidyverse)
library(truncnorm)
library(grid)
library(gridExtra)


set.seed(1)
N <- 200
Z_1 <- runif(N, min = 20, max = 80)
Z_2 <- rbinom(N, 1, ifelse(Z_1 < 50, 0.6, 0.4))
X <- rnorm(N, mean = 9*Z_2 + 4.5*(1-Z_2), sd = 1*(1-Z_2)+ 1.5*Z_2)
Y <- rnorm(N, mean = 4.5 - X/20 - (Z_1-20)/40, sd = 1)

data <- data.frame(age = Z_1, 
                   urban = Z_2, 
                   pm = X, 
                   fev = Y, 
                   id = 1:N)

data$urban <- factor(data$urban, 
                     levels = c(0, 1), 
                     labels = c("Rural", "Urban"))

urban_fill_scale <- scale_fill_manual(name = "", 
                                        values = c("Rural" = "cyan3", 
                                                   "Urban" = "deeppink2"))


urban_col_scale <- scale_colour_manual(name = "", 
                                       values = c("Rural" = "cyan3", 
                                                  "Urban" = "deeppink2"))


ggplot(data, aes(x = age, y = fev, colour = urban)) +
  geom_jitter() +
  urban_col_scale +
  ylab("Urban") + 
  xlab("PM2.5 (mg/m^3)") +
  scale_x_continuous(expand = expansion(0,0)) +
  theme_classic() +
  ylab("")


ps <- list()

ggplot(data, aes(x = age, group = urban, fill = urban)) +
  geom_density(alpha = 0.7)  +
  urban_fill_scale +
  ylab("Density") + 
  xlab("Age (years)") +
  theme_classic() +
  scale_x_continuous(expand = expansion(0,0)) +
  scale_y_continuous(expand = expansion(0, 0))





data <- data %>%
  mutate(y_jittered = as.numeric(urban) + runif(n(), -0.4, 0.4))

data_highlight <- rbind(data %>% filter(urban == "Urban") %>% slice_head(n = 1), 
                        data %>% filter(urban == "Rural") %>% slice_head(n = 1))


ps[["original data"]] <- ggplot(data, aes(x = pm, y = y_jittered, colour = urban)) +
  geom_point() +
  urban_col_scale +
  scale_x_continuous(expand = expansion(0,0),
                     limits = c(0, 15)) +
  scale_y_continuous(limits = c(0.5, 2.5), 
                     breaks = c(1, 2), 
                     labels = c("Rural", "Urban")) +
  geom_vline(xintercept = 5, linetype = "dashed", colour = "darkblue") + 
  geom_vline(xintercept = 9, linetype = "dashed", colour = "darkblue") + 
  theme_classic() + 
  ylab("") +
  xlab("") +
  theme(legend.position = "none")

ps[["ate"]]  <- ggplot(data, aes(x = 9, xend = 5, y = y_jittered , colour = urban)) +
  geom_segment(alpha = 0.8,
               linewidth = 0.3) +
  geom_point(alpha = 0.8, shape = 21, fill = "black") +
  geom_point(x = 5, alpha = 0.8, shape = 21, fill = "white") +
  urban_col_scale +
  ylab("Urban") + 
  xlab("PM2.5 (mg/m^3)") + 
  scale_x_continuous(expand = expansion(0,0),
                     limits = c(0, 15)) +
  scale_y_continuous(limits = c(0.5, 2.5), 
                     breaks = c(1, 2), 
                     labels = c("Rural", "Urban")) +
  theme_classic() + 
  ylab("")+
  xlab("") +
  theme(legend.position = "none")

# Create a single jitter position object
ps[["mtp"]] <- ggplot(data, aes(x = pm, xend = pm - 1, y = y_jittered, yend = y_jittered, colour = urban)) +
  geom_segment(linewidth = 0.3,
               alpha = 0.8) +
  geom_point(alpha = 0.8, shape = 21, fill = "black") +
  geom_point(inherit.aes = F, aes(x = pm -1, y = y_jittered, colour = urban), shape = 21, fill = "white") +
  urban_col_scale +
  xlab(expression("Outdoor PM"[2.5]~(mu*g/m^3))) +
  scale_x_continuous(expand = expansion(0,0), 
                     limits = c(0, 15)) +
  scale_y_continuous(limits = c(0.5, 2.5), 
                     breaks = c(1, 2), 
                     labels = c("Rural", "Urban")) +
  theme_classic() + 
  ylab("")+
  theme(legend.position = "none")


blank <- nullGrob()
cairo_pdf("Figure 1, comparison of counterfactuals.pdf", width = 10, height = 9)
grid.arrange(
  blank,
  arrangeGrob(
    textGrob("A", hjust=0,just = c("left"),x = unit(0.5, "npc"),gp = gpar(col = "black", fontsize = 16)),
    ps[["original data"]],blank,
    nrow = 1, widths = c(1, 10,1)
  ),
  blank,
  arrangeGrob(
    textGrob("B",hjust=0,just = c("left"),x = unit(0.5, "npc"), gp = gpar(col = "black", fontsize = 16)),
    ps[["ate"]], blank,
    nrow = 1, widths = c(1, 10,1)
  ), 
  blank, 
  arrangeGrob(
    textGrob("C",hjust=0,just = c("left"),x = unit(0.5, "npc"), gp = gpar(col = "black", fontsize = 16)),
    ps[["mtp"]],blank,
    nrow = 1, widths = c(1, 10,1)
  ),
  blank,
  ncol = 1, 
  heights = c(2, 10, 1, 10, 1, 10, 2)
)

dev.off()

write.csv(data, file = "simulated_data.R")


  