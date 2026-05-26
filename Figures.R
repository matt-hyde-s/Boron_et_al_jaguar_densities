library(tidyverse)
library(MetBrewer)
library(patchwork)
library(cowplot)

Est <- read.csv('Density_estimates.csv')

Est_wide <- Est |> pivot_wider(names_from = Variable, values_from = Value)

## plot density first

Density <- ggplot(Est_wide,aes(y = Density, x = factor(Year)))+
  geom_point(size = 4,
             show.legend = FALSE)+
  geom_errorbar(aes(ymin= Density_LCI, ymax = Density_UCI), width = .2, lwd = .75,
                show.legend = FALSE)+
  theme_classic()+
  #scale_color_met_d("Hokusai3")+
  labs(x = "Year", y = expression("Density per 100" ~ km^2), color = "Year", title = "a)")+
  theme(axis.title = element_text(size = 12),
        axis.text =element_text(size = 11))


# g0
g0 <- Est_wide %>% filter(Group != "Overall") %>% 
ggplot(aes(y = g0, x = factor(Year), c, color = Group,group = Group))+
  geom_point(size = 4, position = position_dodge(width = 0.5),
             show.legend = FALSE)+
  geom_errorbar(aes(ymin= gLCI, ymax = gUCI), width = .2, lwd = .75, position = position_dodge(width = 0.5),
                show.legend = FALSE)+
  theme_classic()+
  scale_color_met_d("Hokusai3")+
  labs(x = "Year", y = "g0 estimate", color = "Year", title = "b)")+
  theme(axis.title = element_text(size = 12),
        axis.text =element_text(size = 11))

# sigma
sigma <- Est_wide %>% filter(Group != "Overall") %>% 
  ggplot(aes(y = sigma, x = factor(Year), color = Group,group = Group))+
  geom_point(size = 4, position = position_dodge(width = 0.5))+
  geom_errorbar(aes(ymin= sigma_LCI, ymax = sigma_UCI), width = .2, lwd = .75, 
                position = position_dodge(width = 0.5))+
  theme_classic()+
  scale_color_met_d("Hokusai3")+
  labs(x = "Year", y = expression(sigma~estimate), color = "Sex", title = "c)")+
  theme(axis.title = element_text(size = 12),
        axis.text =element_text(size = 11))


plot_grid(Density,g0, sigma, nrow = 1, rel_widths = c(1,1,1.4))

ggsave('estimate_plot.png', bg = 'transparent')
