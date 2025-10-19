setwd("C:/Users/khoza001/Documents/R/R baby")
data<-read.csv("bar.csv", header = TRUE, sep = ",")
install.packages("ggplot2")
install.packages("ggridges")
install.packages("ggpubr")
library(ggplot2)
library(ggridges)
library(ggpubr)

ggplot(data, aes(x = Cover, y = as.factor(Year), group = Year, fill = Year)) +
  geom_density_ridges(alpha = 1.2,scale=5, boundary = 0) + 
  theme_bw() +
  ylab("Year") +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 13)) +
  scale_x_continuous(name = "% Tree Cover", expand = c(0, 0)) +
  scale_y_discrete(name = "Year", expand = c(0, 0)) +
  scale_fill_gradientn(colors = c("darkseagreen1", "palegreen","palegreen3","#228B22","green4", "#006400"), 
                       name = "Year")  # Gradient from light green to dark green
