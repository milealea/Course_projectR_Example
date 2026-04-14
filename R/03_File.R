
# load libraries
library(dplyr)
library(lubridate)
library(readr)
library(ggplot2)

# read data
ebola <- read_csv("data/raw/ebola.csv")
ebola <- ebola |> arrange(Date)  

data_ebola_cum_cases <- ebola %>% 
  select(date = Date, country = Country, cum_conf_cases = Cum_conf_cases) %>% 
  filter(date <= ymd("2015-03-31") & 
           (country == "Guinea" | country ==  "Liberia" | country == "Sierra Leone"))

#geom_point: basic plot
plot_ebola_v0 <- ggplot(data = data_ebola_cum_cases, 
                              mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point()
plot_ebola_v0

#geom_line: basic plot
plot_ebola_v1 <- ggplot(data = data_ebola_cum_cases, 
                              mapping = aes(x = date, y = cum_conf_cases, color = country)) + 
  geom_line(mapping = aes(group = country ))
plot_ebola_v1

#geom_com:basic plot
plot_ebola_v2 <- ggplot(data = data_ebola_cum_cases, 
                              mapping = aes(x = date, y = cum_conf_cases, color)) +
  geom_col(positions = "stack")
plot_ebola_v2 



#geom_point: color plot
plot_ebola_v0_1 <- ggplot(data = data_ebola_cum_cases, 
                        mapping = aes(x = date, y = cum_conf_cases)) + 
  geom_point(alpha = 1, colour = "black", fill = "blue", 
             shape = 21, size = 1.5, stroke = 1.5)
plot_ebola_v0_1


#geom_line: color plot
plot_ebola_v1_1 <- ggplot(data = data_ebola_cum_cases, 
                        mapping = aes(x = date, y = cum_conf_cases, color = country)) + 
  geom_line(mapping = aes(group = country ),
            alpha = 0.7, color= "purple", linetype = "dotted", linewidth = 1.5)
plot_ebola_v1_1


#geom_com:basic plot
plot_ebola_v2_2 <- ggplot(data = data_ebola_cum_cases, 
                        mapping = aes(x = date, y = cum_conf_cases, color)) +
  geom_col(positions = "stack", alpha = 0.7, fill = "red", linetype ="solid", linewith = 0.5, width = 0.7)
plot_ebola_v2_2


# Save the plot as a PNG using ggsave
ggsave("ebola1.png", plot = plot_ebola_v1_1, width = 8, height = 6, units = "in", dpi = 300)

# Save the plot as a PDF using ggsave
ggsave("ebola1.pdf", plot = plot_ebola_v1_1, width = 8, height = 6)



#geom_point: color plot
plot_ebola_v0_2 <- ggplot(data = data_ebola_cum_cases, 
                          mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 1, shape = 21, size = 1.5, stroke = 1.5)
plot_ebola_v0_2

ggsav=e(plot_ebola_v0_2, filename = "output/plot_ebola_v2.png", width = 8, height = 4, units = "in",dpi = 300)

# create line plot
plot_ebola_line_v2_3 <- ggplot(data = data_ebola_cum_cases, 
                             mapping = aes(x = date, y = cum_conf_cases, colour = country)) + 
  geom_line(mapping = aes(group = country), 
            alpha = 0.7, linetype = "dashed", linewidth = 1.5)
plot_ebola_line_v2_3

# create column plot
plot_ebola_col_v3_3 <- ggplot(data = data_ebola_cum_cases, 
                            mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_col(alpha = 0.7, linetype = "solid", 
           linewidth = 0.1, position = "stack", width = 0.7)
plot_ebola_col_v3_3


#geom_point: color plot with labels
plot_ebola_v0_3 <- ggplot(data = data_ebola_cum_cases, 
                          mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 1, shape = 21, size = 1.5, stroke = 1.5) +
  ggtitle(label="Confirmed Ebola Cases") +
  xlab("Time") + ylab("Cum. # of confirmed cases") 
plot_ebola_v0_3

ggsav=e(plot_ebola_v0_2, filename = "output/plot_ebola_v2.png", width = 8, height = 4, units = "in",dpi = 300)

#geom_point: color plot with labels
plot_ebola_v0_4 <- ggplot(data = data_ebola_cum_cases, 
                          mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 1, shape = 21, size = 1.5, stroke = 1.5) +
  scale_fill_manual(name = "country",
                    breaks = c("Guinea", "Liberia", "Sierra Leone"),
                    values = c("darkseagreen4","salmon", "lightpink1"),
                    labels = c("Guinea", "Liberia", "Sierra Leone")) +
  scale_colour_manual(name = "country",
                    breaks = c("Guinea", "Liberia", "Sierra Leone"),
                    values = c("darkseagreen4","salmon", "lightpink1"),
                    labels = c("Guinea", "Liberia", "Sierra Leone")) +
  ggtitle(label="Confirmed Ebola Cases") +
  xlab("Time") + ylab("Cum. # of confirmed cases") 
plot_ebola_v0_4


#geom_line: color plot
plot_ebola_v6 <- ggplot(data = data_ebola_cum_cases, 
                          mapping = aes(x = date, y = cum_conf_cases, color = country)) + 
  geom_line(mapping = aes(group = "country"),
            alpha = 0.7, linetype = "solid", linewidth = 1.5) +
              scale_colour_manual(name = "country",
                                  breaks = c("Guinea", "Liberia", "Sierra Leone"),
                                  values = c("darkseagreen4","blue", "lightpink1"),
                                  labels = c("Guinea", "Liberia", "Sierra Leone"))
plot_ebola_v6


# create line plot
plot_ebola_line_v4 <- ggplot(data = data_ebola_cum_cases, 
                             mapping = aes(x = date, y = cum_conf_cases, colour = country)) + 
  geom_line(mapping = aes(group = country), 
            alpha = 0.7, linetype = "dashed", linewidth = 1.5) +
  scale_colour_manual(name = "Country",
                      breaks = c("Guinea", "Liberia", "Sierra Leone"),
                      values = c("red", "blue","purple"),
                      labels = c("GIN", "LBR", "SLE")) +
  ggtitle(label = "Confirmed Ebola") +
  xlab(label = "Time") +
  ylab(label = "Cum. # of confirmed cases")
plot_ebola_line_v4



#geom_point: color plot with labels
plot_ebola_v0_5 <- ggplot(data = data_ebola_cum_cases, 
                          mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_point(alpha = 1, shape = 21, size = 1.5, stroke = 1.5) +
  scale_fill_manual(name = "country",
                    breaks = c("Guinea", "Liberia", "Sierra Leone"),
                    values = c("darkseagreen4","salmon", "lightpink1"),
                    labels = c("Guinea", "Liberia", "Sierra Leone")) +
  scale_colour_manual(name = "country",
                      breaks = c("Guinea", "Liberia", "Sierra Leone"),
                      values = c("darkseagreen4","salmon", "lightpink1"),
                      labels = c("Guinea", "Liberia", "Sierra Leone")) +
  scale_x_date(breaks = ymd(c("2014-08-29", "2014-10-01", "2014-12-01", 
                              "2015-02-01","2015-04-01")),
               labels = c("29 August", "1 October", "1 December", "1 February", "1 April"),
               limits = ymd(c("2014-08-29", "2015-04-01"))) +
  scale_y_continuous(breaks = seq(from = 0, to = 1000, by = 2500),
                     limits = c(0, 10000)) +
  ggtitle(label="Confirmed Ebola Cases") +
  xlab("Time") + ylab("Cum. # of confirmed cases") 
plot_ebola_v0_5



# create line plot
plot_ebola_line_v10 <- ggplot(data = data_ebola_cum_cases, 
                             mapping = aes(x = date, y = cum_conf_cases, colour = country)) + 
  geom_line(mapping = aes(group = country), 
            alpha = 0.7, linetype = "dashed", linewidth = 1.5) +
  scale_colour_manual(name = "Country",
                      breaks = c("Guinea", "Liberia", "Sierra Leone"),
                      values = c("red", "blue", "green"),
                      labels = c("GIN", "LBR", "SLE")) +
  scale_x_date(breaks = ymd(c("2014-08-29", "2014-10-01", "2014-12-01", "2015-02-01", "2015-04-01")),
               labels = c("29 August", "1 October", "1 December", "1 February", "1 April"),
               limits = ymd(c("2014-08-28", "2015-04-01"))) +
  scale_y_continuous(breaks = seq(from = 0, to = 10000, by = 2500),
                     limits = c(0, 10000)) +
  ggtitle(label = "Confirmed Ebola cases") +
  xlab(label = "Time") +
  ylab(label = "Cum. # of confirmed cases")


plot_ebola_line_v10



# create column plot
plot_ebola_col_v11 <- ggplot(data = data_ebola_cum_cases, 
                            mapping = aes(x = date, y = cum_conf_cases, fill = country, colour = country)) + 
  geom_col(alpha = 0.7, linetype = "solid", 
           linewidth = 0.1, position = "stack", width = 0.7) +
  scale_fill_manual(name = "Country",
                    breaks = c("Guinea", "Liberia", "Sierra Leone"),
                    values = c("red", "blue", "green"),
                    labels = c("GIN", "LBR", "SLE")) +
  scale_colour_manual(name = "Country",
                      breaks = c("Guinea", "Liberia", "Sierra Leone"),
                      values = c("red", "blue", "green"),
                      labels = c("GIN", "LBR", "SLE")) +
  scale_x_date(breaks = ymd(c("2014-08-29", "2014-10-01", "2014-12-01", "2015-02-01", "2015-04-01")),
               labels = c("29 August", "1 October", "1 December", "1 February", "1 April"),
               limits = ymd(c("2014-08-28", "2015-04-01"))) +
  scale_y_continuous(breaks = seq(from = 0, to = 15000, by = 2500),
                     limits = c(0, 15000)) +
  ggtitle(label = "Confirmed Ebola cases") +
  xlab(label = "Time") +
  ylab(label = "Cum. # of confirmed cases")

plot_ebola_col_v11




