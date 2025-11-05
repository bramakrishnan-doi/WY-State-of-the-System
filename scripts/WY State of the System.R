# libraries
library(ggplot2)
library(tidyverse)
library(rhdb)
library(grid)
library(openxlsx)

# Mead Storage = 1721
# Powell Storage = 1719
# Powell Unreg. Inflow = 1856
# Powell 1981 - 2010 unreg Inflow Avg. = 10.831
# Powell 1991 - 2020 unreg Inflow Avg. = 9.603

most_mrid = 3295 #Oct 2025 24MS

# Get current WY forecast
# Define the file path for Precip-Inflow file
path <- "//ibr3lcrfp001.bor.doi.net/div/d4000/COM460/PROGRAMS/Precip-Inflow Report_v3.xlsm"


# Read named ranges directly
uc_inflow_df <- read.xlsx(path, namedRegion = "UC_Inflow_WY_Tot_CY", colNames = FALSE)
wy_current_df <- read.xlsx(path, namedRegion = "Water_Year_Current",   colNames = FALSE)


# If each named range is a single cell, extract scalar values
uc_inflow_value <- uc_inflow_df[[1]][1]
wy_current_value <- wy_current_df[[1]][1]

# Optionally coerce types
uc_inflow_value <- suppressWarnings(as.numeric(uc_inflow_value))
wy_current_value <- if (suppressWarnings(!is.na(as.integer(wy_current_value)))) {
  as.integer(wy_current_value)
} else {
  as.character(wy_current_value)
}



# Powell 
pStart = "1998-10-01"
previousMonth <- floor_date(Sys.Date(), "month") - months(1)
currentMonth <- floor_date(Sys.Date(), "month")

fpEnd = paste0(ifelse(month(Sys.Date())>9,
       year(Sys.Date())+1, 
       year(Sys.Date())), "-09-01")
fpStart = format(currentMonth, "%Y-%m-%d")
pEnd = format(previousMonth, "%Y-%m-%d")

# # Mead
# mStart = "1937-01-01"
# mEnd = "1999-12-31"

daily_end <- format(Sys.Date()-1, "%Y-%m-%d")

mead_stor <- hdb_query(1721,"lc","monthly",pStart, pEnd)
powell_stor <- hdb_query(1719,"uc","monthly",pStart, pEnd)

powell_unreg <- hdb_query(1856,"uc","monthly",pStart, pEnd)

# powell_unreg_forecast <- hdb_query(1856, "uc", "monthly", fpStart, fpEnd, most_mrid)
mead_stor_forecast <- hdb_query(1721,"lc","monthly", fpStart, fpEnd, most_mrid)
powell_stor_forecast <- hdb_query(1719,"uc","monthly", fpStart, fpEnd, most_mrid)

# powell_unreg <- bind_rows(powell_unreg,powell_unreg_forecast)
mead_stor <- bind_rows(mead_stor,mead_stor_forecast)
powell_stor <- bind_rows(powell_stor,powell_stor_forecast)

# powell_unreg %>% setDT()
# powell_unreg %>% .[,`:=` (time_step = as.Date(time_step,  format = "%m/%d/%Y %I:%M:%S %p"))]

pUnreg <- powell_unreg %>% 
  mutate(time_step = as.Date(time_step,  format = "%m/%d/%Y %I:%M:%S %p"),
    Year = ifelse(month(time_step)>9,year(time_step)+1,year(time_step)),
    Year = as.integer(Year)) %>% 
  select(Year, time_step,value) %>% 
  group_by(Year) %>% 
  summarise(Unreg = sum(value)/1000000) %>% 
  mutate(per_unreg = case_when(
    Year<2022 ~ round(Unreg/10.831*100,0),
    .default = round(Unreg/9.60*100,0)
  ))


pUnreg <- pUnreg %>%
  mutate(
    Unreg = if_else(Year == wy_current_value, uc_inflow_value/1000, Unreg),
    per_unreg = if_else(Year == wy_current_value, round(uc_inflow_value/9600*100,0), per_unreg)
  )


final_data <- bind_rows(mead_stor,powell_stor) %>% 
  mutate(Date = as.Date(time_step,  format = "%m/%d/%Y %I:%M:%S %p"),
         Res = case_when(sdi==1721 ~ "Mead",
                         .default = "Powell")) %>% 
  filter(month(Date)==9) %>% 
  select(Date, Res, value) %>% 
  group_by(Date) %>%
  summarise(comb_stor = sum(value)/1000000) %>% 
  mutate(Year = year(Date),
         per_capacity = case_when(
           year(Date)<2012 ~ round(comb_stor/(24.322+25.877)*100,0),
           year(Date)<2022 ~ round(comb_stor/(24.322+26.12)*100,0),
           .default = round(comb_stor/(23.3138+26.12)*100,0)
           )) %>% 
  inner_join(pUnreg, by="Year") 




wyst <- final_data %>% 
  ggplot(aes(Year, comb_stor)) +
  geom_col(aes(fill = "Powell and Mead Storage (MAF)"), width = 0.95) +
  scale_fill_manual(name="",values = "#002060") +
  geom_text(aes(label = paste0(per_capacity,"%")), vjust = 1.8,
            color = "#F79646", size = 4, fontface="bold") +
  
  
  geom_point(aes(Year, Unreg*0.8, color="Unregulated Inflow into Powell (MAF)"),
             size=4.0) +
  geom_line(aes(Year, Unreg*0.8,color="Unregulated Inflow into Powell (MAF)"),
             linewidth=2) +
  scale_color_manual(name="", values="#1b98e0") +
  # geom_point(aes(x=2015,y=42.5), color="red")+
  guides(color = guide_legend(keywidth = unit(1.5, 'cm'), order = 2),
         fill = guide_legend(keywidth = unit(0.6, 'cm'),order=1)) +
  geom_text(data=final_data,aes(Year, Unreg*0.8), 
            label = paste0(final_data$per_unreg,"%"), 
            color="white", nudge_y = 2, 
            size=3.8, fontface="bold") +
  
  scale_x_continuous(breaks = seq(1999,year(fpEnd),1), 
                     limits = c(1998,year(fpEnd)+1),
                     expand = c(-0.02,0)) +
  scale_y_continuous(breaks = seq(0,50,5), 
                     limits = c(0,50),
                     expand = c(0,0)) +
  annotation_custom(grob = grid::textGrob(label = "Powell and Mead Percent Capacity",
                                    hjust=0,
                                    gp=gpar(cex=1.07, col="#F79646",
                                            fontface="bold")),
                    ymin=-10.1, ymax = -10.1,
                    xmin = 2015, xmax = 2015) +
  coord_cartesian(clip = "off") +
  labs(x = "End of Water Year",
       y = "Volums in MAF",
       title = "Unregulated Inflow into Lake Powell\n Powell-Mead Storage and Percent Capacity") +
  theme_bw() +
  theme( 
    plot.title = element_text(hjust = 0.5,  color = "black", size = 18, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5,  color = "black", size = 12),
    panel.grid.major.x = element_blank() ,
    panel.grid.minor.x = element_blank(),
    # panel.grid.major.y = element_line( linewidth = .1, color="grey90" ),
    panel.grid.minor.y = element_blank(),
    axis.text.x = element_text(vjust = 0.5, 
                               hjust=0.5, color = "black",
                               angle = 90,
                               size = 13,
                               face = "bold"),
    axis.text.y = element_text(color = "black", size = 13, face="bold"),
    axis.title = element_text(size = 13, face="bold"),
    axis.title.y = element_text(margin = margin(r = 0.15, l=0.1, unit = "in")),
    axis.title.x = element_text(margin = margin(b = 0.1, t=0.1, unit = "in")),
    legend.position="bottom",
    legend.text=element_text(size=12),
    # 'legend.justification' can take a number from 0 (left) to 1 (right).
    # Try a small value like 0.1 or 0.2 to move it just a bit.
    # legend.justification='left'
    legend.justification = 0.15
    # legend.key.width = unit(1.5,"cm")
  )

wyst

ggsave(here::here("UnregInflow.png"), 
       width = 15, height = 8)






