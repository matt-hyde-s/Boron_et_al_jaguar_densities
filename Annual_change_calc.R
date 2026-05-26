
# load necessary packages
library(terra)
library(tidyverse)
library(scales)
library(MetBrewer)
library(patchwork)
library(cowplot)
library(grid)

# bring in Aurora shapefile
Aurora <- vect('Aurora.shp')


# bring in all the rasters
change_raster_dir <- "Annual_change"
change_rasters <- rast(list.files(change_raster_dir, pattern = "\\.tif$", full.names = TRUE))
crs(change_rasters) # check CRS
PROJ <- crs(change_rasters) # create projection w/ that CRS
crs(Aurora)==crs(change_rasters) # check if crs match

# project Aurora shapefile since they dont match
Aurora <- project(Aurora,PROJ)

#update names, mb = MapBiomas (where all the data are from)

names(change_rasters) <- c("mb2014","mb2015", "mb2016", "mb2017",
                    "mb2018","mb2019","mb2020","mb2021","mb2022","mb2023", "mb2024")


# create a really large buffer to crop down the Colombia wide raster
Aurora_buff <- terra::buffer(Aurora,100000)

# crop it to the 100 km distance
change_rasters <- crop(change_rasters, Aurora_buff)

# can plot to check it out but it takes a while
#plot(change_rasters)

# create a buffer at 10, 25, and 50km, units in meters
buf_dist <- c(10000, 25000, 50000)

# create buffers at the 3 distances
buffers <- lapply(buf_dist, function(dis_buffers) buffer(Aurora, width = dis_buffers))
# name buffers
names(buffers) <- c("buf_10km", "buf_25km", "buf_50km")

# crop the rasters to the buffers
rasters_buf <- lapply(buffers, function(buf) {
  mask(crop(change_rasters, buf), buf)
})

# limit just to disturbed categories (4 and 6)
rasters_cat <- lapply(rasters_buf, function(reclass46) {
  app(reclass46, function(x) x %in% c(4, 6))
})

# count cells in the categories, creates a list by buffer size w/ cells by year
changed_cells <- lapply(rasters_cat, function(reclass46) {
  global(reclass46, sum, na.rm = TRUE)
})

# get total cells, creates a list for each buffer size, value should be constant because it's 
# the same number of pixes
total_cells <- lapply(rasters_buf, function(reclass46) {
  global(!is.na(reclass46), sum)
})

# combine them into a new dataframe
perc_change <- do.call(rbind, lapply(names(changed_cells), function(b) {
  data.frame(buffer = b,
             raster = names(change_rasters),
             changed_cells = changed_cells[[b]][,1],
             total_cells   = total_cells[[b]][,1],
             percent_change = (changed_cells[[b]][,1] /
                        total_cells[[b]][,1]) * 100)}))

# first change the names of the rasters
perc_change <- perc_change |> 
  mutate(Year = as.numeric(gsub("mb", "", raster))) |>
  mutate(Buffer = str_replace(buffer, "^buf_(\\d+)km$", "\\1 km"))

perc_change

# calculate mean annual % change and sd for each buffer distance
overall_change <- perc_change |> group_by(buffer) |> summarise(Mean = mean(percent_change),
                                                        Sd = sd(percent_change))

print(overall_change)





#-----------------------------------------------------
#-----------------------------------------------------
#-----------------------------------------------------
## let's get land cover in Aurora

directory <- "LULC"

LULC <- rast(list.files(directory, pattern = "\\.tif$", full.names = TRUE))

#LULC is going to be Land use land cover for all of Colombia
crs(LULC)==crs(change_rasters) # crs matches
#plot(LULC) # plot to check but these are heavy since they're not clipped yet

# crop to Aurora
LULC_Aurora <- crop(LULC, Aurora)

plot(LULC_Aurora) # this one plots quicker

# frequency and % of cover
results_Au <- lapply(names(LULC_Aurora), function(b) {
  
  r <- LULC_Aurora[[b]]
  
  total_cells <- global(!is.na(r), sum)
  
  freq_list <- lapply(1:nlyr(r), function(i) {
    f <- freq(r[[i]])
    f$year <- names(r)[i]
    f$percent <- f$count / total_cells[i, 1] * 100 
    f
  })
  
  freq_df <- do.call(rbind, freq_list)
  freq_df$buffer <- b
  
  freq_df
})

lulc_aurora <- do.call(rbind, results_Au)
lulc_aurora$value <- as.integer(lulc_aurora$value)

# bring in names from MapBiomas to see what each one means

lulc <- read.csv("LULC_mb.csv")
colnames(lulc)[2] <- "value"

lulc_aurora <- left_join(lulc_aurora,lulc, by = "value")
lulc_aurora$pct <- round(lulc_aurora$percent,2)

view(lulc_aurora)
  
#plot it by year to see what it looks like

lulc_aurora |> ggplot(aes(x = year, y = pct, fill = Class))+
  geom_col(position = position_dodge(width = .5), width = .5)+
  scale_fill_met_d("Hiroshige")+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(title = "Aurora land cover by year")

#------------------------------------------------------------------
#------------------------------------------------------------------
# now get it for buffer area

LULC <- crop(LULC, Aurora_buff) # crops to raster of 100 km buffer

#  mask lulc by buffers of 10, 25, and 50 km
LULC_buf <- lapply(buffers, function(buf) {
  mask(crop(LULC, buf), buf)
})

# celculate percent and area of land cover, this takes a couple mins
lulc_results <- lapply(names(LULC_buf), function(b) {
  
  r <- LULC_buf[[b]]
  
  total_cells <- global(!is.na(r), sum)
  
  freq_list <- lapply(1:nlyr(r), function(i) {
    f <- freq(r[[i]])             # numeric raster values
    f$year <- names(r)[i]         # raster layer name
    f$percent <- f$count / total_cells[i, 1] * 100  # use i-th layer's total cells
    f
  })
  
  freq_df <- do.call(rbind, freq_list)
  freq_df$buffer <- b
  
  freq_df
})

lulc_avg <- do.call(rbind, lulc_results)

lulc_avg <- left_join(lulc_avg,lulc, by = "value") # bind with category names
lulc_avg$pct <- round(lulc_avg$percent,2)


# make a plot w/ disturbed vs underdisturbed cover
yearly_cover <- lulc_avg |> mutate(Year = as.numeric(gsub("classification_", "", year))) |>
  mutate(Buffer = str_replace(buffer, "^buf_(\\d+)km$", "\\1 km")) |> 
  mutate(Cover_class = case_when(
    Class == "Mosaic of agriculture and pasture " ~ "Disturbed",
    TRUE ~ "Natural"
  )) |> 
  group_by(Cover_class, Year, Buffer) |> summarise(Total = sum(pct)) |>
  ggplot(aes(x = Year, y = Total, fill = Cover_class))+
  geom_col(width= .75)+
  scale_x_continuous(breaks = seq(2014,2024,1))+
  labs(y = "Percent cover", fill = "Cover type", title = "a)")+
  theme_classic()+
  theme(legend.key.size = unit(.33, "cm"), 
        strip.background = element_blank(),
        strip.text = element_text(size = 12),
        axis.text.x = element_text(size = 8.5, angle = 45, hjust = 1),
        axis.title = element_text(size = 12))+
  scale_fill_met_d("Hokusai1", direction = 1)+
  facet_wrap(~Buffer)

yearly_cover

#ggsave('yearly_cover.jpg', dpi = 600)

# make a figure with % land use

lulc_fig <- lulc_avg |> mutate(Year = as.numeric(gsub("classification_", "", year))) |>
  mutate(Buffer = str_replace(buffer, "^buf_(\\d+)km$", "\\1 km")) |> 
  mutate(Class = case_when(
    Class == "Mosaic of agriculture and pasture " ~ "Agric./pasture",
    Class == "Grasslands / herbaceous " ~ "Grasslands",
    TRUE ~ Class
  )) |> 
  filter(pct > 5) |> # limit to only classes w/ 5+%
  #mutate(Class = str_wrap(Class, width = 5)) |>
  ggplot(aes(x = Year, y = pct, fill = Class, group = Class))+
  geom_col(width= .75, position = "stack")+
  #geom_text(aes(label = paste0(round(pct, 0), "%")),
            #position = position_stack(vjust = 0.5), # center in each stacked segment
            #size = 2, alpha = .8)+
  scale_x_continuous(breaks = seq(2014,2024,1))+
  labs(y = "Percent cover", fill = "Land cover", title = "b)")+
  theme_classic()+
  theme(legend.key.size = unit(.33, "cm"), 
        strip.background = element_blank(),
        strip.text = element_text(size = 12),
        axis.text.x = element_text(size = 8.5, angle = 45, hjust = 1),
        axis.title = element_text(size = 12))+
  scale_fill_met_d("Hiroshige", direction = 1, labels = label_wrap(20))+
  facet_wrap(~Buffer)

lulc_fig
#ggsave('lulc_fig.jpg', dpi = 600)

#---------------------------------------------------------------------------------
#---------------------------------------------------------------------------------
#-----------------------Figure of annual natural cover loss 2014-2024 

annual_change <- perc_change |> ggplot(aes(x = Year, y = percent_change, fill = Buffer, group = Buffer))+
  geom_col(width = .5,position = position_dodge2(width= .25))+
  scale_fill_met_d("Hokusai3")+
  theme_classic()+
  theme(legend.key.size = unit(.33, "cm"), 
        strip.background = element_blank(),
        strip.text = element_text(size = 12),
        axis.text.x = element_text(size = 11, angle = 45, hjust = 1),
        axis.title = element_text(size = 12))+
  labs(x = "Year", y = "Percent natural cover loss", fill = "Buffer size", title = "c)")+
  scale_x_continuous(breaks = seq(2014,2024,1))

# this if figure 3C
annual_change
#ggsave('annual_change.jpg', dpi = 600)



plot_grid(yearly_cover,lulc_fig,annual_change, nrow = 3, 
          rel_widths = c(1,1, 1),axis = "a", align = "v")



# function to get legend to align plots better
get_legend_safe <- function(p) {
  g <- ggplotGrob(p + theme(legend.position = "right"))
  guides <- which(sapply(g$grobs, function(x) x$name) == "guide-box")
  if (length(guides) > 0) {
    return(g$grobs[[guides]])
  } else {
    return(NULL)
  }
}

# get legend from each of the 3 plots
leg1 <- get_legend_safe(yearly_cover)
leg2 <- get_legend_safe(lulc_fig)
leg3 <- get_legend_safe(annual_change)

# remove original legend
p1 <- yearly_cover + theme(legend.position = "none")
p2 <- lulc_fig + theme(legend.position = "none")
p3 <- annual_change + theme(legend.position = "none")

# stack the plots in cowplot, patchwork wasn't working
plots <- plot_grid(
  p1, p2, p3,
  ncol = 1,
  align = "v",
  axis = "lr"
)

# stack legends
legend_list <- Filter(Negate(is.null), list(leg1, leg2, leg3))

legends <- plot_grid(
  plotlist = legend_list,
  ncol = 1, align = "v"
)

# --- combine ---
final_plot <- plot_grid(plots, legends,ncol = 2,
  rel_widths = c(1, 0.35))

final_plot

ggsave('final_plot.jpg', dpi =600, height = 10, width = 9)


##-------------------------------------------------------------
##-------------------------------------------------------------
# Get land use change just inside Aurora

rasters_aurora <- mask(crop(change_rasters, Aurora), Aurora)

rasters_46_aur <- app(rasters_aurora, function(x) x %in% c(4, 6)) # these are the disturbed categories

# get count of changed cells
aurora_change_cells <- global(rasters_46_aur, sum, na.rm = TRUE)

# count of all cells in the raster
total_cells_aurora <- global(!is.na(rasters_aurora), sum)

# make it a dataframe with the results
aurora_change <- data.frame(
  raster = names(rasters_aurora),
  changed_cells = aurora_change_cells[,1],
  total_cells   = total_cells_aurora[,1],
  percent_change = (aurora_change_cells[,1] / total_cells_aurora[,1]) * 100
)

print(aurora_change)

# mean and sd of annual change in aurora for manuscript
mean_aurora_change <- aurora_change |> summarise(mean_change = mean(percent_change),
                                   sd = sd(percent_change))

print(mean_aurora_change)

#write.csv(aurora_change, 'aurora_lulcchange.csv') 

