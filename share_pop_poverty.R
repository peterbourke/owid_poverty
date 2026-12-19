## Data downloaded from ourworldindata.org/grapher/share-of-population-in-extreme-poverty on December 19th 2026.
data <- read.csv("share-of-population-in-extreme-poverty.csv", header = TRUE)
dim(data)
head(data)
str(data)

colnames(data)

## Give better colnames for plotting:
colnames(data)[4] <- "share_poverty"
colnames(data)[6] <- "region"

## Restrict the data to the countries that were on the
## website (with extreme poverty prop > 10% at any time)
poor_countries <- unique(data[which(data$share_poverty > 10),"Entity"])

dat <- data[data$Entity %in% poor_countries,]

## I like the line graph, but I want to draw out the differences in the region
## as well, as it is clear that there is something different happening in Africa
## and Asia, and this is not immediately obvious from the original.

## A simple approach would be to use different line types for region

## Define plotting ranges:
xrange <- range(dat$Year)
yrange <- c(min(dat$share_poverty,na.rm = TRUE),100)
xticks <- c(1983,seq(1990,2025,5))

## There are 8 countries, so we need 8 colours for the plot
par(mar = c(0,3,0,0))
RColorBrewer::display.brewer.all()

## Use Set 1, it is simplest
cols <- setNames(
  RColorBrewer::brewer.pal(n = length(poor_countries)+1,name = "Set1")[c(1:5,7:9)],
  poor_countries) #exclude yellow

## Find the end values for each country
library(dplyr)
end_values <- dat %>%
  filter(!is.na(share_poverty)) %>%
  group_by(Entity) %>%
  slice_max(Year, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Entity, Year, share_poverty)
endpos <- setNames(end_values$share_poverty, end_values$Entity)

## Problem here is that the lowest values are too close
endpos["Kenya"] <- endpos["Kenya"] + 0.75
endpos["Nigeria"] <- endpos["Nigeria"] - 0.75

endpos["Bangladesh"] <- endpos["Bangladesh"] + 2
endpos["Indonesia"] <- endpos["Indonesia"] + 1
endpos["Bolivia"] <- endpos["Bolivia"] - 1
endpos["Romania"] <- endpos["Romania"] - 3

#########################
## output plot
#########################
## Logo downloaded from https://commons.wikimedia.org/wiki/File:Our_World_in_Data_logo.png
logo <- png::readPNG("Our_World_in_Data_logo.png") 
aspect <- dim(logo)[2] / dim(logo)[1] #aspect ratio of image

## Define as a function, to simplify fine-tuning of plotting parameters
## Output plot writes to the working directory:
plot_out <- function(){
  png("share-of-population-in-extreme-poverty_Bourke.png",
      height = 1500, width = 2300, res = 250)
  ## Set up the plotting area:
  par(mar = c(8,4.1,6.1,5))
  plot(NULL, xlim = xrange, ylim = yrange,
       xlab = "Year", 
       ylab = "",     
       axes = FALSE)
  abline(h = seq(20,100,20),lty = 2, col = "grey88")
  axis(1,at = xticks, cex.axis = 0.8); axis(2, las = 2, cex.axis = 0.8)
  mtext(side = 2,at = 100,
        text = "%",
        line = 2.8,las = 2, cex = 1.25)
  ## Use different line types for each region
  ltys <- setNames(c(1,4,2,5),unique(dat$region))
  
  for(cntry in poor_countries){
    temp <- dat[dat$Entity == cntry & !is.na(dat$share_poverty),]
    lines(x = temp$Year, 
          y = temp$share_poverty,
          lty = ltys[temp$region],
          col = cols[cntry],
          lwd = 2)
    points(x = temp$Year, 
           y = temp$share_poverty,
           col = cols[cntry],
           pch = 19, cex = 0.5)
  }
  
  ## Set up positions for aligned text on the plot margins:
  xalign1 <- 1980
  xalign2 <- 2015
  
  par("xpd" = NA)
  text(x=2030,y = endpos, col = cols, labels = names(cols), cex = 0.8)
  mtext(text = "Data source: World Bank Poverty and Inequality Platform (2026)",
        side = 1,line = 4.5, at = xalign1,cex = 0.8,col = "grey42", adj = 0)
  mtext(text = "OurWorldinData.org/poverty | CC BY",
        side = 1,line = 4.5, at = xalign2,cex = 0.8,col = "grey42", adj = 0)
  mtext(text = "Note: Expressed in international-$ at 2021 prices. Depending on the country and year, it relates to income (after taxes and benefits) or to\nconsumption, per capita. Country series contain breaks in comparability.",
        side = 1,line = 6.5, at = xalign1,cex = 0.8,col = "grey42", adj = 0)
  mtext(text = "Share of population living in extreme poverty",
        side = 3,line = 4.5, at = xalign1,cex = 1.5, adj = 0)
  mtext(text = "Extreme poverty is defined as living below the International Poverty Line of $3 per day. This data is adjusted for\ninflation and differences in living costs between countries.",
        side = 3,line = 2.5, at = xalign1,cex = 0.8,col = "grey42", adj = 0)
  
  ## Add logo (I had to ask ChatGPT for some tips here...)
  usr <- par("usr")
  mar <- par("mai")
  pin <- par("pin")
  logo_width <- 1
  logo_height <- logo_width / aspect
  upx <- 0.5 #fine-tune x postion
  upy <- 1 #fine-tune y postion
  xright <- graphics::grconvertX(
    mar[2] + pin[1] - 0.15 + upx,
    from = "inches", to = "user")
  xleft <- graphics::grconvertX(
    mar[2] + pin[1] - 0.15 - logo_width + upx,
    from = "inches", to = "user")
  ytop <- graphics::grconvertY(
    mar[1] + pin[2] + upy,
    from = "inches", to = "user")
  ybottom <- graphics::grconvertY(
    mar[1] + pin[2] + upy - logo_height,
    from = "inches", to = "user")
  graphics::rasterImage(logo, xleft, ybottom, xright, ytop)
  par("xpd" = FALSE)
  dev.off()
}

plot_out()
