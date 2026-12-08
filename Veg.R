#graph creation for vegetation data

#loading data, reading libraries
install.packages("fields")
library(tidyverse)
library(readxl)
library(fields)
getwd()
list.files()
Veg
names(Veg)

#Dividing north & south plots into seperate things 
#Veg at first was south hill, now it is North
south <- Veg
north <- Veg

#Have to FIX a lot of stuff
#Naming discepencenies, removing NAs, combining the sheets together
names(north)[names(north)=="what3words"] <- "What3Words"
south$area <- "South"
north$area <- "North"

cols <- c("area","What3Words","Habitat type","scientificName","Abundance (DAFOR)")
veg <- rbind(south[,cols], north[,cols])
names(veg) <- c("area","quadrat","habitat.raw","species","dafor")
veg <- veg[which(!is.na(veg$species) & !is.na(veg$quadrat)),]

veg$species[which(veg$species=="Juncus effesus")] <- "Juncus effusus"
veg$species[which(veg$species=="Rhododedron ponticum")] <- "Rhododendron ponticum"
veg$species[which(veg$species=="Nardus Stricta")] <- "Nardus stricta"
veg$species[which(veg$species %in% c("Sphagnum","Sphagnum flesum"))] <- "Sphagnum spp."

#Assigning DAFOR numbers 
veg$letter <- substr(veg$dafor,1,1)
veg$score <- NA
veg$score[which(veg$letter %in% c("R","r"))] <- 1
veg$score[which(veg$letter %in% c("O","o"))] <- 2
veg$score[which(veg$letter %in% c("F","f"))] <- 3
veg$score[which(veg$letter %in% c("A","a"))] <- 4
veg$score[which(veg$letter %in% c("D","d"))] <- 5

#Have to group habitat names because spelling errors, etc 
veg$habitat <- "Other"
veg$habitat[which(veg$habitat.raw %in% c("Acidic grassland","Acidid grassland","Neutral grassland","Improved Grassland","Semi-improved Acidic Grassland"))] <- "Grassland"
veg$habitat[which(veg$habitat.raw %in% c("Broadleaved Woodland","Woodland","Scrub"))] <- "Woodland/scrub"
veg$habitat[which(veg$habitat.raw %in% c("Acidic Moorland","Acidic moorland"))] <- "Moorland"
veg$habitat[which(veg$habitat.raw=="Marsh/marshy grassland")] <- "Marsh"
veg$habitat[which(veg$habitat.raw %in% c("Heathland","Wet dwarf shrub heath","Wet heath/acidic grassland mosaic"))] <- "Heath"
veg$habitat[which(veg$habitat.raw %in% c("Continuous Bracken","Continuous bracken"))] <- "Bracken"
veg$habitat[which(veg$habitat.raw %in% c("Wet Modified Bog","Wet modified bog"))] <- "Bog"
veg$habitat[which(substr(veg$habitat.raw,1,6)=="Mosaic")] <- "Mosaic"
table(veg$habitat) 

#Since rhodo was recorded in species and target notes we need to combine them
#have to fingure out where rhodo target notes was seen via what3words
rhodo.notes.quadrats <- c(
  "joyously.ruin.adventure", "exhales.uppermost.specifics", "looks.reap.galloped",
  "masts.slurs.waving", "brothers.decreased.acids", "profiled.slave.destroyer",
  "wriggle.palace.yummy", "rare.finishing.paintings", "springing.crisps.example",
  "bland.ramps.stoops", "attention.aviation.mouse", "endings.goodnight.cheered",
  "///clocking.verbs.eyepieces", "///blatantly.skirt.agents",
  "///wrong.daffodils.coast", "///clays.managed.rocks",
  "///consonant.plotter.forgiven", "ooze.remover.wagers", "nightcap.lawns.rail",
  "soulful.annual.grabs", "mild.nitrogen.outs")

#Quadrats with Rhododendron recorded and in target notes
rhodo.quadrats <- unique(c(veg$quadrat[which(veg$species=="Rhododendron ponticum")], rhodo.notes.quadrats))

#One row per quadrat
quads <- veg[!duplicated(veg$quadrat),]
quads$Rhododendron <- "Absent"
quads$Rhododendron[which(quads$quadrat %in% rhodo.quadrats)] <- "Present"

#Graph 1 heatmap of the indicator species 
indicators <- c("Sphagnum spp.","Drosera rotundifolia","Eriophorum angustifolium",
                "Narthecium ossifragum","Erica tetralix","Hydrocotyle vulgaris",
                "Pteridium aquilinum","Nardus stricta","Juncus squarrosus",
                "Molinia caerulea","Juncus effusus",
                "Rhododendron ponticum")

veg.ind <- veg[which(veg$species %in% indicators),]
heat.ind <- aggregate(score ~ species + habitat, data=veg.ind, FUN=mean)

#Putting the species in the order of the list above
heat.ind$species <- factor(heat.ind$species, levels=rev(indicators))

ggplot(heat.ind, aes(x=habitat, y=species, fill=score)) +
  geom_tile(colour="white") +
  scale_fill_gradient(low="lightyellow", high="darkgreen", name="Mean DAFOR\n(1=R, 5=D)") +
  theme_bw() +
  theme(axis.text.x=element_text(angle=45, hjust=1),
        axis.text.y=element_text(face="italic")) +
  labs(x="Habitat", y="Species", title="Indicator Species Present using Mean DAFOR Score ")

#Graph 2 quadrats where Rhododendron on S & N hill
present <- quads[which(quads$Rhododendron=="Present"),]
table(present$area)
par(mar=c(5,4,3,1))
barplot(table(present$area), col="coral", ylim=c(0,25),
        xlab="Hill", ylab="Number of quadrats with Rhododendron", main="Rhododendron Detection on each Hill")

#graph 3 habitats x hill
# Number of sampling points in each habitat on each hill
habitats <- matrix(c(0, 5, 4, 2, 0, 0, 9, 1,     # North
                     7, 17, 12, 3, 5, 7, 9, 2),  # South
                   nrow = 2, byrow = TRUE)

colnames(habitats) <- c("Bog", "Bracken", "Grassland", "Heath",
                        "Marsh", "Moorland", "Mosaic", "Woodland/scrub")
rownames(habitats) <- c("North hill", "South hill")

par(mar = c(6, 4, 3, 1))

barplot(habitats,
        beside = TRUE,
        col = c("#56B4E9", "#E69F00"),
        main = "Habitats Recorded on each Hill",
        xlab = "Habitat",
        ylab = "Number of Sampling Points",
        las = 2,
        cex.names = 0.7, 
        legend.text = TRUE)
