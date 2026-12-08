#bugs!
library(readxl)
bugs <- read_excel("BES Data/Bugs/Bugs.xlsx", 
                   sheet = "Associated Occurrences")
View(bugs)

#NS = North slope, SS = South slope (first 2 letters of the ID)
bugs$hill <- "South slope"
bugs$hill[which(substr(bugs$occurrenceID,1,2)=="NS")] <- "North slope"

#blue = North slope, orange = South slope
#Graph 1 the moths and moth trapping
moth <- bugs[which(substr(bugs$occurrenceID,4,9)=="INS-MT"),]

#getting rid of non-moths from traps
not.moths <- c("Halyzia sedecimguttata","Forficula auricularia","Pedicia rivosa","Athalia rosae",
               "Trichoptera","Arachnida","Netelia","Limoniidae","Nicrophorus investigator",
               "Tipulidae","Diptera")
moth <- moth[which(!(moth$scientificName %in% not.moths)),]
moth <- moth[which(substr(moth$scientificName,1,10)!="Valenzuela"),]  

#Total individuals of each species on each hill
moth.tab <- xtabs(organismQuantity ~ scientificName + hill, data=moth)
moth.tab <- moth.tab[order(rowSums(moth.tab)),]   
moth.tab

par(mar=c(5,10,3,1))
barplot(t(moth.tab), horiz=TRUE, las=1, cex.names=0.7, col=c("#56B4E9","#E69F00"),
        legend.text=TRUE, args.legend=list(x="bottomright"),
        xlab="Individuals", main="Moth Species Recorded on each Hill")

#Graph 2 other insects from sweep netting & branch beating
#Keep the sweep net records (SN in the ID), cleaning up da data 
sweep <- bugs[which(substr(bugs$occurrenceID,4,9)=="INS-SN"),]
sweep$scientificName[which(substr(sweep$scientificName,1,10)=="Coleoptera")] <- "Coleoptera"

#Total individuals of each group on each hill
sweep$scientificName[which(sweep$scientificName=="Aranae")] <- "Araneae"
sweep.tab <- xtabs(organismQuantity ~ scientificName + hill, data=sweep)
sweep.tab <- sweep.tab[which(rowSums(sweep.tab) >= 3),]   
sweep.tab <- sweep.tab[order(rowSums(sweep.tab)),]
sweep.tab

par(mar=c(5,10,3,1))
barplot(t(sweep.tab), horiz=TRUE, las=1, cex.names=0.7, col=c("#56B4E9","#E69F00"),
        legend.text=TRUE, args.legend=list(x="bottomright", cex=0.8),
        xlab="Individuals", main="Non-Aquatic Invertebrates Detected")
