## Code for pulling ecosystem indicators from MSE runs

# Classifying Model Components

spp <- as.vector(MAB.full$params$spname)

fleets <- c("LG Mesh",
            "SM Mesh",
            "HMS Fleet",
            "Recreational",
            "Scallop Dredge",
            "Clam Dredge",
            "Other Dredge",
            "PurseSeine",
            "Fixed Gear",
            "Trap")

whales <- c(
  "BaleenWhales",
  "Odontocetes")

benthos <- c(
  "Macrobenthos",
  "Megabenthos",
  "OtherCephalopods") 


shellfish <- c(
  "Surf Clam",
  "AmLobster",
  "AtlScallop"
)

other <- c(
  "Microzooplankton",
  "SeaBirds",
  "Krill",
  "GelZooplankton",
  "LgCopepods",
  "Phytoplankton",
  "Sharks",
  "Other",
  "Bacteria",
  "Detritus",
  "HMS",
  "Micronekton",
  "OtherShrimps",
  "SmCopepods",
  "OceanQuahog",
  "SurfClam",
  "Illex",
  "Loligo",
  "Outside")

teps <- c("Sharks", "Seabirds",  "BaleenWhales",
          "Odontocetes")

notfish <- c(other,shellfish,whales,benthos,fleets)
fish <- spp[! spp %in% notfish]

pelagic <- c("RiverHerring", "Bluefish", "Mesopelagics", "SmPelagics", "AtlCroaker","Butterfish", "Other Pelagics", "AtlMenhaden", "Pelagic")

demersal <- fish[! fish %in% pelagic]

mafmc <- c("AtlMackerel",
           "BlackSeaBass",
           "Bluefish",
           "Butterfish",
           "Goosefish",
           "Illex",
           "Loligo",
           "Scup",
           "SpinyDogfish",
           "SummerFlounder",
           "SurfClam",
           "OceanQuahog")




# Total Biomass
#Total biomass of fish, benthos, marine mammals, seabirds, and cephalopods

bio <- as.data.table(MAB.full$out_Biomass)
bio[, Month := 1:nrow(bio)]
bio <- data.table::melt(bio, id.vars = 'Month', variable.name = 'Group', 
                        value.name = 'Biomass')
start <- data.table::as.data.table(MAB.full$start_state$Biomass)
start[, Group := names(MAB.full$start_state$Biomass)]

bio <- merge(bio, start, by = 'Group')
bio[, Rel.biomass := Biomass / V1]

bio <- bio |>
  group_by(Month) |>
  mutate(totbio = sum(Biomass))

indicators <- bio |>
  select(Month, totbio) |>
  ungroup() |>
  distinct()



# Total Catch

catch <- as.data.table(MAB.full$out_Catch)
catch[, Month := 1:nrow(catch)]
catch <- data.table::melt(catch, id.vars = 'Month', variable.name = 'Group', 
                          value.name = 'Catch')

catch <- catch |>
  group_by(Month) |>
  mutate(totcatch = sum(Catch))

totcatch <- catch |>
  select(Month, totcatch) |>
  ungroup() |>
  distinct()

# adding totcatch to our indicators
indicators <- merge(indicators, totcatch, by = 'Month')

#making a df for general output to look closer / calculate other indicators
out <- merge(bio, catch)


# Catch/Biomass


indicators <- indicators |>
  mutate(catchbioratio = totcatch / totbio)



# Fish Biomass


out <- out |>
  group_by(Month) |>
  mutate(fishbio = sum(Biomass[Group %in% c(fish)]))

fishbio <- out |>
  select(Month, fishbio) |>
  ungroup() |>
  distinct()

# adding totcatch to our indicators
indicators <- merge(indicators, fishbio, by = 'Month')



# Demersal Pelagic Ratio

out <- out |>
  group_by(Month) |>
  mutate(dembio = sum(Biomass[Group %in% c(demersal)]))

out <- out |>
  group_by(Month) |>
  mutate(pelbio = sum(Biomass[Group %in% c(pelagic)]))

out <- out |>
  group_by(Month) |>
  mutate(dempelratio = dembio/pelbio)

dempelratio <- out |>
  select(Month, dempelratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, dempelratio, by = 'Month')


# TEPs

out <- out |>
  group_by(Month) |>
  mutate(tepbio = sum(Biomass[Group %in% c(teps)]))

tepbio <- out |>
  select(Month, tepbio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, tepbio, by = 'Month')


# Seal Biomass


#no seals in the model? 


# Whale Biomass

out <- out |>
  group_by(Month) |>
  mutate(whalebio = sum(Biomass[Group %in% c(whales)]))

whalebio <- out |>
  select(Month, whalebio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, whalebio, by = 'Month')


# Demersal Catch

out <- out |>
  group_by(Month) |>
  mutate(demcatch = sum(Catch[Group %in% c(demersal)]))

demcatch <- out |>
  select(Month, demcatch) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, demcatch, by = 'Month')


# Pelagic Catch

out <- out |>
  group_by(Month) |>
  mutate(pelcatch = sum(Catch[Group %in% c(pelagic)]))

pelcatch <- out |>
  select(Month, pelcatch) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, pelcatch, by = 'Month')


# Mean Trophic Level (MTL) of System 

modelsummary <- summarize.for.webplot(MAB.rpath)
trophiclev <- modelsummary$pointmap |>
  select(Group, TL)

out <- merge(out, trophiclev, by = 'Group')

out <- out |>
  group_by(Month) |>
  mutate(meantlbio = sum((TL)*(Biomass))/sum(Biomass))

meantlbio <- out |>
  select(Month, meantlbio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, meantlbio, by = 'Month')


# Mean Trophic Level (MTL) of Catch 
out <- out |>
  group_by(Month) |>
  mutate(meantlcatch = sum((TL)*(Catch))/sum(Catch))

meantlcatch <- out |>
  select(Month, meantlcatch) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, meantlcatch, by = 'Month')


# Biomass / Primary Production
#Unclear if this raito of total bio to pp should include phytoplankton in the total? For now just using the previously calculated totbio value 

out <- out |>
  group_by(Month) |>
  mutate(ppbio = sum(Biomass[Group == "Phytoplankton"]))

out <- out |>
  group_by(Month) |>
  mutate(totbioppratio = totbio/ppbio)  

totbioppratio <- out |>
  select(Month, totbioppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, totbioppratio, by = 'Month')


# Demersal Biomass / Primary Production

out <- out |>
  group_by(Month) |>
  mutate(dembioppratio = dembio/ppbio)  

dembioppratio <- out |>
  select(Month, dembioppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, dembioppratio, by = 'Month')


# Pelagic Biomass / Primary Production

out <- out |>
  group_by(Month) |>
  mutate(pelbioppratio = pelbio/ppbio)  

pelbioppratio <- out |>
  select(Month, pelbioppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, pelbioppratio, by = 'Month')


# Catch / Primary Production

out <- out |>
  group_by(Month) |>
  mutate(totcatchppratio = totcatch/ppbio)  

totcatchppratio <- out |>
  select(Month, totcatchppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, totcatchppratio, by = 'Month')


# Demersal Catch / Primary Production

out <- out |>
  group_by(Month) |>
  mutate(demcatchppratio = demcatch/ppbio)  

demcatchppratio <- out |>
  select(Month, demcatchppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, demcatchppratio, by = 'Month')



# Pelagic Catch / Primary Production

out <- out |>
  group_by(Month) |>
  mutate(pelcatchppratio = pelcatch/ppbio)  

pelcatchppratio <- out |>
  select(Month, pelcatchppratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, pelcatchppratio, by = 'Month')


# Fish (Commercial) Catch

out <- out |>
  group_by(Month) |>
  mutate(commcatch = sum(Catch[Group %in% c(mafmc)]))

commcatch <- out |>
  select(Month, commcatch) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, commcatch, by = 'Month')



# Fish Catch / Fish Biomass

out <- out |>
  group_by(Month) |>
  mutate(commbio = sum(Biomass[Group %in% c(mafmc)]))

out <- out |>
  group_by(Month) |>
  mutate(commcatchbioratio = commcatch/commbio)

commcatchbioratio <- out |>
  select(Month, commcatchbioratio) |>
  ungroup() |>
  distinct()

indicators <- merge(indicators, commcatchbioratio, by = 'Month')

# Proportion Overfished
#Need a threshold for considering a species overfished, or a category placing them in such


# Total Catch Value
#Currently need a way to quantify this






