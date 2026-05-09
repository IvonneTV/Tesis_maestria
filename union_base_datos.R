setwd("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis")



library(openxlsx)


compl <-read.xlsx("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/Bibliografiaypublicos4.xlsx", sheet = "Antes de borrado de duplicados ")

actu <-read.xlsx("C:/Users/Lucero/Dropbox/CENOTEANDO_IvonneTrejoVentura_Tesis/Docs_Tesis/Bibliografiaypublicos4.xlsx", sheet = "Actualizado")
actu$actualizacion <- "Si"

no_actual <- compl[-which(compl$Numeración %in% actu$Numeración),]
no_actual$actualizacion <- "No"


union <- rbind(actu, no_actual)

write.xlsx(union, "actual_y_no_actual.xlsx")

