library(plotly)


dir <- "D:/LYK file/EDMpaper/绘图/相平面图/phaseplane.csv"
data <- read.csv(dir)

Nt <- data$Fp
lagN <- data$Fp.t.1.
Yt <- data$dFp
lagY <- data$dFp.t.1.
time <- 1:length(Nt)
lag2Y <- data$dFp.t.2.



########################  Original Sequence  #########################
par(mfrow = c(1, 2))
par(mfrow = c(1, 3), mar = c(4, 5, 2, 1)) 
three_point <- 302:304  

plot(time, Nt, 
     type = "n",        
     xlim = c(1,568),
     xlab = "Day", 
     ylab = "N(t)",
     # main = "Egg density",
     panel.first = grid(col = "grey95", lty = 1))  


lines(time, Nt, 
      col = "grey",  
      lwd = 1.2)       


points(time, Nt, 
       pch = 1,        
       col = "black",   
       cex = 1.2,      
       lwd = 1.5)       
points(time[three_point], Nt[three_point], 
       pch = c(1,16,8),
       col = "red",
       cex = 1,
       lwd = 2)  
lines(time[three_point], Nt[three_point], 
      col = "red",
      lwd = 0.1)  
mtext("(a)", side = 3, line = -1.5, adj = 0, cex = 1, outer = TRUE, at = 0.077)


# ## Nt vs Nt-1 
# plot(lagN, Nt, 
#      type = "n",  
#      xlab = expression(N[t-1]), 
#      ylab = expression(N[t]))
#      # main = "Phase Plane: Nt vs Nt-1")
# 
# for(i in 2:(length(Nt)-1)) {
#   segments(lagN[i], Nt[i], Nt[i], Nt[i], col="grey70", lwd=1.2)
#   segments(Nt[i], Nt[i], Nt[i], Nt[i+1], col="grey70", lwd=1.2)
# }
# abline(a=0, b=1, lty=2, col="darkgrey")  
# 
# 
# points(lagN, Nt, 
#        pch = 1,          
#        col = "black",     
#        cex = 1.2,         
#        lwd = 1.5)        
# 
# points(lagN[three_point], Nt[three_point], 
#        pch = c(1,16,8),
#        col = "red",
#        cex = 1,
#        lwd = 2) 
# for(i in 307:308) {
#   segments(lagN[i], Nt[i], Nt[i], Nt[i], col="red", lwd=1.2)
#   segments(Nt[i], Nt[i], Nt[i], Nt[i+1], col="red", lwd=1.2)
# }
# mtext("(b)", side = 3, line = -1.5, adj = 0, cex = 1.2, outer = TRUE, at = 0.6)




## First-order Difference Sequence
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695
plot(time, Yt, 
     type = "n",        
     xlim = c(569,642),
     xlab = "Day", 
     ylab = "dN(t)",
     # main = "First-differenced Egg density",
     panel.first = grid(col = "grey95", lty = 1))  


lines(time, Yt, 
      col = "grey",  
      lwd = 1.2)       

points(time, Yt, 
       pch = 1,       
       col = "black",   
       cex = 1.2,       
       lwd = 1.5)      
points(time[three_point], Yt[three_point], 
       pch = c(1,16,8),
       col = "red",
       cex = 1,
       lwd = 2) 
lines(time[three_point], Yt[three_point], 
      col = "red",
      lwd = 0.1)  
mtext("(b)", side = 3, line = -1.5, adj = 0, cex = 1, outer = TRUE, at = 0.41)


######################   Phase Plane ##########################################
# 2013:1-71, 2014:72-142, 2015:143:213, 2017:214:284, 
# 2018=285:355, 2019=356:426, 2020=427:497, 2022=498:568
# 2023=569:642, 2024=643:695
par(mfrow = c(1, 1))
data2022 = data[643:695,]
##  Yt vs Yt-1 
YYt = data2022$dFp
lagYY = data2022$dFp.t.1.

plot(lagYY, YYt,
     type = "n",  
     xlab = "dN(t-1)",
     ylab = "dN(t)",
     main = "2022~2024")

# cobwebbing 
for(i in 2:(length(YYt)-1)) {
  segments(lagYY[i], YYt[i], YYt[i], YYt[i], col="grey70", lwd=1.2)
  segments(YYt[i], YYt[i], YYt[i], YYt[i+1], col="grey70", lwd=1.2)
}
abline(a=0, b=1, lty=2, col="darkgrey")  


points(lagYY, YYt,
       pch = 1,           
       col = "black",      
       cex = 1.2,         
       lwd = 1.5)        



points(lagY[three_point], Yt[three_point], 
       pch = c(1,16,8),
       col = "red",
       cex = 1,
       lwd = 2)  # 红色圆圈
for(i in 302:303) {
  segments(lagY[i], Yt[i], Yt[i], Yt[i], col="red", lwd=1.2)
  segments(Yt[i], Yt[i], Yt[i], Yt[i+1], col="red", lwd=1.2)
}













