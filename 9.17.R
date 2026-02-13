n<-900
p1<-0.45
p2<-0.35
p<-abs(p1-p2)
p
alpha<-0.05


# p1 - 0.45
z_crit<-qnorm(1-alpha/2)
ME<- (z_crit * sqrt(p1*(1-p1)/n))
ME<-ME*100
print(paste("+/-",ME,"%"))


# p2 - 0.35
z_crit<-qnorm(1-alpha/2)
ME<- (z_crit * sqrt(p2*(1-p2)/n))
ME<-ME*100
print(paste("+/-",ME,"%"))

# p - 0.01
z_crit<-qnorm(1-alpha/2)
ME<-(z_crit * sqrt((p1*(1-p1)/n)+(p2*(1-p2)/n)))
ME<-ME*100
print(paste("+/-",ME,"%"))

