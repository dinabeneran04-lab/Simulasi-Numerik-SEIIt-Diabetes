#PENYELESAIAN MODEL SEIIT PADA PENYAKIT DIABETES MELLITUS DENGAN MENGGUNAKAN METODE HEUN
heun<-function(f,g,j,k,S0,E0,I0,It0,h,t0,n){
  t<-t0
  S<-S0
  E<-E0
  I<-I0
  It<-It0
  for(i in 1:n){
    Se<-S0+h*f(S0,E0,I0,It0)
    Ee<-E0+h*g(S0,E0,I0,It0)
    Ie<-I0+h*j(S0,E0,I0,It0)
    Ite<-It0+h*k(S0,E0,I0,It0)
    
    S0<-S0+(h/2)*(f(S0,E0,I0,It0)+f(Se,Ee,Ie,Ite))
    E0<-E0+(h/2)*(g(S0,E0,I0,It0)+g(Se,Ee,Ie,Ite))
    I0<-I0+(h/2)*(j(S0,E0,I0,It0)+j(Se,Ee,Ie,Ite))
    It0<-It0+(h/2)*(k(S0,E0,I0,It0)+k(Se,Ee,Ie,Ite))
    
    t0<-t0+h
    t<-c(t,t0)
    S<-c(S,S0)
    E<-c(E,E0)
    I<-c(I,I0)
    It<-c(It,It0)
  }
  return(data.frame(x=t,S=S,E=E,I=I,It=It))
}
f=function(S,E,I,It) {(0.017152-0.014170*S-0.021682*S*E)}
g=function(S,E,I,It) {(0.021682*S*E-1.014170*E)}
j=function(S,E,I,It) {(0.5926396*E-0.021*I)}
k=function(S,E,I,It) {(0.407361*E-0.011324*It)}
heun(f, g, j, k, 0.966619, 0.020959, 0.003517, 0.008903, 0.01, 0, 5000)
HHeun=heun(f, g, j, k, 0.966619, 0.020959, 0.003517, 0.008903, 0.01, 0, 
           5000)
Heun2<-data.frame(HHeun)
Heun2
View(Heun2)
head(Heun2)
tail(Heun2)

#Plot Heun
#INSTALL
install.packages("ggplot2")
install.packages("cowplot")

library(ggplot2)
library(cowplot)

AA<-ggplot(Heun2,aes(x,S))+geom_line(aes(color="Susceptible"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu 
(Tahun)",y = "Jumlah Orang yang Rentan")+ theme(legend.position = "right")+
  coord_cartesian(ylim = c(0.96, 1.1))
AA
BB<-ggplot(Heun2,aes(x,E))+geom_line(aes(color="Exposed"))+ labs(colour  = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ",x = "Waktu 
(Tahun)",y = "Jumlah Orang yang laten")+ theme(legend.position = "right")+
  coord_cartesian(ylim=c(0,0.022))+scale_color_manual(values=c('#FFA500'))
BB
CC<-ggplot(Heun2,aes(x,I))+geom_line(aes(color= "Infection"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu 
(Tahun)",y = "Jumlah Orang yang terinfeksi")+ theme(legend.position = "right")+
  coord_cartesian(ylim=c(0.003,0.016))+scale_color_manual(values=c('#008000'))
CC
DD<-ggplot(Heun2,aes(x,It))+geom_line(aes(color= "InfectionWithTreatment"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu 
(Tahun)",y = "Jumlah Orang yang terinfeksi dengan Perawatan")+ 
  theme(legend.position = "right")+coord_cartesian(ylim=c(0.0085,0.017))+scale_color_manual(values=c('#0000FF'))
DD
#GALAT
Heun_10=heun(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.001,10)
Heun_100=heun(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.0001,100)
Heun_1000=heun(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.00001,1000)
Heun_10000=heun(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.000001,10000)
tail(Heun_10)
tail(Heun_100)
tail(Heun_1000)
tail(Heun_10000)
