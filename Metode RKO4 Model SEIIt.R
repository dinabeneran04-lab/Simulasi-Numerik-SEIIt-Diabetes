#Runge-Kutta Orde 4
rm(list=ls(all=TRUE))
Rungekutta4<-function(f,g,j,k,t0,S0,E0,I0,It0,At,n){
  t=t0
  S=S0
  E=E0
  I=I0
  It=It0
  
  for(i in 1:n){
    k1=f(t0,S0,E0,I0,It0)
    l1=g(t0,S0,E0,I0,It0)
    m1=j(t0,S0,E0,I0,It0)
    n1=k(t0,S0,E0,I0,It0)
    
    k2=f(t0,S0+0.5*k1,E0+0.5*l1,I0+0.5*m1,It0+0.5*n1)
    l2=g(t0,S0+0.5*k1,E0+0.5*l1,I0+0.5*m1,It0+0.5*n1)
    m2=j(t0,S0+0.5*k1,E0+0.5*l1,I0+0.5*m1,It0+0.5*n1)
    n2=k(t0,S0+0.5*k1,E0+0.5*l1,I0+0.5*m1,It0+0.5*n1) 
    
    k3=f(t0,S0+0.5*k2,E0+0.5*l2,I0+0.5*m2,It0+0.5*n2)
    l3=g(t0,S0+0.5*k2,E0+0.5*l2,I0+0.5*m2,It0+0.5*n2)
    m3=j(t0,S0+0.5*k2,E0+0.5*l2,I0+0.5*m2,It0+0.5*n2)
    n3=k(t0,S0+0.5*k2,E0+0.5*l2,I0+0.5*m2,It0+0.5*n2) 
    
    k4=f(t0,S0+k3,E0+l3,I0+m3,It0+n3)
    l4=g(t0,S0+k3,E0+l3,I0+m3,It0+n3)
    m4=j(t0,S0+k3,E0+l3,I0+m3,It0+n3)
    n4=k(t0,S0+k3,E0+l3,I0+m3,It0+n3)
    
    S0=S0+((1/6)*At*(k1+(2*k2)+(2*k3)+k4)) 
    E0=E0+((1/6)*At*(l1+(2*l2)+(2*l3)+l4))
    I0=I0+((1/6)*At*(m1+(2*m2)+(2*m3)+m4))
    It0=It0+((1/6)*At*(n1+(2*n2)+(2*n3)+n4))
    
    t0=t0+At
    t=c(t,t0)
    S=c(S,S0)
    E=c(E,E0)
    I=c(I,I0)
    It=c(It,It0) 
  }
  return(data.frame(x=t, S=S, E=E, I=I, It=It))
}
f=function(t,S,E,I,It){(0.017152-0.014170*S-0.021682*S*E)}
g=function(t,S,E,I,It){(0.021682*S*E-1.014170*E)}
j=function(t,S,E,I,It){(0.5926396*E-0.021376*I)}
k=function(t,S,E,I,It){(0.407361*E-0.017016*It)} 
Rungekutta4(f,g,j,k,0,0.966619, 0.020959, 0.003517, 0.008903,0.01,5000)
RK4=Rungekutta4(f,g,j,k,0,0.966619, 0.020959, 0.003517, 
                0.008903,0.01,5000)
RK44<-data.frame(RK4) 
View(RK44)
head(RK44)
tail(RK44)

library(ggplot2)
library(cowplot)
AA<-ggplot(RK44,aes(x,S))+geom_line(aes(color="Susceptible"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu 
(Tahun)",y = "Jumlah Orang yang Rentan")+ theme(legend.position = "right")+
  coord_cartesian(ylim = c(0.96, 1.09))
AA
BB<-ggplot(RK44,aes(x,E))+geom_line(aes(color = "Exposed"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ",x = "Waktu 
(Tahun)",y = "Jumlah Orang yang laten")+ theme(legend.position = "right")+
  coord_cartesian(ylim=c(0,0.022))+scale_color_manual(values=c('#FFA500'))
BB
CC<-ggplot(RK44,aes(x,I))+geom_line(aes(color = "Infection"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu 
(Tahun)",y = "Jumlah Orang yang terinfeksi")+ theme(legend.position = "right")+coord_cartesian(ylim=c(0.003,0.015))+scale_color_manual(values=c('#008000'))
CC
DD<-ggplot(RK44,aes(x,It))+geom_line(aes(color= "InfectionWithTreatment"))+ labs(colour = "")+
  labs(title = "Model SEIIt Pada Penyakit Diabetes Melitus ", x = "Waktu (Tahun)",y = "Jumlah Orang yang terinfeksi dengan Perawatan")+ 
  theme(legend.position = "right")+
  coord_cartesian(ylim=c(0.0075,0.016))+scale_color_manual(values=c('#0000FF'))
DD
#GALAT
RK4_10=Rungekutta4(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.001,10)
RK4_100=Rungekutta4(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.0001,100)
RK4_1000=Rungekutta4(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.00001,100)
RK4_10000=Rungekutta4(f,g,j,k,0,0.966619,0.020959,0.003517,0.008903,0.000001,10000)
tail(RK4_10)
tail(RK4_100)
tail(RK4_1000)
tail(RK4_10000)