euler <- function(f, g, j, k, S0, E0, I0, It0, h, t0, n) {
  t = t0
  S = S0
  E = E0
  I = I0
  It = It0
  for(i in 1:n) {
    S0 = S0 + h * f(S0, E0, I0, It0)
    E0 = E0 + h * g(S0, E0, I0, It0)
    I0 = I0 + h * j(S0, E0, I0, It0)
    It0 = It0 + h * k(S0, E0, I0, It0)
    
    t0 = t0 + h
    S = c(S, S0)
    E = c(E, E0)
    I = c(I, I0)
    It = c(It, It0)
    t = c(t, t0)
  }
  return(data.frame(t = t, S = S, E = E, I = I, It = It))
}

# Definisikan fungsi f, g, j, k
f = function(S, E, I, It) { (0.017152 - 0.014170 * S - 0.021682 * S * E) }
g = function(S, E, I, It) { (0.021682 * S * E - 1.014170 * E) }
j = function(S, E, I, It) { (0.5926396 * E - 0.021376 * I) }
k = function(S, E, I, It) { (0.407361 * E - 0.017016 * It) }

# Jalankan fungsi euler
eulerr = euler(f, g, j, k, 0.966619, 0.020959, 0.003517, 0.008903, 0.01, 0, 5000)

#INSTALL
install.packages("ggplot2")

# Plotting
library(ggplot2)

# Plot Susceptible
AA <- ggplot(eulerr, aes(t, S)) + 
  geom_line(aes(color = "Susceptible")) + 
  labs(colour = "") + 
  labs(title = "Model SEIIT Pada Penyakit Diabetes Melitus Dengan Metode Euler", 
       x = "Waktu (Tahun)", 
       y = "Jumlah Orang yang Rentan") + 
  theme(legend.position = "right") + 
  coord_cartesian(ylim = c(0.96, 1.1))
print(AA)

# Plot Exposed
BB <- ggplot(eulerr, aes(t, E)) + 
  geom_line(aes(color = "Exposed")) + 
  labs(colour = "") + 
  labs(title = "Model SEIIT Pada Penyakit Diabetes Melitus", 
       x = "Waktu (Tahun)", 
       y = "Jumlah Orang yang Laten") + 
  theme(legend.position = "right") + 
  coord_cartesian(ylim = c(0, 0.022)) + 
  scale_color_manual(values = c('#FFA500'))
print(BB)

# Plot Infection
CC <- ggplot(eulerr, aes(t, I)) + 
  geom_line(aes(color = "Infection")) + 
  labs(colour = "") + 
  labs(title = "Model SEIIT Pada Penyakit Diabetes Melitus", 
       x = "Waktu (Tahun)", 
       y = "Jumlah Orang yang Terinfeksi") + 
  theme(legend.position = "right") + 
  coord_cartesian(ylim = c(0.003, 0.015)) + 
  scale_color_manual(values = c('#008000'))
print(CC)

# Plot Infection With Treatment
DD <- ggplot(eulerr, aes(t, It)) + 
  geom_line(aes(color = "Infection With Treatment")) + 
  labs(colour = "") + 
  labs(title = "Model SEIIT Pada Penyakit Diabetes Melitus", 
       x = "Waktu (Tahun)", 
       y = "Jumlah Orang yang Terinfeksi dengan Perawatan") + 
  theme(legend.position = "right") + 
  coord_cartesian(ylim = c(0.007, 0.0165)) + 
  scale_color_manual(values = c('#0000FF'))
print(DD)

#GALAT
eulerr_10=euler(f,g,j,k,0.966619,0.020959,0.003517,0.008903,0.001,0,10)
eulerr_100=euler(f,g,j,k,0.966619,0.020959,0.003517,0.008903,0.0001,0,100
)
eulerr_1000=euler(f,g,j,k,0.966619,0.020959,0.003517,0.008903,0.00001,0,1000)
eulerr_10000=euler(f,g,j,k,0.966619,0.020959,0.003517,0.008903,0.000001,
                   0,10000)
tail(eulerr_10)
tail(eulerr_100)
tail(eulerr_1000)
tail(eulerr_10000)

