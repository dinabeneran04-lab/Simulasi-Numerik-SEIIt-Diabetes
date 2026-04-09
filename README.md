# Simulasi Numerik Model SEIIt pada Penyakit Diabetes Melitus

Repositori ini berisi implementasi numerik untuk memodelkan dinamika penyebaran penyakit Diabetes Melitus menggunakan model **SEIIt** (*Susceptible, Exposed, Infected, Infected with Treatment*).

## Metode yang Dibandingkan
Proyek ini membandingkan tiga metode numerik utama untuk menyelesaikan sistem persamaan diferensial non-linear:
1. **Metode Euler**: Pendekatan orde pertama yang sederhana.
2. **Metode Heun**: Perbaikan dari metode Euler dengan akurasi yang lebih baik.
3. **Metode Runge-Kutta Orde 4 (RK4)**: Metode dengan tingkat akurasi dan stabilitas tinggi.

## Deskripsi Kode
- `Metode Euler Model SEIIt.R`: Implementasi penyelesaian menggunakan skema Euler.
- `Metode Heun Model SEIIt.R`: Implementasi penyelesaian menggunakan skema Heun (Predictor-Corrector).
- `Metode RKO4 Model SEIIt.R`: Implementasi menggunakan skema RK4 dengan analisis galat.

## Visualisasi
Hasil simulasi divisualisasikan menggunakan library `ggplot2` untuk melihat tren populasi *Susceptible*, *Exposed*, *Infected*, dan *Infection with Treatment* dari waktu ke waktu.
