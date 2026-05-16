# Zadanie 2.1: Wyznaczenie (graficzne) obszaru absolutnej stabilności dla schematu
# Eulera otwartego i zamkniętego. Obszar absolutnej stabilności to podzbiór 
# płaszczyzny zespolonej opisany przez warunek {z w C : |R(z)| < 1}.
# Narysować oba obszary (osobne rysunki, obszar [-4,4]x[-4,4]).

library(ggplot2)

t0 <- -4
T <- 4
n <- 400
x <- seq(t0, T, length.out = n+1)
y <- seq(t0, T, length.out = n+1)
siatka1 <- expand.grid( x=x, y=y)
siatka1$z <- siatka1$x + siatka1$y * 1i

R_otwarty <- function(z) { 1 + z}
siatka1$test_otwarty = abs(R_otwarty(siatka1$z)) < 1

ggplot(siatka1) + 
  geom_raster(aes(x=x, y=y, fill=test_otwarty)) + # raster ploting wykres
  scale_fill_manual(values = c("white", "darkgreen"), name = "stabilny?") +
  geom_vline(xintercept = 0, color="grey") + 
  geom_hline(yintercept = 0, color="grey") + 
  ggtitle("Obszar stabilności: Euler Otwarty") +
  theme_minimal() +coord_fixed()

R_zamkniety <- function(z) { 1 / (1 - z) }
siatka1$test_zamkniety = abs(R_zamkniety(siatka1$z)) < 1

ggplot(siatka1) + 
  geom_raster(aes(x=x, y=y, fill=test_zamkniety)) +
  scale_fill_manual(values = c("white", "purple"), name ="stabilny?") +
  geom_vline(xintercept = 0, color="grey") +
  geom_hline(yintercept = 0, color="grey") +
  ggtitle("Obszar stabilności: Euler Zamknięty") +
  theme_minimal() + coord_fixed()