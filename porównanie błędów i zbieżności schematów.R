# Zadanie 2.2: Porównanie błędów i zbieżności schematów Eulera otwartego 
# i zamkniętego na problemie Prothero-Robinsona:
# x' = lambda(x - cos(t)) - sin(t), x(0) = 1, t w [0, 2].
# Rozwiązanie dokładne: phi(t) = cos(t).
# Należy rozpatrzeć kilka wartości lambda (np. -2, -200, -2000) 
# i sprawdzić związek długości kroku h ze stabilnością.


# lambda = -200

lambda <- -200 
t0 <- 0
T <- 2
x0 <- 1
x_exact <- function(t) cos(t)
# kroki h przykładowe
h_vec <- c(0.1, 0.05, 0.025, 0.01, 0.005, 0.001)

tabela <- data.frame()

for (h in h_vec) {
  n <- round((T - t0) / h)
  t_vec <- seq(t0, T, by = h)
  
  x_otw <- numeric(n + 1)
  x_zam <- numeric(n + 1)
  x_otw[1] <- x0
  x_zam[1] <- x0
  
  for (k in 1:n) {
    # Euler otwarty
    f_k <- lambda * (x_otw[k] - cos(t_vec[k])) - sin(t_vec[k])
    x_otw[k+1] <- x_otw[k] + h * f_k
    # Euler zamkn, wzór wyliczony
    x_zam[k+1] <- ( x_zam[k] - h * lambda * cos(t_vec[k+1]) - h * sin(t_vec[k+1]) ) / (1 - h * lambda)
  }
  
  err_otw <- max(abs(x_otw - x_exact(t_vec))) # miara błędu dowolna, więc przjmijmy maks błąd bezwględny
  err_zam <- max(abs(x_zam - x_exact(t_vec)))
  
  tabela <- rbind(tabela, data.frame(lambda = lambda,
                                     h = h, 
                                     N = n,
                                     err_Euler_otwarty = err_otw, 
                                     err_Euler_zamkniety = err_zam))
}

print(tabela)

# lambda = -20


lambda <- -20
t0 <- 0
T <- 2
x0 <- 1
x_exact <- function(t) cos(t)
# kroki h przykładowe
h_vec <- c(0.1, 0.05, 0.025, 0.01, 0.005, 0.001)

tabela <- data.frame()

for (h in h_vec) {
  n <- round((T - t0) / h)
  t_vec <- seq(t0, T, by = h)
  
  x_otw <- numeric(n + 1)
  x_zam <- numeric(n + 1)
  x_otw[1] <- x0
  x_zam[1] <- x0
  
  for (k in 1:n) {
    # Euler otwarty
    f_k <- lambda * (x_otw[k] - cos(t_vec[k])) - sin(t_vec[k])
    x_otw[k+1] <- x_otw[k] + h * f_k
    # Euler zamkn, wzór wyliczony
    x_zam[k+1] <- ( x_zam[k] - h * lambda * cos(t_vec[k+1]) - h * sin(t_vec[k+1]) ) / (1 - h * lambda)
  }
  
  err_otw <- max(abs(x_otw - x_exact(t_vec))) # miara błędu dowolna, więc przjmijmy maks błąd bezwględny
  err_zam <- max(abs(x_zam - x_exact(t_vec)))
  
  tabela <- rbind(tabela, data.frame(lambda = lambda,
                                     h = h, 
                                     N = n,
                                     err_Euler_otwarty = err_otw, 
                                     err_Euler_zamkniety = err_zam))
}

print(tabela)