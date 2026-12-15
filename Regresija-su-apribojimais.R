# Duomenų nuskaitymas ir tvarkymas
duomenys <- readxl::read_excel("duomenys - vanduo.xlsx")
duomenys <- as.data.frame(duomenys)
n <- nrow(duomenys)

# Mineralinio vandens kainų kitimo laike grafikas
png("Grafikas.png")
plot(x = duomenys$t,
     y = duomenys$`Mineralinis vanduo`,
     type = "l", xlab = "t", ylab = "Kaina")
abline(v = 13, lty = 2)
legend("bottomright",
       legend = "Euro įvedimo laiko momentas",
       lty = 2, cex = 0.9, bty = "n")
dev.off()

# Plano matricos sudarymas ir parametrų įvertinimas mažiausių kvadratų metodu
t <- duomenys$t
Y <- duomenys$`Mineralinis vanduo`
k <- 12

X <- matrix(data = c(rep(1, times = n), 
                     c(t[1:k], rep(k, times = n - k)),
                     c(rep(0, times = k), c(t[(k + 1):n] - k))),
            nrow = n,
            ncol = 3)

parametrai <- solve(crossprod(X)) %*% crossprod(X, Y)

# Modelio parametrų įvertinimas naudojant funkciją lsfit()
modelis <- lsfit(X, Y, intercept = FALSE)

modelis$coefficients

# Prognozių apskaičiavimas ir jų grafinis pavaizdavimas
prognozes <- X %*% modelis$coefficients

png("Prognozes.png")
plot(x = duomenys$t,
     y = duomenys$`Mineralinis vanduo`,
     type = "l", xlab = "t", ylab = "Kaina")
abline(v = 13, lty = 2)
points(x = t, y = prognozes, pch = 20)
legend("bottomright",
       legend = c("Euro įvedimo laiko momentas",
                  "Y prognozės laiko momentais t"),
       lty = c(2, NA), pch = c(NA, 20), cex = 0.8, bty = "n")
dev.off()

# Stjudento testo statistikos ir jai apskaičiuoti reikalingų elementų radimas
beta <- parametrai
l <- matrix(data = c(0, 1, -1), nrow = 3, ncol = 1)

sigma_2 <- sum((Y - (X %*% beta))^2) / (n - 3)

statistika <- (t(l) %*% beta) / sqrt(t(l) %*% (sigma_2 *  solve(crossprod(X))) %*% l)

# Kritinės srities nustatymas
reiksmingumo_lygmuo <- 0.05
qt(p = 1 - (reiksmingumo_lygmuo / 2), df = n - 3)