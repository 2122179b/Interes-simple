# Script interactivo para interés simple

## Función para leer valores del usuario
tomar_valor <- function(mensaje) {
  entrada <- readline(mensaje)
  if (entrada == "") {
    return(NA)
  } else {
    return(as.numeric(entrada))
  }
}

cat("Deja en blanco el valor que deseas calcular.\n")

va <- tomar_valor("Valor actual (va): ")
vf <- tomar_valor("Valor futuro (vf): ")
r  <- tomar_valor("Tasa de interés (r): ")
n  <- tomar_valor("Número de periodos (n): ")

interesSimple <- function(va = NA, vf = NA, r = NA, n = NA) {
  if (is.na(vf) & !is.na(va) & !is.na(r) & !is.na(n)) {
    vf <- va * (1 + r * n)
    return(paste("Valor Futuro (vf) =", vf))
  } else if (is.na(va) & !is.na(vf) & !is.na(r) & !is.na(n)) {
    va <- vf / (1 + r * n)
    return(paste("Valor Actual (va) =", va))
  } else if (is.na(r) & !is.na(va) & !is.na(vf) & !is.na(n)) {
    r <- (vf / va - 1) / n
    return(paste("Tasa de interés (r) =", r))
  } else if (is.na(n) & !is.na(va) & !is.na(vf) & !is.na(r)) {
    n <- (vf / va - 1) / r
    return(paste("Número de periodos (n) =", n))
  } else {
    return("Error: Necesitas dejar solamente una variable en blanco/NA para poder calcular.")
  }
}

resultado <- interesSimple(va, vf, r, n)
cat(resultado, "\n")
