# Ejercicio 3

# Método del factor principal con m = 2

# Matriz S

S <- matrix(c(
  0.35,  0.15, -0.19,
  0.15,  0.13, -0.03,
  -0.19, -0.03,  0.16
), nrow = 3, byrow = TRUE)

S

# Transformar S a R

D <- diag(sqrt(diag(S)))
R <- solve(D) %*% S %*% solve(D)

R

# Función: método del factor principal

factor_principal <- function(A, m = 2, eps = 0.05, max_iter = 100) {
  p <- nrow(A)
  
  # Comunalidades iniciales:
  # h_i^2 = a_ii - 1 / (A^{-1})_ii
  A_inv <- solve(A)
  h2_old <- diag(A) - 1 / diag(A_inv)
  
  # Guardar historia
  historial <- list()
  iter <- 0
  diff_max <- Inf
  
  while (diff_max > eps && iter < max_iter) {
    iter <- iter + 1
    
    # Matriz reducida
    A_red <- A
    diag(A_red) <- h2_old
    
    # Descomposición espectral
    eig <- eigen(A_red)
    valores <- eig$values
    vectores <- eig$vectors
    
    # Tomar los m mayores valores propios positivos
    valores_m <- valores[1:m]
    vectores_m <- vectores[, 1:m, drop = FALSE]
    
    # Matriz de cargas
    L <- vectores_m %*% diag(sqrt(valores_m))
    
    # Nuevas comunalidades
    h2_new <- rowSums(L^2)
    
    # Criterio de convergencia
    diff_max <- max(abs(h2_new - h2_old))
    
    # Guardar iteración
    historial[[iter]] <- list(
      iter = iter,
      h2_old = h2_old,
      A_red = A_red,
      valores = valores,
      vectores = vectores,
      L = L,
      h2_new = h2_new,
      diff_max = diff_max
    )
    
    # Actualizar
    h2_old <- h2_new
  }
  
  # Varianzas específicas
  psi <- diag(A) - h2_old
  
  list(
    iteraciones = iter,
    convergencia = diff_max,
    cargas = L,
    comunalidades = h2_old,
    psi = psi,
    historial = historial
  )
}


# Aplicar método a S

res_S <- factor_principal(S, m = 2, eps = 0.05)

cat("===== RESULTADOS CON S =====\n")
cat("Iteraciones:", res_S$iteraciones, "\n")
cat("Convergencia final:", res_S$convergencia, "\n\n")

cat("Matriz de cargas L (con S):\n")
print(res_S$cargas)

cat("\nComunalidades (con S):\n")
print(res_S$comunalidades)

cat("\nVarianzas específicas Psi (con S):\n")
print(res_S$psi)


# Aplicar método a R

res_R <- factor_principal(R, m = 2, eps = 0.05)

cat("\n\n===== RESULTADOS CON R =====\n")
cat("Iteraciones:", res_R$iteraciones, "\n")
cat("Convergencia final:", res_R$convergencia, "\n\n")

cat("Matriz de cargas L (con R):\n")
print(res_R$cargas)

cat("\nComunalidades (con R):\n")
print(res_R$comunalidades)

cat("\nVarianzas específicas Psi (con R):\n")
print(res_R$psi)