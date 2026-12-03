#setwd("C:/Users/ASUS/Desktop/R/Repos en GitHub/Estadistica_Computacional/Estadistica_Computacional_Grupo5/Trabajo_Final")

set.seed(1234)

activo_cc <- 1 # esto activa y desactiva el control de capacidad de carga en la reproduccion de presas 1=activa

# definimos parametros


ancho <- 100
alto  <- 100
pasos <- 1000
n_presas_inicial <- 100
n_predadores_inicial <- 15
capacidad_carga <- 600

# Presas
velocidad_presa <- 1.8
prob_reproduccion_presa <- 0.28
radio_huida <- 11
mortalidad_presa <- 0.001

# Predadores
velocidad_predador <- 2.0
radio_ataque <- 1.6
energia_inicial <- 40
perdida_energia <- 0.55
energia_por_captura <- 14
energia_reproduccion <- 40
prob_reproduccion_predador <- 0.12

#inicializacion de agentes, posicion, energia (predadores)

presas <- data.frame(
  x = runif(n_presas_inicial, 0, ancho),
  y = runif(n_presas_inicial, 0, alto)
)

predadores <- data.frame(
  x = runif(n_predadores_inicial, 0, ancho),
  y = runif(n_predadores_inicial, 0, alto),
  energia = rep(energia_inicial, n_predadores_inicial)
)


# funcion de reflejar en los limites (el rebote en los bordes cuando el paso lo dejaria fuera de la grilla)

reflejar <- function(posicion, longitud) {
  
  z <- posicion %% (2 * longitud)
  
  ifelse(
    z <= longitud,
    z,
    2 * longitud - z
  )
}


# nueva posicion de las presas

mover_presas <- function(presas, predadores) {
  
  for (i in seq_len(nrow(presas))) {
    
    if (nrow(predadores) > 0) {
      
      dx <- predadores$x - presas$x[i]
      dy <- predadores$y - presas$y[i]
      distancias <- sqrt(dx^2 + dy^2)
      
      j <- which.min(distancias)
      
      if (distancias[j] < radio_huida) {
        
        angulo <- atan2(-dy[j], -dx[j]) +
          rnorm(1, 0, 0.35)
        
      } else {
        
        angulo <- runif(1, 0, 2*pi)
      }
      
    } else {
      
      angulo <- runif(1, 0, 2*pi)
    }
    
    nuevo_x <- presas$x[i] +
      velocidad_presa * cos(angulo)
    
    nuevo_y <- presas$y[i] +
      velocidad_presa * sin(angulo)
    
    presas$x[i] <- reflejar(nuevo_x, ancho)
    presas$y[i] <- reflejar(nuevo_y, alto)
  }
  
  return(presas)
}


# nueva posicion predadores, nueva energia predadores, nacimiento predadores

actualizar_predadores <- function(presas, predadores) {
  
  nuevos_predadores <- data.frame(
    x = numeric(),
    y = numeric(),
    energia = numeric()
  )
  
  n_predadores <- nrow(predadores)
  
  if (n_predadores == 0) {
    
    return(list(
      presas = presas,
      predadores = predadores
    ))
  }
  
  for (i in seq_len(n_predadores)) {
    
    # Perdida de energia
    
    predadores$energia[i] <-
      predadores$energia[i] - perdida_energia
    
    if (nrow(presas) > 0) {
      
      # Busca presa mas cercana
      
      dx <- presas$x - predadores$x[i]
      dy <- presas$y - predadores$y[i]
      
      distancias <- sqrt(dx^2 + dy^2)
      
      j <- which.min(distancias)
      
      distancia <- distancias[j]
      
      if (distancia <= radio_ataque) {
        
        presas <- presas[-j, , drop = FALSE]
        
        predadores$energia[i] <-
          predadores$energia[i] + energia_por_captura
        
      } else {
        
        # Movimiento hacia la presa
        
        avance <- min(velocidad_predador, distancia)
        
        nuevo_x <- predadores$x[i] +
          avance * dx[j] / distancia
        
        nuevo_y <- predadores$y[i] +
          avance * dy[j] / distancia
        
        predadores$x[i] <- reflejar(nuevo_x, ancho)
        predadores$y[i] <- reflejar(nuevo_y, alto)
        
        dx_nuevo <- presas$x[j] - predadores$x[i]
        dy_nuevo <- presas$y[j] - predadores$y[i]
        
        distancia_nueva <- sqrt(
          dx_nuevo^2 + dy_nuevo^2
        )
        
        if (distancia_nueva <= radio_ataque) {
          
          presas <- presas[-j, , drop = FALSE]
          
          predadores$energia[i] <-
            predadores$energia[i] + energia_por_captura
        }
      }
      
    } else {
      
      # Movimiento aleatorio si no hay presas
      
      angulo <- runif(1, 0, 2*pi)
      
      nuevo_x <- predadores$x[i] +
        velocidad_predador * cos(angulo)
      
      nuevo_y <- predadores$y[i] +
        velocidad_predador * sin(angulo)
      
      predadores$x[i] <- reflejar(nuevo_x, ancho)
      predadores$y[i] <- reflejar(nuevo_y, alto)
    }
    
    # Reproduccion de predadores
    
    if (
      predadores$energia[i] >= energia_reproduccion &&
      runif(1) < prob_reproduccion_predador
    ) {
      
      nueva_energia <- predadores$energia[i] / 2
      
      predadores$energia[i] <- nueva_energia
      
      nuevos_predadores <- rbind(
        nuevos_predadores,
        data.frame(
          x = reflejar(
            predadores$x[i] + rnorm(1, 0, 1),
            ancho
          ),
          y = reflejar(
            predadores$y[i] + rnorm(1, 0, 1),
            alto
          ),
          energia = nueva_energia
        )
      )
    }
  }
  
  # Eliminar predadores sin energia
  
  predadores <- predadores[
    predadores$energia > 0, ,
    drop = FALSE
  ]
  
  # Incorporar nuevos predadores
  
  if (nrow(nuevos_predadores) > 0) {
    predadores <- rbind(predadores, nuevos_predadores)
  }
  
  return(list(
    presas = presas,
    predadores = predadores
  ))
}


# nacimiento presas

reproducir_presas <- function(presas) {
  
  n <- nrow(presas)
  
  if (n == 0) {
    return(presas)
  }
  
  if(activo_cc == 1){
    p_nacimiento <- prob_reproduccion_presa *    max(0, 1 - n / capacidad_carga)
  } else {p_nacimiento <- prob_reproduccion_presa}
  
  padres <- which(runif(n) < p_nacimiento)
  
  if (length(padres) > 0) {
    
    nuevas_presas <- data.frame(
      
      x = reflejar(
        presas$x[padres] + rnorm(length(padres), 0, 1),
        ancho
      ),
      
      y = reflejar(
        presas$y[padres] + rnorm(length(padres), 0, 1),
        alto
      )
    )
    
    presas <- rbind(presas, nuevas_presas)
  }
  
  return(presas)
}


# definicion de graficos

dibujar <- function(t, presas, predadores,
                    historial_presas, historial_predadores) {
  
  par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  
  plot(
    0, 0,
    type = "n",
    xlim = c(0, ancho),
    ylim = c(0, alto),
    xlab = "Posición X",
    ylab = "Posición Y",
    main = paste("Paso de simulacion:", t),
    asp = 1,
    xaxs = "i",
    yaxs = "i"
  )
  
  # Presas
  
  if (nrow(presas) > 0) {
    points(
      presas$x,
      presas$y,
      pch = 16,
      col = "forestgreen",
      cex = 0.8
    )
  }
  
  # Predadores
  
  if (nrow(predadores) > 0) {
    points(
      predadores$x,
      predadores$y,
      pch = 17,
      col = "firebrick",
      cex = 1.3
    )
  }
  
  legend(
    "topright",
    legend = c(
      paste("Presas:", nrow(presas)),
      paste("Predadores:", nrow(predadores))
    ),
    col = c("forestgreen", "firebrick"),
    pch = c(16, 17),
    bty = "n"
  )
  
  # Panel derecho: dinamica poblacional
  
  par(mar = c(4, 4, 3, 1))
  
  max_poblacion <- max(
    10,
    historial_presas[1:(t+1)],
    historial_predadores[1:(t+1)]
  ) * 1.15
  
  xlim_actual <- max(20, t)

  plot(
    0, 0,
    type = "n",
    xlim = c(0, xlim_actual),
    ylim = c(0, max_poblacion),
    xlab = "Tiempo",
    ylab = "Número de individuos",
    main = "Dinámica de poblaciones"
  )
  
  lines(
    0:t,
    historial_presas[1:(t+1)],
    col = "forestgreen",
    lwd = 2
  )
  
  lines(
    0:t,
    historial_predadores[1:(t+1)],
    col = "firebrick",
    lwd = 2
  )
  
  legend(
    "topright",
    legend = c("Presas", "Predadores"),
    col = c("forestgreen", "firebrick"),
    lwd = 2,
    bty = "n"
  )
}


# simulacion

historial_presas <- integer(pasos + 1)
historial_predadores <- integer(pasos + 1)

historial_presas[1] <- nrow(presas)
historial_predadores[1] <- nrow(predadores)

# Crear lista para guardar los estados

estados <- vector("list", pasos + 1)

# Guardar estado inicial

estados[[1]] <- list(
  presas = presas,
  predadores = predadores
)

# Evolucion temporal

for (t in seq_len(pasos)) {
  
  # Movimiento de presas
  
  presas <- mover_presas(presas, predadores)
  
  # Mortalidad natural de presas
  
  if (nrow(presas) > 0) {
    
    sobreviven <- runif(nrow(presas)) > mortalidad_presa
    
    presas <- presas[
      sobreviven, ,
      drop = FALSE
    ]
  }
  
  # Movimiento y actualizacion de predadores
  
  resultado <- actualizar_predadores(
    presas, predadores
  )
  
  presas <- resultado$presas
  predadores <- resultado$predadores
  
  # Reproduccion de presas
  
  presas <- reproducir_presas(presas)
  
  # Guardar poblaciones
  
  historial_presas[t+1] <- nrow(presas)
  historial_predadores[t+1] <- nrow(predadores)
  
  # Guardar estado de los agentes
  
  estados[[t+1]] <- list(
    presas = presas,
    predadores = predadores
  )
  
  if (nrow(presas) == 0 || nrow(predadores) == 0) {
    break
  }
  
  # Mostrar progreso en consola (cada 50 pasos)
  
  if (t %% 50 == 0) {
    cat("Paso:", t, "de", pasos, "\n")
  }
}


# guardo esa simulacion

saveRDS(
  list(
    estados = estados,
    historial_presas = historial_presas,
    historial_predadores = historial_predadores
  ),
  "simulacion.rds"
)

cat("Simulacion guardada correctamente.\n")


# funcion para mostrar animacion paso a paso

reproducir_animacion <- function(archivo, pausa) {
  
  datos <- readRDS(archivo)
  
  estados <- datos$estados
  historial_presas <- datos$historial_presas
  historial_predadores <- datos$historial_predadores
  
  # Carpeta para guardar temporalmente cada cuadro
  carpeta <- "frames"
  
  if (!dir.exists(carpeta)) {
    dir.create(carpeta)
  }
  
  # Limpiar imágenes de animaciones anteriores
  file.remove(list.files(carpeta, full.names = TRUE))
  
  # Generar una imagen por cada estado
  # Generar una imagen por cada estado
  for (t in seq_along(estados)) {
    
    png(
      filename = sprintf("%s/frame_%04d.png", carpeta, t),
      width = 1400,
      height = 700,
      res = 120
    )
    
    dibujar(
      t - 1,
      estados[[t]]$presas,
      estados[[t]]$predadores,
      historial_presas,
      historial_predadores
    )
    
    dev.off()
    
    if (t %% 50 == 0) {
      cat("Generando cuadro", t, "de", length(estados), "\n")
    }
    
    # Cortar si se extingue cualquiera de las dos poblaciones
    if (nrow(estados[[t]]$presas) == 0 || nrow(estados[[t]]$predadores) == 0) {
      cat("Extinción detectada en el paso", t - 1, "- cortando generación de cuadros.\n")
      break
    }
  }
  
  # Unir todas las imágenes en un GIF
  imagenes <- list.files(
    carpeta,
    pattern = "\\.png$",
    full.names = TRUE
  )
  
  nombre_archivo <- paste0(
    "simulacion_",
    length(estados) - 1,
    "pasos_",
    pausa,
    "pausa.gif"
  )
  
  
  
  gifski::gifski(
    png_files = imagenes,
    gif_file = nombre_archivo,
    delay = pausa,
    loop = TRUE
  )
  
  cat("¡Animación terminada! Se guardó como", nombre_archivo, "\n")
}



reproducir_animacion("simulacion.rds", pausa = 0.01)


# ejecutar animacion pre guardada
ultimo_idx <- Position(function(x) !is.null(x), estados, right = TRUE)
ultimo_paso <- ultimo_idx - 1

# Graficar el último frame en el visor de R
dibujar(
  t = ultimo_paso,
  presas = estados[[ultimo_idx]]$presas,
  predadores = estados[[ultimo_idx]]$predadores,
  historial_presas = historial_presas,
  historial_predadores = historial_predadores
)

