
# ============================================================
# ESTIMACION DE CCF, LAI, CFL Y CBD FOLIAR
# Fotografias hemisfericas y analisis de sensibilidad
# ============================================================


# ============================================================
# 1. LIBRERIAS Y PARAMETROS MODIFICABLES
# ============================================================

# Instalar las librerias que no esten disponibles.
paquetes <- c("magick", "dplyr", "ggplot2", "openxlsx")
faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(faltantes) > 0) install.packages(faltantes)

library(magick)
library(dplyr)
library(ggplot2)
library(openxlsx)


# ------------------------------------------------------------
# 1.1. CONFIGURACION DE LAS FOTOGRAFIAS
# ------------------------------------------------------------

# FALSE reutiliza el procesamiento anterior si es compatible.
# Si no existe, procesa automaticamente las fotografias.
reprocesar <- FALSE

# TRUE permite ajustar nuevamente el centro y radio del lente.
reajustar_lente <- FALSE

# TRUE permite excluir reflejos u objetos manualmente.
excluir_regiones <- FALSE

# Identificacion de la parcela.
parcela <- "Parcela_01"

# Altura a la que se tomaron las fotografias (m).
altura_foto <- 1.5

# Umbral RGB para separar cielo y vegetacion.
umbral_RGB <- 0.15

# Configuracion angular del lente.
angulo_lente <- 90
angulo_max <- 70
paso_angular <- 5
n_sectores <- 8

# Proporcion minima de pixeles validos.
min_valido <- 0.90

# Intervalos cenitales para calcular CCF.
angulos_CCF <- c(5, 10, 15, 20, 30)

# Intervalo principal de CCF: 0 a 10 grados.
CCF_final <- 10

# Intervalo utilizado para calcular LAI.
theta_min <- 55
theta_max <- 60


# ------------------------------------------------------------
# 1.2. DATOS ESTRUCTURALES DE TERRENO
# ------------------------------------------------------------

# CH: altura total del arbol (m).
# CBH: altura de inicio de la copa viva (m).

arboles <- data.frame(
  CH = c(3.5, 3.8, 4.1),
  CBH = c(0.1, 0.2, 0.3)
)

# Calcular los promedios de la parcela.
CH <- mean(arboles$CH)
CBH <- mean(arboles$CBH)

# Profundidad promedio de copa (m).
CD <- CH - CBH


# ------------------------------------------------------------
# 1.3. PARAMETROS DE BEER-LAMBERT
# ------------------------------------------------------------

# Funcion de proyeccion foliar.
G <- 0.50

# Metodo de agrupamiento:
# "LX": calculado mediante Lang y Xiang.
# "manual": utiliza el valor ingresado en Omega_manual.

metodo_Omega <- "LX"

Omega_manual <- 1

# Proporcion del area vegetal correspondiente a hojas.
# 1 supone que toda la obstruccion corresponde a hojas.
fraccion_foliar <- 1


# ------------------------------------------------------------
# 1.4. BASE BIBLIOGRAFICA DE ESPECIES
# ------------------------------------------------------------

# SLA expresado en m2/kg.
# LMA expresado en kg/m2.
# Agregar nuevas especies incorporando nuevas filas.
# Si se conoce solamente LMA, ingresar NA en SLA.

especies <- read.table(
  text = "
Especie;Nombre_cientifico;SLA;LMA;Condicion
Espino;Vachellia caven;19.32;NA;Invernadero
Espino;Vachellia caven;19.90;NA;Campo Loncha
Litre;Lithraea caustica;4.58;NA;Ladera NE
Litre;Lithraea caustica;4.41;NA;Ladera SO
Litre;Lithraea caustica;6.21;NA;Invernadero
Litre;Lithraea caustica;5.57;NA;Campo Loncha
Litre;Lithraea caustica;3.85;NA;Campo Santa Laura
Quillay;Quillaja saponaria;4.814;NA;Ladera NE
Quillay;Quillaja saponaria;4.666;NA;Ladera SO
Quillay;Quillaja saponaria;5.71;NA;Campo Loncha
",
  header = TRUE,
  sep = ";",
  stringsAsFactors = FALSE
)

# Verificar que SLA y LMA sean coherentes si ambos se ingresan.
stopifnot(
  all(
    is.na(especies$SLA) |
      is.na(especies$LMA) |
      abs(especies$SLA * especies$LMA - 1) < 0.02
  )
)

# Completar SLA o LMA utilizando su relacion inversa.
especies <- especies %>%
  mutate(
    SLA = ifelse(is.na(SLA), 1/LMA, SLA),
    LMA = 1/SLA,
    LMA_g_m2 = LMA * 1000,
    Escenario = paste(Especie, Condicion, sep = " - ")
  )

# Especies que se evaluaran individualmente.
especies_evaluar <- c("Espino", "Litre", "Quillay")

# NULL utiliza todas las condiciones bibliograficas.
condiciones_evaluar <- NULL

# Ejemplo para evaluar solamente condiciones de campo:
# condiciones_evaluar <- "Campo Loncha"

seleccion <- especies %>%
  filter(Especie %in% especies_evaluar)

if (!is.null(condiciones_evaluar)) {
  seleccion <- seleccion %>%
    filter(Condicion %in% condiciones_evaluar)
}


# ------------------------------------------------------------
# 1.5. COMPOSICION MULTIESPECIFICA
# ------------------------------------------------------------

# Proporciones hipoteticas de contribucion al LAI total.
# No corresponden a proporciones medidas en terreno.

composicion <- data.frame(
  Especie = c("Espino", "Litre", "Quillay"),
  Proporcion = c(0.30, 0.30, 0.40),
  Condicion = c("Campo Loncha",
                "Campo Loncha",
                "Campo Loncha")
)

# TRUE activa el calculo de escenarios mixtos.
evaluar_mezcla <- TRUE

# Composiciones adicionales para evaluar sensibilidad.
# Cada fila debe sumar 1.

mezclas_prueba <- data.frame(
  Escenario = c(
    "Equilibrada",
    "Dominancia espino",
    "Dominancia litre",
    "Dominancia quillay"
  ),
  Espino = c(1/3, 0.80, 0.10, 0.10),
  Litre = c(1/3, 0.10, 0.80, 0.10),
  Quillay = c(1/3, 0.10, 0.10, 0.80)
)


# ------------------------------------------------------------
# 1.6. PARAMETROS DEL ANALISIS DE SENSIBILIDAD
# ------------------------------------------------------------

# Variaciones porcentuales respecto al valor original.
cambios <- c(-80, -50, -20, 0, 20, 50, 80)

# Valores manuales adicionales de proyeccion foliar.
G_prueba <- c(0.30, 0.40, 0.50, 0.60, 0.70)

# Valores manuales adicionales de agrupamiento.
Omega_prueba <- c(0.20, 0.40, 0.50, 0.60, 0.80, 1)

# Valores de prueba de la fraccion foliar.
foliar_prueba <- c(0.60, 0.80, 1)


# ------------------------------------------------------------
# 1.7. COMPROBAR PARAMETROS
# ------------------------------------------------------------

stopifnot(
  all(is.finite(arboles$CH)),
  all(is.finite(arboles$CBH)),
  all(arboles$CH > arboles$CBH),
  all(arboles$CBH >= 0),
  altura_foto >= 0,
  G > 0, G <= 1,
  Omega_manual > 0, Omega_manual <= 1,
  fraccion_foliar >= 0, fraccion_foliar <= 1,
  metodo_Omega %in% c("LX", "manual"),
  paso_angular > 0,
  angulo_max <= angulo_lente,
  angulo_max %% paso_angular == 0,
  n_sectores > 0,
  min_valido > 0, min_valido <= 1,
  theta_min >= 0,
  theta_max > theta_min,
  theta_max <= angulo_max,
  theta_min %% paso_angular == 0,
  theta_max %% paso_angular == 0,
  all(angulos_CCF > 0),
  all(angulos_CCF <= angulo_max),
  all(angulos_CCF %% paso_angular == 0),
  CCF_final %in% angulos_CCF,
  all(is.finite(especies$SLA)),
  all(especies$SLA > 0),
  !anyDuplicated(especies$Escenario),
  nrow(seleccion) > 0,
  all(cambios > -100)
)

if (altura_foto > min(arboles$CBH)) {
  warning(
    "La camara esta sobre la base de alguna copa.
    El LAI puede omitir vegetacion bajo la camara.
    Interpretar el CBD como exploratorio."
  )
}

cat("CH promedio:", CH, "m\n")
cat("CBH promedio:", CBH, "m\n")
cat("Profundidad de copa:", CD, "m\n")


# ============================================================
# 2. PROCESAMIENTO DE FOTOGRAFIAS HEMISFERICAS
# ============================================================

# Solicitar la carpeta de fotografias.
carpeta <- choose.dir(
  caption = "Seleccionar carpeta de fotografias"
)

if (is.na(carpeta)) stop("No seleccionaste una carpeta.")

# Identificar las fotografias disponibles.
fotos <- list.files(
  carpeta,
  pattern = "\\.(jpg|jpeg|png|webp|tiff?)$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(fotos) == 0)
  stop("No se encontraron fotografias.")

# Crear carpeta para guardar los resultados.
salida <- file.path(carpeta, "Resultados")
diagnostico <- file.path(salida, "Diagnostico")

dir.create(diagnostico, recursive = TRUE, showWarnings = FALSE)

ruta_geo <- file.path(salida, "Geometria.csv")
ruta_optica <- file.path(salida, "Optica_RGB.rds")

# Identificar las fotografias y su contenido.
# Permite detectar cambios en los archivos originales.
identidad_fotos <- tools::md5sum(fotos)

# Registrar los parametros del procesamiento fotografico.
configuracion <- list(
  archivos = identidad_fotos,
  umbral = umbral_RGB,
  angulo_lente = angulo_lente,
  angulo_max = angulo_max,
  paso = paso_angular,
  sectores = n_sectores,
  min_valido = min_valido,
  excluir = excluir_regiones
)

# Recuperar procesamiento previo, si existe.
optica <- NULL

if (file.exists(ruta_optica)) {
  optica <- tryCatch(
    readRDS(ruta_optica),
    error = function(e) NULL
  )
}

# Determinar si es necesario procesar las fotografias.
procesar <- reprocesar ||
  reajustar_lente ||
  is.null(optica) ||
  !identical(optica$configuracion, configuracion)

# Funcion para mostrar una fotografia.
mostrar <- function(img, titulo = "") {
  
  info <- image_info(img)
  
  plot(
    NA_real_, NA_real_,
    xlim = c(0, info$width),
    ylim = c(info$height, 0),
    asp = 1,
    axes = FALSE,
    xaxs = "i", yaxs = "i",
    xlab = "", ylab = "",
    main = titulo
  )
  
  rasterImage(
    as.raster(img),
    0, info$height, info$width, 0,
    interpolate = FALSE
  )
}

# Funcion para dibujar un circulo.
circulo <- function(cx, cy, R, color = "red") {
  symbols(
    cx, cy,
    circles = R,
    inches = FALSE,
    add = TRUE,
    fg = color
  )
}

# Funcion para calcular un promedio sin valores invalidos.
media <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

# Ejecutar solamente si el procesamiento es necesario.
if (procesar) {
  
  cat("Procesando fotografias hemisfericas...\n")
  
  # Recuperar la geometria guardada.
  geometria <- if (
    file.exists(ruta_geo) && !reajustar_lente
  ) {
    read.csv(ruta_geo, stringsAsFactors = FALSE)
  } else {
    data.frame()
  }
  
  # Evitar reutilizar geometria de versiones incompatibles.
  columnas_geo <- c(
    "Foto", "Hash", "cx", "cy", "R", "Ancho", "Alto"
  )
  
  if (!all(columnas_geo %in% names(geometria))) {
    geometria <- data.frame()
  }
  
  resultados <- list()
  
  # Limites de los anillos cenitales.
  limites <- seq(0, angulo_max, by = paso_angular)
  
  # Amplitud de cada sector azimutal.
  ancho_sector <- 360/n_sectores
  
  cat("Numero de anillos:", length(limites)-1, "\n")
  cat("Numero de sectores:", n_sectores, "\n")
  
  for (archivo in fotos) {
    
    nombre <- basename(archivo)
    hash <- unname(identidad_fotos[archivo])
    
    img <- image_read(archivo)[1]
    info <- image_info(img)
    
    nx <- info$width
    ny <- info$height
    
    cat("Procesando:", nombre, "\n")
    
    # Buscar el centro y radio previamente guardados.
    geo <- geometria[0, ]
    
    if (nrow(geometria) > 0) {
      geo <- geometria %>%
        filter(
          Foto == nombre,
          Hash == hash,
          Ancho == nx,
          Alto == ny
        )
    }
    
    # Ajustar el circulo del lente mediante seis puntos.
    if (nrow(geo) != 1 || reajustar_lente) {
      
      windows()
      
      repeat {
        
        mostrar(img, "Selecciona 6 puntos del borde del lente")
        
        p <- locator(6, type = "p", col = "yellow")
        
        if (is.null(p) || length(p$x) != 6) {
          dev.off()
          stop("Ajuste del lente cancelado.")
        }
        
        # Ajustar matematicamente el circulo.
        x <- p$x
        y <- p$y
        
        b <- coef(lm(I(x^2 + y^2) ~ x + y))
        
        cx <- unname(b[2]/2)
        cy <- unname(b[3]/2)
        R <- sqrt(unname(b[1]) + cx^2 + cy^2)
        
        if (!all(is.finite(c(cx, cy, R))) || R <= 0)
          next
        
        circulo(cx, cy, R)
        
        if (winDialog("yesno", "Circulo correcto?") == "YES")
          break
      }
      
      dev.off()
      
      # Guardar geometria y error del ajuste circular.
      geo <- data.frame(
        Foto = nombre,
        Hash = hash,
        cx = cx,
        cy = cy,
        R = R,
        Ancho = nx,
        Alto = ny,
        RMSE = sqrt(mean(
          (sqrt((x-cx)^2 + (y-cy)^2)-R)^2
        ))
      )
      
      if (nrow(geometria) > 0)
        geometria <- filter(geometria, Foto != nombre)
      
      geometria <- bind_rows(geometria, geo)
      
      write.csv(geometria, ruta_geo, row.names = FALSE)
    }
    
    # Coordenadas de los pixeles respecto al centro.
    x <- seq_len(nx)-0.5-geo$cx
    y <- seq_len(ny)-0.5-geo$cy
    
    # Distancia radial normalizada.
    r <- sqrt(outer(x^2, y^2, "+"))/geo$R
    
    # Convertir distancia radial a angulo cenital.
    # Supuesto inicial: proyeccion equidistante.
    theta <- r * angulo_lente
    
    # Calcular el angulo azimutal de cada pixel.
    azimut <- (
      outer(x, y, function(a,b) atan2(a,-b))*180/pi+360
    ) %% 360
    
    # Seleccionar pixeles dentro del area analizada.
    original <- r <= 1 & theta < angulo_max
    mascara <- original
    
    # Excluir manualmente objetos o reflejos.
    if (excluir_regiones) {
      
      windows()
      mostrar(img, "Seleccionar regiones no validas")
      
      while (winDialog("yesno", "Excluir una region?") == "YES") {
        
        p <- locator(2)
        
        if (is.null(p) || length(p$x) != 2)
          break
        
        ix <- which(
          seq_len(nx)-0.5 >= min(p$x) &
            seq_len(nx)-0.5 <= max(p$x)
        )
        
        iy <- which(
          seq_len(ny)-0.5 >= min(p$y) &
            seq_len(ny)-0.5 <= max(p$y)
        )
        
        mascara[ix, iy] <- FALSE
        
        rect(
          min(p$x), min(p$y),
          max(p$x), max(p$y),
          border = "orange"
        )
      }
      
      dev.off()
    }
    
    # Extraer los canales rojo, verde y azul.
    rgb <- image_data(img, channels = "rgb")
    
    rojo <- matrix(as.integer(rgb[1,,]), nx, ny)/255
    verde <- matrix(as.integer(rgb[2,,]), nx, ny)/255
    azul <- matrix(as.integer(rgb[3,,]), nx, ny)/255
    
    # Calcular el indice de predominancia azul.
    indice_RGB <- (2*azul-rojo-verde)/
      (rojo+verde+azul+1e-8)
    
    # Clasificar los pixeles.
    # TRUE: cielo.
    # FALSE: vegetacion u obstruccion.
    cielo <- indice_RGB > umbral_RGB
    cielo[!mascara] <- NA
    
    # Crear imagen clasificada para control visual.
    colores <- matrix("grey65", nx, ny)
    
    colores[which(cielo == TRUE)] <- "white"
    colores[which(cielo == FALSE)] <- "black"
    
    # Guardar diagnostico de la fotografia.
    png(
      file.path(diagnostico, paste0(nombre, "_RGB.png")),
      width = 1500, height = 750
    )
    
    par(mfrow = c(1,2))
    
    mostrar(img, "Fotografia original")
    
    circulo(geo$cx, geo$cy, geo$R)
    
    # Dibujar anillos cenitales.
    for (a in limites[-1]) {
      circulo(
        geo$cx, geo$cy,
        geo$R*a/angulo_lente,
        "yellow"
      )
    }
    
    # Dibujar limites de los sectores azimutales.
    for (a in seq(0, 360-ancho_sector, by = ancho_sector)) {
      
      radio <- geo$R*angulo_max/angulo_lente
      
      segments(
        geo$cx, geo$cy,
        geo$cx + radio*sin(a*pi/180),
        geo$cy - radio*cos(a*pi/180),
        col = "cyan"
      )
    }
    
    # Mostrar directamente la imagen clasificada.
    plot(
      NA_real_, NA_real_,
      xlim = c(0,nx), ylim = c(ny,0),
      asp = 1, axes = FALSE,
      xaxs = "i", yaxs = "i",
      xlab = "", ylab = "",
      main = paste("Clasificacion RGB:", umbral_RGB)
    )
    
    rasterImage(
      as.raster(t(colores)),
      0, ny, nx, 0,
      interpolate = FALSE
    )
    
    dev.off()
    
    # Identificar anillos y sectores.
    for (i in seq_len(length(limites)-1)) {
      
      tmin <- limites[i]
      tmax <- limites[i+1]
      
      anillo <- theta >= tmin &
        theta < tmax &
        original
      
      # Comprobar si el anillo esta completo.
      completo <- geo$R*tmax/angulo_lente <=
        min(geo$cx, nx-geo$cx, geo$cy, ny-geo$cy)
      
      for (j in seq_len(n_sectores)) {
        
        zona <- anillo &
          azimut >= (j-1)*ancho_sector &
          azimut < j*ancho_sector
        
        validos <- zona & mascara
        
        # Contar pixeles de cada region angular.
        nt <- sum(zona)
        nv <- sum(validos)
        nc <- sum(cielo[validos], na.rm = TRUE)
        
        resultados[[length(resultados)+1]] <- data.frame(
          Foto = nombre,
          Anillo = i,
          Theta_min = tmin,
          Theta_max = tmax,
          Theta = (tmin+tmax)/2,
          Sector = j,
          Azimut_min = (j-1)*ancho_sector,
          Azimut_max = j*ancho_sector,
          N_total = nt,
          N_validos = nv,
          N_cielo = nc,
          N_vegetacion = nv-nc,
          Completo = completo
        )
      }
    }
  }
  
  # Unir resultados de todas las fotografias.
  sectores <- bind_rows(resultados)
  
  # Guardar solamente la geometria de las fotos actuales.
  geometria <- geometria %>%
    filter(Foto %in% basename(fotos))
  
  # Guardar procesamiento para futuras ejecuciones.
  saveRDS(
    list(
      configuracion = configuracion,
      sectores = sectores,
      geometria = geometria
    ),
    ruta_optica
  )
  
} else {
  
  cat("Utilizando procesamiento fotografico guardado.\n")
  
  sectores <- optica$sectores
  geometria <- optica$geometria
}


# ============================================================
# 3. PROCESAMIENTO DE DATOS Y FRACCION DE CLAROS
# ============================================================

# Calcular fraccion de claros por sector azimutal.
sectores <- sectores %>%
  mutate(
    
    Proporcion_valida = ifelse(
      N_total > 0, N_validos/N_total, NA_real_
    ),
    
    Valido = Completo &
      N_validos > 0 &
      !is.na(Proporcion_valida) &
      Proporcion_valida >= min_valido,
    
    Gf = ifelse(
      Valido, N_cielo/N_validos, NA_real_
    ),
    
    Obstruccion = 1-Gf
  )

# Funcion de agrupamiento de Lang y Xiang.
# Omega = log(promedio Gf) / promedio(log Gf).

calcular_Omega <- function(gf) {
  
  # No calcular si faltan sectores o existen logaritmos de cero.
  if (
    length(gf) != n_sectores ||
    any(!is.finite(gf)) ||
    any(gf <= 0) ||
    all(gf == 1)
  ) return(NA_real_)
  
  log(mean(gf))/mean(log(gf))
}

# Calcular fraccion de claros y Omega por anillo cenital.
anillos <- sectores %>%
  
  group_by(Foto, Anillo, Theta_min, Theta_max, Theta) %>%
  
  summarise(
    
    Omega_LX = calcular_Omega(Gf),
    
    Completo = all(Completo),
    
    N_total = sum(N_total),
    N_validos = sum(N_validos),
    N_cielo = sum(N_cielo),
    N_vegetacion = sum(N_vegetacion),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    # Control de calidad del anillo.
    Valido = Completo &
      N_validos > 0 &
      N_validos/N_total >= min_valido,
    
    # Fraccion de claros del anillo completo.
    Gf = ifelse(
      Valido, N_cielo/N_validos, NA_real_
    ),
    
    # Fraccion de obstruccion.
    Obstruccion = 1-Gf,
    
    # Identificar anillos sin cielo visible.
    Saturado = !is.na(Gf) & Gf == 0
  )

# Resumen del control de calidad.
control_calidad <- anillos %>%
  group_by(Foto) %>%
  summarise(
    N_anillos = n(),
    Anillos_validos = sum(Valido),
    Anillos_invalidos = sum(!Valido),
    Anillos_saturados = sum(Saturado),
    Omega_no_estimable = sum(is.na(Omega_LX)),
    .groups = "drop"
  )

if (any(anillos$Saturado)) {
  warning("Existen anillos saturados con Gf igual a cero.")
}


# ============================================================
# 4. ESTIMACION DE COBERTURA DE COPA (CCF)
# ============================================================

# CCF = (1 - fraccion de claros) * 100.
# Corresponde a una aproximacion cercana al cenit.

CCF <- bind_rows(lapply(angulos_CCF, function(a) {
  
  anillos %>%
    filter(Theta_max <= a) %>%
    group_by(Foto) %>%
    summarise(
      
      CCF = if (
        all(Valido) &&
        n() == a/paso_angular
      ) {
        100*(1-sum(N_cielo)/sum(N_validos))
      } else {
        NA_real_
      },
      
      .groups = "drop"
      
    ) %>%
    mutate(Angulo = a)
}))

# Promedio de cobertura por parcela.
CCF_parcela <- CCF %>%
  group_by(Angulo) %>%
  summarise(
    Parcela = parcela,
    N_fotos = sum(is.finite(CCF)),
    CCF = media(CCF),
    SD = sd(CCF, na.rm = TRUE),
    .groups = "drop"
  )

# Seleccionar el intervalo principal de cobertura.
CCF_principal <- CCF %>%
  filter(Angulo == CCF_final) %>%
  select(Foto, CCF)


# ============================================================
# 5. ESTIMACION DE PAI Y LAI MEDIANTE BEER-LAMBERT
# ============================================================

# Seleccionar los anillos utilizados para estimar LAI.
datos_LAI <- anillos %>%
  
  filter(
    Theta_min >= theta_min,
    Theta_max <= theta_max
  ) %>%
  
  mutate(
    
    # Convertir grados a radianes.
    Theta_rad = Theta*pi/180,
    
    # Peso angular si se utilizan varios anillos.
    Peso = cos(Theta_min*pi/180) -
      cos(Theta_max*pi/180),
    
    # Componente optico de Beer-Lambert.
    # Los valores Gf = 0 no se reemplazan artificialmente.
    Factor_optico = -log(
      ifelse(Gf > 0, Gf, NA_real_)
    ) * cos(Theta_rad),
    
    # Seleccionar el indice de agrupamiento de referencia.
    Omega_base = if (metodo_Omega == "LX") {
      Omega_LX
    } else {
      Omega_manual
    }
  )

if (metodo_Omega == "LX" &&
    any(is.na(datos_LAI$Omega_base))) {
  
  warning(
    "Omega LX no pudo estimarse en algunos anillos.
    Revisar los sectores azimutales.
    No se reemplazaran automaticamente por Omega = 1."
  )
}

# Funcion reutilizable para calcular PAI y LAI.
# Permite cambiar G, Omega y la fraccion foliar.

calcular_LAI <- function(
    G_valor = G,
    Omega_valor = NULL,
    factor_Omega = 1,
    f = fraccion_foliar
) {
  
  datos <- datos_LAI
  
  # Utilizar Omega estimado o un valor manual.
  datos$Omega_usado <- if (is.null(Omega_valor)) {
    datos$Omega_base * factor_Omega
  } else {
    rep(Omega_valor, nrow(datos))
  }
  
  datos %>%
    
    mutate(
      
      # Excluir valores de Omega fuera del intervalo admisible.
      Omega_usado = ifelse(
        Omega_usado > 0 & Omega_usado <= 1,
        Omega_usado,
        NA_real_
      ),
      
      # Indice de area vegetal efectivo.
      PAIe = Factor_optico/G_valor,
      
      # Corregir por agrupamiento.
      PAI = PAIe/Omega_usado
      
    ) %>%
    
    group_by(Foto) %>%
    
    summarise(
      
      Valido =
        n() == (theta_max-theta_min)/paso_angular &
        all(is.finite(PAI)),
      
      Omega = if (Valido) {
        weighted.mean(Omega_usado, Peso)
      } else {
        NA_real_
      },
      
      PAIe = if (all(is.finite(PAIe))) {
        weighted.mean(PAIe, Peso)
      } else {
        NA_real_
      },
      
      PAI = if (Valido) {
        weighted.mean(PAI, Peso)
      } else {
        NA_real_
      },
      
      .groups = "drop"
      
    ) %>%
    
    # Convertir area vegetal a area foliar.
    mutate(LAI = PAI*f)
}

# Calcular LAI de referencia.
LAI_base <- calcular_LAI() %>%
  left_join(CCF_principal, by = "Foto")

# Identificar fotografias validas para comparar escenarios.
fotos_base <- LAI_base$Foto[is.finite(LAI_base$LAI)]

if (length(fotos_base) == 0) {
  warning(
    "No existe LAI valido con el metodo seleccionado.
    Revisar Omega LX y las imagenes clasificadas."
  )
}

# Resumen del LAI por parcela.
LAI_parcela <- LAI_base %>%
  summarise(
    Parcela = parcela,
    N_fotos = sum(is.finite(LAI)),
    across(c(Omega, PAIe, PAI, LAI, CCF), media)
  )


# ============================================================
# 6. ESTIMACION DE CARGA DE COMBUSTIBLE FOLIAR (CFL)
# ============================================================

# ------------------------------------------------------------
# 6.1. ESCENARIOS MONOESPECIFICOS
# ------------------------------------------------------------

# Cada especie se evalua individualmente utilizando
# el LAI obtenido de las mismas fotografias.

CFL_fotos <- bind_rows(
  lapply(seq_len(nrow(seleccion)), function(i) {
    
    LAI_base %>%
      
      mutate(
        
        Especie = seleccion$Especie[i],
        Condicion = seleccion$Condicion[i],
        Escenario = seleccion$Escenario[i],
        
        SLA = seleccion$SLA[i],
        LMA = seleccion$LMA[i],
        
        # CFL = LAI * LMA (kg/m2).
        CFL = LAI*LMA
      )
  })
)


# ------------------------------------------------------------
# 6.2. ESCENARIOS MULTIESPECIFICOS
# ------------------------------------------------------------

# Funcion para calcular las contribuciones foliares
# de cada especie sin duplicar el LAI total.

calcular_mezcla <- function(tabla, nombre) {
  
  stopifnot(
    all(is.finite(tabla$Proporcion)),
    all(tabla$Proporcion >= 0),
    abs(sum(tabla$Proporcion)-1) < 1e-6,
    !anyDuplicated(tabla$Especie)
  )
  
  # Asociar cada especie con su condicion bibliografica.
  tabla <- tabla %>%
    left_join(
      especies %>% select(Especie, Condicion, SLA, LMA),
      by = c("Especie", "Condicion")
    )
  
  if (any(!is.finite(tabla$LMA)))
    stop("Faltan valores foliares para la mezcla.")
  
  # Calcular el LAI y CFL correspondiente a cada especie.
  bind_rows(lapply(seq_len(nrow(tabla)), function(i) {
    
    LAI_base %>%
      
      mutate(
        
        Escenario = nombre,
        Especie = tabla$Especie[i],
        Condicion = tabla$Condicion[i],
        
        Proporcion = tabla$Proporcion[i],
        SLA = tabla$SLA[i],
        LMA = tabla$LMA[i],
        
        # Distribuir el LAI total entre las especies.
        LAI_especie = LAI*Proporcion,
        
        # Carga foliar aportada por cada especie.
        CFL = LAI_especie*LMA
      )
  }))
}

# Crear tablas vacias si no se evaluan mezclas.
CFL_mezcla <- data.frame()
CBD_mezcla <- data.frame()
CBD_mezcla_parcela <- data.frame()
sensibilidad_mezcla <- data.frame()

if (evaluar_mezcla) {
  
  # Escenario mixto principal.
  CFL_mezcla <- calcular_mezcla(
    composicion,
    "Mezcla base"
  )
  
  # Evaluar las diferentes composiciones propuestas.
  for (i in seq_len(nrow(mezclas_prueba))) {
    
    tabla <- composicion
    
    # Recuperar las proporciones segun la especie.
    tabla$Proporcion <- as.numeric(
      unlist(
        mezclas_prueba[i, tabla$Especie],
        use.names = FALSE
      )
    )
    
    CFL_mezcla <- bind_rows(
      CFL_mezcla,
      calcular_mezcla(
        tabla,
        mezclas_prueba$Escenario[i]
      )
    )
  }
}


# ============================================================
# 7. ESTIMACION DE DENSIDAD DE COMBUSTIBLE FOLIAR (CBD)
# ============================================================

# CBD = CFL / profundidad de copa (kg/m3).

# CBD por fotografia y especie.
CBD_fotos <- CFL_fotos %>%
  mutate(
    Parcela = parcela,
    CH = CH,
    CBH = CBH,
    CD = CD,
    CBD = CFL/CD
  )

# CBD promedio por parcela, especie y condicion.
CBD_parcela <- CBD_fotos %>%
  
  group_by(
    Parcela, Especie, Condicion,
    Escenario, SLA, LMA
  ) %>%
  
  summarise(
    
    N_fotos = sum(is.finite(CBD)),
    
    across(c(CCF, PAIe, PAI, LAI, CFL, CBD), media),
    
    CBD_SD = sd(CBD, na.rm = TRUE),
    
    .groups = "drop"
  )

# Calcular CBD de los escenarios mixtos.
if (evaluar_mezcla) {
  
  CBD_mezcla <- CFL_mezcla %>%
    
    group_by(Foto, Escenario) %>%
    
    summarise(
      
      LAI = first(LAI),
      
      # Sumar la carga foliar aportada por cada especie.
      CFL = sum(CFL),
      
      .groups = "drop"
      
    ) %>%
    
    mutate(
      CD = CD,
      CBD = CFL/CD
    )
  
  CBD_mezcla_parcela <- CBD_mezcla %>%
    
    group_by(Escenario) %>%
    
    summarise(
      N_fotos = sum(is.finite(CBD)),
      across(c(LAI, CFL, CBD), media),
      .groups = "drop"
    )
  
  # Comparar las composiciones con la mezcla original.
  CBD_ref_mezcla <- CBD_mezcla_parcela$CBD[
    CBD_mezcla_parcela$Escenario == "Mezcla base"
  ]
  
  sensibilidad_mezcla <- CBD_mezcla_parcela %>%
    mutate(
      CBD_base = CBD_ref_mezcla,
      Diferencia_CBD = CBD-CBD_base,
      Cambio_CBD = ifelse(
        CBD_base > 0,
        100*(CBD-CBD_base)/CBD_base,
        NA_real_
      )
    )
}


# ============================================================
# 8. ANALISIS DE SENSIBILIDAD
# ============================================================

# Se modifica un parametro a la vez.
# Los demas parametros permanecen constantes.

# ------------------------------------------------------------
# 8.1. CREAR LOS ESCENARIOS DE COMBUSTIBLE
# ------------------------------------------------------------

# Cada escenario posee un LMA efectivo.
# En una mezcla, LMA efectivo = suma(Proporcion * LMA).

escenarios <- seleccion %>%
  select(Especie, Condicion, Escenario, SLA, LMA)

if (evaluar_mezcla) {
  
  # Obtener el LMA efectivo de la mezcla original.
  tabla_mezcla <- composicion %>%
    left_join(
      especies %>% select(Especie, Condicion, LMA),
      by = c("Especie", "Condicion")
    )
  
  LMA_mezcla <- sum(
    tabla_mezcla$Proporcion*tabla_mezcla$LMA
  )
  
  escenarios <- bind_rows(
    escenarios,
    data.frame(
      Especie = "Mezcla",
      Condicion = "Hipotetica",
      Escenario = "Mezcla base",
      SLA = 1/LMA_mezcla,
      LMA = LMA_mezcla
    )
  )
}

# Funcion para resumir un escenario.
# Se utiliza siempre el mismo conjunto de fotos validas.
# Si alguna deja de ser valida, no se compara el escenario.

resumir_prueba <- function(datos, LMA, CD_valor) {
  
  datos <- datos %>%
    filter(Foto %in% fotos_base)
  
  valido <- length(fotos_base) > 0 &&
    nrow(datos) == length(fotos_base) &&
    all(is.finite(datos$LAI))
  
  LAI_medio <- if (valido) {
    mean(datos$LAI)
  } else {
    NA_real_
  }
  
  CFL_medio <- LAI_medio*LMA
  
  data.frame(
    Valido = valido,
    N_fotos = sum(is.finite(datos$LAI)),
    LAI = LAI_medio,
    CFL = CFL_medio,
    CBD = CFL_medio/CD_valor
  )
}

# Guardar las pruebas y escenarios rechazados.
resultados_sensibilidad <- list()

# ------------------------------------------------------------
# 8.2. SENSIBILIDAD INDIVIDUAL
# ------------------------------------------------------------

for (i in seq_len(nrow(escenarios))) {
  
  LMA_base <- escenarios$LMA[i]
  SLA_base <- escenarios$SLA[i]
  
  # Valores originales de cada parametro.
  referencia <- c(
    SLA = SLA_base,
    LMA = LMA_base,
    G = G,
    Omega = media(
      LAI_base$Omega[LAI_base$Foto %in% fotos_base]
    ),
    CH = CH,
    CBH = CBH,
    CD = CD,
    Fraccion_foliar = fraccion_foliar
  )
  
  # CBD original del escenario.
  base <- resumir_prueba(LAI_base, LMA_base, CD)
  
  # Modificar cada parametro individualmente.
  for (parametro in names(referencia)) {
    
    for (cambio in cambios) {
      
      factor <- 1+cambio/100
      
      # Recuperar valores originales.
      LMA_nuevo <- LMA_base
      G_nuevo <- G
      factor_Omega <- 1
      CH_nuevo <- CH
      CBH_nuevo <- CBH
      CD_nuevo <- CD
      f_nuevo <- fraccion_foliar
      
      # Cambiar solamente el parametro seleccionado.
      valor <- referencia[[parametro]]*factor
      
      if (parametro == "SLA")
        LMA_nuevo <- 1/valor
      
      if (parametro == "LMA")
        LMA_nuevo <- valor
      
      if (parametro == "G")
        G_nuevo <- valor
      
      if (parametro == "Omega")
        factor_Omega <- factor
      
      if (parametro == "CH")
        CH_nuevo <- valor
      
      if (parametro == "CBH")
        CBH_nuevo <- valor
      
      if (parametro == "Fraccion_foliar")
        f_nuevo <- valor
      
      # Recalcular profundidad cuando cambian las alturas.
      CD_nuevo <- CH_nuevo-CBH_nuevo
      
      if (parametro == "CD")
        CD_nuevo <- valor
      
      # Comprobar que los valores sean admisibles.
      admisible <- is.finite(valor) &&
        G_nuevo > 0 && G_nuevo <= 1 &&
        f_nuevo >= 0 && f_nuevo <= 1 &&
        CH_nuevo > CBH_nuevo &&
        CBH_nuevo >= 0 &&
        CD_nuevo > 0 &&
        LMA_nuevo > 0
      
      # Comprobar tambien las alturas individuales.
      if (parametro == "CH") {
        admisible <- admisible &&
          all(arboles$CH*factor > arboles$CBH)
      }
      
      if (parametro == "CBH") {
        admisible <- admisible &&
          all(arboles$CH > arboles$CBH*factor)
      }
      
      if (admisible) {
        
        # Recalcular LAI con los parametros modificados.
        LAI_nuevo <- calcular_LAI(
          G_valor = G_nuevo,
          factor_Omega = factor_Omega,
          f = f_nuevo
        )
        
        resultado <- resumir_prueba(
          LAI_nuevo,
          LMA_nuevo,
          CD_nuevo
        )
        
      } else {
        
        resultado <- data.frame(
          Valido = FALSE,
          N_fotos = NA_integer_,
          LAI = NA_real_,
          CFL = NA_real_,
          CBD = NA_real_
        )
      }
      
      # Registrar los resultados de cada prueba.
      resultados_sensibilidad[[
        length(resultados_sensibilidad)+1
      ]] <- resultado %>%
        
        mutate(
          
          Especie = escenarios$Especie[i],
          Escenario = escenarios$Escenario[i],
          
          Parametro = parametro,
          Tipo = "Porcentual",
          
          Valor_base = referencia[[parametro]],
          Valor = valor,
          Cambio_parametro = cambio,
          
          SLA_usado = 1/LMA_nuevo,
          LMA_usado = LMA_nuevo,
          
          CBD_base = base$CBD,
          
          Estado = if (!admisible) {
            "Parametro fuera de rango"
          } else if (!Valido) {
            "Sin conjunto comun valido"
          } else {
            "Valido"
          }
        )
    }
  }
  
  
  # ----------------------------------------------------------
  # 8.3. ESCENARIOS MANUALES DE G, OMEGA Y FRACCION FOLIAR
  # ----------------------------------------------------------
  
  pruebas_manuales <- list(
    G = G_prueba,
    Omega = Omega_prueba,
    Fraccion_foliar = foliar_prueba
  )
  
  for (parametro in names(pruebas_manuales)) {
    
    for (valor in pruebas_manuales[[parametro]]) {
      
      limite_inferior <- if (
        parametro == "Fraccion_foliar"
      ) 0 else 1e-12
      
      admisible <- is.finite(valor) &&
        valor >= limite_inferior &&
        valor <= 1
      
      if (admisible) {
        
        LAI_nuevo <- calcular_LAI(
          
          G_valor = if (parametro == "G") valor else G,
          
          Omega_valor = if (parametro == "Omega") {
            valor
          } else {
            NULL
          },
          
          f = if (parametro == "Fraccion_foliar") {
            valor
          } else {
            fraccion_foliar
          }
        )
        
        resultado <- resumir_prueba(
          LAI_nuevo, LMA_base, CD
        )
        
      } else {
        
        resultado <- data.frame(
          Valido = FALSE,
          N_fotos = NA_integer_,
          LAI = NA_real_,
          CFL = NA_real_,
          CBD = NA_real_
        )
      }
      
      resultados_sensibilidad[[
        length(resultados_sensibilidad)+1
      ]] <- resultado %>%
        
        mutate(
          
          Especie = escenarios$Especie[i],
          Escenario = escenarios$Escenario[i],
          
          Parametro = parametro,
          Tipo = "Manual",
          
          Valor_base = referencia[[parametro]],
          Valor = valor,
          
          Cambio_parametro = ifelse(
            Valor_base > 0,
            100*(valor-Valor_base)/Valor_base,
            NA_real_
          ),
          
          SLA_usado = SLA_base,
          LMA_usado = LMA_base,
          
          CBD_base = base$CBD,
          
          Estado = if (!admisible) {
            "Parametro fuera de rango"
          } else if (!Valido) {
            "Sin conjunto comun valido"
          } else {
            "Valido"
          }
        )
    }
  }
}

# Unir todas las pruebas.
sensibilidad <- bind_rows(resultados_sensibilidad) %>%
  
  mutate(
    
    # Diferencia absoluta del CBD.
    Diferencia_CBD = CBD-CBD_base,
    
    # Diferencia porcentual del CBD.
    Cambio_CBD = ifelse(
      CBD_base > 0,
      100*(CBD-CBD_base)/CBD_base,
      NA_real_
    )
  )

# Registrar las pruebas que no pudieron evaluarse.
pruebas_invalidas <- sensibilidad %>%
  filter(!Valido)

# Seleccionar solamente las pruebas validas.
sensibilidad_valida <- sensibilidad %>%
  filter(Valido, is.finite(CBD))


# ------------------------------------------------------------
# 8.4. IDENTIFICAR LOS PARAMETROS MAS INFLUYENTES
# ------------------------------------------------------------

# Comparar cambios equivalentes del -20%.
# Permite comparar los parametros bajo la misma variacion.

impacto <- sensibilidad_valida %>%
  
  filter(
    Tipo == "Porcentual",
    Cambio_parametro == -20
  ) %>%
  
  mutate(Impacto = abs(Cambio_CBD)) %>%
  
  arrange(Escenario, desc(Impacto))

# Variabilidad del CBD dentro de los rangos evaluados.
impacto_rangos <- sensibilidad_valida %>%
  
  filter(is.finite(Cambio_CBD)) %>%
  
  group_by(Especie, Escenario, Parametro) %>%
  
  summarise(
    
    CBD_min = min(CBD),
    CBD_max = max(CBD),
    
    Cambio_min = min(Cambio_CBD),
    Cambio_max = max(Cambio_CBD),
    
    Impacto_max = max(abs(Cambio_CBD)),
    
    .groups = "drop"
    
  ) %>%
  
  arrange(Escenario, desc(Impacto_max))


# ------------------------------------------------------------
# 8.5. COMPARACION ENTRE LADERAS NE Y SO
# ------------------------------------------------------------

# Utilizar solamente especies con informacion de ambas laderas.
# Espino no tiene datos bibliograficos especificos de ladera.

ladera_NE <- CBD_parcela %>%
  
  filter(Condicion == "Ladera NE") %>%
  
  select(
    Especie,
    SLA_NE = SLA,
    LMA_NE = LMA,
    CFL_NE = CFL,
    CBD_NE = CBD
  )

ladera_SO <- CBD_parcela %>%
  
  filter(Condicion == "Ladera SO") %>%
  
  select(
    Especie,
    SLA_SO = SLA,
    LMA_SO = LMA,
    CFL_SO = CFL,
    CBD_SO = CBD
  )

comparacion_laderas <- inner_join(
  ladera_NE,
  ladera_SO,
  by = "Especie"
) %>%
  
  mutate(
    
    Diferencia_CFL = CFL_SO-CFL_NE,
    Diferencia_CBD = CBD_SO-CBD_NE,
    
    Cambio_CBD_pct = ifelse(
      CBD_NE > 0,
      100*(CBD_SO-CBD_NE)/CBD_NE,
      NA_real_
    ),
    
    # Diferencia teorica atribuible solamente al LMA.
    Cambio_teorico_pct = 100*(LMA_SO/LMA_NE-1)
  )

# Comparar especies bajo una misma condicion bibliografica.
comparacion_especies <- CBD_parcela %>%
  filter(Condicion == "Campo Loncha")


# ============================================================
# 9. GRAFICOS Y EXPORTACION DE RESULTADOS
# ============================================================

# Funcion para mostrar y guardar graficos.
guardar <- function(grafico, nombre,
                    ancho = 11, alto = 7) {
  
  print(grafico)
  
  ggsave(
    file.path(salida, nombre),
    grafico,
    width = ancho,
    height = alto,
    dpi = 300
  )
}


# ------------------------------------------------------------
# GRAFICO 1. FRACCION DE CLAROS
# ------------------------------------------------------------

guardar(
  
  ggplot(anillos, aes(Theta, Gf, color = Foto)) +
    geom_line() +
    geom_point() +
    theme_bw() +
    theme(legend.position = "none") +
    labs(
      title = "Fraccion de claros por fotografia",
      x = "Angulo cenital (grados)",
      y = "Fraccion de claros"
    ),
  
  "01_Fraccion_claros.png"
)


# ------------------------------------------------------------
# GRAFICO 2. SENSIBILIDAD ANGULAR DEL CCF
# ------------------------------------------------------------

guardar(
  
  ggplot(CCF_parcela, aes(Angulo, CCF)) +
    geom_line(color = "darkgreen") +
    geom_point(size = 3, color = "darkgreen") +
    theme_bw() +
    labs(
      title = "Sensibilidad angular de la cobertura de copa",
      x = "Angulo cenital maximo (grados)",
      y = "CCF (%)"
    ),
  
  "02_Sensibilidad_CCF.png"
)


# ------------------------------------------------------------
# GRAFICO 3. INDICE DE AGRUPAMIENTO
# ------------------------------------------------------------

guardar(
  
  ggplot(anillos, aes(Theta, Omega_LX, color = Foto)) +
    geom_line() +
    geom_point() +
    geom_hline(yintercept = 1, linetype = "dashed") +
    theme_bw() +
    theme(legend.position = "none") +
    labs(
      title = "Agrupamiento aparente Lang y Xiang",
      x = "Angulo cenital (grados)",
      y = "Omega"
    ),
  
  "03_Agrupamiento.png"
)


# ------------------------------------------------------------
# GRAFICO 4. CBD POR ESPECIE Y CONDICION
# ------------------------------------------------------------

guardar(
  
  ggplot(
    CBD_parcela,
    aes(reorder(Escenario, CBD), CBD, fill = Especie)
  ) +
    geom_col() +
    coord_flip() +
    theme_bw() +
    labs(
      title = "CBD foliar por especie y condicion",
      x = "Escenario bibliografico",
      y = "CBD (kg/m3)",
      fill = "Especie"
    ),
  
  "04_CBD_especies.png"
)


# ------------------------------------------------------------
# GRAFICO 5. SENSIBILIDAD ABSOLUTA
# ------------------------------------------------------------

if (nrow(sensibilidad_valida) > 0) {
  
  guardar(
    
    ggplot(
      sensibilidad_valida %>% filter(Tipo == "Porcentual"),
      aes(
        Valor,
        CBD,
        color = Especie,
        group = Escenario
      )
    ) +
      geom_line() +
      geom_point(size = 1.5) +
      facet_wrap(~Parametro, scales = "free_x") +
      theme_bw() +
      labs(
        title = "Sensibilidad absoluta del CBD",
        x = "Valor del parametro",
        y = "CBD (kg/m3)",
        color = "Especie"
      ),
    
    "05_Sensibilidad_absoluta.png",
    ancho = 14, alto = 9
  )
}


# ------------------------------------------------------------
# GRAFICO 6. SENSIBILIDAD PORCENTUAL
# ------------------------------------------------------------

datos_grafico <- sensibilidad_valida %>%
  filter(Tipo == "Porcentual", is.finite(Cambio_CBD))

if (nrow(datos_grafico) > 0) {
  
  guardar(
    
    ggplot(
      datos_grafico,
      aes(
        Cambio_parametro,
        Cambio_CBD,
        color = Especie,
        group = Escenario
      )
    ) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_vline(xintercept = 0, color = "grey60") +
      geom_line() +
      geom_point(size = 1.5) +
      facet_wrap(~Parametro) +
      theme_bw() +
      labs(
        title = "Sensibilidad porcentual del CBD",
        x = "Variacion del parametro (%)",
        y = "Variacion del CBD (%)",
        color = "Especie"
      ),
    
    "06_Sensibilidad_porcentual.png",
    ancho = 14, alto = 9
  )
}


# ------------------------------------------------------------
# GRAFICO 7. COMPARACION ENTRE LADERAS
# ------------------------------------------------------------

datos_laderas <- CBD_parcela %>%
  filter(Condicion %in% c("Ladera NE", "Ladera SO"))

if (nrow(datos_laderas) > 0) {
  
  guardar(
    
    ggplot(
      datos_laderas,
      aes(Especie, CBD, fill = Condicion)
    ) +
      geom_col(position = "dodge") +
      theme_bw() +
      labs(
        title = "CBD foliar segun exposicion de ladera",
        subtitle = "Mismas fotografias y estructura de copa",
        x = "Especie",
        y = "CBD (kg/m3)",
        fill = "Ladera"
      ),
    
    "07_Comparacion_laderas.png"
  )
}


# ------------------------------------------------------------
# GRAFICO 8. COMPOSICION MULTIESPECIFICA
# ------------------------------------------------------------

if (evaluar_mezcla) {
  
  guardar(
    
    ggplot(
      CBD_mezcla_parcela,
      aes(reorder(Escenario, CBD), CBD)
    ) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      theme_bw() +
      labs(
        title = "CBD segun composicion de especies",
        subtitle = "Escenarios hipoteticos de contribucion foliar",
        x = "Composicion",
        y = "CBD (kg/m3)"
      ),
    
    "08_Composicion_especies.png"
  )
}


# ------------------------------------------------------------
# EXPORTAR RESULTADOS A EXCEL
# ------------------------------------------------------------

# Registrar los parametros utilizados.
parametros <- data.frame(
  
  Parcela = parcela,
  
  CH = CH,
  CBH = CBH,
  CD = CD,
  Altura_foto = altura_foto,
  
  G = G,
  Metodo_Omega = metodo_Omega,
  Omega_manual = Omega_manual,
  Fraccion_foliar = fraccion_foliar,
  
  Umbral_RGB = umbral_RGB,
  Proyeccion = "Equidistante",
  
  Angulo_lente = angulo_lente,
  Angulo_max = angulo_max,
  Paso_angular = paso_angular,
  
  N_anillos = angulo_max/paso_angular,
  N_sectores = n_sectores,
  Amplitud_sector = 360/n_sectores,
  
  Min_valido = min_valido,
  
  Theta_min_LAI = theta_min,
  Theta_max_LAI = theta_max,
  Angulo_CCF = CCF_final,
  
  Tipo_CBD = "Foliar exploratorio"
)

# Crear el archivo Excel.
write.xlsx(
  
  list(
    
    Parametros = parametros,
    Arboles = arboles,
    Base_especies = especies,
    
    Geometria = geometria,
    Sectores = sectores,
    Anillos = anillos,
    Control_calidad = control_calidad,
    
    CCF_fotos = CCF,
    CCF_parcela = CCF_parcela,
    
    LAI_fotos = LAI_base,
    LAI_parcela = LAI_parcela,
    
    CFL_CBD_fotos = CBD_fotos,
    CBD_parcela = CBD_parcela,
    
    Sensibilidad = sensibilidad,
    Pruebas_invalidas = pruebas_invalidas,
    
    Impacto_20pct = impacto,
    Impacto_rangos = impacto_rangos,
    
    Comparacion_especies = comparacion_especies,
    Comparacion_laderas = comparacion_laderas,
    
    Composicion = composicion,
    CFL_mezcla = CFL_mezcla,
    CBD_mezcla = CBD_mezcla,
    CBD_mezcla_parcela = CBD_mezcla_parcela,
    Sensibilidad_mezcla = sensibilidad_mezcla
  ),
  
  file.path(salida, "Resultados_CBD_Multiespecies.xlsx"),
  
  overwrite = TRUE
)


# ------------------------------------------------------------
# MOSTRAR RESULTADOS FINALES
# ------------------------------------------------------------

cat("\n========================================\n")
cat("PROCESAMIENTO FINALIZADO\n")
cat("========================================\n")

cat("Parcela:", parcela, "\n")
cat("Fotografias:", length(fotos), "\n")
cat("Anillos cenitales:", angulo_max/paso_angular, "\n")
cat("Sectores azimutales:", n_sectores, "\n")
cat("Umbral RGB:", umbral_RGB, "\n")
cat("Profundidad de copa:", CD, "m\n")
cat("Fotografias con LAI valido:", length(fotos_base), "\n")

cat("\nRESULTADOS DE CCF\n")
print(CCF_parcela)

cat("\nRESULTADOS DE LAI\n")
print(LAI_parcela)

cat("\nRESULTADOS DE CBD\n")
print(CBD_parcela)

cat("\nCOMPARACION ENTRE LADERAS\n")
print(comparacion_laderas)

cat("\nIMPACTO DE LOS PARAMETROS AL DISMINUIR UN 20%\n")
print(impacto)

cat("\nPRUEBAS NO VALIDAS:", nrow(pruebas_invalidas), "\n")

cat("\nResultados guardados en:\n")
cat(salida, "\n")

cat("========================================\n")
