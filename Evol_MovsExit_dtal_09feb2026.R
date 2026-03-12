#' Evolución del Padrón Electoral y la Lista Nominal por Distrito 
#' 
#' 
#'######## Descripción de los datos de movimientos Exitosos#######
#' 
#' 

# -                                N O T A S
#'
#'Descripcion de Campos de movimientos exitosos
#'1.- AAAA = Año de solicitud
#'2.- AAAA_MM = Año-Mes de la solicitud
#'3.- estado
#'4.- distrito
#'5.- inscrip = Inscripciones
#'6.- intra_des = Cambio de domicilio intraestatal estado de destino
#'7.- intra_ori = Cambio de domicilio intraestatal estado de origen
#'8.- inter_des = Cambio de domicilio interestatal estado destino
#'9.- inter_ori = Cambio de domicilio interestatal estado origen
#'10.- saldoest  = (reemplazar "saldoest") , (Saldo Neto Migratorio interestatal)
#'11.- saldodtal = Saldo neto inter distrital, cambios inter estatales más inter dtales (pero dentro de la entidad)
#'     cambios del Distrito a otra entidad  más cambios a otro dto dentro de la entidad (inter_ori + inter_des2)
#'12.- intra_des2 = Cam Dom interdistrital e intraestatal estado destino
#'13.- intra_ori2 = Cam Dom interdistrital e intraestatal estado origen
#'14.- intradtal = cambios dentro del distrito
#'15.- correccion = Corrección de Datos
#'16.- reposicion = Reposición de credencial
#'17.- reincorpo = Reincorporación al padrón electoral
#'18.- reemplazo = 
#'19.- tod_mov = Todos los tipos de movimientos
#'
#'########################################################################## 
# 
rm(list=ls())  # Borra variables
cat("\014") # Borra consola
options(scipen=999)#Previene notacion científica

gc()

#Se detecta, establece e imprime el directorio en el que se va a trabajar:
current_path = rstudioapi::getActiveDocumentContext()$path
setwd(dirname(current_path))
print(getwd())

# Cargan librerias-----------
library(pacman)
pacman::p_load(base64enc, data.table, dplyr, DT, dslabs, kableExtra, foreign,
               future, ggplot2, htmlwidgets, lubridate, leaflet, leaflet.extras,
               leafem, magick, plotly, plyr, promises, pryr, RColorBrewer, 
               readxl, reshape2, rmapshaper, scales, sf, shiny, shinybusy, 
               shinycssloaders, shinydashboard,
               shinyjs, shinyWidgets, sp, stringr, tidyverse)

# Permite ejecutar tareas en paralelo
plan(multisession) 

# Carga datos -----
pd_dto <- read.csv("pd_dto.csv")

# se cuentan el numero de columnas
totcol <- dim(pd_dto)[2]

# Reemplaza NA por ceros
pd_dto[is.na(pd_dto)] <- 0

# Se quitan las columnas "EDODTO" y "DISTRITO"
pd_edo <- pd_dto %>% 
  filter(ESTADO <= 32) %>% 
  select(-all_of(c("EDODTO", "DISTRITO")))

col_names2 <- names(pd_edo)

# se selecionan los nombres de las columnas referentes al Padrón
nombres_col <- names(pd_dto [-c(1:4)])

pd_edo <- pd_edo %>%
  filter(ESTADO <= 32) %>%
  group_by(ESTADO, PD_LN) %>% 
  dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), 
                   .groups = "drop")



# Carga datos de Lista y se depura
ln_dto <- read.csv("ln_dto.csv")

# se cuentan el numero de columnas
totcol <- dim(ln_dto)[2]

# quitar NA
ln_dto[is.na(ln_dto)] <- 0

# selecciona las columnas a utilizar para agrupar por edo
ln_edo <- ln_dto %>% 
  select(-all_of(c("EDODTO", "DISTRITO")))

col_names2 <- names(ln_edo)

# se selecionan los nombres de las columnas referentes al padron
nombres_col <- names(ln_dto [-c(1:4)])

ln_edo <- ln_edo %>%
  filter(ESTADO <= 32) %>% 
  group_by(ESTADO, PD_LN) %>%
  dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
# "dplyr::" es para especificar con que libreria va a usar "summarise"


colnames(ln_edo) <- col_names2

# unir data frames de padron y lista
# Se unen bases padron y lista por distrito
# pl_dto <- rbind(pd_dto, ln_dto)

# Se unen bases padron y lista por estado
pl_edo <- rbind(pd_edo, ln_edo)

# se carga la base de movimientos exitosos por DISTRITO
#mov_x_dto <- read.csv("BASEXDISTRITO.CSV")
mov_x_dto <- read.csv("BASEXDTO.CSV")

# REVISA SI EL PRIMER CAMPO ESTÁ EN MINÚSCULAS PARA CAMBIAR LOS NOMBRES DE ALGUNOS CAMPOS A MAYÚSCULAS 
if (names(mov_x_dto)[1] == tolower(names(mov_x_dto)[1])) {
  mov_x_dto <- mov_x_dto %>% 
    dplyr::rename(AAAA = año, AAAA_MM = año_mes, saldodto = saldo_dto, 
                  sdo_dto_emi =sdo_dto_em, sdo_dto_inm = sdo_dto_in)
}

mov_exit_dto <- mov_x_dto %>% 
  mutate(camdom = intra_des +inter_des) %>%  # va a ser columna 21
  select(all_of(c("AAAA","AAAA_MM","estado" ,"distrito","inscrip","camdom",
                  "correccion","reposicion","reincorpo","reemplazo",
                  "tod_mov","saldoest", "intra_des", "intra_des2", 
                  "intra_ori2", "inter_des", "inter_ori",  "saldodtal" ="saldodto" ,
                  "sdo_dto_emi", "sdo_dto_inm")))

# Cerramos mov_x_dto para no ocupar memoria
rm(mov_x_dto)

# se agrupan los movimientos por estado y año
mov_exit_edo <- mov_exit_dto %>% 
  select(-all_of("distrito"))

col_names2 <- names(mov_exit_edo)

nombres_col <- names(mov_exit_edo [-c(1:3)])

mov_exit_edo_año <- mov_exit_edo %>%
  filter(estado <= 32) %>% 
  group_by(AAAA, estado) %>%
  dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

#colnames(mov_exit_edo_año) <- col_names2 [-2] 

mov_exit_edo_año_mes <- mov_exit_edo %>%
  filter(estado <= 32) %>% 
  group_by(AAAA_MM, estado) %>%
  dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), .groups = "drop")

#colnames(mov_exit_edo_año_mes) <- col_names2 [-1]

# CATALOGO DE DISTRITOS y SHAPES------
cat_dtos <- read.csv("coordenadas_x_Dto_2023.csv",fileEncoding = "Latin1")

cat_dtos <- cat_dtos %>% 
  mutate(cve_cabecera = paste0(CveDto, ".- ", Cabecera)) %>% 
  arrange(estado, CveDto)

coord_edo <- read.csv("coordenadas_x_Edo.csv")

# SE CARGAN LOS SHAPES de 2023
RDS_ruta <- c("E:/C/EvolMovs_x_DISTRITO/RDS_para_mapas/")
# "E:/C/Mapas_Tableros/"

#EDOS <- readRDS(paste0(RDS_ruta, "EDOS_2024.rds"))

EDOS_2023 <- readRDS(paste0(RDS_ruta, "EDOS_2023.rds"))
DTOS_2023 <- readRDS(paste0(RDS_ruta, "DTOS_2023.rds"))

# SE CARGAN LOS SHAPES de 2020
EDOS_2020 <- readRDS(paste0(RDS_ruta,"EDOS_2020.rds"))
DTOS_2020 <- readRDS(paste0(RDS_ruta,"DTOS_2020.rds")) 

# SE RENOMBRA EL CAMPO "edodto"
names(DTOS_2020)[names(DTOS_2020) == "edodto"] <- "edo_dto"

# Variable Globales ------
param <- list()
param$h_graficas = 800
param$h_mapas = 920
param$grupos = c("Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")
param$PD_LN = c("Lista Nominal", "Padrón Electoral")
param$años <- sort(unique(mov_exit_dto$AAAA))
param$tipo_tram <- c( "Total de movimientos","Inscripciones", "Cambios de domicilio", "Correcciones",
                      "Reposiciones", "Reincorporaciones", "Reemplazos",
                      "Saldo Neto Migratorio", "Inmigrantes", "Emigrantes")
param$tipo_tram_nac <- c("Total de movimientos","Inscripciones", "Cambios de domicilio", 
                         "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos",
                         "Saldo Neto Migratorio", "Inmigrantes", "Emigrantes",
                         "Densidad electoral", 
                         "Tasa de Empadronamiento por Inscripción", 
                         "Tasa de Actualización por Inmigración",
                         "Tasa de Actualización por Emigración",
                         "Tasa de Actualización por Cambio de domicilio",
                         "Tasa de reposición de la CPV", 
                         "Tasa de corrección de datos en CPV", 
                         "Tasa de reemplazo de la CPV",
                         "SNM ponderado")
param$campos <- c("inscrip", "camdom", "correccion", "reposicion", "reincorpo")
param$meses <- c("enero","febrero","marzo",
                 "abril","mayo","junio",
                 "julio","agosto","septiembre",
                 "octubre","noviembre","diciembre")
param$mes_abrev <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul",
                     "Ago", "Sep", "Oct", "Nov", "Dic")
param$Edos <- c('Aguascalientes', 'Baja California', 
                'Baja California Sur', 'Campeche', 
                'Coahuila', 'Colima', 'Chiapas', 
                'Chihuahua', 'Ciudad de México', 
                'Durango', 'Guanajuato', 'Guerrero',
                'Hidalgo', 'Jalisco', 'México', 
                'Michoacán', 'Morelos', 'Nayarit',
                'Nuevo León', 'Oaxaca', 'Puebla', 
                'Querétaro', 'Quintana Roo', 
                'San Luis Potosí', 'Sinaloa',
                'Sonora', 'Tabasco', 'Tamaulipas',
                'Tlaxcala', 'Veracruz', 'Yucatán',
                'Zacatecas')
param$abrv_Edos = c("Ags","BC","BCS","Camp","Coah","Col","Chis","Chih",
                    "CDMX","Dgo","Gto","Gro","Hgo","Jal","Mex","Mich",
                    "Mor","Nay","NL","Oax","Pue","Qro","QRoo","SLP",
                    "Sin","Son","Tab","Tamps","Tlax","Ver","Yuc","Zac")

param$idioma_tabla = list(sProcessing = "Procesando...", 
                          sSearch = "Buscar:", 
                          sLengthMenu = "Mostrar _MENU_ registros", 
                          sInfo = "Mostrando registros del _START_ al _END_ de un total de _TOTAL_ registros", 
                          sInfoEmpty = "Mostrando registros del 0 al 0 de un total de 0 registros", 
                          sInfoFiltered = "(filtrado de un total de _MAX_ registros)", 
                          sInfoPostFix = "", 
                          sLoadingRecords = "Cargando...", 
                          sZeroRecords = "No se encontraron resultados", 
                          sEmptyTable = "Ningún dato disponible en esta tabla", 
                          sUrl = "",
                          sInfoThousands = ",",
                          oPaginate = list(
                            sFirst = "Primero", 
                            sPrevious = "Anterior", 
                            sNext = "Siguiente", 
                            sLast = "Último"
                          ), 
                          oAria = list(
                            sSortAscending = ": Activar para ordenar la columna de manera ascendente", 
                            sSortDescending = ": Activar para ordenar la columna de manera descendente"
                          ))

fechas <- colnames(pl_edo)[-c(1:2)] %>% 
  substr(4,9)
param$fechas <- as.Date(paste0("20",fechas), format = "%Y%m%d")

param$num_edos = c(1:32)
param$font_size = 12

param_graficas <- list()
param_graficas$morado = 'darkmagenta'
param_graficas$pal_mapas = "RdPu"
param_graficas$rango_histogramas = 5
param_graficas$moradoINE = '#8C1B64'
param_graficas$moradoClaro = 'darkorchid' ##Morado claro
param_graficas$rosaINE = '#D93DA2'
param_graficas$azulCielo = "skyblue" ##Azul cielo
param_graficas$size_marker = 10 #Tamaño de punto resaltado en boxplot
param_graficas$opac_marker = 0.5 #Transparencia de punto no resaltado en boxplot
param_graficas$ub_puntos_boxplot = -2 #Ubicación de los puntos en boxplot

# Se eliminan los objetos que ya no son necesarios
#rm(col_names2, fechas, nombres_col, totcol) ...es igual a lo de abajo
rm(col_names2 )
rm(fechas)
rm(nombres_col)
rm(totcol)

botones <- list(
  btn_1 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- En esta gráfica se puede observar y comparar el comportamiento del
                          PE y la LN a través del tiempo."),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "a lo largo de las
                          líneas, se va mostrando el mes, año y el PE o la LN correspondiente."),
                      tags$h3("- Dando", span(em("click")), "en la zona de la gráfica y arrastrando el
                          cursor hacia la derecha o la izquierda, se selecciona un intervalo donde
                          se puede analizar, con más detalle, el comportamiento del PE y la LN."),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir los
                          movimientos (valores absolutos) o indicadores (valores en porcentajes),
                          así como el año que se desea observar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_2 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- En este cuadro se pueden ver los totales por cada tipo de trámite para el año seleccionado."),
                      tags$h3("- La información se puede ordenar por Estado o por trámite."),
                      tags$h3("- Se puede buscar por Estado."),
                      tags$h3("- La tabla se puede exportar en un archivo csv."),
                      tags$h3("- La gráfica se puede descargar como archivo png."),
                      tags$h2(span("Definiciones",
                                   style = "font-weight:bold")),
                      tags$h3("A continuación, se definen los encabezados de las filas de la tabla:"),
                      tags$div(
                        tags$ul(#Create an unordered list
                          tags$h3(HTML('<b>• Total de solicitudes.</b> Es la suma de cada uno de los movimientos definidos abajo.')),
                          tags$h3(HTML('<b>• Inscripciones.</b> Ciudadanos que se inscriben por primera vez al Padrón Electoral y, 
                              por lo tanto, nunca han obtenido la Credencial para Votar.')),
                          tags$h3(HTML('<b>• Cambios de domicilio.</b> Movimiento que realiza un ciudadano respecto a la ubicación 
                              física de su domicilio, al modificar los datos del nombre de la calle, de la colonia, 
                              número exterior y/o número interior y código postal.')),
                          tags$h3(HTML('<b>• Correcciones.</b> Movimiento del ciudadano para corregir datos personales (apellidos, 
                              nombre(s), lugar o fecha de nacimiento, sexo), o de domicilio (prefijo y/o nombre de 
                              calle o colonia, número interior y/o exterior, código postal, entidad, distrito, municipio, 
                              sección, localidad, manzana).')),
                          tags$h3(HTML('<b>• Reposiciones.</b> En caso de robo o extravío. Son aquellos trámites en los cuales no 
                              existe ninguna modificación de datos personales, datos geoelectorales ni de domicilio, 
                              por lo tanto, la credencial se debe generar con la misma información que se tiene en padrón.')),
                          tags$h3(HTML('<b>• Reincorporaciones.</b> Corresponde a los trámites de los ciudadanos que han sido 
                              rehabilitados en sus derechos político-electorales, además de los ciudadanos cuyo 
                              registro fue dado de baja porque su credencial perdió vigencia y no la reemplazó en el 
                              periodo correspondiente, que fueron dados de baja indebidamente, que fueron dados de 
                              baja por aplicación del artículo 199 y solicitan nuevamente su credencial.')),
                          tags$h3(HTML('<b>• Reemplazos.</b> Se refiere a trámites de ciudadanos, que, incluidos  en el Padrón 
                              Electoral, su credencial perdió vigencia y solicitan su reemplazo. Así como aquellos 
                              que solicitan renovar su credencial, debido a que ya no se cuenta con espacio en los 
                              años para el marcaje del voto, y en los cuales no existe ninguna modificación de datos 
                              personales, datos geoelectorales ni de domicilio.')),
                          tags$h3(HTML('<b>• Saldo Neto Migratorio.</b> Diferencia entre el número de cambios de domicilio, cuando en 
                              la demarcación se registran como el destino, menos  el número de cambios de domicilio, 
                              cuando en la demarcación se registran como el origen, por periodo específico.')),
                          tags$h3(HTML('<b>• Inmigrantes.</b> Ciudadanos que, al realizar su cambio de domicilio, traspasan tanto su 
                              Distrito de ', '<u>destino</u>','como su Estado de', '<u>destino</u>.')),
                          tags$h3(HTML('<b>• Emigrantes.</b> Ciudadanos que, al realizar su cambio de domicilio, traspasan tanto su 
                              distrito de ', '<u>origen</u>', 'como su Estado de', '<u>origen</u>.')),
                          tags$h3(HTML('<b>• Intra.</b> Aquellos cambios de domicilio que se dan dentro del Estado, incluyendo los 
                              que se realizan dentro del mismo distrito.')),
                          tags$h3(HTML('<b>• Inter.</b> Aquellos con domicilio de destino donde el Estado de origen es distinto al 
                              Estado de destino.')))))),
  btn_3 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "por las barras, se 
                          muestra el número total del trámite o los porcentajes del indicador 
                          y el año seleccionados."),
                      tags$h3("- Dando", span(em("click")), "en la zona de la gráfica y arrastrando el 
                          cursor hacia la derecha o la izquierda, se puede seleccionar un intervalo 
                          donde es posible analizar, con más detalle, el comportamiento de los 
                          Estados elegidos."),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir los
                          trámites (valores absolutos) o indicadores (valores en porcentajes),así   
                          como el año que se desea analizar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_4 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "por cada barra,
                          se muestra el número total del trámite seleccionado
                          en el año elegido, la línea horizontal muestra la media."),
                      tags$h3("- Dando", span(em("click")), "en la zona de la gráfica y arrastrando  
                          el cursor hacia la derecha o la izquierda, se puede seleccionar un
                          intervalo donde es posible analizar, con más detalle, el comportamiento
                          del trámite o indicador."),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir los
                        trámites (valores absolutos) o indicadores (valores en porcentajes), así 
                        como el año que se desea analizar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_5 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "sobre el mapa,
                  se muestran los totales del 
                          trámite o los porcentajes para el indicador seleccionado, 
                          durante el año elegido."),
                      tags$h3("- Las áreas geográficas se colorean de acuerdo con los rangos que se 
                          muestran en la parte inferior izquierda del mapa, clasificándose en:"),
                      tags$div(
                        tags$ul(#Create an unordered list
                          tags$h3('• Muy bajo'),
                          tags$h3('• Bajo'),
                          tags$h3('• Medio'),
                          tags$h3('• Alto'),
                          tags$h3('• Muy alto'),
                        )),
                      tags$h3("- Con el", span(em("scroll")),"del", span(em("mouse")), ", se
                          puede hacer zoom en el área geográfica deseada." ),
                      tags$h3("- En los seleccionadores de la barra izquierda se puede elegir 
                          la opacidad del mapa, de esta manera se pueden apreciar mejor 
                          los colores de acuerdo con el trámite consultado o con la 
                          orografía de la zona."),
                      tags$h3("- En los seleccionadores de la barra izquierda, también se 
                          pueden elegir los trámites (valores absolutos) o indicadores 
                          (valores en porcentajes), así como el año que se desea analizar."))),
  btn_6 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Cuando se elige un trámite, al pasar el cursor 
                          del", span(em("mouse")), "por cada punto rosa, se muestra
                          el total de trámites por mes; los puntos azules muestran 
                          el número total del trámite seleccionado."),
                      tags$h3("- Cuando se elige un indicador, al pasar el cursor 
                          del", span(em("mouse")), "por cada punto azul, se muestra su 
                          porcentaje."),
                      tags$h3("- Dando", span(em("click")),"en la zona de la gráfica y 
                          arrastrando el cursor hacia la derecha o la izquierda, 
                          se selecciona un intervalo donde se puede analizar, con 
                          más detalle, el comportamiento de la gráfica. Dando doble", 
                              span(em("click")),"sobre ésta, la gráfica regresa a la escala 
                          original." ),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir los
                        trámites (valores absolutos) o indicadores (valores en porcentajes),
                        así como el año que se desea analizar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_7 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- En este tipo de diagramas se puede apreciar la distribución de los 
                          datos en cuartiles, resaltando el promedio y los valores atípicos. 
                          Si se pasa el", span(em("mouse")), "sobre los distintos elementos, 
                          se obtiene la información relacionada."),
                      tags$h3("- La línea central de la caja indica la mediana de los datos. Una 
                          mitad de los datos está por debajo de este valor, y la otra por encima. 
                          Si los datos son simétricos, la mediana estará en el centro de la caja. 
                          Si los datos están sesgados, la mediana estará más cerca de la parte 
                          superior o inferior de la caja."),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "por el conglomerado de 
                          puntos azules, se muestra el total del trámite o indicador, el distrito
                          y Estado durante el año seleccionado para cada punto."),
                      tags$h3("- Al pasar el cursor por el diagrama de caja, se muestra la siguiente 
                          información para el trámite o indicador seleccionado:"),
                      tags$div(
                        tags$ul(#Create an unordered list
                          tags$h3('• Valor máximo'),
                          tags$h3('• Límite superior'),
                          tags$h3('• Tercer cuantil (q3, que contiene el 75% de los datos'),
                          tags$h3('• Mediana'),
                          tags$h3('• Muy alto'),
                          tags$h3('• Muy alto'),
                        )),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir los
                        trámites (valores absolutos) o indicadores (valores eb porcentajes), así 
                        como el año que se desea analizar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_8 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "por cada barra del 
                          histograma, se muestra el rango por número de distritos y la 
                          frecuencia del total del trámite o indicador seleccionado."),
                      tags$h3("- En los seleccionadores de la barra izquierda se pueden elegir 
                          los trámites (valores absolutos) o indicadores (valores en 
                          porcentajes), así como el año que se desea analizar."),
                      tags$h3("- La gráfica se puede descargar como archivo png."))),
  btn_9 = HTML(paste0(tags$h2(span("Descripción de funcionalidad:",
                                   style = "font-weight:bold")),
                      tags$h3("- Al pasar el cursor del", span(em("mouse")), "sobre cada área geográfica, se muestran 
                los nombres de éstas y los totales del trámite o los porcentajes para
                el indicador seleccionado, durante el año elegido."),
                      tags$h3("- Las áreas geofráficas se colorean de acuerdo con los rangos que se muestran en la 
                parte inferior izquierda del mapa, clasificándose en:"),
                      tags$div(
                        tags$ul(#Create an unordered list
                          tags$h3('• Muy bajo'),
                          tags$h3('• Bajo'),
                          tags$h3('• Medio'),
                          tags$h3('• Alto'),
                          tags$h3('• Muy alto'),
                        )),
                      tags$h3("- Con el", span(em("scroll")), "del", span(em("mouse")), "se puede hacer zoom 
                en el área geográfica deseada."),
                      tags$h3("- En los seleccionadores de la barra izquierda se puede elegir la opacidad del
                mapa, de esta manera se pueden apreciar mejor los colores de acuerdo con el 
                trámite consultado o con la orografía de la zona."),
                      tags$h3("- En los seleccionadores de la barra izquierda, también se pueden elegir los 
                trámites (valores absolutos) o indicadores (valores en porcentajes), así como
                el año que se desea analizar."))))

# Cargar y manipular la imagen (quitar fondo blanco, por ejemplo)
img <- image_read("INE_DE2.png")
img <- image_transparent(img, "white") # Eliminar el fondo blanco (puedes ajustar el color dependiendo del fondo)

# Convertir la imagen a base64 y almacenarla en una variable
img_base64 <- base64encode(image_write(img, tempfile(fileext = ".png")))  
img_src <- paste0("data:image/png;base64,", img_base64)  # Construir el src con Base64
img64_buzon <- dataURI(file = "Buzon_sugerencias.png", mime = "image/png")

rm(img)
gc() # LIBERA MEMORIA

# User Interface & Server -------------------------------------------------
ui <- tagList(
  tags$head(
    tags$title("Evolución del PE y LN"),  # Asigna el nombre de la ventana del navegador
    tags$style(HTML("
      /* Fijar el encabezado en la parte superior */
      .main-header {
        position: fixed;
        width: 100%;
        top: 0;
        z-index: 1000;
      }
      /* Ajustar el contenido para que no quede oculto detrás del encabezado fijo */
      .content-wrapper, .right-side, .main-footer {
        margin-top: 0px;  /* Ajustar este valor según la altura del encabezado */
      }
    "))
  ),
  dashboardPage(
    skin = "purple", #usando shinydashboard
    ##Encabezado
    dashboardHeader(
      title = tags$div(
        tags$img(src = "https://ine.mx/wp-content/uploads/2023/01/logo-ine.png", 
                 height = '40px', 
                 style = "margin-right: 10px; vertical-align: middle; background-color: rgba(255,255,255, 0.9);"),
        span("Evolución del Padrón Electoral, Lista Nominal, Movimientos Exitosos e Indicadores de Empadronamiento y Actualización", 
             style = "vertical-align: middle;")
      ),
      titleWidth = 1400
    ),
    ## Menú en barra izquierda
    dashboardSidebar(
      sidebarMenu(id="menu_izq",style = "position: fixed;width:220px;",
                  #Se define una pestaña para cada conjunto de datos
                  menuItem("Información", tabName = "info_gral", 
                           icon = icon("info-circle")),
                  
                  menuItem("Nacional", tabName = "tab_nac", 
                           icon = icon("globe-americas")),
                  
                  #' Se muestra el menú de Padrón o Lista en: Nacioanal, Estado y distrito
                  conditionalPanel(condition="input.menu_izq=='tab_nac' || 
                                   input.menu_izq=='tab_edo' ||
                                   input.menu_izq=='tab_dto'",
                                   selectInput(inputId="tipo_pd_ln",label="Padrón o Lista:",
                                               choices = param$PD_LN,
                                               multiple = F,
                                               selected = param$PD_LN[1])),
                  
                  #' Se muestra el menú de Trámite en: Nacional
                  conditionalPanel(condition="input.menu_izq=='tab_nac'",
                                   selectInput(inputId="tipo_tram_nac",label="Movimientos e Indicadores:",
                                               choices = param$tipo_tram_nac,
                                               multiple = F,
                                               selected = param$tipo_tram_nac[1])),
                  #' Se muestran los menús de años en: Nacional, Estado y
                  #' distrito.
                  conditionalPanel(condition="input.menu_izq=='tab_nac'",
                                   selectInput(inputId="años",label="Año:",
                                               choices = param$años,
                                               multiple = F,
                                               selected = param$años[length(param$años)])),
                  
                  menuItem("Estado", tabName = "tab_edo", 
                           icon = icon("flag")),
                  
                  #' Se muestra el menú de Estados en: Estado, Dto
                  conditionalPanel(condition="input.menu_izq=='tab_edo'",
                                   selectInput(inputId="nom_Edo",label="Estado:",
                                               choices = param$Edos,
                                               multiple = F)),
                  
                  #' Se muestra el menú de Trámite en: Estado, Dto
                  conditionalPanel(condition="input.menu_izq=='tab_edo'",
                                   selectInput(inputId="tipo_tram_edo",label="Movimientos e Indicadores:",
                                               choices = param$tipo_tram_nac,
                                               multiple = F,
                                               selected = param$tipo_tram_nac[1])),
                  #' Se muestran los menús de años en: Nacional, Estado y
                  #' Distrito.
                  conditionalPanel(condition="input.menu_izq=='tab_edo' ",
                                   selectInput(inputId="años_edo",label="Año:",
                                               choices = param$años,
                                               multiple = F,
                                               selected = param$años[length(param$años)])),
                  menuItem("Distrito", tabName = "tab_dto", 
                           icon = icon("vote-yea")),
                  #' Se muestra el menú de Entidades en: Estado, Dto
                  conditionalPanel(condition="input.menu_izq=='tab_dto'",
                                   selectInput(inputId="nom_Edo_dto",label="Estado:",
                                               choices = param$Edos,
                                               multiple = F)),
                  #' Se muestra el seleccionador Distrito condicionados: Distrito
                  conditionalPanel(condition="input.menu_izq=='tab_dto'",
                                   #uiOutput("tab_dto"),
                                   uiOutput("cond_1_Dto")),
                  
                  #' Se muestra el menú de Trámite en: Estado, Dto
                  conditionalPanel(condition="input.menu_izq=='tab_dto'",
                                   selectInput(inputId="tipo_tram_dto",label="Movimientos e Indicadores:",
                                               choices = param$tipo_tram_nac,
                                               multiple = F,
                                               selected = param$tipo_tram_nac[1])),
                  #' Se muestran los menús de años en: Nacional, Estado y
                  #' Distrito.
                  conditionalPanel(condition="input.menu_izq=='tab_dto' ",
                                   selectInput(inputId="años_dto",label="Año:",
                                               choices = param$años,
                                               multiple = F,
                                               selected = param$años[length(param$años)])),
                  conditionalPanel(condition="input.menu_izq=='tab_nac' || 
                                 input.menu_izq=='tab_edo' || 
                                 input.menu_izq=='tab_dto'",
                                   sliderInput("slide_dec", "Opacidad:",
                                               min = 0.1, max = 1,value = 0.6, 
                                               step = 0.05)),
                  
                  menuItem("Acerca de", tabName = "tab_acerca", 
                           icon = icon("question-circle"))
      )#Fin sidebarMenu
    ),#Fin dashboardSidebar
    
    ## Cuerpo del dashboard
    dashboardBody(
      useShinyjs(),  # Habilita shinyjs
      #' Agrega el fondo en el cuerpo del tablero
      tags$head(
        tags$style(HTML("
        #custom-spinner {
          position: fixed;
          top: 50%;
          left: 50%;
          transform: translate(-50%, -50%);
          text-align: center;
          z-index: 1000;
          display: none; 
          }
        #custom-spinner img {
          width: 350px; /* Cambia el tamaño de la imagen */
          animation: pulse 1.5s infinite alternate; 
          }
        @keyframes pulse {
          0% { transform: scale(1); opacity: 1; }
          100% { transform: scale(1.8); opacity: 0.5; }
          }
          /* CSS personalizado para cambiar el ancho del menú izquierdo */
        .main-sidebar {
          width: 250px !important;
          }
          /* Cambiar color de fondo del menú izquierdo */
          .main-sidebar {
          background-color: #572364  !important; /* background-color: cambia el color del menú izquierdo */
          }
        .content-wrapper {
          margin-left: 250px !important;
          } 
        .main-header .logo {
          height: 60px; /* Ajusta esta altura según sea necesario */
          line-height: 60px; /* Para alinear el texto verticalmente */ 
          }
        .main-header .navbar {
          min-height: 50px; /* Ajusta esta altura según sea necesario */
          }
        .main-header {
          position: fixed;
          width: 100%;
          z-index: 1000;
          }
        .main-sidebar {
          padding-top: 50px;
          }
        .content-wrapper, .right-side {
          padding-top: 50px;
    
        .custom-height {
          height: 600px;  /* Cambia a la altura deseada */
          width: 100%;    /* Opcional: ajusta el ancho si es necesario */
          }
      .content-wrapper, .right-side {
      background-color: white; /* Fondo blanco en toda la pantalla */
      background-image: 
             } linear-gradient(rgba(255, 255, 255, 0.95), rgba(255, 255, 255, 0.95)), 
        url('https://siceen21.ine.mx/assets/img/Boleta-rosa.png');
      background-size: 50% auto; /* Ajusta manualmente el tamaño */
      background-position: center center;
      background-repeat: no-repeat;
      background-attachment: fixed;
      opacity: 0.90; /* Controla la opacidad de la imagen sin afectar el fondo */
      }
  "))),
      withMathJax(),# Símbolos matemáticos
      tags$head( 
        tags$style(HTML("
    .light-blue-button {
      background-color: lightblue; 
      color: black; 
      border: none; 
      padding: 10px 15px;
      font-size: 14px;
      display: inline-block; /* Necesario para que scale funcione */
      transition: transform 0.2s ease-in-out, background-color 0.2s ease-in-out;
    }

    .light-blue-button:hover {
      background-color: #5baade !important; /* Azul más oscuro al pasar el cursor */
      transform: scale(1.1); /* Efecto de agrandar el botón */
    }
  "))),
      #' Se resalta la pestaña seleccionada y se permite escribir texto matemático
      #' en el renglón en el que se está escribiendo
      tags$style(HTML("
        # /* Estilos generales para el body */
        # .content-wrapper {
        #   background-color: #DE88D8;")),
      tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
      ),
      tags$head(tags$style(HTML('.skin-purple .sidebar-menu > li.active > a {
                              background-color: #FF1493;}')),
                tags$link(rel="stylesheet",
                          href="https://cdn.jsdelivr.net/npm/katex@0.10.1/dist/katex.min.css",
                          integrity="sha384-dbVIfZGuN1Yq7/1Ocstc1lUEm+AT+/rCkibIcC/OmWo5f0EA48Vf8CytHzGrSwbQ",
                          crossorigin="anonymous"),
                HTML('<script defer src="https://cdn.jsdelivr.net/npm/katex@0.10.1/dist/katex.min.js" integrity="sha384-2BKqo+exmr9su6dir+qCw08N2ZKRucY4PrGQPPWU1A7FtlCGjmEGFqXCv5nyM5Ij" crossorigin="anonymous"></script>'),
                HTML('<script defer src="https://cdn.jsdelivr.net/npm/katex@0.10.1/dist/contrib/auto-render.min.js" integrity="sha384-kWPLUVMOks5AQFrykwIup5lo0m3iMkkHrD0uJ4H5cjeGihAutqP0yW0J6dpFiVkI" crossorigin="anonymous"></script>'),
                HTML('
    <script>
      document.addEventListener("DOMContentLoaded", function(){
        renderMathInElement(document.body, {
          delimiters: [{left: "$", right: "$", display: false}]
        });
      })
    </script>')),
      tags$head(tags$style('body, label, h1, h2, h3, h4, h5, h6 {
      font-family: Century Gothic;
      font-size: 18px;
   }')),
      # Regresa al inicio de pantalla al cambiar pestaña
      tags$script(HTML("
      $(document).on('shiny:inputchanged', function(event) {
        if (event.name === 'menu_izq') {
          $('html, body').animate({ scrollTop: 0 }, 'slow');  // Scroll al inicio
          }
          });
                       ")),
      tabItems(
        #Dentro de cada tabItem se define lo que irá dentro de cada pestaña
        tabItem("info_gral",
                tags$h3(span("Presentación: ", #DIANA HIZO LOS CAMBIOS DE TODA LA PARTE DE "info_gral"
                             style = "font-weight: bold")),
                tags$h3("El Padrón Electoral (PE) y la Lista Nominal (LN), son los instrumentos que 
                        permiten a la ciudadanía participar de manera indirecta en la toma 
                        de decisiones realizadas por parte de sus representantes populares en los 
                        órganos de los poderes ejecutivos y legislativos del país y que definen las
                        reglas, mediante las cuales, la sociedad transitará a través del cumplimiento
                        de los principios democráticos hacia condiciones de justicia y bienestar de 
                        la población. La confiabilidad en el buen estado de estos instrumentos está 
                        depositada en la ciudadanía."),
                tags$h3("Sin embargo, la conducta individual, es decir, de cada ciudadano, como la 
                        decisión de acudir en tiempo y forma a las instancias administrativas 
                        para solicitar su inscripción en el PE, reportar su cambio de domicilio, 
                        renovar su credencial para votar cuando ésta ha perdido su vigencia e incluso 
                        la notificación de las defunciones, inciden de manera directa en la actualización
                        del PE."),
                tags$h3("También, como es de suponerse, aspectos como la mortalidad o la migración 
                        modifican la población de electores."),
                tags$h3("Por otro lado, la dinámica demográfica del país, de cada entidad federativa y
                        de cada distrito, se puede explicar mediante la evolución que los registros en 
                        el PE han tenido en el tiempo."),
                tags$h3("En este sentido, en el presente tablero se muestran algunas cifras con el 
                        propósito de observar el comportamiento de la población empadronada y de algunos 
                        elementos que inciden en la calidad del PE y de la LN a nivel nacional, estatal y
                        municipal."),
                tags$h3("De igual modo, se presentan cuadros y gráficas comparativos de los datos, por año, 
                        a nivel estatal y para distritos en particular, con los que se puede interactuar. 
                        Esto permite observar el comportamiento de los componentes relacionados con el PE 
                        y la LN de Electores, incluyendo las inscripciones al PE, los cambios de domicilio, 
                        las correcciones, el total de solicitudes, así como algunos indicadores."),
                tags$h3(span("Objetivo:",
                             style = "font-weight: bold")),
                tags$h3("El propósito de este tablero de información es contar con una herramienta 
                        interactiva que permita dar a conocer la evolución del PE, la LN, los movimientos 
                        exitosos y el comportamiento de algunos indicadores como:"),
                tags$div(
                  tags$ul(
                    tags$h3("• Densidad Electoral"),
                    tags$h3("• Tasa de Empadronamiento por Inscripción"),
                    tags$h3("• Tasa de Actualización por Cambios de domicilio"),
                    tags$h3("• Tasa de Actualización por Inmigración"),
                    tags$h3("• Tasa de Actualización por Emigración"),
                    tags$h3("• Tasa de Reposición de la Credencial para Votar (CPV)"),
                    tags$h3("• Tasa de Corrección de Datos en la CPV"),
                    tags$h3("• Tasa de Reemplazode la CPV"),
                    tags$h3("• Saldo Neto Migratorio ponderado"),
                  )),
                tags$h3(span("Principal utilidad: ",
                             style = "font-weight: bold")),
                tags$h3("Servir como una herramienta de información y análisis, permitiendo el monitoreo
                        del PE, la LN de electores y los movimientos exitosos. También facilita el 
                        análisis de la tendencia y el comportamiento de los distintos indicadores 
                        a diversas escalas geográficas (nacional, estatal y municipal),así como la 
                        realización de consultas específicas por temporalidad desde 2008."),
                tags$h3(span("Ventajas:",
                             style = "font-weight: bold")),
                tags$div(
                  tags$ul(
                    tags$h3("- Se cuenta con información histórica al momento."),
                    tags$h3("- No es necesario buscar en diferentes archivos, por lo que la consulta se 
                            hace más sencilla."),
                    tags$h3("- Se tiene toda la información a distintos niveles geográficos y temporales"),
                    tags$h3("- Es fácil de usar."),
                    tags$h3("- Tanto los gráficos como los cuadros y mapas son interactivos."),
                  )),
                tags$h3(span("Definición de movimiento exitoso: ",
                             style = "font-weight: bold")),
                tags$h3("Se le llama solicitud al trámite que se realiza en el MAC a petición del ciudadano. 
                        Cuando esta solicitud sale del CECyRD es entonces que se considera movimento exitoso. 
                        A continuación se hace una breve definición de cada uno:"),
                tags$div(
                  tags$ul(
                    tags$h3(span("• Inscripción:", 
                                 style = "font-weight: bold"),"ciudadanos que se inscriben por primera vez al 
                            Padrón Electoral y por lo tanto nunca han obtenido la Credencial para Votar."),
                    tags$h3(span("• Cambio de domicilio: ",
                                 style = "font-weight: bold"),"movimiento que realiza un ciudadano respecto
                            a la ubicación física de su domicilio, al modificar los datos del nombre de la calle, 
                            de la colonia, número exterior y/o número interior y código postal."),
                    tags$h3(span("• Corrección:",
                                 style = "font-weight: bold"),"movimiento del ciudadano para corregir datos 
                            personales (apellidos, nombre(s), lugar o fecha de nacimiento, sexo), o de domicilio
                            (prefijo y/o nombre de calle o colonia, número interior y/o exterior, código postal, 
                            entidad, distrito, distrito, sección, localidad, manzana)."),
                    tags$h3(span("• Reposición:",
                                 style = "font-weight: bold"),"en caso de robo o extravío. Son aquellos trámites
                            en los cuales no existe ninguna modificación de datos personales, datos geoelectorales
                            ni de domicilio, por lo tanto la credencial se debe generar con la misma información 
                            que se tiene en padrón."),
                    tags$h3(span("• Reincorporación:",
                                 style = "font-weight: bold"),"Corresponde a los trámites de los ciudadanos que 
                            han sido rehabilitados en sus derechos político-electorales, además de los ciudadanos 
                            cuyo registro fue dado de baja porque su credencial perdió vigencia y no la reemplazó
                            en el periodo correspondiente, que fueron dados de baja indebidamente, que fueron dados
                            de baja por aplicación del artículo 199 y solicitan nuevamente su credencial."),
                    tags$h3(span("• Reemplazo:",
                                 style = "font-weight: bold"),"se refiere a trámites de ciudadanos, que incluidos
                                 en el Padrón Electoral, su credencial perdió vigencia y solicitan su reemplazo.
                                 Así como aquellos que solicitan renovar su credencial, debido a que ya no se 
                                 cuenta con espacio en los años para el marcaje del voto, y en los cuales no existe
                                 ninguna modificación de datos personales, datos geoelectorales ni de domicilio."),
                    tags$h3(span("• Saldo Neto Migratorio (SNM):", 
                                 style = "font-weight: bold"),"Diferencia entre el número de cambios de 
                                 domicilio, cuando en la demarcación se registran como el",tags$u("destino"), "menos
                                 el número de cambios de domicilio, cuando en la demarcación se registran
                                 como el", tags$u("origen"), "por periodo específico."),),
                  tags$h3("Cabe señalar que el total de movimientos exitosos se refiere a la suma de cada uno de 
                          los movimientos arriba definidos. ")),
                tags$h3(span("Definición de los indicadores: ",
                             style = "font-weight: bold")),
                tags$h3("Para calcular los indicadores se utiliza la LN a mitad del año que se está consultando al 
                        año seleccionado."),
                tags$div(
                  tags$ul(
                    tags$h3(span("• Densidad Electoral: ",
                                 style = "font-weight: bold"),"Número de empadronados con capacidad de votar 
                                 en la demarcación por kilómetro cuadrado de la misma  por periodo específico. 
                                 Se construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>DE = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Superficie</span><span style="display: block;">Lista Nominal</span></span>&times; 
                                 100</strong></p>')),
                    tags$h3(span("• Tasa de Empadronamiento por Inscripción:",
                                 style = "font-weight: bold"),"Relación de ingresos al padrón de personas con 
                                  capacidad de ejercer su voto en la demarcación por periodo específico. Se 
                                  construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TE = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Inscripciones</span><span style="display: block;">Lista Nominal</span></span>
                                 &times; 100</strong></p>')), 
                    tags$h3(span("• Tasa de Actualización por Inmigración:",
                                 style = "font-weight: bold"),"Relación de ingresos al padrón de personas inmigrantes
                                 con capacidad de ejercer su voto en la demarcación por periodo específico. 
                                 Se construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TEI = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Inmigrantes</span><span style="display: block;">Lista Nominal</span></span> 
                                 &times; 100</strong></p>')),
                    tags$h3(span("• Tasa de Actualización por Emigración:",
                                 style = "font-weight: bold"),"Relación de egresos al padrón de personas emigrantes
                                 con capacidad de ejercer su voto en la demarcación por periodo específico. Se 
                                 construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TEE = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Emigrantes</span><span style="display: block;">Lista Nominal</span></span>
                                 &times; 100</strong></p>')),
                    tags$h3(span("• Tasa de Reposición de la Credencial para Votar (CPV):",
                                 style = "font-weight: bold"),"Relación de reposición de la CPV por empadronados
                                 con capacidad para ejercer el voto en la demarcación por periodo específico. Se 
                                 construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TRep = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Reposiciones</span><span style="display: block;">personas inscritas a la LN
                                 </span></span> &times; 100</strong></p>')),
                    tags$h3(span("• Tasa de Corrección de Datos en la CPV:",
                                 style = "font-weight: bold"),"Relación de corrección en datos de la CPV por 
                                 empadronados con capacidad para ejercer el voto en la demarcación por periodo
                                 específico. Se construye como: "),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TCD = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Correcciones</span><span style="display: block;">Lista Nominal</span></span> 
                                 &times; 100</strong></p>')),
                    tags$h3(span("• Tasa de Reemplazo de la CPV:", 
                                 style = "font-weight: bold"),"Relación de Reemplazos por pérdida de vigencia de 
                                 la CPV  por empadronados con capacidad para ejercer el voto en la demarcación por 
                                 periodo específico. Se construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>TReem = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Reemplazos</span><span style="display: block; ">Lista Nominal</span></span> &times; 
                                 100</strong></p>')),
                    tags$h3(span("• Saldo Neto Migratorio ponderado:", 
                                 style = "font-weight: bold"),"Relación entre el Saldo Neto Migratorio y la Lista Nominal. 
                                 Es considerada una tasa de atracción - expulsión.
                                 Se construye como:"),
                    tags$h3(HTML('<p style="text-align: center;"><strong>SNMp = <span style="display: inline-block; 
                                 vertical-align: middle;"><span style="border-bottom: 1px solid; display: block;
                                 ">Saldo Neto Migratorio</span><span style="display: block; ">Lista Nominal</span></span> 
                                 &times; 100</strong></p>')),)),
                tags$h3(span("Notas: ",
                             style = "font-weight: bold")),
                tags$h3("1. En los seleccionadores de la izquierda se podrán elegir: trámites (valores absolutos)
                            o indicadores (valores en porcentajes), así como el año que se desea analizar."),
                tags$h3("¿Qué son los seleccionadores? Los seleccionadores, que se encuentran situados en la 
                            barra vertical de la parte izquierda del Tablero, son una herramienta cuya función es que
                            el usuario elija el tipo de trámite o indicador, el año y la escala geográfica que se desea 
                            consultar, así como el grado de opacidad de los mapas."),
                tags$h3("2. En la esquina superior derecha de la gráfica, aparecen una serie de íconos con 
                            diversas funciones que se describen a continuación:"),
                tags$div(
                  tags$ul(
                    tags$h3(HTML("• <strong>cámara</strong>: descarga la gráfica como imagen .png")),
                    tags$h3(HTML("• <strong>cruz</strong>: mueve hacia la derecha, izquierda, arriba y hacia 
                                 abajo la gráfica")),
                    tags$h3(HTML("• <strong>cuadrado punteado</strong>: selecciona un conjunto de barras")),
                    tags$h3(HTML("• <strong>lazo</strong>: selecciona barras separadas")),
                    tags$h3(HTML("• <strong>más (+)</strong> y <strong>menos (-)</strong>: amplifica o reduce 
                                 la anchura de las barras, de tal manera que se pueden visualizar más o menos años")),
                    tags$h3(HTML("• <strong>mira</strong>: devuelve la escala original")),
                    tags$h3(HTML("• <strong>casita</strong>: reinicia los ejes, deshace la última función hecha")),
                    tags$h3(HTML("• <strong>flecha de pentágono</strong>: muestra el dato correspondiente al pasar 
                                 el cursor por la gráfica")),
                    tags$h3(HTML("• <strong>doble flecha de pentágono</strong>: muestra los datos de la gráfica y 
                                 del eje horizontal al pasar el cursor por cada una de las barras")),
                  )),
        ),#Fin info_gral
        # Inicia pestaña Nacional
        tabItem("tab_nac",
                tags$style(# CSS para ajustar el tamaño de la letra de DataTable
                  tags$head(
                    tags$style(HTML("
      /* Cambia el tamaño de letra de toda la tabla */
      .dataTables_wrapper {
        font-size: 15px;  /* Ajusta este valor para cambiar el tamaño de la letra */
      }
    "))
                  ),
                ),
                # BOTONES (declaración) 
                fluidPage(
                  tags$head( 
                    tags$style(HTML(".light-blue-button {
      background-color: lightblue; color: black; border: none; padding: 10px 15px;
      font-size: 14px;}"))
                  ), 
                  box(tags$h1(span("Padrón Electoral y Lista Nominal Nacional, año - mes"), 
                              style = "font-weight: bold"),
                      width = 12, background = "light-blue")),
                fluidRow(
                  actionButton("btn_1_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 1
                tags$h2(strong(textOutput('text_graf_cuad_PD_LN'))),
                box(plotlyOutput("graf_lin_PL_nac", height = param$h_graficas),width = 8),
                box(DT::dataTableOutput("PL_nac_mes", height = param$h_graficas), width = 4),
                tags$h3("Las gráficas se construyeron por mes, desde 2008 hasta 2025, para observar
                        la evolución del PE y la LN en ese periodo. Los valles (caídas) de las gráficas 
                        significan las bajas de credencializados por pérdida de vigencia. Nótese que
                        a principios de 2011 y hasta mediados de 2014 se observa una marcada diferencia
                        entre el PE y la LN debido a que, por un proyecto, se dieron de baja de la LN a 
                        los ciudadanos cuyas credenciales perdieron vigencia, pero no se hizo en el PE."), # DIANA
                tags$hr(),
                box(tags$h1(span("Información de movimientos por Estado y Nacional (EUM)"),
                            style = "font-weight: bold"),
                    width = 12,  background = "light-blue"), 
                fluidRow(
                  actionButton("btn_2_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 2 
                tags$h2(strong(textOutput('text_cuad_x_tram'))), 
                box(DT::dataTableOutput("tram_nac_año"), width = 12), 
                box(tags$h1(span("Trámite o indicador seleccionado y movimientos exitosos, 2008 - 2025"), # Fig. 4
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h3("En los seleccionadores de la barra izquierda se pueden elegir los
                            movimientos (valores absolutos) o indicadores (valores en porcentajes)
                            a analizar, así como el año que se desea observar."), width = 12 ),
                tags$hr(), # Esto crea un separador horizontal
                fluidRow(
                  actionButton("btn_3_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 3 
                box(plotlyOutput("tipo_tram_año", height = param$h_graficas),  width = 12),
                tags$h2(strong(textOutput('text_graf_ind_tram'))), #27/08/2024
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h1(span("Trámite o indicador en el año seleccionado, por Estado"), # Fig. 5
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                fluidRow(
                  actionButton("btn_4_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 4
                box(plotlyOutput("tipo_mov_año", height = param$h_graficas),width = 12),
                tags$h2(strong(textOutput('text_graf_ind_tram_nac'))), #27/08/2024 
                box(tags$h1(span("Mapa del trámite o indicador, en el año seleccionado"), # Fig. 6
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(tags$h3("En este mapa se podrán apreciar los tramites por 
                      su tipo y año seleccionado. Además se observarán los valores 
                      absolutos y los ponderados con respecto a la Lista Nominal"), 
                    width = 12),
                fluidRow(
                  actionButton("btn_5_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), # Boton 5
                fluidRow( box(width = 12, height = 1000, uiOutput("map_or_message_nac_1"))),
                tags$h3("En este mapa se pueden apreciar los valores absolutos (para el tipo de trámite
                        seleccionado) o los ponderados (para la tasa elegida) con respecto a la Lista 
                        Nominal por Estado y por rangos."),
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h1(span("Gráfica por tipo de movimiento o indicador y año seleccionado, según mes"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                fluidRow(
                  actionButton("btn_6_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), # Boton 6
                box(plotlyOutput("tipo_mov_mes_nac", height = param$h_graficas),width = 12),
                tags$hr(),
                box(tags$h1(span("Diagrama de caja e histograma del número de Distritos según la relación del
                                 trámite o indicador entre la Lista Nominal, durante el año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(tags$h3("En las gráficas se puede visualizar el valor del trámite o el porcentaje del indicador
                            de los Distritos a nivel Nacional"), width = 12),
                box(fluidRow(
                  actionButton("btn_7_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 7
                box(fluidRow(
                  actionButton("btn_8_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 8
                box(plotlyOutput("caja_nac", height = param$h_graficas),width = 6),
                box(plotlyOutput("hist_nac", height = param$h_graficas),width = 6),
                tags$h2(strong(textOutput('text_graf_ind_caja_hist_nac'))), #27/08/2024
                box(tags$h1(span("Distritos con la mayor y menor puntuación del trámite o indicador, durante el año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(DT::dataTableOutput("top_nac_año_mas"), width = 6),
                tags$hr(), # Esto crea un separador horizontal
                box(DT::dataTableOutput("top_nac_año_menos"), width = 6),
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h1(span("Mapa de la relación entre el trámite 
                               seleccionado y la Lista Nominal, según el año 
                               seleccionado por Distrito"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(tags$h3("En este mapa se podrán apreciar la relación del 
                tramites entre la Lista Nominal por año seleccionado. Ademas se observaran los valores 
                            absolutos y los ponderados con respecto a la Lista Nominal"), 
                    width = 12),
                fluidRow(
                  actionButton("btn_9_p1", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), # Boton 9
                fluidRow( box(width = 12, height = 1000, uiOutput("map_or_message_nac_2"))),
                box(tags$h3("En este mapa se pueden apreciar los valores absolutos (para el tipo de trámite 
                            seleccionado) o los ponderados (para el indicador seleccionado) con respecto a
                            la Lista Nominal, por Distrito y por rangos."), #DIANA
                    width = 12),
                tags$hr(),
                box(tags$h1(span("Distritos por Estado, según rango y año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"), #DIANA
                box(box(width = 2, height = param$h_mapas),
                    box(DT::dataTableOutput("rangos_dtos"), width = 8),
                    box(width = 2, height = param$h_mapas), width = 12),
        ), # Fin de tab_nac
        #Inicia pestaña Estado ==========================================
        tabItem("tab_edo",
                box(tags$h1(span("Padrón Electoral y Lista Nominal por Estado, año - mes"), 
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(fluidRow(
                  actionButton("btn_1_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 12), #Boton 1
                br(),
                fluidRow(
                  box(tags$h2(strong(textOutput('text_graf_cuad_PD_LN_edo'))), width = 12),
                  box(plotlyOutput("graf_lin_PL_edo", height = param$h_graficas),width = 8),
                  box(DT::dataTableOutput("PL_edo_mes", height = param$h_graficas), width = 4),
                  tags$h3("Las gráficas se construyeron por mes, desde 2008 hasta 2025, para observar
                        la evolución del PE y la LN en ese periodo. Los valles (caídas) de las gráficas 
                        significan las bajas de credencializados por pérdida de vigencia. Nótese que
                        a principios de 2011 y hasta mediados de 2014 se observa una marcada diferencia
                        entre el PE y la LN debido a que, por un proyecto, se dieron de baja de la LN a 
                        los ciudadanos cuyas credenciales perdieron vigencia, pero no se hizo en el PE.")), # DIANA
                box(tags$h1(span("Información de movimientos por Distrito y Estado"),
                            style = "font-weight: bold"),
                    width = 12,  background = "light-blue"),
                fluidPage(
                  tags$h2(strong(textOutput('text_cuad_x_tram_edo'))),
                  fluidRow(
                    actionButton("btn_2_p2", "Notas", icon = icon("sticky-note"), 
                                 class = "light-blue-button")), #Boton 2     
                  box(DT::dataTableOutput("tram_edo_año"), width = 12)),
                box(tags$h3("En el seleccionador de la izquierda se podrán elegir los valores absolutos
                            o ponderados del indicador, y abajo se tiene la opción del tipo de Trámite a
                            visualizar"), width = 12 ),
                box(tags$h1(span("Trámite o indicador seleccionado y movimientos exitosos, 2008 - 2025"), # Fig. 4
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                fluidRow(
                  actionButton("btn_3_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 3 
                box(plotlyOutput("tipo_tram_edo_año", height = param$h_graficas), width = 12),
                
                tags$h2(strong(textOutput('text_graf_ind_tram_edo'))),
                box(tags$h1(span("Trámite o indicador en el año seleccionado, por Distrito"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                tags$div(
                  fluidRow(
                    actionButton("btn_4_p2", "Notas", icon = icon("sticky-note"), 
                                 class = "light-blue-button")), #Boton 4
                  box(plotlyOutput("tipo_mov_edo_año", height = param$h_graficas), width = 12),),
                tags$hr(), 
                box(tags$h1(span("Mapa del Estado y evolución del trámite o indicador, seleccionados "),
                            style = "font-weight: bold"), width = 12, background = "light-blue"),
                box(fluidRow(
                  actionButton("btn_5_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 5
                box(fluidRow(
                  actionButton("btn_6_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")       ), width = 6), # Boton 6
                fluidRow(box(width = 6, height = 800, uiOutput("map_or_message_edo_1")),
                         box(plotlyOutput("tipo_mov_mes_edo", height = 800), width = 6),
                         tags$hr(), # Esto crea un separador horizontal
                         box(tags$h3("En este mapa se pueden apreciar los valores absolutos (para el tipo de trámite
                        seleccionado) o los ponderados (para la tasa elegida) con respecto a la Lista
                        Nominal por Estado y por rangos."), 
                             width = 12)),
                box(tags$h1(span("Los 3 Distritos con la mayor y menor puntuación del trámite o 
                                 indicador por Estado, durante el año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(DT::dataTableOutput("top_edo_año_mas"), width = 6),
                box(DT::dataTableOutput("top_edo_año_menos"), width = 6),
                tags$hr(),
                box(tags$h1(span("Diagrama de caja y mapa del número de Distritos según la 
                                              relación del trámite o indicador entre la Lista Nominal, 
                                              durante el año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(tags$h3("En el diagrama de caja se puede visualizar el valor del trámite
                                        o el porcentaje del indicador de losDistritos del Estado seleccionado 
                                        con respecto al total de Distritos a nivel Nacional"), width = 12),
                box(fluidRow(
                  actionButton("btn_7_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 7
                box(fluidRow(
                  actionButton("btn_9_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 9
                box(plotlyOutput("caja_edo", height = 800), width = 6),
                fluidRow( box(width = 6, height = 800, uiOutput("map_or_message_edo_2"))),
                box(tags$h1(span("Distritos por Estado, según rango y año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(box(width = 2, height = param$h_mapas),
                    box(DT::dataTableOutput("rangos_dtos_edo"), width = 8),
                    box(width = 2, height = param$h_mapas), width = 12), 
                tags$hr(),
                box(fluidRow(
                  actionButton("btn_8_p2", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), width = 6), # Boton 8
                tags$hr(),
                box(plotlyOutput("hist_edo", height = param$h_graficas),width = 12), 
        ), # Fin de tab_edo
        #Inicia pestaña Distrito    ============================================
        tabItem("tab_dto",
                box(tags$h1(span("Padrón Electoral y Lista Nominal por Distrito seleccionado, año - mes"), 
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                fluidRow(
                  actionButton("btn_1_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 1
                tags$h2(strong(textOutput('text_graf_cuad_PD_ln_dto'))),
                box(plotlyOutput("graf_lin_PL_dto", height = param$h_graficas),width = 8),
                box(DT::dataTableOutput("PL_dto_mes", height = param$h_graficas), width = 4),
                tags$h3("Las gráficas se construyeron por mes, desde 2008 hasta 2025, para observar
                        la evolución del PE y la LN en ese periodo. Los valles (caídas) de las gráficas 
                        significan las bajas de credencializados por pérdida de vigencia. Nótese que
                        a principios de 2011 y hasta mediados de 2014 se observa una marcada diferencia
                        entre el PE y la LN debido a que, por un proyecto, se dieron de baja de la LN a 
                        los ciudadanos cuyas credenciales perdieron vigencia, pero no se hizo en el PE."), # DIANA
                tags$div(
                  box(tags$h1(span("Información de movimientos por Distrito y Estado seleccionados"),
                              style = "font-weight: bold"),
                      width = 12,  background = "light-blue"), 
                  fluidRow(
                    actionButton("btn_2_p3", "Notas", icon = icon("sticky-note"), 
                                 class = "light-blue-button")), #Boton 2             
                  tags$h2(strong(textOutput('text_cuad_x_tram_dto'))), 
                  box(DT::dataTableOutput("tram_dto_año"), width = 12),
                  box(tags$h1(span(" Trámite o indicador y movimientos exitosos, 2008 - 2025"),
                              style = "font-weight: bold"),
                      width = 12, background = "light-blue"),),
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h3("En el seleccionador de la izquierda se podrán elegir
              los valores absolutos o ponderados del 
                          indicador, y abajo se tiene la opción del tipo de Trámite a visualizar"), width = 12 ),
                tags$hr(), # Esto crea un separador horizontal
                fluidRow(
                  actionButton("btn_3_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 3 
                tags$hr(), # Esto crea un separador horizontal
                box(plotlyOutput("tipo_tram_dto_año", height = param$h_graficas), width = 12),
                tags$h2(strong(textOutput('text_graf_ind_tram_dto'))), #27/08/2024
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h1(span("Trámite o indicador en el año seleccionado, según Distrito elegido"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                fluidRow(
                  actionButton("btn_4_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")), #Boton 4
                tags$hr(), # Esto crea un separador horizontal
                box(plotlyOutput("tipo_mov_dto_año", height = param$h_graficas), width = 12), 
                tags$h2(strong(textOutput('text_graf_ind_tram_dto'))), #27/08/2024 
                box(tags$h1(span("Mapa y gráfica del trámite o indicador, en el año seleccionado."),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                tags$hr(), # Esto crea un separador horizontal
                box(tags$h3("En este mapa se pueden apreciar los valores absolutos (para el tipo de trámite
                        seleccionado) o los ponderados (para la tasa elegida) con respecto a la Lista 
                        Nominal por Distrito y por rangos."), 
                    width = 6, height = 110),
                box(tags$h1(span("Gráfica por tipo de movimiento o indicador y año seleccionado, según mes"),
                            style = "font-weight: bold"), height = 110,
                    width = 6, background = "light-blue"),
                tags$hr(),
                box(fluidRow(
                  actionButton("btn_5_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")),width = 6), # Boton 5
                box(fluidRow(
                  actionButton("btn_6_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")),width = 6), # Boton 6
                box(fluidRow(uiOutput("map_or_message_dto_1")), width = 6, height = param$h_mapas),
                box(plotlyOutput("tipo_mov_mes_dto", height = param$h_mapas), width = 6),
                tags$hr(),
                box(tags$h1(span("Diagrama de caja e histograma del número de Distritos según la relación del
                                 trámite o indicador entre la Lista Nominal, durante el año seleccionado"),
                            style = "font-weight: bold"),
                    width = 12, background = "light-blue"),
                box(tags$h3("En las gráficas se puede visualizar el valor del trámite o el porcentaje del indicador
                            del Distrito seleccionado, con respecto al total de Distritos a nivel Nacional"), width = 12),
                box(fluidRow(
                  actionButton("btn_7_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")),width = 6), # Boton 7
                box(fluidRow(
                  actionButton("btn_8_p3", "Notas", icon = icon("sticky-note"), 
                               class = "light-blue-button")),width = 6), # Boton 8
                box(plotlyOutput("caja_dto", height = param$h_graficas), width = 6),
                box(plotlyOutput("hist_dto", height = param$h_graficas),width = 6), 
                tags$h2(strong(textOutput('text_graf_ind_caja_hist_dto'))), #27/08/2024
        ), # Fin de tab_dto    ===================================================
        tabItem("tab_acerca",
                tags$h1(span("Acerca de", style = "font-weight: bold")),#DIANA
                tags$h2(span("Contacto", style = "font-weight: bold")),
                tags$h3("Este tablero de información es producto del esfuerzo y dedicación 
                        del equipo que colabora en la Jefatura de Análisis Estadístico y 
                        Pronósticos, bajo la supervisión de la Subdirección de Análisis 
                        Estadístico y Demográfico. y la Dirección de Estadística."),
                tags$h3("Para cualquier duda o aclaración puedes contactar con:"),
                tags$div(
                  tags$ul(
                    tags$h3("- Lic. José Alfredo Arana Millán: ", tags$a(href = "mailto: alfredo.arana@ine.mx", "alfredo.arana@ine.mx")),
                    tags$h3("- Lic. Manuel Francisco Moreno González: ", tags$a(href = "mailto: manuel.moreno@ine.mx", "manuel.moreno@ine.mx")),
                    tags$h3("- Mtra. Diana Silvia Carvajal Rabiella: ", tags$a(href = "mailto: diana.carvajal@ine.mx", "diana.carvajal@ine.mx")),
                    tags$h3("- C. Othón Reyes Tena: ",tags$a(href="mailto: othon.reyes@ine.mx", "othon.reyes@ine.mx")),
                    tags$h3("- Act. Laura Nora Rodriguez Pimentel: ",tags$a(href="mailto: laura.rodriguezp@ine.mx", "laura.rodriguezp@ine.mx")),
                    tags$h3("- Mtro. Luis Alberto Degante Mendez: ", tags$a(href = "mailto: alberto.degante@ine.mx", "alberto.degante@ine.mx")),
                    tags$h3("- Mtro. Ignacio Navarro Juárez: ", tags$a(href = "mailto: ignacio.navarro@ine.mx", "ignacio.navarro@ine.mx"))
                  )),
                br(),
                tags$div(
                  tags$ul(
                    tags$h4("•	Versión 1.2"),
                    tags$h4("•	Última actualización: Septiembre 2025"),
                    br(),
                    tags$hr(),
                    # Agrega un línea animada como separador de sección
                    tags$style("@keyframes gradientMove { 
                0% { background-position: 0% 50%; } 
                100% { background-position: 100% 50%; }} 
                .animated-separator { 
                border: none; 
                height: 20px; 
                background: linear-gradient(to right, #FFEB3B, #2196F3, #E91E63); 
                background-size: 200% 200%; 
                animation: gradientMove 3s linear infinite; 
                margin: 20px 0; 
                border-radius: 4px;}"),
                    tags$hr(class = "animated-separator"),
                    tags$hr(),
                    tags$h2(span("Buzón de Quejas y Sugerencias", style = "font-weight: bold")),
                    tags$h3("Para agregar una queja o sugerencia hacer click sobre el código QR ó escanearlo. 
                            El enlace abrirá un formato en Forms de Office, que le permitirá expresar sus observaciones."),
                    div(
                      style = "text-align: center;",   # centrado
                      tags$a(
                        href = "https://forms.office.com/r/xBEHbz3u7z", target = "_blank",
                        tags$img(src = img64_buzon, height = "300px",
                                 style = "border:2px solid #ddd; border-radius:10px;")))
                  )),
                br()
        )# Fin acerca
      ), #Fin tabItems
      # Spinner personalizado con imagen en Base64
      div(id = "custom-spinner",
          img(src = img_src)  # Usar la imagen convertida a Base64
      ) # Fin de Spinner personalizado
    )#Fin dashboardBody
  )#Fin dashboardPage // ui
)#Fin de tagList


#Servidor ----000000000000000000000000000000000000000000000000
server <- function(input,output, session){
  # Ocultar el spinner y mensaje al inicio
  shinyjs::hide("custom-spinner")
  # Función para mostrar el spinner y mensaje
  show_spinner <- function() { #'
    shinyjs::show("custom-spinner")
  }
  # Función para ocultar el spinner y mensaje con retraso manual
  hide_spinner_with_delay <- function(delay_time = 2000) {  #' delay_time en milisegundos
    shinyjs::delay(delay_time, hide("custom-spinner"))
  }
  
  # Prepara los textos de los botones de NOTAS
  eventos <- list(
    "btn_1_p1" = "btn_1", "btn_1_p2" = "btn_1", "btn_1_p3" = "btn_1",
    "btn_2_p1" = "btn_2", "btn_2_p2" = "btn_2", "btn_2_p3" = "btn_2",
    "btn_3_p1" = "btn_3", "btn_3_p2" = "btn_3", "btn_3_p3" = "btn_3",
    "btn_4_p1" = "btn_4", "btn_4_p2" = "btn_4", "btn_4_p3" = "btn_4",
    "btn_5_p1" = "btn_5", "btn_5_p2" = "btn_5", "btn_5_p3" = "btn_5",
    "btn_6_p1" = "btn_6", "btn_6_p2" = "btn_6", "btn_6_p3" = "btn_6",
    "btn_7_p1" = "btn_7", "btn_7_p2" = "btn_7", "btn_7_p3" = "btn_7",
    "btn_8_p1" = "btn_8", "btn_8_p2" = "btn_8", "btn_8_p3" = "btn_8",
    "btn_9_p1" = "btn_9", "btn_9_p2" = "btn_9", "btn_9_p3" = "btn_9"
  )
  
  # Crear eventos para cada botón en cada pestaña
  lapply(names(eventos), function(id) { #'
    observeEvent(input[[id]], {
      showModal(modalDialog(title = paste("Notas", substr(eventos[[id]], 5, 5)),
                            botones[[eventos[[id]]]],
                            footer = modalButton("Cerrar")))
    })
  })
  
  ################### NACIONAL ###################
  output$text_graf_cuad_PD_LN <- renderText({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    Texto1 <- paste("Nacional",": Gráfica y cuadro del Padrón Electoral y Lista Nominal por mes, 2000 -",
                    max(param$años))
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    Texto1
  })
  
  # Gráfica de lineas de Padrón Electoral y Lista Nominal Nacional Año-Mes. Fig. 1
  output$graf_lin_PL_nac <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    
    # Se obtienen los nombres de los cortes
    nombres_col <- colnames(pd_edo)[-c(1:2)]
    
    # Se obtienen los totales nacionales de Padron y Lista
    pd_tot_nac <- colSums (pd_edo[ , 3:length(pd_edo)])
    ln_tot_nac <- colSums (ln_edo[ , 3:length(ln_edo)])
    
    pl_tot_nac <- rbind(Fecha = nombres_col,
                        Padrón = pd_tot_nac, 
                        Lista = ln_tot_nac) %>% 
      t() %>% 
      as.data.frame() %>% 
      mutate(Fecha = paste0("20",substr(Fecha, 4,9))) %>% 
      mutate(Fecha = as.Date(Fecha, format = "%Y%m%d"))
    
    pl_tot_nac <- pl_tot_nac %>% 
      mutate(Padrón = as.numeric(Padrón),
             Lista = as.numeric(Lista))
    
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # grafico de PADRON y LISTA Nacional por mes
    plot_ly(pl_tot_nac, x = ~Fecha, y = ~Padrón, 
            type = 'scatter', mode = 'lines+markers',
            textposition = 'top center',
            line = list(color = 'darkmagenta'), name = 'Padrón Electoral')  %>% 
      add_trace(y = ~Lista, textposition = 'top center', line = list(color = 'deeppink'), name = 'Lista Nominal')  %>% 
      layout(title = "",
             xaxis = list(title = "Mes", tickmode = "auto",          # Establece el modo automático para las marcas
                          nticks = 84,                # Número de marcas deseado
                          tickformat = "%b-%Y",       # Formato de las marcas (abreviatura del mes y año)
                          tickangle = -90),
             yaxis = list(title = "Empadronados", tickformat = '.2s'),
             legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom")) %>% #' Leyenda ABAJO
      # legend = list(orientation = "h", x = 0.5, y = 1.2, xanchor = "center")) %>% #' Leyenda ARRIBA
      config(locale = "es")
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  # Cuadro de Padrón y lista Nacional año-mes. Fig. 2
  output$PL_nac_mes <- DT::renderDataTable({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    # Se obtienen los nombres de los cortes
    nombres_col <- colnames(pd_edo)[-c(1:2)]
    
    # Se obtienen los totales nacionales de Padron y Lista
    pd_tot_nac <- colSums (pd_edo[ , 3:length(pd_edo)])
    ln_tot_nac <- colSums (ln_edo[ , 3:length(ln_edo)])
    
    cuad_pl_tot_nac <- rbind(Fecha = nombres_col,
                             Padrón = pd_tot_nac, 
                             Lista = ln_tot_nac) %>% 
      t() %>% 
      as.data.frame() %>% 
      mutate(Fecha = paste0("20",substr(Fecha, 4,9))) %>% 
      mutate(Fecha = as.Date(Fecha, format = "%Y%m%d"),
             Padrón = prettyNum(as.numeric(Padrón), big.mark = ","),
             Lista = prettyNum(as.numeric(Lista), big.mark = ","))
    
    rownames(cuad_pl_tot_nac) <- NULL
    
    # Se genera la tabla
    n_col <- dim(cuad_pl_tot_nac)[2] - 1
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    DT::datatable(data = cuad_pl_tot_nac,
                  extensions = 'Buttons',
                  options = list(columnDefs = list(list(className = "dt-center",
                                                        targets = 1:n_col)),
                                 language = param$idioma_tabla,
                                 dom = 'Bfrtip',
                                 buttons = list(
                                   list(extend = "csv", 
                                        text = "Exportar archivo en CSV", 
                                        charset = "utf-8",
                                        bom = T,
                                        title = "Padron_Lista_Nac")), 
                                 pageLength = 15),
                  rownames = FALSE)
  }, server = F)# server = F permite importar toda la información 
  
  gc() # Libera memoria después de la generación de la figura
  
  # Texto Gráfica y cuadro de Padrón y Lista por mes
  output$text_cuad_x_tram <- renderText({
    paste("Cuadro con el tipo de movimientos por Estado para ",
          input$años)
  })
  
  # Cuadro con Información de movimientos por estado, asi como el nacional. Fig. 3
  output$tram_nac_año <- DT::renderDataTable({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo
    
    año_sele <- input$años
    
    tram_nac_x_año <- mov_exit_dto %>% 
      select(-all_of(c("AAAA_MM", "distrito"))) %>% 
      group_by(AAAA, estado) %>% 
      dplyr::summarise(across(c(inscrip, camdom, correccion, reposicion, reincorpo,
                                reemplazo, tod_mov, saldoest, sdo_dto_inm, sdo_dto_emi,
                                intra_des, inter_des), 
                              ~ sum(.x, na.rm = TRUE)),
                       .groups = "drop") %>% 
      filter(AAAA %in% año_sele, estado != 0)
    
    #  se agregan los nombres de los estado
    tram_nac_x_año$Estado <- param$Edos
    
    # Se seleccionan las columnas con los movimientos
    tram_nac_x_año <- tram_nac_x_año %>%
      ungroup() %>% 
      select(all_of(c("Estado", "tod_mov", "inscrip", "camdom", "correccion",
                      "reposicion", "reincorpo", "reemplazo", "saldoest", 
                      "intra_des", "inter_des", "sdo_dto_emi", "sdo_dto_inm")))
    
    r_tram <- c("EUM",colSums(tram_nac_x_año[,2:dim(tram_nac_x_año)[2]], na.rm = T))
    tram_nac_x_año <- rbind(r_tram,tram_nac_x_año)
    
    tram_nac_x_año <- tram_nac_x_año %>% 
      mutate("Total de movimientos" = prettyNum(tod_mov, big.mark = ","),
             "Inscripciones" = prettyNum(inscrip, big.mark = ","),
             "Cambios de domicilio" = prettyNum(camdom, big.mark = ","),
             "Correcciones" = prettyNum(correccion, big.mark = ","),
             "Reposiciones" = prettyNum(reposicion, big.mark = ","),
             "Reincorporaciones" = prettyNum(reincorpo, big.mark = ","),
             "Reemplazos" = prettyNum(reemplazo, big.mark = ","),
             "Saldo Neto Migratorio" = prettyNum(saldoest, big.mark = ","),
             "Inmigrantes" = prettyNum(sdo_dto_inm, big.mark = ","),
             "Emigrantes" = prettyNum(sdo_dto_emi, big.mark = ","),
             "Intra" = prettyNum(intra_des, big.mark = ","),
             "Inter" = prettyNum(inter_des, big.mark = ",")) %>% 
      select(-all_of(c(2:13))) %>% 
      as.data.frame()
    
    n_col <- dim(tram_nac_x_año)[2] - 1
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    DT::datatable(data = tram_nac_x_año,
                  extensions = 'Buttons',
                  options = list(
                    pageLength = 17,
                    columnDefs = list(
                      list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda
                      list(className = "dt-center", targets = 1:n_col),  # Otras columnas centradas
                      list(targets = 9, visible = TRUE, width = "auto", className = "border-right")  # Línea divisoria entre columna 9 y 10
                    ),
                    language = param$idioma_tabla,
                    dom = 'Bfrtip',
                    buttons = list(
                      list(extend = "csv", 
                           text = "Exportar archivo en CSV", 
                           charset = "utf-8",
                           bom = TRUE,
                           title = paste0("Mov_exit_año_", año_sele))),
                    lengthMenu = nrow(tram_nac_x_año)
                  ),
                  rownames = FALSE
    ) %>%
      DT::formatStyle(
        columns = 8,
        `border-right` = "4px solid black"
      )
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  #' ============
  # Gráfica de barras del tipo de trámite seleccionado. Fig. 4
  output$tipo_tram_año <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    
    # Se elige el tipo de trámite
    tram <- input$tipo_tram_nac
    año_sele <- as.numeric(input$años)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    
    if(tram == "Saldo Neto Migratorio"){
      tram_tip_año <- mov_exit_dto
    }else{
      tram_tip_año <- mov_exit_dto 
    }
    
    tram_tip_año <- tram_tip_año %>%
      group_by(AAAA) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # Se calculan los totales
    todo_mov <- c(tram_tip_año$`Total de movimientos`)
    
    tot_tram <- cbind(tram_tip_año, todo_mov) %>% 
      as.data.frame()
    
    # Información de la lista nominal a nivel nacional
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col2 <- paste0("20",substr(nombres_col, 4,7))
    
    ln_tram <- padron_o_lista %>% 
      select(-all_of("ESTADO")) %>% 
      group_by(PD_LN) %>% 
      dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    
    colnames(ln_tram) <- c("PD_LN",nombres_col2)
    
    ln_tram <- reshape2::melt(ln_tram, id.vars = "PD_LN")
    
    ln_tram$variable <- as.numeric(as.character(ln_tram$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_tram %>%
      select(all_of("variable")) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(all_of(c("Año", "Mes"))) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))))
    
    ln_tram <- meses_años %>% 
      left_join(ln_tram, by = c("año_mes" = "variable"))
    
    ln_tram <- ln_tram %>% 
      select(all_of(c(LN = "value")))
    
    tot_tram <- cbind(tot_tram, ln_tram)
    
    sup_nac <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie))
    
    sup_nac <- as.numeric(rep(sup_nac$Superficie,length(param$años))) %>% 
      as.data.frame()
    
    colnames(sup_nac) <- c("Superficie")
    
    # Se une el dataframe con la superficie Nacional
    tot_tram <- cbind(tot_tram, sup_nac)
    
    tot_tram <- tot_tram %>% 
      mutate("Densidad electoral" = round((LN/Superficie),2),
             "Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(tot_tram) <- c("AAAA", "Inscripciones", "Cambios de domicilio", 
                            "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                            "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                            "Emigrantes", "saldodtal", "Intra",
                            "Inter", "todo_mov", "LN", "Superficie", "Densidad electoral", 
                            "Tasa de Atracción-Expulsión", "Tasa de Empadronamiento por Inscripción",
                            "Tasa de Actualización por Inmigración", 
                            "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio", 
                            "Tasa de reposición de la CPV",
                            "Tasa de corrección de datos en CPV", 
                            "Tasa de reemplazo de la CPV","SNM ponderado")
    
    selec <- tot_tram  %>% 
      select(all_of(c(Tram_sele = tram,
                      tod_mov = "Total de movimientos")))
    
    tot_tram <- cbind(tot_tram, selec)
    
    #Se define el vector con los colores de las barras
    ind_año <- which(año_sele == param$años)
    colores <- rep(param_graficas$morado, length(param$num_edos))
    colores[ind_año] <- param_graficas$azulCielo #Campaña elegida: azul
    
    colores_años <- rep('darkmagenta', length(tot_tram$AAAA))  # Por defecto todos los años en gris
    colores_años[tot_tram$AAAA == año_sele] <- param_graficas$azulCielo  # Año seleccionado en azul
    
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # Ajustar el código para que se utilicen los colores personalizados
    if(any(which(tram == param$tipo_tram_nac) == 1 | which(tram == param$tipo_tram_nac) == 8)){
      plot_ly(tot_tram, x = ~AAAA, y = ~Tram_sele,
              type = 'bar',
              marker = list(color = ifelse(tot_tram$Tram_sele >= 0, 
                                           colores_años, '#FA0751'),   #ifelse(tot_tram$Tram_sele >= 0, 'darkmagenta', '#FA0751'), 
                            name = 'Total de movimientos'))  %>% 
        layout(title = "",
               xaxis = list(title = "Año", tickvals = tot_tram$AAAA, 
                            ticktext = tot_tram$AAAA ),
               yaxis = list(title = tram),
               barmode = 'overlay') %>%
        config(locale = "es")
    }else{
      if(any(which(tram == param$tipo_tram_nac) >= 2 & which(tram == param$tipo_tram_nac) <= 10)){
        # Se corrige esta parte del código 10-nov-2025
        # plot_ly(tot_tram, x = ~AAAA, y = ~tod_mov,
        #         type = 'bar',
        #         line = list(color = colores_años), name = 'Total de movimientos')  %>%
        #   add_trace(y = ~Tram_sele, name = tram,
        #             marker = list(color = colores_años)) %>%  # Colores definidos para cada año
        #   layout(title = "",
        #          xaxis = list(title = "Año", tickvals = tot_tram$AAAA, ticktext = tot_tram$AAAA ),
        #          yaxis = list(title = tram),
        #          barmode = 'overlay') %>%
        #   config(locale = "es")
        
        plot_ly(data = tot_tram, x = ~AAAA, y = ~tod_mov,
                type = 'bar',
                marker = list(color = colores_años),  # ✅ corregido
                name = 'Total de movimientos') %>% 
          add_trace(y = ~Tram_sele, 
                    name = tram, 
                    marker = list(color = colores_años)) %>%  # colores definidos para cada año
          layout(title = "",
                 xaxis = list(title = "Año", tickvals = tot_tram$AAAA, ticktext = tot_tram$AAAA),
                 yaxis = list(title = tram),
                 barmode = 'overlay') %>%
          config(locale = "es")
        
      }else{
        plot_ly(tot_tram, x = ~AAAA, y = ~Tram_sele,
                type = 'bar',
                marker = list(color = ifelse(tot_tram$Tram_sele >= 0, 
                                             colores_años, '#FA0751'), 
                              name = 'Total de movimientos'))  %>% 
          layout(title = "",
                 xaxis = list(title = "Año", tickvals = tot_tram$AAAA, 
                              ticktext = tot_tram$AAAA ),
                 yaxis = list(title = tram),
                 barmode = 'overlay') %>%
          config(locale = "es")
      }
    }
  })
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_tram <- renderText({   
    mov_sele <- input$tipo_tram_nac
    
    if(which(mov_sele == param$tipo_tram_nac) == 1){
      paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), "; 
      donde se muestra el ", mov_sele,  ", en cada año.") # cuando se elige un trámite
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 1)){
        paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), "; 
      se hace la comparación de total de trámites (movimientos exitosos) 
      con el total de ", mov_sele,  ", en cada año.") # cuando se elige un trámite
        
      } else{
        paste0("La gráfica muestra el porcentaje de ", mov_sele, " por año, 
      desde 2008 hasta ", max(param$años), ".") #cuando se elige un indicador
      }
    }
  }) 
  
  # Gráfica de barras por estado, del movimiento seleccionado por año. Fig. 5
  output$tipo_mov_año <- renderPlotly({
    # Se selecciona año y tipo de movimiento
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    
    movs_año_tipo <- mov_exit_edo %>% 
      filter(AAAA %in% año_sele,
             estado != 0) %>% 
      group_by(AAAA, estado) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la 
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO != 0 & ESTADO <= 32) %>% 
      ungroup()
    
    colnames(ln_año_sele) <- c("ESTADO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "ESTADO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("ESTADO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("estado" = "ESTADO"))
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of(c("Cve_edo", "Superficie"))) %>% 
      group_by(Cve_edo) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() %>% 
      select(all_of(c("Cve_edo", "Superficie")))
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- left_join(movs_año_tipo, sup_edo, by = c("estado" = "Cve_edo"))
    
    movs_año_tipo <- movs_año_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c(Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- cbind(movs_año_tipo, selec)
    
    # Se agrega la abreviatura del estado
    movs_año_tipo <- data.frame(movs_año_tipo, nom_Abrev = param$abrv_Edos,
                                stringsAsFactors = F)
    
    Med <- mean(movs_año_tipo$Tram_sele)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      # Se ordenan la variables de acuerdo al valor del tramite o indicador
      movs_año_tipo$nom_Abrev <- factor(movs_año_tipo$nom_Abrev, 
                                        levels = movs_año_tipo$nom_Abrev[order(movs_año_tipo$Tram_sele,
                                                                               decreasing = F)])
      plot_ly(movs_año_tipo, x = ~nom_Abrev, y = ~Tram_sele,
              type = 'bar',
              name = mov_sele,
              marker = list(color = ifelse(movs_año_tipo$Tram_sele >= 0, 'darkmagenta', '#FA0751')
              )) %>%
        add_trace(x = ~nom_Abrev, y = rep(Med, length(movs_año_tipo$nom_Abrev)), 
                  type = 'scatter', 
                  mode = 'lines+markers',              # Solo líneas, sin marcadores
                  line = list( color = 'black', width = 2), # Línea continua
                  name = 'Media',
                  marker = list(size = 0)) %>%
        layout(title = "",
               xaxis = list(title = "Estado"),
               yaxis = list(title = mov_sele),
               legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
               barmode = 'overlay') %>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_tram_nac <- renderText({
    mov_sele <- input$tipo_tram_nac
    
    if(which(mov_sele == param$tipo_tram_nac) <= 10){
      "La gráfica se construyó con el número total del trámite seleccionado
        durante el año elegido, para cada Estado"# cuando se elige un trámite  
    } else{
      "La gráfica muestra el porcentaje del indicador seleccionado por Estado, durante 
          el año elegido" #cuando se elige un indicador
    }
  })
  
  # Texto del Mapa con el tipo de trámite y año seleccionado.
  output$map_or_message_nac_1 <- renderUI({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Si no hay datos, muestra un mensaje
      tags$div(
        style = "display: flex; justify-content: center; align-items: center; height: 100%; font-size: 30px; color: red;",
        "Las Reincorporaciones se implementan a partir de 2015"
      )
    } else {
      # Si hay datos, muestra el mapa
      leafletOutput("map1_nac", height = param$h_mapas)
    }
  })
  
  # Mapa con el tipo de trámite y año seleccionado. Fig. 6
  output$map1_nac <- renderLeaflet({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    mov_sele <- input$tipo_tram_nac
    año_sele <- as.numeric(input$años)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      año_sele <- as.numeric(input$años)
    }else{
      año_sele <- as.numeric(input$años)
    }
    
    movs_año_tipo <- mov_exit_edo %>% 
      filter(AAAA %in% año_sele,
             estado != 0) %>% 
      group_by(AAAA, estado) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la 
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO != 0 & ESTADO <= 32) %>% 
      ungroup()
    
    colnames(ln_año_sele) <- c("Entidad",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "Entidad")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("Entidad", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("estado" = "Entidad"))
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of(c("Cve_edo", "Superficie"))) %>% 
      group_by(Cve_edo) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() %>% 
      select(all_of("Superficie"))
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- cbind(movs_año_tipo, sup_edo)
    
    movs_año_tipo <- movs_año_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c(Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- cbind(movs_año_tipo, selec)
    
    # Se agrega el nombre del estado
    movs_año_tipo <- data.frame(movs_año_tipo, Estado = param$Edos,
                                stringsAsFactors = F)
    
    # Agregamos el shape
    num_año_el <- which(año_sele == param$años)
    
    if (num_año_el <= 15) { # La condición debe devolver TRUE o FALSE
      EDOS <- EDOS_2020
    } else {
      EDOS <- EDOS_2023
    } 
    
    #Se transforman los datos para tener la proyección adecuada
    Edo_INE_4326 <- EDOS %>% st_transform(4326)
    
    Edo_INE_4326 <- ms_simplify(Edo_INE_4326, keep = 1) # keep reduce el número de vértices
    
    #Se relacionan las tablas con el SNM y el shape
    Edo_INE_4326 <- Edo_INE_4326 %>% 
      left_join(movs_año_tipo, by = c("ENTIDAD" = "estado"))
    
    #' #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' #' min y máx del tramite
    valores <- seq(min(Edo_INE_4326$Tram_sele), 
                   max(Edo_INE_4326$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = Edo_INE_4326$Tram_sele)
    
    prom <- mean(Edo_INE_4326$Tram_sele)
    desv_std <- sd(Edo_INE_4326$Tram_sele)
    minimo <- min(Edo_INE_4326$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      Edo_INE_4326 <- Edo_INE_4326 %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - desv_std, 0) ~ "Muy bajo",
            Tram_sele > round(prom - desv_std, 0) & Tram_sele <= round(prom - 0.5 * desv_std, 0) ~ "Bajo",
            Tram_sele > round(prom - 0.5 * desv_std, 0) & Tram_sele <= round(prom + 0.5 * desv_std, 0) ~ "Medio",
            Tram_sele > round(prom + 0.5 * desv_std, 0) & Tram_sele <= round(prom + desv_std, 0) ~ "Alto",
            Tram_sele > round(prom + desv_std, 0) ~ "Muy alto"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripcion usando mutate y case_when
        Edo_INE_4326 <- Edo_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - (minimo * 2) ~ "Muy bajo",
              Tram_sele > prom - (minimo * 2) & Tram_sele <= prom - minimo ~ "Bajo",
              Tram_sele > prom - minimo & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (desv_std * 2) ~ "Alto",
              Tram_sele > prom + (desv_std * 2) ~ "Muy alto"
            )
          )
      }else{
        Edo_INE_4326 <- Edo_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 2 * desv_std ~ "Muy bajo",
              Tram_sele > prom - 2 * desv_std & Tram_sele <= prom - desv_std ~ "Bajo",
              Tram_sele > prom - desv_std & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + 2 * desv_std ~ "Alto",
              Tram_sele > prom + 2 * desv_std ~ "Muy alto"
            )
          )
      }
    }
    
    # Etiquetas 
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = FALSE),")", " ", "Muy bajo"), 
                  paste0("(", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = FALSE)," - ",  prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = FALSE),")", " ", "Bajo"), 
                  paste0("(", prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = FALSE)," - ", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = FALSE),")", " ", "Medio"), 
                  paste0("(", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = FALSE)," - ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = FALSE),")", " ", "Alto"), 
                  paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = FALSE),")", " ", "Muy alto"))
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10  & param$tipo_tram_nac != 8)){
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = FALSE),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = FALSE)," - ",   prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = FALSE),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = FALSE)," - ",  prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = FALSE),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = FALSE)," - ",  prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = FALSE),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = FALSE),")", " ", "Muy alto"))
      }else{
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = FALSE),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = FALSE)," - ",  prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = FALSE),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = FALSE)," - ", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = FALSE),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = FALSE)," - ", prettyNum(round(prom + (desv_std * 2), 2), big.mark = ",", scientific = FALSE),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 2), big.mark = ",", scientific = FALSE), ")", " Muy alto"))
      }
    }
    
    # Se generan las capas de los rangos 
    gpo1 <- Edo_INE_4326 %>% filter(rango %in% "Muy bajo")
    gpo2 <- Edo_INE_4326 %>% filter(rango %in% "Bajo")
    gpo3 <- Edo_INE_4326 %>% filter(rango %in% "Medio")
    gpo4 <- Edo_INE_4326 %>% filter(rango %in% "Alto")
    gpo5 <- Edo_INE_4326 %>% filter(rango %in% "Muy alto")
    
    # Agrupar los dataframes en una lista
    grupos_sf <- list(gpo1, gpo2, gpo3, gpo4, gpo5)
    
    # Definir los nombres de los grupos y los colores correspondientes
    nombres_grupos <- c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy alto")
    colores <- c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177")
    
    #Se definen las etiquetas con el nombre del Estado y el valor del Trámite
    eti_gpo1 <-sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                       gpo1$Estado, prettyNum(gpo1$Tram_sele, 
                                              big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo2 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo2$Estado, prettyNum(gpo2$Tram_sele, 
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo3 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo3$Estado, prettyNum(gpo3$Tram_sele,
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo4 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo4$Estado, prettyNum(gpo4$Tram_sele,
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo5 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo5$Estado, prettyNum(gpo5$Tram_sele, 
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    # Agrupar las etiquetas en una lista
    etiquetas <- list(eti_gpo1, eti_gpo2, eti_gpo3, eti_gpo4, eti_gpo5)
    
    # Crear el mapa Leaflet
    mapa <- leaflet() %>%
      addTiles() %>% 
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite",
                       options = providerTileOptions(opacity = 0.8))
    
    # Añadir los grupos al mapa, solo si tienen datos
    for (i in seq_along(grupos_sf)) {
      if (nrow(grupos_sf[[i]]) > 0) {  # Verificar si el grupo tiene registros
        mapa <- mapa %>%
          addPolygons(data = grupos_sf[[i]], 
                      weight = 2,
                      fillColor = colores[i], 
                      fillOpacity = input$slide_dec,
                      color = "purple", 
                      group = nombres_grupos[i],
                      label = etiquetas[[i]])
      }
    }
    
    # Filtrar los nombres de los grupos que realmente se añadieron al mapa
    grupos_con_datos <- nombres_grupos[sapply(grupos_sf, nrow) > 0]
    
    # Añadir control de capas
    mapa <- mapa %>%
      addLayersControl(baseGroups = c("Mapa", "Satélite"),
                       overlayGroups = grupos_con_datos, # Solo incluir grupos con datos
                       options = layersControlOptions(collapsed = FALSE) # Control expandido por defecto
      ) %>% 
      addLegend(pal = rangos,
                values = valores,
                opacity = 3,
                title = "Rangos:",
                position = "bottomleft",
                labFormat = function(type, cuts, p) {   #' Personaliza las etiquetas de la leyenda
                  labels
                })
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # Mostrar el mapa
    mapa
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Gráfica de Áreas por tipo de movimiento y año según mes. Fig. 7 =========
  output$tipo_mov_mes_nac <- renderPlotly({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_mes_x_tipo <- mov_exit_edo_año_mes %>%
      mutate(Año_Mes = paste0(AAAA_MM, "01"),
             Año = as.numeric(substr(Año_Mes, 1, 4)),
             Mes = as.numeric(substr(Año_Mes, 5,6))) %>% 
      mutate(Fecha = as.Date(Año_Mes, format = "%Y%m%d")) %>% 
      filter(Año %in% año_sele) %>% 
      group_by(Fecha) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of("PD_LN")) %>%
      filter(ESTADO <= 32,
             DISTRITO != 0) %>% 
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO", "ESTADO", "DISTRITO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("EDODTO", "ESTADO", "DISTRITO"))
    
    meses_años <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008 & Año <= 2024) %>% 
      select(Año, Mes) %>%
      distinct() %>%
      group_by(Año) %>%
      # Seleccionar el mes más cercano a junio (6) por año
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      mutate(Año_mes =paste0(Año, "0", Mes)) %>% 
      ungroup()
    
    dic_2024 <- data.frame(Año = 2025, Mes = 12, Año_mes = 202412)
    
    meses_años <- rbind(meses_años, dic_2024)
    
    ln_año_sele <- left_join(meses_años, ln_año_sele, by = c("Año_mes" = "variable"))
    
    if(año_sele == 2025){
      ln_año_sele <- ln_año_sele %>% 
        filter(Año_mes == 202412) %>% 
        select(all_of(c("value", "Mes")))
    }else{
      ln_año_sele <- ln_año_sele %>% 
        filter(Año == año_sele) %>% 
        select(all_of(c("value", "Mes")))
    }
    
    colnames(ln_año_sele) <- c("LN","Mes")
    
    ln_año_sele <- sum(ln_año_sele[ , 1])
    ln_año_sele <- rep(ln_año_sele, nrow(movs_mes_x_tipo)) %>% 
      as.data.frame()
    
    colnames(ln_año_sele) <- c("LN")
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, ln_año_sele)
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() %>% 
      select(all_of("Superficie"))
    
    sup_edo <- as.numeric(rep(sup_edo$Superficie,dim(movs_mes_x_tipo)[1])) %>% 
      as.data.frame()
    
    colnames(sup_edo) <- "Superficie"
    
    # Se unen los dataframes de movimientos y superficie
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, sup_edo)
    
    movs_mes_tipo <- movs_mes_x_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_mes_tipo) <- c("Fecha", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    # convierte la fecha a solo mes
    movs_mes_tipo <- movs_mes_tipo  %>% 
      dplyr::mutate(Meses = lubridate::month(Fecha, label = TRUE, abbr = FALSE))
    
    selec <- movs_mes_tipo  %>% 
      select(all_of(c(mov_sele = mov_sele, tod_mov = "Total de movimientos")))
    
    movs_mes_tipo <- cbind(movs_mes_tipo, selec)
    
    # Crear el dataframe con todos los meses
    todos_los_meses <- data.frame(Meses = param$meses)
    
    # Convertir a caracter ambas columnas para evitar problemas de unión
    movs_mes_tipo$Meses <- as.character(movs_mes_tipo$Meses)
    todos_los_meses$Meses <- as.character(todos_los_meses$Meses)
    
    # Unir y asegurarse de mantener el orden correcto
    movs_mes_tipo <- todos_los_meses %>%
      left_join(movs_mes_tipo, by = "Meses") %>%
      mutate(Meses = factor(Meses, levels = param$meses)) %>%
      arrange(Meses)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      if (which(mov_sele == param$tipo_tram_nac) != 1 & 
          which(mov_sele == param$tipo_tram_nac) != 8 & 
          which(mov_sele == param$tipo_tram_nac) <= 10){
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele)) %>%
          config(locale = "es")
      }else{
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele, tickformat = '.2s')) %>%
          config(locale = "es")
      }
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Caja: Número de estados según rango del trámite/LN (porcentaje). Fig. 8 =========
  output$caja_nac <- renderPlotly({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele, estado != 0) %>% 
      select(-all_of(c("AAAA", "AAAA_MM"))) %>% 
      group_by(estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      ungroup() 
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("EDODTO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("ESTADO", "DISTRITO", nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("ESTADO", "DISTRITO"))
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("ESTADO", "DISTRITO", LN = "value"))) %>% 
      mutate(ESTADO = as.numeric(ESTADO))
    
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, 
                           by = c("estado" = "ESTADO", "distrito" = "DISTRITO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c( "Cve_edo", "Nombre" = "estado", Distrito = "CveDto", "Superficie"))) %>% 
      group_by(Cve_edo, Nombre, Distrito) %>% 
      dplyr::summarize(Superficie = sum(Superficie))
    
    # colnames(sup_dto) <- c("Cve_edo", "Nombre", "Distrito", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, 
                           by = c("estado" = "Cve_edo", "distrito" = "Distrito"))
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "Distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                             "Emigrantes", "saldodtal", "Intra", "Inter",
                             "LN", "Nombre", "Superficie",
                             "Tasa de Atracción-Expulsión", "Densidad electoral",
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>% 
      select(all_of(c(tram_sele = mov_sele)))
    
    datos_hist <- cbind(datos_aux, selec) 
    
    datos_hist <- datos_hist %>% 
      filter(Distrito != 0)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      plot_ly(datos_hist, y = ~tram_sele, type = "box", boxpoints = "all", 
              text = ~paste("Dto. ", Distrito, ", ", Nombre),
              jitter = 0.3, name = mov_sele, 
              fillcolor = param_graficas$rosaINE,
              line = list(color = param_graficas$morado, width = 2),
              unselected = list(marker = list(color = param_graficas$azulCielo,
                                              opacity = param_graficas$opac_marker)),
              selected = list(marker = list(color = param_graficas$rosaINE,
                                            size = param_graficas$size_marker)),
              pointpos = param_graficas$ub_puntos_boxplot) %>%
        layout(title = paste0("Distribución de ", mov_sele, " \ndurante ", 
                              año_sele, " a nivel Estatal"),
               font = list(size = param$font_size),
               margin = list(l = 0, r = 0, b = 30, t = 80, pad = 10),
               xaxis = list(title = '', zeroline = F),
               yaxis = list(title = mov_sele, zeroline = F)) %>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Histograma: Distritos por trámite y año. Fig. 9 ============
  output$hist_nac <- renderPlotly({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                             "Emigrantes",  "saldodtal", "Intra",
                             "Inter", "edo_dto", "LN", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>%
      select(all_of(c(tram_sele = mov_sele))) %>% 
      filter_all(all_vars(!is.na(.) & is.finite(.)))
    
    datos <- as.data.frame(selec$tram_sele)
    
    colnames(datos) <- "Tram"
    
    # Se genera el histograma
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        )
    }else{
      # breaks <- switch (mov_sele,
      #                   "Inscripciones" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Cambios de domicilio" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Correcciones" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Reposiciones" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Reincorporaciones" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Reemplazos" = c(0, 10, 50, 200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 4000, 4200, 4400, 4600, max(datos$Tram)),
      #                   "Total de movimientos" = c(0, 10, 100, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500, 8000, 8500, 9000, 9500, 10000, 10500, 11000, 11500, max(datos$Tram)),
      #                   "Saldo Neto Migratorio" = c(min(datos$Tram), -1000, -900, -500, -100, 100, 500, 900, 1000, max(datos$Tram)),
      #                   "Inmigrantes" = c(0, 5, 10, 20, 30, 50, 100, 200, 300, 400, 500, 600, 700, 800, 900, 1000, 1100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 2000, 2200, max(datos$Tram)),
      #                   "Emigrantes" = c(0, 5, 10, 20, 30, 50, 100, 200, 300, 400, 500, 600, 700, 800, 900, 1000, 1100, 1200, 1300, 1400, 1500, 1600, 1700, 1800, 2000, 2200, max(datos$Tram)),
      #                   "Densidad electoral" = c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.2, 1.3, 1.4, 1.5, 1.6, 1.7, 1.8, 1.9, 2, 2.1, 2.2, 2.3, 2.4, 2.5, max(datos$Tram)),
      #                   "Tasa de Empadronamiento por Inscripción" = c(0, 0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 2.25, 2.5, 2.75, 3, 3.25, 3.5, 3.75, 4, 4.25, 4.5, 4.75, 5, 5.25, 5.5, 5.75, 6, 6.25 , max(datos$Tram))*1,
      #                   "Tasa de Actualización por Inmigración" = c(0, 0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 2.25, 2.5, 2.75, 3, 3.25, 3.5, 3.75, 4, 4.25, 4.5, 4.75, 5, 5.25, 5.5, 5.75, 6, 6.25 , max(datos$Tram))*1,
      #                   "Tasa de Actualización por Emigración" = c(0, 0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 2.25, 2.5, 2.75, 3, 3.25, 3.5, 3.75, 4, 4.25, 4.5, 4.75, 5, 5.25, 5.5, 5.75, 6, 6.25 , max(datos$Tram))*1,
      #                   "Tasa de Actualización por Cambio de domicilio" = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11,12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, max(datos$Tram))*1,
      #                   "Tasa de reposición de la CPV" = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11,12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, max(datos$Tram))*1,
      #                   "Tasa de corrección de datos en CPV" = c(0, 0.2, 0.4, 0.6, 0.8, 1, 1.2, 1.4, 1.6, 1.8, 2, 2.2, 2.4, 2.6, 2.8, 3, 3.2, 3.4, 3.6, 3.8, 4, 4.2, 4.4, 4.6, 4.8, 5, max(datos$Tram))*1,
      #                   "Tasa de reemplazo de la CPV" = c(0, 0.2, 0.4, 0.6, 0.8, 1, 1.2, 1.4, 1.6, 1.8, 2, 2.2, 2.4, 2.6, 2.8, 3, 3.2, 3.4, 3.6, 3.8, 4, 4.2, 4.4, 4.6, 4.8, 5, max(datos$Tram))*1,
      #                   "SNM ponderado" = c(min(datos$Tram), -3, -2.75, -2.5, -2.25, -2, -1.75, -1.5, -1.25, -1, -0.75, -0.5, -0.25, 0, 0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 2.25, 2.5, 2.75, 3, max(datos$Tram))*1)
      
      prom <- mean(datos$Tram)
      desv_std <- sd(datos$Tram)
      
      breaks <- switch (mov_sele,
                        "Inscripciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Cambios de domicilio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Correcciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Reposiciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Reincorporaciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Reemplazos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        # "Total de movimientos" = c(0, 10, 100, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500, 8000, 8500, 9000, 9500, 10000, 10500, 11000, 11500, max(datos$Tram)),
                        "Total de movimientos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Saldo Neto Migratorio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Inmigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        "Emigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos$Tram)),
                        # "Densidad electoral" = c(min(datos$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos$Tram)),
                        "Densidad electoral" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Empadronamiento por Inscripción" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Inmigración" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Emigración" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Cambio de domicilio" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de reposición de la CPV" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de corrección de datos en CPV" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de reemplazo de la CPV" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "SNM ponderado" = round(seq(from = max(min(datos$Tram), prom - 3*desv_std), to   = min(max(datos$Tram), prom + 3*desv_std), length.out = 25), 3))
      
      # Se generan las etiquetas
      labels <- paste(breaks[-length(breaks)], breaks[-1], sep = " a ")
      
      # Función para asignar datos a los rangos
      assign_to_range <- function(values, breaks, labels) { #'
        cut(values, breaks = breaks, labels = labels, include.lowest = TRUE, right = FALSE)
      }
      
      # Asignar los datos globales a los rangos
      ranges_globales <- assign_to_range(datos$Tram, breaks, labels)
      
      # Crear un data frame con los datos y los rangos
      datos <- data.frame(
        Rango = factor(ranges_globales, levels = labels),  # Asegurar que los niveles están en el orden correcto
        Globales = datos)
      
      # Contar los valores por categoría
      datos <- table(datos$Rango)
      datos <- as.data.frame(datos)
      
      # Ordenar las categorías por el conteo
      datos <- datos[order(datos$Freq, decreasing = TRUE), ]
      
      if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
        plot_ly()  %>% 
          layout(
            annotations = list(
              x = 0.5,
              y = 0.5,
              text = "Las Reincorporaciones se implementan \n a partir de 2015",
              showarrow = FALSE,
              font = list(size = 25)
            ),
            xaxis = list(showticklabels = FALSE, zeroline = FALSE),
            yaxis = list(showticklabels = FALSE, zeroline = FALSE)
          ) 
      }else{
        # Crear el gráfico de columnas
        plot_ly(
          datos,
          x = ~Var1,
          y = ~Freq,
          type = 'bar',
          name = 'Trámite',
          color = I(param_graficas$moradoClaro)) %>% 
          layout(font = list(size = param$font_size),
                 margin = list(l = 10,
                               r = 10,
                               b = 10,
                               t = 60,
                               pad = 0),
                 xaxis = list(title = paste0("Rango del indicador: ", mov_sele),
                              tickangle = 90),
                 yaxis = list(title = "Número de distritos") %>%
                   config(locale = "es")
          )
      }
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_caja_hist_nac <- renderText({
    mov_sele <- input$tipo_tram_nac
    año_sele <- as.numeric(input$años)
    
    if(which(mov_sele == param$tipo_tram_nac) <= 10){
      paste0("Se observa la comparación, de manera mensual, del ", mov_sele, 
             " con el total de movimientos realizados en ", año_sele)# cuando se elige un trámite  
    } else{
      paste0("Se observa el comportamiento, de manera mensual, de ", mov_sele, 
             " durante ", año_sele)# cuando se elige un trámite
    }
    
  })
  
  #' Cuadro de distritos con el top MAS de movimientos o indicador, Fig. 10 =============
  output$top_nac_año_mas <- DT::renderDataTable({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "estado", "Cabecera", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto","edo", "Cabecera", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "SNM por Emigración",
                             "SNM por Inmigración", "edo_dto", "LN", "Estado", "Cabecera", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux  %>% 
      select(all_of(c(Tram_sele = mov_sele)))
    
    datos_aux <- cbind(datos_aux, selec)
    
    if(which(mov_sele == param$tipo_tram_nac) >= 11){
      datos <- datos_aux %>% 
        select(all_of(c("Estado", Distrito = "distrito",
                        switch(mov_sele,
                               "Densidad electoral" = "Superficie",
                               "Tasa de Empadronamiento por Inscripción" = "Inscripciones",
                               "Tasa de Actualización por Inmigración" = "Inmigrantes",
                               "Tasa de Actualización por Emigración" = "Emigrantes",
                               "Tasa de Actualización por Cambio de domicilio" = "Cambios de domicilio",
                               "Tasa de reposición de la CPV" = "Reposiciones",
                               "Tasa de corrección de datos en CPV" = "Correcciones",
                               "Tasa de reemplazo de la CPV" = "Reemplazos",
                               "SNM ponderado" = "Saldo Neto Migratorio"), "LN", "Tram_sele"))) %>% 
        filter(Tram_sele != Inf) %>% 
        as.data.frame()
      
      top_mas <- datos %>% 
        filter(Tram_sele != 0) %>% 
        arrange(desc(Tram_sele)) %>% 
        head(25)
      
      colnames(top_mas) <- c(colnames(datos)[-5], mov_sele)
      
      rownames(top_mas) <- NULL
    }else{
      datos <- datos_aux %>%
        select(all_of(c("Estado", "distrito", tram_sele = "Tram_sele"))) %>% 
        filter(tram_sele != Inf) %>% 
        as.data.frame()
      
      top_mas <- datos %>% 
        filter(tram_sele != 0) %>% 
        arrange(desc(tram_sele)) %>% 
        head(25)
      
      colnames(top_mas) <- c("Estado", "Distrito", mov_sele)
      
      rownames(top_mas) <- NULL
    }
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    } else {
      if(which( mov_sele == param$tipo_tram_nac) <= 10){
        DT::datatable(
          data = top_mas,
          extensions = 'Buttons',
          options = list(
            pageLength = 13,
            columnDefs = list(
              list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 1:2)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_mas)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los 25 distritos con la puntuación más alta de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = 3, 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }else{
        DT::datatable(
          data = top_mas,
          extensions = 'Buttons',
          options = list(
            pageLength = 13,
            columnDefs = list(
              list(className = "dt-left", targets = 1),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 2:length(top_mas)-1)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_mas)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los 25 distritos con la puntuación más alta de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = c(3, 4), 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Cuadro de distritos con el top MENOS de movimientos o indicador. Fig. 11 ============
  output$top_nac_año_menos <- DT::renderDataTable({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "estado", "Cabecera", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto","edo", "Cabecera", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "SNM por Emigración",
                             "SNM por Inmigración", "edo_dto", "LN", "Estado", "Cabecera", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux  %>% 
      select(all_of(c(Tram_sele = mov_sele)))
    
    datos_aux <- cbind(datos_aux, selec)
    
    if(which(mov_sele == param$tipo_tram_nac) >= 11){
      datos <- datos_aux %>% 
        select(all_of(c("Estado", Distrito = "distrito",
                        switch(mov_sele,
                               "Densidad electoral" = "Superficie",
                               "Tasa de Empadronamiento por Inscripción" = "Inscripciones",
                               "Tasa de Actualización por Inmigración" = "Inmigrantes",
                               "Tasa de Actualización por Emigración" = "Emigrantes",
                               "Tasa de Actualización por Cambio de domicilio" = "Cambios de domicilio",
                               "Tasa de reposición de la CPV" = "Reposiciones",
                               "Tasa de corrección de datos en CPV" = "Correcciones",
                               "Tasa de reemplazo de la CPV" = "Reemplazos",
                               "SNM ponderado" = "Saldo Neto Migratorio"), "LN", "Tram_sele"))) %>% 
        filter(Tram_sele != Inf) %>% 
        as.data.frame()
      
      top_menos <- datos %>% 
        filter(Tram_sele != 0) %>% 
        arrange(desc(Tram_sele)) %>% 
        tail(25)
      
      colnames(top_menos) <- c(colnames(top_menos)[-5], mov_sele)
      
      rownames(top_menos) <- NULL
    }else{
      datos <- datos_aux %>%
        select(all_of(c("Estado", "distrito", tram_sele = "Tram_sele"))) %>% 
        filter(tram_sele != Inf) %>% 
        as.data.frame()
      
      top_menos <- datos %>% 
        filter(tram_sele != 0) %>% 
        arrange(desc(tram_sele)) %>% 
        tail(25)
      
      colnames(top_menos) <- c("Estado", "Distrito", mov_sele)
      
      rownames(top_menos) <- NULL
    }
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    }else{
      if(which( mov_sele == param$tipo_tram_nac) <= 10){
        DT::datatable(
          data = top_menos,
          extensions = 'Buttons',
          options = list(
            pageLength = 13,
            columnDefs = list(
              list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 1:2)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_menos)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los 25 distritos con la puntuación más baja de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = 3, 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }else{
        DT::datatable(
          data = top_menos,
          extensions = 'Buttons',
          options = list(
            pageLength = 13,
            columnDefs = list(
              list(className = "dt-left", targets = 1),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 2:length(top_menos)-1)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_menos)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los 25 distritos con la puntuación más baja de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = c(3 ,4), 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  # Texto del Mapa con el tipo de trámite y año seleccionado.
  output$map_or_message_nac_2 <- renderUI({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    
    if(mov_sele == "Reincorporaciones" & input$años <= 2014) {
      # Si no hay datos, muestra un mensaje
      tags$div(
        style = "display: flex; justify-content: center; align-items: center; height: 100%; font-size: 30px; color: red;",
        "Las Reincorporaciones se implementan a partir de 2015"
      )
    } else {
      # Si hay datos, muestra el mapa
      leafletOutput("map2_nac", height = param$h_mapas)
    }
  })
  
  # Mapa con el tipo de trámite y año seleccionado. Fig. 12
  output$map2_nac <- renderLeaflet({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_año_rel <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      mutate(edo_dto = paste0(estado, "_",distrito)) %>% 
      as.data.frame()
    
    #' # Seleccionamos el corte de la lista nominal con la 
    #' # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("edo_dto",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "edo_dto")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("edo_dto", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_rel <- left_join(movs_año_rel, ln_año_sele, by = c("edo_dto"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c(edo_dto = "CveEdo_CveDto", edo ="estado", "Cabecera", "Superficie"))) %>%
      group_by(edo_dto, edo, Cabecera) %>%
      dplyr::summarize(Superficie = sum(Superficie)) %>%
      ungroup()
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_rel <- left_join(movs_año_rel, sup_dto, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    movs_año_rel <- movs_año_rel %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_rel) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                "Emigrantes", "saldodtal", "Intra", "Inter", "edo_dto", 
                                "LN", "edo", "Cabecera", "Superficie", "Tasa de Atracción-Expulsión",
                                "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec <- movs_año_rel  %>% 
      select(all_of(c("edo_dto", Tram_sele = mov_sele)))
    
    movs_año_rel <- left_join(movs_año_rel, selec, by = "edo_dto")
    
    #' # Agregamos el shape del estado
    num_año_el <- which(año_sele == param$años)
    
    if (num_año_el <= 15) { # La condición debe devolver TRUE o FALSE
      EDOS <- EDOS_2020
    } else {
      EDOS <- EDOS_2023
    }
    
    #Se transforman los datos para tener la proyección adecuada
    Edo_INE_4326 <- EDOS %>% st_transform(4326)
    
    Edo_INE_4326 <- ms_simplify(Edo_INE_4326, keep = 1) # keep reduce el número de vértices
    
    #' # Agregamos el shape del distrito
    num_año_ele <- which(año_sele == param$años)
    
    if (num_año_ele <= 15) { # La condición debe devolver TRUE o FALSE
      DTOS <- DTOS_2020
    } else {
      DTOS <- DTOS_2023
    }
    
    #Se transforman los datos para tener la proyección adecuada
    DTO_INE_4326 <- DTOS %>% st_transform(4326)
    
    DTO_INE_4326 <- ms_simplify(DTO_INE_4326, keep = 1) # keep reduce el número de vértices
    
    DTO_INE_4326 <-DTO_INE_4326 %>% 
      mutate(edo_dto = paste0(ENTIDAD,"_", DISTRITO_F))
    
    DTO_INE_4326 <- left_join(DTO_INE_4326, movs_año_rel, by = "edo_dto")
    
    DTO_INE_4326[is.na(DTO_INE_4326)] <- 0
    
    # filtra los posibles errores al calcular
    DTO_INE_4326 <- DTO_INE_4326 %>% filter(Tram_sele != Inf, Tram_sele != -Inf)
    
    #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' min y máx del tramite
    valores <- seq(min(DTO_INE_4326$Tram_sele), 
                   max(DTO_INE_4326$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = DTO_INE_4326$Tram_sele)
    
    prom <- mean(DTO_INE_4326$Tram_sele)
    desv_std <- sd(DTO_INE_4326$Tram_sele)
    minimo <- min(DTO_INE_4326$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      DTO_INE_4326 <- DTO_INE_4326 %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - 0.5*desv_std, 0) ~ "Muy bajo",
            Tram_sele > round(prom - 0.5*desv_std, 0) & Tram_sele <= round(prom - 0.25 * desv_std, 0) ~ "Bajo",
            Tram_sele > round(prom - 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.25 * desv_std, 0) ~ "Medio",
            Tram_sele > round(prom + 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.5*desv_std, 0) ~ "Alto",
            Tram_sele > round(prom + 0.5*desv_std, 0) ~ "Muy alto"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & which(mov_sele == param$tipo_tram_nac) != 8)){
        # Agregar una nueva columna descripción usando mutate y case_when
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= 10 ~ "Muy bajo",
              Tram_sele > 10 & Tram_sele <= 50 ~ "Bajo",
              Tram_sele > 50 & Tram_sele <= prom + 0.5 * desv_std ~ "Medio",
              Tram_sele > prom + 0.5 * desv_std & Tram_sele <= prom + (desv_std * 1) ~ "Alto",
              Tram_sele > prom + (desv_std * 1) ~ "Muy alto"
            )
          )
      }else{
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 1 * desv_std ~ "Muy bajo",
              Tram_sele > prom - 1 * desv_std & Tram_sele <= prom - 0.5 * desv_std ~ "Bajo",
              Tram_sele > prom - 0.5 * desv_std & Tram_sele <= prom + 0.5 * desv_std ~ "Medio",
              Tram_sele > prom + 0.5 * desv_std & Tram_sele <= prom + 1 * desv_std ~ "Alto",
              Tram_sele > prom + 1 * desv_std ~ "Muy alto"
            )
          )
      }
    }
    
    # Etiquetas para Saldo Neto Migratorio
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - 0.5*desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                  paste0("(", prettyNum(round(prom - 0.5*desv_std, 0), big.mark = ",", scientific = F)," a ",  prettyNum(round(prom - 0.25 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                  paste0("(", prettyNum(round(prom - 0.25 * desv_std, 0), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + 0.25 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                  paste0("(", prettyNum(round(prom + 0.25 * desv_std, 0), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + 0.5*desv_std, 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                  paste0("(", "Mayor a ", prettyNum(round(prom + 0.5*desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10  & which(mov_sele == param$tipo_tram_nac) != 8)){
        labels <- c(paste0("(", "Menor a ", prettyNum(round(10,0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(10,0), big.mark = ",", scientific = F)," a ",  prettyNum(round(50, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(50, 0), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + 0.5 * desv_std,0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + 0.5 * desv_std,0), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + (desv_std * 1), 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 1), 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
      }else{
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - 1 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - 1 * desv_std, 2), big.mark = ",", scientific = F)," a ",  prettyNum(round(prom - 0.5 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - 0.5 * desv_std, 2), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + 0.5 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + 0.5 * desv_std, 2), big.mark = ",", scientific = F)," a ", prettyNum(round(prom + 1 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + 1 * desv_std, 2), big.mark = ",", scientific = F),")", " Muy alto"))
      }
    }
    
    # Se generan las capas de los rangos 
    gpo1 <- DTO_INE_4326 %>% filter(rango %in% "Muy bajo")
    gpo2 <- DTO_INE_4326 %>% filter(rango %in% "Bajo")
    gpo3 <- DTO_INE_4326 %>% filter(rango %in% "Medio")
    gpo4 <- DTO_INE_4326 %>% filter(rango %in% "Alto")
    gpo5 <- DTO_INE_4326 %>% filter(rango %in% "Muy alto")
    
    # Agrupar los dataframes en una lista
    grupos_sf <- list(gpo1, gpo2, gpo3, gpo4, gpo5)
    
    # Definir los nombres de los grupos y los colores correspondientes
    nombres_grupos <- c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy alto")
    colores <- c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177")
    
    #Se definen las etiquetas con el nombre del Estado y el valor del Trámite 10-nov-2025 agrega etiqueta "Distrito: "
    eti_gpo1 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo1$edo, gpo1$distrito, prettyNum(gpo1$Tram_sele, 
                                                           big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo2 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo2$edo, gpo2$distrito, prettyNum(gpo2$Tram_sele, 
                                                           big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo3 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo3$edo, gpo3$distrito, prettyNum(gpo3$Tram_sele, 
                                                           big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo4 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo4$edo, gpo4$distrito, prettyNum(gpo4$Tram_sele, 
                                                           big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo5 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo5$edo, gpo5$distrito, prettyNum(gpo5$Tram_sele, 
                                                           big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    # Agrupar las etiquetas en una lista
    etiquetas <- list(eti_gpo1, eti_gpo2, eti_gpo3, eti_gpo4, eti_gpo5)
    
    # Crear el mapa Leaflet
    map2 <- leaflet() %>% 
      setView(lng =  -102.552784, lat = 23.634501,zoom = 4.5) %>% #Centro de México
      addTiles() %>% #Mapa base
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite",
                       options = providerTileOptions(opacity = 0.8)) %>%
      addPolygons(data = Edo_INE_4326,
                  weight = 4,
                  color = "Black",
                  fillOpacity = 0,
                  group = "contorno_edos")
    
    # Añadir los grupos al mapa, solo si tienen datos
    for (i in seq_along(grupos_sf)) {
      if (nrow(grupos_sf[[i]]) > 0) {  # Verificar si el grupo tiene registros
        map2 <- map2 %>%
          addPolygons(data = grupos_sf[[i]], 
                      weight = 2,
                      fillColor = colores[i], 
                      fillOpacity = input$slide_dec,
                      color = "purple", 
                      group = nombres_grupos[i],
                      label = etiquetas[[i]])
      }
    }
    
    # Filtrar los nombres de los grupos que realmente se añadieron al mapa
    grupos_con_datos <- nombres_grupos[sapply(grupos_sf, nrow) > 0]
    
    # Añadir control de capas
    map2 <- map2 %>%
      addLayersControl(
        baseGroups = c("Mapa", "Satélite"),
        overlayGroups = grupos_con_datos,
        options = layersControlOptions(collapsed = FALSE) # Control expandido por defecto
      ) %>% 
      addLegend(pal = rangos,
                values = valores,
                opacity = 3,
                title = "Rangos:",
                position = "bottomleft",
                labFormat = function(type, cuts, p) {   #' Personaliza las etiquetas de la leyenda
                  labels
                })
    # Mostrar el mapa
    map2
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  # Tabla con el número de distritos por estado segú su rango. Fig. 13
  output$rangos_dtos <- DT::renderDataTable({
    año_sele <- as.numeric(input$años)
    mov_sele <- input$tipo_tram_nac
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_año_rel <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      mutate(edo_dto = paste0(estado, "_",distrito)) %>% 
      as.data.frame()
    
    #' # Seleccionamos el corte de la lista nominal con la 
    #' # que se hará la ponderación
    nombres_col <- colnames(pd_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("edo_dto",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "edo_dto")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("edo_dto", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_rel <- left_join(movs_año_rel, ln_año_sele, by = c("edo_dto"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c(edo_dto = "CveEdo_CveDto", edo ="estado", Distrito = "CveDto" , "Superficie"))) %>%
      group_by(edo_dto, edo, Distrito) %>%
      dplyr::summarize(Superficie = sum(Superficie)) %>%
      ungroup()
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_rel <- left_join(movs_año_rel, sup_dto, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    movs_año_rel <- movs_año_rel %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_rel) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio","Inmigrantes", "Emigrantes",
                                "saldodtal", "Intra", "Inter", "edo_dto", "LN", "edo", "Distrito", "Superficie", 
                                "Tasa de Atracción-Expulsión", "Densidad electoral", 
                                "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio", 
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec <- movs_año_rel  %>% 
      select(all_of(c("edo_dto", Tram_sele = mov_sele)))
    
    movs_año_rel <- left_join(movs_año_rel, selec, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    # filtra los posibles errores al calcular
    movs_año_rel <- movs_año_rel %>% filter(Tram_sele != Inf, Tram_sele != -Inf)
    
    #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' min y máx del tramite
    valores <- seq(min(movs_año_rel$Tram_sele), 
                   max(movs_año_rel$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = movs_año_rel$Tram_sele)
    
    prom <- mean(movs_año_rel$Tram_sele)
    desv_std <- sd(movs_año_rel$Tram_sele)
    minimo <- min(movs_año_rel$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      movs_año_rel <- movs_año_rel %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - 0.5*desv_std, 0) ~ "uno",
            Tram_sele > round(prom - 0.5*desv_std, 0) & Tram_sele <= round(prom - 0.25 * desv_std, 0) ~ "dos",
            Tram_sele > round(prom - 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.25 * desv_std, 0) ~ "tres",
            Tram_sele > round(prom + 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.5*desv_std, 0) ~ "cuatro",
            Tram_sele > round(prom + 0.5*desv_std, 0) ~ "cinco"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10  & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripción usando mutate y case_when
        movs_año_rel <- movs_año_rel %>%
          mutate(
            rango = case_when(
              Tram_sele <= 10 ~ "uno",
              Tram_sele > 10 & Tram_sele <= 50 ~ "dos",
              Tram_sele > 50 & Tram_sele <= prom + 0.5 *desv_std ~ "tres",
              Tram_sele > prom + 0.5 *desv_std & Tram_sele <= prom + (desv_std * 1) ~ "cuatro",
              Tram_sele > prom + (desv_std * 1) ~ "cinco"
            )
          )
      }else{
        movs_año_rel <- movs_año_rel %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 1 * desv_std ~ "uno",
              Tram_sele > prom - 1 * desv_std & Tram_sele <= prom - 0.5 * desv_std ~ "dos",
              Tram_sele > prom - 0.5 * desv_std & Tram_sele <= prom + 0.5 * desv_std ~ "tres",
              Tram_sele > prom + 0.5 * desv_std & Tram_sele <= prom + 1 * desv_std ~ "cuatro",
              Tram_sele > prom + 1 * desv_std ~ "cinco"
            )
          )
      }
    }
    
    # Seleccion de las columnas
    movs_año_rel <- movs_año_rel %>% 
      select(all_of(c("estado", "rango")))
    
    # Se cuentan el numero de distritos por estado según el rango
    movs_año_rel <- movs_año_rel %>%
      group_by(estado, rango) %>%
      dplyr::summarise(Frecuencia = n(), .groups = 'drop')
    
    movs_año_rel <- pivot_wider(movs_año_rel, 
                                names_from = rango, 
                                values_from = Frecuencia,
                                values_fill = list(Frecuencia = 0))
    
    movs_año_rel <- movs_año_rel %>% 
      filter(estado != 0)
    
    # Se suman las filas y se agrega al dataframe
    movs_año_rel$Total <- rowSums(movs_año_rel[, -1]) - 1
    
    # Se suman las columnas y se agrega al dataframe
    EUM <- colSums(movs_año_rel[, -1])
    
    EUM <- c("33", EUM)
    
    # Agregar una fila con los totales al final
    movs_año_rel <- rbind(EUM, movs_año_rel)
    
    # Aplicar prettyNum a las columnas 2 a n
    movs_año_rel[, 2:ncol(movs_año_rel)] <- lapply(movs_año_rel[, 2:ncol(movs_año_rel)], prettyNum, big.mark = ",")
    
    # Definir el mapeo de nombres actuales a los nombres deseados
    mapeo_nombres <- c("uno" = "Muy bajo", 
                       "dos" = "Bajo", 
                       "tres" = "Medio", 
                       "cuatro" = "Alto", 
                       "cinco" = "Muy alto")
    
    # Renombrar las columnas si existen en el dataframe
    nombres_actuales <- names(movs_año_rel)
    nombres_renombrados <- ifelse(nombres_actuales %in% names(mapeo_nombres), 
                                  mapeo_nombres[nombres_actuales], 
                                  nombres_actuales)
    names(movs_año_rel) <- nombres_renombrados
    
    # Definir el orden deseado incluyendo las columnas que siempre deben estar presentes
    orden_deseado <- c("estado", "Total", "Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")
    
    # Reordenar las columnas, colocando primero las deseadas y luego cualquier otra columna restante
    movs_año_rel <- movs_año_rel[, intersect(orden_deseado, names(movs_año_rel))]
    
    Estado <- c("EUM", param$Edos)
    
    movs_año_rel <- cbind(Estado, movs_año_rel) %>% 
      select(-all_of("estado"))
    
    rownames(movs_año_rel) <- NULL
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    }else{
      DT::datatable(data = movs_año_rel,
                    extensions = 'Buttons',
                    options = list(pageLength = 17,
                                   autoWidth = FALSE,  # Activar el autoajuste de ancho de columnas
                                   columnDefs = list(
                                     list(className = "dt-left", targets = 0:1),  # Primera columna alineada a la izquierda
                                     list(className = "dt-center", targets = 2:length(movs_año_rel)-1)  # Otras columnas centradas
                                   ),
                                   language = param$idioma_tabla,
                                   dom = 'Bfrtip',
                                   buttons = list(
                                     list(extend = "csv", 
                                          text = "Exportar archivo en CSV", 
                                          charset = "utf-8",
                                          bom = T,
                                          title = paste0("Mov_exit_año_", mov_sele, "_", año_sele))),
                                   lengthMenu = nrow(movs_año_rel)),
                    rownames = FALSE,
                    caption = htmltools::tags$caption(
                      style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
                      paste0("Número de distritos por estado según rango de ", mov_sele, " durante ", año_sele)
                    )) %>% 
        DT::formatStyle(
          columns = 2,
          `border-right` = "4px solid black")
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  ################### ESTADO ###################
  output$text_graf_cuad_PD_LN_edo <- renderText({
    paste(input$nom_Edo, ": Gráfica y cuadro del Padrón Electoral y Lista Nominal por mes, 2000 -",
          max(param$años))
  })
  #' Gráfica de lineas de Padrón Electoral y Lista Nominal por Estado Año-Mes.        Fig. 1 =====
  output$graf_lin_PL_edo <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    
    # Se obtienen la información del Estado elegido
    edo_ele <- which(param$Edos == input$nom_Edo)
    
    nombres_col <- colnames(pd_edo)[-c(1:2)]
    
    pd_edo_ele <- pd_edo %>% 
      filter(ESTADO %in% edo_ele)
    ln_edo_ele <- ln_edo %>% 
      filter(ESTADO %in% edo_ele)
    
    nombres_col <- c("ESTADO", "PD_LN", nombres_col)
    
    pl_edo_ele <- rbind(Fecha = nombres_col,
                        Padrón = pd_edo_ele, 
                        Lista = ln_edo_ele) %>% 
      t() %>% 
      as.data.frame() %>% 
      mutate(Fecha = paste0("20",substr(Fecha, 4,9))) %>% 
      mutate(Fecha = as.Date(Fecha, format = "%Y%m%d")) 
    
    pl_edo_ele <- pl_edo_ele[-c(1, 2), ]
    
    pl_edo_ele <- pl_edo_ele %>% 
      mutate(Padrón = as.numeric(Padrón),
             Lista = as.numeric(Lista))
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # grafico de PADRON y LISTA Nacional por mes
    plot_ly(pl_edo_ele, x = ~Fecha, y = ~Padrón, 
            type = 'scatter', mode = 'lines+markers',
            line = list(color = 'darkmagenta'), name = 'Padrón')  %>% 
      add_trace(y = ~Lista, line = list(color = 'deeppink'), name = 'Lista')  %>% 
      layout(title = "",
             xaxis = list(title = "Mes", tickmode = "auto",          # Establece el modo automático para las marcas
                          nticks = 84,                # Número de marcas deseado
                          tickformat = "%b-%Y",       # Formato de las marcas (abreviatura del mes y año)
                          tickangle = -90),
             yaxis = list(title = "Empadronados", '$.2s'),
             legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom")) %>% 
      config(locale = "es")
  } )
  
  gc() # Libera memoria después de la generación de la figura
  
  
  
  output$PL_edo_mes <- DT::renderDataTable({
    
    #' Cuadro de Padrón y lista por Estado año-mes.               Fig. 2==========
    # Se obtienen los nombres de los cortes
    nombres_col <- colnames(pd_edo)
    edo_ele <- which(param$Edos == input$nom_Edo)
    
    # Se obtienen Padron y Lista
    pd_edo_ele <- pd_edo %>% 
      filter(ESTADO %in% edo_ele)
    ln_edo_ele <- ln_edo %>% 
      filter(ESTADO %in% edo_ele)
    
    cuad_pl_edo_ele <- rbind(fecha = nombres_col,
                             Padrón = pd_edo_ele, 
                             Lista = ln_edo_ele) %>% 
      t() %>% 
      as.data.frame()
    
    cuad_pl_edo_ele <- cuad_pl_edo_ele[-c(1, 2), ]
    
    cuad_pl_edo_ele <- cuad_pl_edo_ele %>% 
      mutate(fecha = paste0("20",substr(fecha, 4,9))) %>% 
      mutate(fecha = as.Date(fecha, format = "%Y%m%d"),
             Padrón = prettyNum(as.numeric(Padrón), big.mark = ","),
             Lista = prettyNum(as.numeric(Lista), big.mark = ","))
    
    rownames(cuad_pl_edo_ele) <- NULL
    
    # Se genera la tabla
    n_col <- dim(cuad_pl_edo_ele)[2] - 1
    
    DT::datatable(data = cuad_pl_edo_ele,
                  extensions = 'Buttons',
                  options = list(columnDefs = list(list(className = "dt-center",
                                                        targets = 1:n_col)),
                                 language = param$idioma_tabla,
                                 dom = 'Bfrtip',
                                 buttons = list(
                                   list(extend = "csv", 
                                        text = "Exportar archivo en CSV", 
                                        charset = "utf-8",
                                        bom = T,
                                        title = "Padron_Lista_Nac")),
                                 pageLength = 15),
                  rownames = FALSE)
  }, server = F) # server = F permite importar toda la información 
  
  gc() # Libera memoria después de la generación de la figura
  
  # Texto Gráfica y cuadro de Padrón y Lista por mes
  output$text_cuad_x_tram_edo <- renderText({
    paste("Cuadro con el tipo de movimientos por Estado para ",
          input$años)
  })
  
  #' Cuadro con Información de movimientos por distrito, asi como el estatal. Fig. 3  =========
  output$tram_edo_año <- DT::renderDataTable({
    edo_ele <- which(param$Edos == input$nom_Edo)
    año_sele <- input$años_edo
    
    tram_edo_x_año <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             estado %in% edo_ele) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(inscrip = sum(inscrip),
                       camdom = sum(camdom),
                       correccion = sum(correccion),
                       reposicion = sum(reposicion),
                       reincorpo = sum(reincorpo),
                       reemplazo = sum(reemplazo),
                       tod_mov = sum(tod_mov),
                       intra_des2 = sum(intra_des2),
                       inter_ori = sum(inter_ori),
                       intra_ori2 = sum(intra_ori2),
                       saldoest = sum(saldoest),
                       saldodtal = sum(saldodtal),
                       intra_des = sum(intra_des),
                       inter_des = sum(inter_des))
    
    #  se agregan el nombre del estado y los distritos
    tram_edo_x_año$Edo <- param$Edos[edo_ele]
    
    dtos_sele <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c(distrito ="CveDto", "Cabecera")))
    
    tram_edo_x_año <- left_join(tram_edo_x_año,dtos_sele, by = "distrito")
    
    tram_edo_x_año <- tram_edo_x_año  %>% 
      mutate(Inmi = inter_des + intra_des2,
             Emi = inter_ori + intra_ori2,
             SNM = Inmi - Emi)
    
    # Se seleccionan las columnas con los movimientos
    tram_edo_x_año <- tram_edo_x_año %>%
      ungroup() %>% 
      select(all_of(c("Distrito" = "distrito" , "tod_mov", "inscrip", "camdom", "correccion",
                      "reposicion", "reincorpo", "reemplazo", "SNM",
                      "Inmi", "Emi", "intra_des", "inter_des")))
    
    r_tram <- c(input$nom_Edo,colSums(tram_edo_x_año[,2:dim(tram_edo_x_año)[2]], na.rm = T))
    tram_edo_x_año <- rbind(r_tram,tram_edo_x_año)
    
    tram_edo_x_año <- tram_edo_x_año %>% 
      mutate("Total de movimientos" = prettyNum(tod_mov, big.mark = ","),
             "Inscripciones" = prettyNum(inscrip, big.mark = ","),
             "Cambios de domicilio" = prettyNum(camdom, big.mark = ","),
             "Correcciones" = prettyNum(correccion, big.mark = ","),
             "Reposiciones" = prettyNum(reposicion, big.mark = ","),
             "Reincorporaciones" = prettyNum(reincorpo, big.mark = ","),
             "Reemplazos" = prettyNum(reemplazo, big.mark = ","),
             "Saldo Neto Migratorio" = prettyNum(SNM, big.mark = ","),
             "Inmigrantes" = prettyNum(Inmi, big.mark = ","),
             "Emigrantes" = prettyNum(Emi, big.mark = ","),
             "Intra" = prettyNum(intra_des, big.mark = ","),
             "Inter" = prettyNum(inter_des, big.mark = ",")) %>% 
      # filter(distrito != 'is.na') %>% 
      select(-all_of(c(2:13))) %>% 
      as.data.frame()
    
    # tram_edo_x_año$Distrito[is.na(tram_edo_x_año$Distrito)] <- "0.- Del Extranjero" 10-nov-2025 cambia por la linea de abajo
    tram_edo_x_año$Distrito[is.na(tram_edo_x_año$Distrito) | tram_edo_x_año$Distrito == 0] <- "0.- Del Extranjero"
    
    n_col <- dim(tram_edo_x_año)[2] -1
    
    DT::datatable(data = tram_edo_x_año,
                  extensions = 'Buttons',
                  options = list(pageLength = 10, # Se cambia el num. de registros a mostrar por hoja
                                 columnDefs = list(
                                   # list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda 10-nov-2025 se comenta la linea
                                   list(className = "dt-center", targets = 0:n_col)  # Otras columnas centradas 10-nov-2025 se centran todas las columnas
                                 ),
                                 language = param$idioma_tabla,
                                 dom = 'Bfrtip',
                                 buttons = list(
                                   list(extend = "csv", 
                                        text = "Exportar archivo en CSV", 
                                        charset = "utf-8",
                                        bom = T,
                                        title = paste0("Mov_exit_año_", año_sele))),
                                 lengthMenu = nrow(tram_edo_x_año)),
                  rownames = FALSE)%>%
      DT::formatStyle(
        columns = 8,
        `border-right` = "4px solid black"
      )
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Gráfica de barras del tipo de trámite seleccionado. Fig.                     4  ============
  output$tipo_tram_edo_año <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo
    
    # Se elige el tipo de trámite
    tram <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    año_sele <- as.numeric(input$años_edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    
    tram_tip_año <- mov_exit_dto %>%
      filter(distrito != 0) %>% 
      group_by(AAAA, estado) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # # Se calculan los totales
    # todo_mov <- c(tram_tip_año$`Total de movimientos`)
    
    tot_tram <- tram_tip_año %>% 
      as.data.frame()
    
    # Información de la lista nominal a nivel nacional
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col2 <- paste0("20",substr(nombres_col, 4,7))
    
    ln_tram <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO <= 32)
    
    colnames(ln_tram) <- c("ESTADO",nombres_col2)
    
    ln_tram <- reshape2::melt(ln_tram, id.vars = "ESTADO")
    
    ln_tram$variable <- as.numeric(as.character(ln_tram$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_tram %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))))
    
    ln_tram <- meses_años %>% 
      left_join(ln_tram, by = c("año_mes" = "variable"))
    
    ln_tram <- ln_tram %>% 
      select(all_of(c(LN = "value")))
    
    tot_tram <- cbind(tot_tram, ln_tram)
    
    sup_nac <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie))
    
    sup_nac <- as.numeric(rep(sup_nac$Superficie,length(param$años))) %>% 
      as.data.frame()
    
    colnames(sup_nac) <- c("Superficie")
    
    # Se une el dataframe con la superficie Nacional
    tot_tram <- cbind(tot_tram, sup_nac)
    
    tot_tram <- tot_tram %>% 
      mutate("Densidad electoral" = round((LN/Superficie),2),
             "Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(tot_tram) <- c("AAAA", "estado", "Inscripciones", "Cambios de domicilio", 
                            "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                            "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", "Emigrantes",
                            "saldodtal", "Intra", "Inter", "LN", "Superficie", 
                            "Densidad electoral", "Tasa de Atracción-Expulsión",
                            "Tasa de Empadronamiento por Inscripción", 
                            "Tasa de Actualización por Inmigración", 
                            "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio", 
                            "Tasa de reposición de la CPV",
                            "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                            "SNM ponderado")
    
    selec <- tot_tram  %>% 
      select(all_of(c(Tram_sele = tram,
                      tod_mov = "Total de movimientos")))
    
    tot_tram <- cbind(tot_tram, selec)
    
    tot_tram <- tot_tram %>% 
      filter(estado %in% edo_ele)
    
    #Se define el vector con los colores de las barras
    ind_año <- which(año_sele == param$años)
    colores <- rep(param_graficas$morado, length(param$num_edos))
    colores[ind_año] <- param_graficas$azulCielo #Campaña elegida: azul
    
    colores_años <- rep('darkmagenta', length(tot_tram$AAAA))  # Por defecto todos los años en gris
    colores_años[tot_tram$AAAA == año_sele] <- param_graficas$azulCielo  # Año seleccionado en azul
    
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # Ajustar el código para que se utilicen los colores personalizados
    if(any(which(tram == param$tipo_tram_nac) == 1 | which(tram == param$tipo_tram_nac) == 8)){
      plot_ly(tot_tram, x = ~AAAA, y = ~Tram_sele,
              type = 'bar',
              marker = list(color = ifelse(tot_tram$Tram_sele >= 0, 
                                           colores_años, '#FA0751'),   #ifelse(tot_tram$Tram_sele >= 0, 'darkmagenta', '#FA0751'), 
                            name = 'Total de movimientos'))  %>% 
        layout(title = "",
               xaxis = list(title = "Año", tickvals = tot_tram$AAAA, 
                            ticktext = tot_tram$AAAA ),
               yaxis = list(title = tram),
               barmode = 'overlay') %>%
        config(locale = "es")
    }else{
      if(any(which(tram == param$tipo_tram_nac) >= 2 & which(tram == param$tipo_tram_nac) <= 10)){
        # Se corrige esta parte del código 10-nov-2025
        # plot_ly(tot_tram, x = ~AAAA, y = ~tod_mov,
        #         type = 'bar',
        #         line = list(color = colores_años), name = 'Total de movimientos')  %>% 
        #   add_trace(y = ~Tram_sele, name = tram, 
        #             marker = list(color = colores_años)) %>%  # Colores definidos para cada año
        #   layout(title = "",
        #          xaxis = list(title = "Año", tickvals = tot_tram$AAAA, ticktext = tot_tram$AAAA ),
        #          yaxis = list(title = tram),
        #          barmode = 'overlay') %>%
        #   config(locale = "es")
        
        plot_ly(data = tot_tram, x = ~AAAA, y = ~tod_mov,
                type = 'bar',
                marker = list(color = colores_años),  # ✅ corregido
                name = 'Total de movimientos') %>% 
          add_trace(y = ~Tram_sele, 
                    name = tram, 
                    marker = list(color = colores_años)) %>%  # colores definidos para cada año
          layout(title = "",
                 xaxis = list(title = "Año", tickvals = tot_tram$AAAA, ticktext = tot_tram$AAAA),
                 yaxis = list(title = tram),
                 barmode = 'overlay') %>%
          config(locale = "es")
        
      }else{
        plot_ly(tot_tram, x = ~AAAA, y = ~Tram_sele,
                type = 'bar',
                marker = list(color = ifelse(tot_tram$Tram_sele >= 0, 
                                             colores_años, '#FA0751'), 
                              name = 'Total de movimientos'))  %>% 
          layout(title = "",
                 xaxis = list(title = "Año", tickvals = tot_tram$AAAA, 
                              ticktext = tot_tram$AAAA ),
                 yaxis = list(title = tram),
                 barmode = 'overlay') %>%
          config(locale = "es")
      }
    }
  })
  
  gc() #' Libera memoria después de la generación de la             figura 4 ============
  
  #27/08/2024
  output$text_graf_ind_tram_edo <- renderText({   
    mov_sele <- input$tipo_tram_edo
    
    if(which(mov_sele == param$tipo_tram_nac) == 1){
      paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), "; 
      donde se muestra el ", mov_sele,  ", en cada año.") # cuando se elige un trámite
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 1)){
        paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), "; 
      se hace la comparación de total de trámites (movimientos exitosos) 
      con el total de ", mov_sele,  ", en cada año.") # cuando se elige un trámite
        
      } else{
        paste0("La gráfica muestra el porcentaje de ", mov_sele, " por año, 
      desde 2008 hasta ", max(param$años), ".") #cuando se elige un indicador
      }
    }
  }) 
  
  #' Gráfica de barras por distrito, del movimiento seleccionado por año. Fig. 5 =======
  output$tipo_mov_edo_año <- renderPlotly({
    # Se selecciona año y tipo de movimiento
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_año_tipo <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             estado %in% edo_ele,
             distrito != 0) %>%
      group_by(AAAA, estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("EDODTO", "PD_LN"))) %>%
      filter(DISTRITO != 0 & ESTADO == edo_ele,) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("ESTADO", "DISTRITO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("ESTADO", "DISTRITO"))
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("DISTRITO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("distrito" = "DISTRITO"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c(distrito = "CveDto", "Cabecera", "Superficie")))
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- left_join(movs_año_tipo, sup_dto, by = "distrito")
    
    movs_año_tipo <- movs_año_tipo %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Cabecera", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio", 
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c(Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- cbind(movs_año_tipo, selec)
    
    movs_año_tipo <- movs_año_tipo %>%
      filter(Tram_sele != Inf)
    
    # Se ordenan la variables de acuerdo al valor del tramite o indicador
    movs_año_tipo$distrito <- factor(movs_año_tipo$distrito,
                                     levels = movs_año_tipo$distrito[order(movs_año_tipo$Tram_sele,
                                                                           decreasing = F)])
    
    Med <- round(mean(movs_año_tipo$Tram_sele), 2)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      plot_ly(movs_año_tipo, x = ~distrito, y = ~Tram_sele,
              type = 'bar',
              name = mov_sele,
              marker = list(color = ifelse(movs_año_tipo$Tram_sele >= 0, 'darkmagenta', '#FA0751')))  %>% 
        add_trace(x = ~distrito, y = rep(Med, length(movs_año_tipo$distrito)), 
                  type = 'scatter', 
                  mode = 'lines+markers',              # Solo líneas, sin marcadores
                  line = list( color = 'black', width = 2), # Línea continua
                  name = 'Media',
                  marker = list(size = 0)) %>%
        layout(title = "",
               xaxis = list(title = "Distrito"),
               yaxis = list(title = mov_sele),
               legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
               barmode = 'overlay') %>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_tram_edo_dto <- renderText({
    mov_sele <- input$tipo_tram_edo
    
    if(which(mov_sele == param$tipo_tram_nac) <= 10){
      "La gráfica se construyó con el número total del trámite seleccionado
        durante el año elegido, para cada Distrito"# cuando se elige un trámite  
    } else{
      "La gráfica muestra el porcentaje del indicador seleccionado por Estado, durante 
          el año elegido" #cuando se elige un indicador
    }
  })
  
  # Texto del Mapa con el tipo de trámite y año seleccionado.
  output$map_or_message_edo_1 <- renderUI({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Si no hay datos, muestra un mensaje
      tags$div(
        style = "display: flex; justify-content: center; align-items: center; height: 100%; font-size: 30px; color: red;",
        "Las Reincorporaciones se implementan a partir de 2015"
      )
    } else {
      # Si hay datos, muestra el mapa
      leafletOutput("map1_edo", height = 800)
    }
  })
  
  # Mapa con el tipo de trámite y año seleccionado. Fig. 6
  output$map1_edo <- renderLeaflet({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    mov_sele <- input$tipo_tram_nac
    año_sele <- as.numeric(input$años_edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      edo_ele <- which(param$Edos == input$nom_Edo)
    }else{
      edo_ele <- which(param$Edos == input$nom_Edo)
    }
    
    movs_año_tipo <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             distrito != 0) %>% 
      select(-all_of(c("AAAA_MM", "distrito"))) %>% 
      group_by(AAAA, estado) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la 
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO != 0 & ESTADO <= 32) %>% 
      ungroup()
    
    colnames(ln_año_sele) <- c("Entidad",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "Entidad")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("Entidad", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("estado" = "Entidad"))
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of(c(cve_Edo ="Cve_edo", "Superficie"))) %>% 
      group_by(cve_Edo) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() 
    
    sup_edo <- left_join(sup_edo, coord_edo, by = "cve_Edo")
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- cbind(movs_año_tipo, sup_edo)
    
    movs_año_tipo <- movs_año_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "cve_Edo", "Superficie", "longitud", "latitud", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c(Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- cbind(movs_año_tipo, selec)
    
    # Se agrega el nombre del estado
    movs_año_tipo <- data.frame(movs_año_tipo, Estado = param$Edos,
                                stringsAsFactors = F)
    
    # Agregamos el shape
    num_año_el <- which(año_sele == param$años)
    
    if (num_año_el <= 15) { # La condición debe devolver TRUE o FALSE
      EDOS <- EDOS_2020
    } else {
      EDOS <- EDOS_2023
    } 
    
    #Se transforman los datos para tener la proyección adecuada
    Edo_INE_4326 <- EDOS %>% st_transform(4326)
    
    Edo_INE_4326 <- ms_simplify(Edo_INE_4326, keep = 1) # keep reduce el número de vértices
    
    #Se relacionan las tablas con el SNM y el shape
    Edo_INE_4326 <- Edo_INE_4326 %>% 
      left_join(movs_año_tipo, by = c("ENTIDAD" = "estado"))
    
    #' #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' #' min y máx del tramite
    valores <- seq(min(Edo_INE_4326$Tram_sele), 
                   max(Edo_INE_4326$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = Edo_INE_4326$Tram_sele)
    
    prom <- mean(Edo_INE_4326$Tram_sele)
    desv_std <- sd(Edo_INE_4326$Tram_sele)
    minimo <- min(Edo_INE_4326$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      Edo_INE_4326 <- Edo_INE_4326 %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - desv_std, 0) ~ "Muy bajo",
            Tram_sele > round(prom - desv_std, 0) & Tram_sele <= round(prom - 0.5 * desv_std, 0) ~ "Bajo",
            Tram_sele > round(prom - 0.5 * desv_std, 0) & Tram_sele <= round(prom + 0.5 * desv_std, 0) ~ "Medio",
            Tram_sele > round(prom + 0.5 * desv_std, 0) & Tram_sele <= round(prom + desv_std, 0) ~ "Alto",
            Tram_sele > round(prom + desv_std, 0) ~ "Muy alto"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10  & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripcion usando mutate y case_when
        Edo_INE_4326 <- Edo_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - (minimo * 2) ~ "Muy bajo",
              Tram_sele > prom - (minimo * 2) & Tram_sele <= prom - minimo ~ "Bajo",
              Tram_sele > prom - minimo & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (desv_std * 2) ~ "Alto",
              Tram_sele > prom + (desv_std * 2) ~ "Muy alto"
            )
          )
      }else{
        Edo_INE_4326 <- Edo_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 2 * desv_std ~ "Muy bajo",
              Tram_sele > prom - 2 * desv_std & Tram_sele <= prom - desv_std ~ "Bajo",
              Tram_sele > prom - desv_std & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + 2 * desv_std ~ "Alto",
              Tram_sele > prom + 2 * desv_std ~ "Muy alto"
            )
          )
      }
    }
    
    # Selección del Estado
    Edo_INE_4326 <- Edo_INE_4326 %>% 
      filter(ENTIDAD %in% edo_ele)
    
    # Etiquetas 
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                  paste0("(", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                  paste0("(", prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                  paste0("(", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                  paste0("(", "Mayor a ", prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
      }else{
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + 2 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + 2 * desv_std, 2), big.mark = ",", scientific = F),")", " Muy alto"))
      }
    }
    
    # Se generan las capas de los rangos 
    gpo1 <- Edo_INE_4326 %>% filter(rango %in% "Muy bajo")
    gpo2 <- Edo_INE_4326 %>% filter(rango %in% "Bajo")
    gpo3 <- Edo_INE_4326 %>% filter(rango %in% "Medio")
    gpo4 <- Edo_INE_4326 %>% filter(rango %in% "Alto")
    gpo5 <- Edo_INE_4326 %>% filter(rango %in% "Muy alto")
    
    # Agrupar los dataframes en una lista
    grupos_sf <- list(gpo1, gpo2, gpo3, gpo4, gpo5)
    
    # Definir los nombres de los grupos y los colores correspondientes
    nombres_grupos <- c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy alto")
    colores <- c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177")
    
    
    #Se definen las etiquetas con el nombre del Estado y el valor del Trámite
    eti_gpo1 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo1$Estado, prettyNum(gpo1$Tram_sele, 
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo2 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo2$Estado, prettyNum(gpo2$Tram_sele, 
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo3 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo3$Estado, prettyNum(gpo3$Tram_sele,
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo4 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo4$Estado, prettyNum(gpo4$Tram_sele,
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo5 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/> 
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo5$Estado, prettyNum(gpo5$Tram_sele, 
                                               big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    # Agrupar las etiquetas en una lista
    etiquetas <- list(eti_gpo1, eti_gpo2, eti_gpo3, eti_gpo4, eti_gpo5)
    
    # cve_1_edo <- which(input$nom_Edo == param$nom_Edos)
    ind_1_edo <- which(edo_ele == Edo_INE_4326$ENTIDAD)
    un_edo <- Edo_INE_4326[ind_1_edo,]
    
    # Crear el mapa Leaflet
    mapa <- leaflet() %>% 
      setView(lng =  Edo_INE_4326$longitud, lat = Edo_INE_4326$latitud,zoom = 6.5) %>% #Centro de México
      addTiles() %>% 
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite",
                       options = providerTileOptions(opacity = 0.8))
    
    # Añadir los grupos al mapa, solo si tienen datos
    for (i in seq_along(grupos_sf)) {
      if (nrow(grupos_sf[[i]]) > 0) {  # Verificar si el grupo tiene registros
        mapa <- mapa %>%
          addPolygons(data = Edo_INE_4326,
                      weight = 4,
                      color = "Black",
                      fillOpacity = 0,
                      group = "contorno_edos") %>%
          addPolygons(data = grupos_sf[[i]], 
                      weight = 2,
                      fillColor = colores[i], 
                      fillOpacity = input$slide_dec,
                      color = "Purple", 
                      group = nombres_grupos[i],
                      label = etiquetas[[i]])
      }
    }
    
    # Filtrar los nombres de los grupos que realmente se añadieron al mapa
    grupos_con_datos <- nombres_grupos[sapply(grupos_sf, nrow) > 0]
    
    # Añadir control de capas
    mapa <- mapa %>%
      addLayersControl(
        baseGroups = c("Mapa", "Satélite"),
        overlayGroups = grupos_con_datos,
        options = layersControlOptions(collapsed = FALSE) # Control expandido por defecto
      ) %>% 
      addLegend(pal = rangos,
                values = valores,
                opacity = 3,
                title = "Rangos:",
                position = "bottomleft",
                labFormat = function(type, cuts, p) {   #' Personaliza las etiquetas de la leyenda
                  labels
                })
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    # Mostrar el mapa
    mapa
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Gráfica de Áreas por tipo de movimiento y año según mes. Fig. 7  ===========
  output$tipo_mov_mes_edo <- renderPlotly({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_mes_x_tipo <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             estado %in% edo_ele,
             distrito != 0) %>%
      mutate(Año_Mes = paste0(AAAA_MM, "01"),
             Año = as.numeric(substr(Año_Mes, 1, 4)),
             Mes = as.numeric(substr(Año_Mes, 5,6))) %>%
      mutate(Fecha = as.Date(Año_Mes, format = "%Y%m%d")) %>%
      group_by(Fecha) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("EDODTO", "PD_LN"))) %>%
      filter(ESTADO %in% edo_ele,
             DISTRITO != 0) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("ESTADO", "DISTRITO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("ESTADO", "DISTRITO"))
    
    meses_años <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008 & Año <= 2024) %>% 
      select(Año, Mes) %>%
      distinct() %>%
      group_by(Año) %>%
      # Seleccionar el mes más cercano a junio (6) por año
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      mutate(Año_mes =paste0(Año, "0", Mes)) %>% 
      ungroup()
    
    dic_2024 <- data.frame(Año = 2025, Mes = 12, Año_mes = 202412)
    
    meses_años <- rbind(meses_años, dic_2024)
    
    ln_año_sele <- left_join(meses_años, ln_año_sele, by = c("Año_mes" = "variable"))
    
    if(año_sele == 2025){
      ln_año_sele <- ln_año_sele %>% 
        filter(Año_mes == 202412) %>% 
        select(all_of(c("value", "Mes")))
    }else{
      ln_año_sele <- ln_año_sele %>% 
        filter(Año == año_sele) %>% 
        select(all_of(c("value", "Mes")))
    }
    
    colnames(ln_año_sele) <- c("LN","Mes")
    
    ln_año_sele <- sum(ln_año_sele[ , 1])
    ln_año_sele <- rep(ln_año_sele, nrow(movs_mes_x_tipo)) %>% 
      as.data.frame()
    
    colnames(ln_año_sele) <- c("LN")
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, ln_año_sele)
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() %>% 
      select(all_of("Superficie"))
    
    sup_edo <- as.numeric(rep(sup_edo$Superficie,dim(movs_mes_x_tipo)[1])) %>% 
      as.data.frame()
    
    colnames(sup_edo) <- "Superficie"
    
    # Se unen los dataframes de movimientos y superficie
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, sup_edo)
    
    movs_mes_tipo <- movs_mes_x_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_mes_tipo) <- c("Fecha", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    # convierte la fecha a solo mes
    movs_mes_tipo <- movs_mes_tipo  %>% 
      mutate(Meses = lubridate::month(Fecha, label = TRUE, abbr = FALSE))
    
    selec <- movs_mes_tipo  %>% 
      select(all_of(c(mov_sele = mov_sele, tod_mov = "Total de movimientos")))
    
    movs_mes_tipo <- cbind(movs_mes_tipo, selec)
    
    # Crear el dataframe con todos los meses
    todos_los_meses <- data.frame(Meses = param$meses)
    
    # Convertir a caracter ambas columnas para evitar problemas de unión
    movs_mes_tipo$Meses <- as.character(movs_mes_tipo$Meses)
    todos_los_meses$Meses <- as.character(todos_los_meses$Meses)
    
    # Unir y asegurarse de mantener el orden correcto
    movs_mes_tipo <- todos_los_meses %>%
      left_join(movs_mes_tipo, by = "Meses") %>%
      mutate(Meses = factor(Meses, levels = param$meses)) %>%
      arrange(Meses)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      if (which(mov_sele == param$tipo_tram_nac) != 1 & 
          which(mov_sele == param$tipo_tram_nac) != 8 & 
          which(mov_sele == param$tipo_tram_nac) <= 10){
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele)) %>%
          config(locale = "es")
      }else{
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele, tickformat = '.2s')) %>%
          config(locale = "es")
      }
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  # Caja: Número de estados según rango del trámite/LN (porcentaje). Fig. 8
  output$caja_edo <- renderPlotly({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             distrito != 0) %>% 
      select(-all_of(c("AAAA", "AAAA_MM"))) %>% 
      group_by(estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      ungroup() %>% 
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "estado", "CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto", "edo", "Distrito", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "Intra",
                             "Inter", "edo_dto", "LN", "edo", "dto", "Superficie", "Tasa de Atracción-Expulsión",
                             "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                             "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>% 
      select(all_of(c(tram_sele = mov_sele)))
    
    datos_caja <- cbind(datos_aux, selec) %>% 
      filter(tram_sele != 0)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      ind_edo <- which(datos_caja$edo == input$nom_Edo) - 1
      
      plot_ly(datos_caja,y = ~tram_sele, type = "box", boxpoints = "all", 
              text = ~paste('Dto ',distrito,
                            '</br>',edo),
              jitter = 0.3, name = mov_sele, 
              fillcolor = param_graficas$rosaINE,
              line = list(color = param_graficas$morado, width = 2),
              selectedpoints = ind_edo,
              unselected = list(marker = list(color = param_graficas$azulCielo,
                                              opacity = param_graficas$opac_marker)),
              selected = list(marker = list(color = param_graficas$rosaINE,
                                            size = param_graficas$size_marker)),
              pointpos = param_graficas$ub_puntos_boxplot) %>%
        layout(title=paste0("Distribución de ", mov_sele, " \ndurante ", año_sele, " a nivel Municipal"),
               font = list(size = param$font_size),
               margin = list(l = 0,
                             r = 0,
                             b = 15,
                             t = 60,
                             pad = 0),
               xaxis = list(title = '',zeroline = F),
               yaxis = list(title = mov_sele, zeroline = F))%>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Histograma: Distritos por trámite y año. Fig. 9     =====================
  output$hist_edo <- renderPlotly({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "Intra",
                             "Inter", "edo_dto", "LN", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>%
      select(all_of(c("edo_dto", tram_sele = mov_sele))) 
    
    selec_edo <- datos_aux %>%
      filter(estado %in% edo_ele) %>% 
      select(all_of(c("edo_dto", tram_sele_edo = mov_sele)))  
    
    datos <- left_join(selec, selec_edo, by = "edo_dto")
    
    datos_nac <- datos %>% 
      select(all_of(c(Tram = "tram_sele")))
    
    datos_edo <- datos %>% 
      select(all_of(c(Tram = "tram_sele_edo")))
    
    val_inf <- datos_nac %>% 
      filter(Tram  != Inf)
    
    # filtra los posibles errores al calcular
    datos_nac <- datos_nac %>% filter_all(all_vars(is.finite(.)))
    
    # Se genera el histograma
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        )
    }else{
      # Se calcúla el PROMEDIO y DESVIACIÓN ESTANDAR
      prom <- mean(datos_nac$Tram)
      desv_std <- sd(datos_nac$Tram)
      
      breaks <- switch (mov_sele,
                        "Inscripciones" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Cambios de domicilio" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Correcciones" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Reposiciones" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Reincorporaciones" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Reemplazos" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Total de movimientos" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Saldo Neto Migratorio" = c(min(datos_nac$Tram)-0.01,  prom - 0.5 * desv_std, prom - 0.25 *desv_std, prom + 0.25 * desv_std, prom+0.5*desv_std, max(datos_nac$Tram)+1),
                        "Inmigrantes" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Emigrantes" = c(min(datos_nac$Tram)-0.01,  10, 50, prom + desv_std, prom+(desv_std*2), max(datos_nac$Tram)+1),
                        "Densidad electoral" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1),
                        "Tasa de Empadronamiento por Inscripción" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de Actualización por Inmigración" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de Actualización por Emigración" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de Actualización por Cambio de domicilio" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de reposición de la CPV" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de corrección de datos en CPV" = c(min(datos_nac$Tram)-1, prom-desv_std, prom-0.5*desv_std, prom+0.5*desv_std, prom+desv_std, max(datos_nac$Tram)+1)*1,
                        "Tasa de reemplazo de la CPV" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*1,
                        "SNM ponderado" = c(min(datos_nac$Tram)-1,  prom - 2 * desv_std, prom - desv_std, prom+desv_std, prom+2*desv_std, max(datos_nac$Tram)+1)*10)
      
      # Se generan las etiquetas
      labels <- paste(breaks[-length(breaks)], breaks[-1], sep = "-")
      
      # Función para asignar datos a los rangos
      assign_to_range <- function(values, breaks, labels) { #'
        cut(values, breaks = breaks, labels = labels, include.lowest = TRUE, right = FALSE)
      }
      
      # Asignar los datos globales a los rangos
      ranges_globales_nac <- assign_to_range(datos_nac$Tram, breaks, labels)
      ranges_globales_edo <- assign_to_range(datos_edo$Tram, breaks, labels)
      
      # Crear un data frame con los datos y los rangos
      datos_nac <- data.frame(
        Rango = factor(ranges_globales_nac, levels = labels),  # Asegurar que los niveles están en el orden correcto
        Tram = datos_nac)
      
      datos_edo <- data.frame(
        Rango = factor(ranges_globales_edo, levels = labels),  # Asegurar que los niveles están en el orden correcto
        Tram = datos_edo)
      
      # Contar los valores por categoría
      datos_nac <- table(datos_nac$Rango)
      datos_nac <- as.data.frame(datos_nac)
      
      datos_edo <- table(datos_edo$Rango)
      datos_edo <- as.data.frame(datos_edo)
      
      # se genera el porcentaje dentro de los rangos
      num_dtos_nac <- dim(val_inf)[1]
      num_dtos_nac <- as.numeric(rep(num_dtos_nac,dim(datos_nac)[1]))
      
      datos_nac <- cbind(datos_nac, num_dtos_nac)
      
      datos_nac <- datos_nac %>% 
        mutate(porc = Freq / num_dtos_nac)
      
      num_dtos_edo <-  dim(datos_aux %>% 
                             filter(estado %in% edo_ele))[1]
      num_dtos_edo <- as.numeric(rep(num_dtos_edo,dim(datos_edo)[1]))
      
      datos_edo <- cbind(datos_edo, num_dtos_edo)
      
      datos_edo <- datos_edo %>% 
        mutate(porc = Freq / num_dtos_edo)
      
      # Crear el gráfico de columnas
      plot_ly(datos_nac, x = ~Var1, y = ~porc, type = 'bar', name = 'Nacional',
              color = I(param_graficas$moradoClaro)) %>% 
        add_trace(y = ~datos_edo$porc, name = input$nom_Edo,
                  marker = list(line = list(color = 'black', width = 2)),
                  color = I(param_graficas$rosa),
                  opacity = 0.5) %>%  # Ajusta la transparencia aquí, por ejemplo, 0.5 para 50% de transparencia
        layout(font = list(size = param$font_size),
               margin = list(l = 10,
                             r = 10,
                             b = 10,
                             t = 60,
                             pad = 0),
               xaxis = list(title = paste0("Nivel del indicador: ", mov_sele),
                            tickangle = 0,
                            tickvals = labels,
                            ticktext = c("Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")),
               yaxis = list(title = "Porcentaje de Distritos",
                            tickformat = '.0%'),
               barmode = 'overlay')%>% 
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_caja_hist_edo <- renderText({
    mov_sele <- input$tipo_tram_edo
    año_sele <- as.numeric(input$años_edo)
    
    if(which(mov_sele == param$tipo_tram_nac) <= 10){
      paste0("Se observa la comparación, de manera mensual, del ", mov_sele, 
             " con el total de movimientos realizados en ", año_sele)# cuando se elige un trámite  
    } else{
      paste0("Se observa el comportamiento, de manera mensual, de ", mov_sele, 
             " durante ", año_sele)# cuando se elige un trámite
    }
    
  })
  
  #' Cuadro de DISTRITOS con el top MAS de movimientos o indicador. Fig. 10   ==========
  output$top_edo_año_mas <- DT::renderDataTable({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_sele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0,
             estado %in% edo_sele) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0,
             ESTADO %in% edo_sele) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      filter(Cve_edo %in% edo_sele) %>% 
      select(all_of(c("CveEdo_CveDto", "estado", "CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto","edo", "CveDto", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "SNM por Emigración",
                             "SNM por Inmigración", "edo_dto", "LN", "Estado", "Distrito", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux  %>% 
      select(all_of(c(Tram_sele = mov_sele)))
    
    datos_aux <- cbind(datos_aux, selec)
    
    if(which(mov_sele == param$tipo_tram_nac) >= 11){
      datos <- datos_aux %>% 
        select(all_of(c("Estado"= "estado", "Distrito" = "distrito",
                        switch(mov_sele,
                               "Densidad electoral" = "Superficie",
                               "Tasa de Empadronamiento por Inscripción" = "Inscripciones",
                               "Tasa de Actualización por Inmigración" = "Inmigrantes",
                               "Tasa de Actualización por Emigración" = "Emigrantes",
                               "Tasa de Actualización por Cambio de domicilio" = "Cambios de domicilio",
                               "Tasa de reposición de la CPV" = "Reposiciones",
                               "Tasa de corrección de datos en CPV" = "Correcciones",
                               "Tasa de reemplazo de la CPV" = "Reemplazos",
                               "SNM ponderado" = "Saldo Neto Migratorio"), "LN", "Tram_sele"))) %>% 
        filter(Tram_sele != Inf) %>% 
        as.data.frame()
      
      top_mas <- datos %>% 
        filter(Tram_sele != 0) %>% 
        arrange(desc(Tram_sele)) %>% 
        #head(3)
        head(3) #DIANA
      
      colnames(top_mas) <- c(colnames(top_mas)[-5], mov_sele)
      
      rownames(top_mas) <- NULL
    }else{
      datos <- datos_aux %>%
        select(all_of(c("Estado" = "estado", "Distrito" = "distrito", tram_sele = "Tram_sele"))) %>% 
        filter(tram_sele != Inf) %>% 
        as.data.frame()
      
      top_mas <- datos %>% 
        filter(tram_sele != 0) %>% 
        arrange(desc(tram_sele)) %>% 
        #head(3)
        head(3) #DIANA
      
      colnames(top_mas) <- c("Estado", "Distrito", mov_sele)
      
      rownames(top_mas) <- NULL
    }
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    }else{
      if(which( mov_sele == param$tipo_tram_nac) <= 10){
        DT::datatable(
          data = top_mas,
          extensions = 'Buttons',
          options = list(
            pageLength = 33,
            columnDefs = list(
              list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 1:2)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_mas)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los Distritos de ", input$nom_Edo, " con la puntuación más alta de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = 3, 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }else{
        DT::datatable(
          data = top_mas,
          extensions = 'Buttons',
          options = list(
            pageLength = 33,
            columnDefs = list(
              list(className = "dt-left", targets = 1),  # Primera columna alineada a la izquierda
              list(className = "dt-center", targets = 2:length(top_mas)-1)),  # Otras columnas centradas
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_mas)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los distritos de ", input$nom_Edo, " con la puntuación más alta de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = c(3, 4), 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Cuadro de distritos con el top MENOS de movimientos o indicador. Fig. 11 ===============
  output$top_edo_año_menos <- DT::renderDataTable({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_sele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0,
             estado %in% edo_sele) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0,
             ESTADO %in% edo_sele) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      filter(Cve_edo %in% edo_sele) %>% 
      select(all_of(c("CveEdo_CveDto", "estado", "CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto","edo", "CveDto", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                             "Emigrantes", "saldodtal", "SNM por Emigración",
                             "SNM por Inmigración", "edo_dto", "LN", "Estado", "Distrito", "Superficie", 
                             "Tasa de Atracción-Expulsión", "Densidad electoral", 
                             "Tasa de Empadronamiento por Inscripción", "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux  %>% 
      select(all_of(c(Tram_sele = mov_sele)))
    
    datos_aux <- cbind(datos_aux, selec)
    
    if(which(mov_sele == param$tipo_tram_nac) >= 11){
      datos <- datos_aux %>% 
        select(all_of(c("Estado"= "estado", "Distrito" = "distrito",
                        switch(mov_sele,
                               "Densidad electoral" = "Superficie",
                               "Tasa de Empadronamiento por Inscripción" = "Inscripciones",
                               "Tasa de Actualización por Inmigración" = "Inmigrantes",
                               "Tasa de Actualización por Emigración" = "Emigrantes",
                               "Tasa de Actualización por Cambio de domicilio" = "Cambios de domicilio",
                               "Tasa de reposición de la CPV" = "Reposiciones",
                               "Tasa de corrección de datos en CPV" = "Correcciones",
                               "Tasa de reemplazo de la CPV" = "Reemplazos",
                               "SNM ponderado" = "Saldo Neto Migratorio"), "LN", "Tram_sele"))) %>% 
        filter(Tram_sele != Inf) %>% 
        as.data.frame()
      
      top_menos <- datos %>% 
        filter(Tram_sele != 0) %>% 
        arrange(desc(Tram_sele)) %>% 
        #tail(3)
        tail(3) #DIANA
      
      colnames(top_menos) <- c(colnames(top_menos)[-5], mov_sele)
      
      rownames(top_menos) <- NULL
    }else{
      datos <- datos_aux %>%
        select(all_of(c("Estado", "Distrito", tram_sele = "Tram_sele"))) %>% 
        filter(tram_sele != Inf) %>% 
        as.data.frame()
      
      top_menos <- datos %>% 
        filter(tram_sele != 0) %>% 
        arrange(desc(tram_sele)) %>% 
        #tail(3)
        tail(3) #DIANA
      
      colnames(top_menos) <- c("Estado", "Distrito", mov_sele)
      
      rownames(top_menos) <- NULL
    }
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    }else{
      if(which( mov_sele == param$tipo_tram_nac) <= 10){
        DT::datatable(
          data = top_menos,
          extensions = 'Buttons',
          options = list(
            pageLength = 33,
            columnDefs = list(
              list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 1:2)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_menos)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los distritos de ", input$nom_Edo, " con la puntuación más baja de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = 3, 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }else{
        DT::datatable(
          data = top_menos,
          extensions = 'Buttons',
          options = list(
            pageLength = 33,
            columnDefs = list(
              list(className = "dt-left", targets = 1),  # Primera columna alineada a la izquierda 10-nov-2025
              list(className = "dt-center", targets = 2:length(top_menos)-1)),  # Otras columnas centradas 10-nov-2025
            language = param$idioma_tabla,
            dom = 'Bfrtip',
            buttons = list(
              list(extend = "csv", 
                   text = "Exportar archivo en CSV", 
                   charset = "utf-8",
                   bom = T)),
            lengthMenu = nrow(top_menos)),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
            paste0("Los distritos de ", input$nom_Edo, " con la puntuación más baja de ", mov_sele, " durante ", año_sele))) %>% 
          DT::formatCurrency(columns = c(3, 4), 
                             currency = "", 
                             digits = 0, 
                             mark = ",")  # Aplica formato de miles a la columna 3
      }
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Texto del Mapa con el tipo de trámite y año seleccionado.=================
  output$map_or_message_edo_2 <- renderUI({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Si no hay datos, muestra un mensaje
      tags$div(
        style = "display: flex; justify-content: center; align-items: center; height: 100%; font-size: 30px; color: red;",
        "Las Reincorporaciones se implementan a partir de 2015"
      )
    } else {
      # Si hay datos, muestra el mapa
      leafletOutput("map2_edo", height = 800)
    }
  })
  
  #' Mapa con el tipo de trámite y año seleccionado. Fig. 12 =========
  output$map2_edo <- renderLeaflet({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_año_rel <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             distrito != 0) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      mutate(edo_dto = paste0(estado, "_",distrito)) %>% 
      ungroup() %>% 
      as.data.frame()
    
    #' # Seleccionamos el corte de la lista nominal con la 
    #' # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup() 
    ln_año_sele <- as.data.table(ln_año_sele)
    
    colnames(ln_año_sele) <- c("edo_dto",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "edo_dto")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("edo_dto", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_rel <- left_join(movs_año_rel, ln_año_sele, by = c("edo_dto"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c(edo_dto = "CveEdo_CveDto", edo ="estado", "CveDto", "Superficie"))) %>%
      group_by(edo_dto, edo, CveDto) %>%
      dplyr::summarize(Superficie = sum(Superficie)) %>%
      ungroup()
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_rel <- left_join(movs_año_rel, sup_dto, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    movs_año_rel <- movs_año_rel %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_rel) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                                "Emigrantes", "saldodtal", "SNM por Emigración",
                                "SNM por Inmigración", "edo_dto", "LN", "edo", "CveDto", "Superficie", "Tasa de Atracción-Expulsión",
                                "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec <- movs_año_rel  %>% 
      select(all_of(c("edo_dto", Tram_sele = mov_sele)))
    
    movs_año_rel <- movs_año_rel %>% 
      left_join( selec, by = c("edo_dto" = "edo_dto"))
    
    #' # Agregamos el shape del estado
    num_año_el <- which(año_sele == param$años)
    
    if (num_año_el <= 15) { # La condición debe devolver TRUE o FALSE
      EDOS <- EDOS_2020
    } else {
      EDOS <- EDOS_2023
    }
    
    #Se transforman los datos para tener la proyección adecuada
    Edo_INE_4326 <- EDOS %>% st_transform(4326) %>% 
      filter(ENTIDAD %in% edo_ele)
    
    Edo_INE_4326 <- ms_simplify(Edo_INE_4326, keep = 1) # keep reduce el número de vértices
    
    coordenada_edo <- coord_edo %>% 
      filter(cve_Edo %in% edo_ele)
    
    #' # Agregamos el shape del distrito
    num_año_ele <- which(año_sele == param$años)
    
    if (num_año_ele <= 15) { # La condición debe devolver TRUE o FALSE
      DTOS <- DTOS_2020
    } else {
      DTOS <- DTOS_2023
    }
    
    #Se transforman los datos para tener la proyección adecuada
    DTO_INE_4326 <- DTOS %>% st_transform(4326) %>% 
      mutate(edo_dto = paste0(ENTIDAD,"_",DISTRITO_F))
    
    DTO_INE_4326 <- ms_simplify(DTO_INE_4326, keep = 1) # keep reduce el número de vértices
    
    # DTO_INE_4326 <- left_join(DTO_INE_4326, movs_año_rel, by = "edo_dto")
    DTO_INE_4326 <- DTO_INE_4326 %>% 
      left_join(movs_año_rel, by = "edo_dto")
    
    DTO_INE_4326[is.na(DTO_INE_4326)] <- 0
    
    # filtra los posibles errores al calcular
    DTO_INE_4326 <- DTO_INE_4326 %>% filter(Tram_sele != Inf, Tram_sele != -Inf)
    
    #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' min y máx del tramite
    valores <- seq(min(DTO_INE_4326$Tram_sele), 
                   max(DTO_INE_4326$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = DTO_INE_4326$Tram_sele)
    
    prom <- mean(DTO_INE_4326$Tram_sele)
    desv_std <- sd(DTO_INE_4326$Tram_sele)
    minimo <- min(DTO_INE_4326$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      DTO_INE_4326 <- DTO_INE_4326 %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - (0.5*desv_std), 0) ~ "Muy bajo",
            Tram_sele > round(prom - (0.5*desv_std), 0) & Tram_sele <= round(prom - (0.25 * desv_std), 0) ~ "Bajo",
            Tram_sele > round(prom - (0.25 * desv_std), 0) & Tram_sele <= round(prom + (0.25 * desv_std), 0) ~ "Medio",
            Tram_sele > round(prom + (0.25 * desv_std), 0) & Tram_sele <= round(prom + (0.5 *desv_std), 0) ~ "Alto",
            Tram_sele > round(prom + (0.5 * desv_std), 0) ~ "Muy alto"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripción usando mutate y case_when
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= 10 ~ "Muy bajo",
              Tram_sele > 10 & Tram_sele <= 50 ~ "Bajo",
              Tram_sele > 50 & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (desv_std * 2) ~ "Alto",
              Tram_sele > prom + (desv_std * 2) ~ "Muy alto"
            )
          )
      }else{
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - (2 * desv_std) ~ "Muy bajo",
              Tram_sele > prom - (2 * desv_std) & Tram_sele <= prom - desv_std ~ "Bajo",
              Tram_sele > prom - desv_std & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (2 * desv_std) ~ "Alto",
              Tram_sele > prom + (2 * desv_std) ~ "Muy alto"
            )
          )
      }
    }
    
    # Etiquetas 
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - (0.5*desv_std), 0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                  paste0("(", prettyNum(round(prom - (0.5*desv_std), 0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - (0.25 * desv_std), 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                  paste0("(", prettyNum(round(prom - (0.25 * desv_std), 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + (0.25 * desv_std), 0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                  paste0("(", prettyNum(round(prom + (0.25 * desv_std), 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + (0.5 *desv_std), 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                  paste0("(", "Mayor a ", prettyNum(round(prom + (0.5 *desv_std), 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        labels <- c(paste0("(", "Menor a ", prettyNum(round(10,0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(10,0), big.mark = ",", scientific = F)," - ",  prettyNum(round(50, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(50, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std,0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
      }else{
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - (2 * desv_std), 2), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - (2 * desv_std), 2), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round( prom + (2 * desv_std), 2), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round( prom + (2 * desv_std), 2), big.mark = ",", scientific = F),")", " Muy alto"))
      }
    }
    
    # Seleccion del estado
    DTO_INE_4326 <- DTO_INE_4326 %>%
      filter(ENTIDAD %in% edo_ele)
    
    # Se generan las capas de los rangos 
    gpo1 <- DTO_INE_4326 %>% filter(rango %in% "Muy bajo")
    gpo2 <- DTO_INE_4326 %>% filter(rango %in% "Bajo")
    gpo3 <- DTO_INE_4326 %>% filter(rango %in% "Medio")
    gpo4 <- DTO_INE_4326 %>% filter(rango %in% "Alto")
    gpo5 <- DTO_INE_4326 %>% filter(rango %in% "Muy alto")
    
    # Agrupar los dataframes en una lista
    grupos_sf <- list(gpo1, gpo2, gpo3, gpo4, gpo5)
    
    # Definir los nombres de los grupos y los colores correspondientes
    nombres_grupos <- c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy alto")
    colores <- c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177")
    
    #Se definen las etiquetas con el nombre del Estado y el valor del Trámite 10-nov-2025 agrega etiqueta "Distrito: "
    eti_gpo1 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo1$edo, gpo1$DISTRITO_F, prettyNum(gpo1$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo2 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo2$edo, gpo2$DISTRITO_F, prettyNum(gpo2$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo3 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo3$edo, gpo3$DISTRITO_F, prettyNum(gpo3$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo4 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo4$edo, gpo4$DISTRITO_F, prettyNum(gpo4$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo5 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>Distrito: %s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo5$edo, gpo5$DISTRITO_F, prettyNum(gpo5$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    # Agrupar las etiquetas en una lista
    etiquetas <- list(eti_gpo1, eti_gpo2, eti_gpo3, eti_gpo4, eti_gpo5)
    
    # Crear el mapa Leaflet
    map2 <- leaflet() %>% 
      addTiles() %>% #Mapa base
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite",
                       options = providerTileOptions(opacity = 0.8)) %>%
      addPolygons(data = Edo_INE_4326,
                  weight = 4,
                  color = "Black",
                  fillOpacity = 0,
                  group = "contorno_edos")
    
    # Añadir los grupos al mapa, solo si tienen datos
    for (i in seq_along(grupos_sf)) {
      if (nrow(grupos_sf[[i]]) > 0) {  # Verificar si el grupo tiene registros
        map2 <- map2 %>%
          addPolygons(data = grupos_sf[[i]], 
                      weight = 2,
                      fillColor = colores[i], 
                      fillOpacity = input$slide_dec,
                      color = "Purple", 
                      group = nombres_grupos[i],
                      label = etiquetas[[i]])
      }
    }
    
    
    
    
    # Filtrar los nombres de los grupos que realmente se añadieron al mapa
    grupos_con_datos <- nombres_grupos[sapply(grupos_sf, nrow) > 0]
    
    # Añadir control de capas
    map2 <- map2 %>%
      addLayersControl(baseGroups = c("Mapa", "Satélite"),
                       overlayGroups = grupos_con_datos, # Solo incluir grupos con datos
                       options = layersControlOptions(collapsed = FALSE) # Control expandido por defecto
      ) %>% 
      addLegend(pal = rangos,
                values = valores,
                opacity = 3,
                title = "Rangos:",
                position = "bottomleft",
                labFormat = function(type, cuts, p) {   #' Personaliza las etiquetas de la leyenda
                  labels
                })
    # Mostrar el mapa
    map2
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Tabla con el número de distritos por estado según su rango. Fig. 13==========
  output$rangos_dtos_edo <- DT::renderDataTable({
    año_sele <- as.numeric(input$años_edo)
    mov_sele <- input$tipo_tram_edo
    edo_ele <- which(param$Edos == input$nom_Edo)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    movs_año_rel <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele, 
             distrito != 0) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      mutate(edo_dto = paste0(estado, "_",distrito)) %>% 
      as.data.frame()
    
    #' # Seleccionamos el corte de la lista nominal con la 
    #' # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>% 
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("edo_dto",nombres_col)
    ln_año_sele <- as.data.table(ln_año_sele)
    
    ln_año_sele <- data.table::melt(ln_año_sele, id.vars = "edo_dto")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("edo_dto", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_rel <- left_join(movs_año_rel, ln_año_sele, by = c("edo_dto"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c(edo_dto = "CveEdo_CveDto", edo ="estado", "CveDto", "Superficie"))) %>%
      group_by(edo_dto, edo, CveDto) %>%
      dplyr::summarize(Superficie = sum(Superficie)) %>%
      ungroup()
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_rel <- left_join(movs_año_rel, sup_dto, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    movs_año_rel <- movs_año_rel %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_rel) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio","Inmigrantes", "Emigrantes",
                                "saldodtal", "Intra", "Inter", "edo_dto", "LN", "edo", "Distrito", "Superficie", 
                                "Tasa de Atracción-Expulsión", "Densidad electoral", 
                                "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec <- movs_año_rel  %>% 
      select(all_of(c("edo_dto", Tram_sele = mov_sele)))
    
    movs_año_rel <- left_join(movs_año_rel, selec, by = "edo_dto")
    
    movs_año_rel[is.na(movs_año_rel)] <- 0
    
    # filtra los posibles errores al calcular
    movs_año_rel <- movs_año_rel %>% filter(Tram_sele != Inf, Tram_sele != -Inf) 
    
    #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' min y máx del tramite
    valores <- seq(min(movs_año_rel$Tram_sele), 
                   max(movs_año_rel$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = movs_año_rel$Tram_sele)
    
    prom <- mean(movs_año_rel$Tram_sele)
    desv_std <- sd(movs_año_rel$Tram_sele)
    minimo <- min(movs_año_rel$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      movs_año_rel <- movs_año_rel %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - 0.5*desv_std, 0) ~ "uno",
            Tram_sele > round(prom - 0.5*desv_std, 0) & Tram_sele <= round(prom - 0.25 * desv_std, 0) ~ "dos",
            Tram_sele > round(prom - 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.25 * desv_std, 0) ~ "tres",
            Tram_sele > round(prom + 0.25 * desv_std, 0) & Tram_sele <= round(prom + 0.5 *desv_std, 0) ~ "cuatro",
            Tram_sele > round(prom + 0.5 * desv_std, 0) ~ "cinco"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10  & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripción usando mutate y case_when
        movs_año_rel <- movs_año_rel %>%
          mutate(
            rango = case_when(
              Tram_sele <= 10 ~ "uno",
              Tram_sele > 10 & Tram_sele <= 50 ~ "dos",
              Tram_sele > 50 & Tram_sele <= prom + desv_std ~ "tres",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (desv_std * 2) ~ "cuatro",
              Tram_sele > prom + (desv_std * 2) ~ "cinco"
            )
          )
      }else{
        movs_año_rel <- movs_año_rel %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 2 * desv_std ~ "uno",
              Tram_sele > prom - 2 * desv_std & Tram_sele <= prom - desv_std ~ "dos",
              Tram_sele > prom - desv_std & Tram_sele <= prom + desv_std ~ "tres",
              Tram_sele > prom + desv_std & Tram_sele <= prom + 2 * desv_std ~ "cuatro",
              Tram_sele > prom + 2 * desv_std ~ "cinco"
            )
          )
      }
    }
    
    # Seleccion del Estado
    movs_año_rel <- movs_año_rel %>% 
      filter(estado %in% edo_ele) %>% 
      select(all_of(c( "Distrito", "Tram_sele", "rango")))
    
    # Se cuentan el numero de distritos según el rango
    movs_año_rel <- movs_año_rel %>%
      group_by(Distrito, Tram_sele, rango) %>%
      dplyr::summarise(Frecuencia = n(), .groups = 'drop')
    
    movs_año_rel <- pivot_wider(movs_año_rel, 
                                names_from = rango, 
                                values_from = Frecuencia,
                                values_fill = list(Frecuencia = 0))
    
    # # Se suman las filas y se agrega al dataframe
    # movs_año_rel$Total <- rowSums(movs_año_rel[, -c(1, 2)]) # 05-nov-2025 se comenta
    
    # Se suman las columnas y se agrega al dataframe
    dtos <- colSums(movs_año_rel[, -c(1, 2)])
    
    dtos <- c(input$nom_Edo, 0, dtos)
    
    # Agregar una fila con los totales al final
    movs_año_rel <- rbind(dtos, movs_año_rel)
    
    # Aplicar prettyNum a las columnas 2 a n
    movs_año_rel[, 2:ncol(movs_año_rel)] <- lapply(movs_año_rel[, 2:ncol(movs_año_rel)], prettyNum, big.mark = ",")
    
    # Definir el mapeo de nombres actuales a los nombres deseados
    mapeo_nombres <- c("uno" = "Muy bajo", 
                       "dos" = "Bajo", 
                       "tres" = "Medio", 
                       "cuatro" = "Alto", 
                       "cinco" = "Muy alto")
    
    # Renombrar las columnas si existen en el dataframe
    nombres_actuales <- names(movs_año_rel)
    nombres_renombrados <- ifelse(nombres_actuales %in% names(mapeo_nombres), 
                                  mapeo_nombres[nombres_actuales], 
                                  nombres_actuales)
    names(movs_año_rel) <- nombres_renombrados
    
    # Definir el orden deseado incluyendo las columnas que siempre deben estar presentes
    orden_deseado <- c("Distrito", "Tram_sele", "Total", "Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")
    
    # Reordenar las columnas, colocando primero las deseadas y luego cualquier otra columna restante
    movs_año_rel <- movs_año_rel[, intersect(orden_deseado, names(movs_año_rel))]
    
    ord_dtos <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c("CveDto", "Cabecera")))
    
    vec_edo <- c(0, input$nom_Edo)
    
    ord_dtos <- rbind(vec_edo, ord_dtos)
    
    ord_dtos$CveDto <- as.numeric(as.character(factor(ord_dtos$CveDto, levels = ord_dtos$CveDto)))
    
    
    # ord_dtos <- ord_dtos %>% 
    #   select(-all_of("CveMpio"))
    # movs_año_rel$Distrito <- as.numeric(movs_año_rel$Distrito) 05-nov-2025 se comenta
    
    movs_año_rel <- cbind(ord_dtos, movs_año_rel) # 05-nov-2025 se cambia left_join por cbinb
    
    # 05-nov-2025 se elimina la columna CveDto
    movs_año_rel <- movs_año_rel %>% 
      select(-all_of(c("CveDto")))
    
    
    # names(movs_año_rel)[1] <- "Distrito" # 05-nov-2025 se comenta
    
    rownames(movs_año_rel) <- NULL
    
    #' ################### 05_NOV_2025 SE COMENTA ESTA PARTE DEL CODIGO
    # # Paso 1: Seleccionar las filas 4 a 7 (índices 4:7) y las columnas excepto la columna 2
    # rows <- 2:dim(movs_año_rel)[1]
    # cols <- setdiff(3:ncol(movs_año_rel), 3)  # Comenzar desde la segunda columna
    # 
    # # Paso 2: Reemplazar los valores 1 con el valor de la columna 2 correspondiente
    # movs_año_rel[rows, cols] <- lapply(cols, function(col) { #'
    #   ifelse(movs_año_rel[rows, col] == 1, movs_año_rel[rows, 2], movs_año_rel[rows, col])
    # })
    #' ######################################################################################
    
    movs_año_rel <- movs_año_rel %>% 
      select(-all_of("Tram_sele"))
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Muestra un mensaje en lugar de la tabla
      datatable(data.frame(Mensaje = "Las Reincorporaciones se implementan a partir de 2015"), 
                options = list(
                  dom = 't',           # Oculta las opciones de paginación, búsqueda, etc.
                  paging = FALSE,      # Desactiva la paginación
                  searching = FALSE,   # Desactiva la barra de búsqueda
                  ordering = FALSE,    # Desactiva la capacidad de ordenar columnas
                  info = FALSE,        # Oculta el mensaje de información de la tabla
                  rownames = FALSE,    # Oculta la columna de índices
                  columnDefs = list(list(visible = FALSE, targets = 0)) # Oculta el encabezado
                ))
    }else{
      DT::datatable(data = movs_año_rel,
                    extensions = 'Buttons',
                    options = list(pageLength = 17,
                                   autoWidth = FALSE,  # Activar el autoajuste de ancho de columnas
                                   columnDefs = list(
                                     list(className = "dt-left", targets = 0:1),  # Primera columna alineada a la izquierda
                                     list(className = "dt-center", targets = 2:length(movs_año_rel)-1)  # Otras columnas centradas
                                   ),
                                   language = param$idioma_tabla,
                                   dom = 'Bfrtip',
                                   buttons = list(
                                     list(extend = "csv", 
                                          text = "Exportar archivo en CSV", 
                                          charset = "utf-8",
                                          bom = T,
                                          title = paste0("Mov_exit_año_", mov_sele, "_", año_sele))),
                                   lengthMenu = nrow(movs_año_rel)),
                    rownames = FALSE,
                    caption = htmltools::tags$caption(
                      style = 'caption-side: top; text-align: center; font-size: 20px; color: black;',
                      paste0("Número de distritos según la categoria de ", mov_sele, " en ", 
                             input$nom_Edo, " durante ", año_sele, " y su nivel de puntuación por distrito")
                    ))%>% 
        DT::formatStyle(
          columns= colnames(movs_año_rel),
          value = "Distrito",  # Usamos una columna para establecer la condición
          target  = "row",  # Aplicamos el estilo a toda la fila
          #backgroundColor 
          background = styleEqual( c(input$nom_Edo), 
                                   c("#CAC4BE"))
        ) %>% 
        DT::formatStyle(
          columns = 2,
          `border-right` = "4px solid black")
    }
  }, server = F)# server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  ################### DISTRITO ###################
  output$cond_1_Dto <- renderUI({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo 
    
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    
    opc_dtos <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>% 
      select(all_of("CveDto" )) %>% 
      pull()
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    selectInput(inputId="un_Dto",
                label="Distrito:",
                choices = opc_dtos,
                multiple = F,
                selected = opc_dtos[1])
  })
  
  output$text_graf_cuad_PD_ln_dto <- renderText({
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    
    opc_dtos <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>% 
      select(all_of("CveDto" )) %>% 
      t()
    
    dto_ele <- input$un_Dto
    
    paste("Distrito ", dto_ele, ": Gráfica y cuadro del Padrón Electoral y Lista Nominal por mes, 2000 -",
          max(param$años))
  })
  
  # Gráfica de lineas de Padrón Electoral y Lista Nominal por Distrito Año-Mes. Fig. 1
  output$graf_lin_PL_dto <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo
    
    # Se obtienen la información del Estado elegido
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    nombres_col <- colnames(pd_dto)[-c(1:4)]
    
    # opc_dtos <- cat_dtos %>%
    #   filter(Cve_edo %in% edo_ele) %>%
    #   arrange(CveDto) %>%
    #   select(all_of("CveDto")) %>%
    #   t()
    
    dto_ele <- input$un_Dto
    
    nom_Dto <- cat_dtos %>% 
      select(all_of(c("CveEdo_CveDto",  "Cabecera")))
    
    pd_dto_sele <- right_join( pd_dto,nom_Dto,  by = c( "EDODTO" = "CveEdo_CveDto" ))
    pd_dto_sele <- pd_dto_sele %>% 
      relocate(Cabecera,.after = "DISTRITO")
    
    
    pd_dto_sele$Cabecera[is.na( pd_dto_sele$Cabecera)] <- 0
    
    # data frame raro
    pd_dto_sele <- pd_dto_sele %>%
      filter(ESTADO %in% edo_ele,
             DISTRITO %in% dto_ele) %>% 
      select(-all_of(c(1:2))) %>% 
      reshape2::melt(id.vars = c("DISTRITO", "Cabecera",  "PD_LN")) %>% 
      as.data.frame() %>% 
      select(-all_of(c(1:3)))
    
    colnames(pd_dto_sele) <- c("Fecha", "Padrón")
    
    ln_dto_sele <- ln_dto %>% 
      filter(DISTRITO != 0)
    
    ln_dto_sele <- ln_dto_sele %>% 
      filter(ESTADO %in% edo_ele,
             DISTRITO %in% dto_ele) %>% 
      select(-all_of(c(1:2))) %>% 
      reshape2::melt(id.vars = c("DISTRITO", "PD_LN")) %>% 
      as.data.frame() %>% 
      select(-all_of(c(1:2)))
    
    colnames(ln_dto_sele) <- c("Fecha", "Lista")
    
    filasde_ln_dto_sele <- nrow(ln_dto_sele)
    # Se relaciona el padron y la lista
    pl_dto_sele <- pd_dto_sele %>% 
      left_join(ln_dto_sele,by = c("Fecha" = "Fecha")) %>% 
      as.data.frame()
    
    pl_dto_sele <- pl_dto_sele %>% 
      as.data.frame() %>% 
      mutate(Fecha = paste0("20",substr(Fecha, 4,9))) %>% 
      mutate(Fecha = as.Date(Fecha, format = "%Y%m%d"),
             Padrón = as.numeric(Padrón),
             Lista = as.numeric(Lista))
    
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    # grafico de PADRON y LISTA Nacional por mes
    plot_ly(pl_dto_sele, x = ~pl_dto_sele$Fecha, y = ~Padrón, 
            type = 'scatter', mode = 'lines+markers',
            line = list(color = 'darkmagenta'), name = 'Padrón')  %>% 
      add_trace(y = ~Lista, line = list(color = 'deeppink'), name = 'Lista')  %>% 
      layout(title = "",
             xaxis = list(title = "Mes",# tickmode = "auto",          # Establece el modo automático para las marcas
                          nticks = 84,                # Número de marcas deseado
                          tickformat = "%b-%Y",       # Formato de las marcas (abreviatura del mes y año)
                          tickangle = -90),
             yaxis = list(title = "Empadronados", '$.2s'), 
             legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom")) %>% 
      config(locale = "es")
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Cuadro de Padrón y lista por Estado año-mes. Fig. 2 ==========================
  output$PL_dto_mes <- DT::renderDataTable({
    # Se obtienen los nombres de los cortes
    nombres_col <- colnames(pd_dto)[-c(1:4)]
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(Cve_edo) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto
    
    nom_dto <- cat_dtos %>% 
      select(all_of(c("CveEdo_CveDto", "CveDto")))
    
    pd_dto_ele <- left_join(pd_dto, nom_dto, by = c("EDODTO" = "CveEdo_CveDto"))
    ln_dto_ele <- left_join(ln_dto, nom_dto, by = c("EDODTO" = "CveEdo_CveDto"))
    
    # Se obtienen Padron y Lista
    pd_dto_ele <- pd_dto_ele %>% 
      filter(ESTADO %in% edo_ele,
             CveDto %in% dto_ele) %>% 
      select(-all_of(c("EDODTO", "ESTADO", "DISTRITO", "PD_LN", "CveDto")))
    ln_dto_ele <- ln_dto_ele %>% 
      filter(ESTADO %in% edo_ele,
             CveDto %in% dto_ele) %>% 
      select(-all_of(c("EDODTO", "ESTADO", "DISTRITO", "PD_LN", "CveDto")))
    
    cuad_pl_dto_ele <- rbind(Fecha = nombres_col,
                             Padrón = pd_dto_ele, 
                             Lista = ln_dto_ele) %>% 
      t() %>% 
      as.data.frame()
    
    cuad_pl_dto_ele <- cuad_pl_dto_ele %>% 
      dplyr::mutate(Fecha = paste0("20",substr(Fecha, 4,9))) %>% 
      dplyr::mutate(Fecha = as.Date(Fecha, format = "%Y%m%d"),
                    Padrón = prettyNum(as.numeric(Padrón), big.mark = ","),
                    Lista = prettyNum(as.numeric(Lista), big.mark = ","))
    
    rownames(cuad_pl_dto_ele) <- NULL
    
    # Se genera la tabla
    n_col <- dim(cuad_pl_dto_ele)[2] - 1
    
    DT::datatable(data = cuad_pl_dto_ele,
                  extensions = 'Buttons',
                  options = list(columnDefs = list(list(className = "dt-center",
                                                        targets = 1:n_col)),
                                 language = param$idioma_tabla,
                                 dom = 'Bfrtip',
                                 buttons = list(
                                   list(extend = "csv", 
                                        text = "Exportar archivo en CSV", 
                                        charset = "utf-8",
                                        bom = T,
                                        title = "Padron_Lista_Nac")),
                                 pageLength = 15),
                  rownames = FALSE)
  }, server = F)# server = F permite importar toda la información 
  
  gc() # Libera memoria después de la generación de la figura
  
  # Texto Gráfica y cuadro de Padrón y Lista por mes
  output$text_cuad_x_tram_dto <- renderText({
    paste("Cuadro con el tipo de movimientos por Estado para ",
          input$años)
  })
  
  #' Cuadro con Información de movimientos por distrito, asi como el estatal. Fig. 3 ========
  output$tram_dto_año <- DT::renderDataTable({
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    año_sele <- input$años_dto
    
    # opc_dtos <- cat_dtos %>%
    #   filter(Cve_edo %in% edo_ele) %>%
    #   arrange(CveDto) %>%
    #   select(all_of("CveDto" )) %>%
    #   t()
    
    dto_ele <- input$un_Dto
    
    nom_dto <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele ) %>% 
      select(all_of(c("edo" = "estado", "CveDto", "Cabecera")))
    
    tram_dto_x_año <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             estado %in% edo_ele) %>% 
      select(-all_of("AAAA_MM")) %>% 
      group_by(AAAA, estado, distrito) %>% 
      dplyr::summarize(inscrip = sum(inscrip),
                       camdom = sum(camdom),
                       correccion = sum(correccion),
                       reposicion = sum(reposicion),
                       reincorpo = sum(reincorpo),
                       reemplazo = sum(reemplazo),
                       tod_mov = sum(tod_mov),
                       intra_des2 = sum(intra_des2),
                       inter_ori = sum(inter_ori),
                       intra_ori2 = sum(intra_ori2),
                       saldoest = sum(saldoest),
                       saldodtal = sum(saldodtal),
                       intra_des = sum(intra_des),
                       inter_des = sum(inter_des))
    
    tram_dto_x_año <- left_join(tram_dto_x_año, nom_dto, by = c("distrito" = "CveDto")) %>% 
      relocate(edo, .after = "estado") %>% 
      relocate(Cabecera, .after = "distrito") 
    
    tram_dto_x_año <- tram_dto_x_año  %>% 
      mutate(Inmi = inter_des + intra_des2,
             Emi = inter_ori + intra_ori2,
             SNM = Inmi - Emi)
    
    # Se seleccionan las columnas con los movimientos
    tram_dto_x_año <- tram_dto_x_año %>%
      ungroup() %>% 
      select(all_of(c(Distrito = "distrito", "Cabecera",  "tod_mov", "inscrip", "camdom", "correccion",
                      "reposicion", "reincorpo", "reemplazo", "SNM",
                      "Inmi", "Emi", "intra_des", "inter_des")))
    
    r_tram <- c(input$nom_Edo_dto,colSums(tram_dto_x_año[,3:dim(tram_dto_x_año)[2]], na.rm = T))
    
    tram_dto_x_año <- tram_dto_x_año %>% 
      filter(Distrito %in% dto_ele) %>% 
      select(all_of(c( "Cabecera",  "tod_mov", "inscrip", "camdom", "correccion",
                       "reposicion", "reincorpo", "reemplazo", "SNM",
                       "Inmi", "Emi", "intra_des", "inter_des")))
    
    
    tram_dto_x_año <- rbind(r_tram,tram_dto_x_año)
    
    
    tram_dto_x_año <- tram_dto_x_año %>%
      dplyr::mutate("Total" = prettyNum(tod_mov, big.mark = ","),
                    "Inscripciones" = prettyNum(inscrip, big.mark = ","),
                    "Cambios de domicilio" = prettyNum(camdom, big.mark = ","),
                    "Correcciones" = prettyNum(correccion, big.mark = ","),
                    "Reposiciones" = prettyNum(reposicion, big.mark = ","),
                    "Reincorporaciones" = prettyNum(reincorpo, big.mark = ","),
                    "Reemplazos" = prettyNum(reemplazo, big.mark = ","),
                    "Saldo Neto Migratorio" = prettyNum(SNM, big.mark = ","),
                    "Inmigrantes" = prettyNum(Inmi, big.mark = ","),
                    "Emigrantes" = prettyNum(Emi, big.mark = ","),
                    "Intra" = prettyNum(intra_des, big.mark = ","),
                    "Inter" = prettyNum(inter_des, big.mark = ","))  %>%
      select(-all_of(c(2:13))) %>%
      as.data.frame()
    
    
    n_col <- dim(tram_dto_x_año)[2] -1
    
    DT::datatable(data = tram_dto_x_año,
                  extensions = 'Buttons',
                  options = list(pageLength = 10, # Se cambia el num. de registros a mostrar por hoja
                                 columnDefs = list(
                                   #list(className = "dt-left", targets = 0),  # Primera columna alineada a la izquierda
                                   list(className = "dt-center", targets = 1:n_col)  # Otras columnas centradas
                                 ),
                                 language = param$idioma_tabla,
                                 dom = 'Bfrtip',
                                 buttons = list(
                                   list(extend = "csv", 
                                        text = "Exportar archivo en CSV", 
                                        charset = "utf-8",
                                        bom = T,
                                        title = paste0("Mov_exit_año_", año_sele))),
                                 lengthMenu = nrow(tram_dto_x_año)),
                  rownames = FALSE)%>%
      DT::formatStyle(
        columns = 8,
        `border-right` = "4px solid black"
      )
  }, server = F) #  server = F permite importar toda la información
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Gráfica de barras del tipo de trámite seleccionado.              Fig. 4 ==========
  output$tipo_tram_dto_año <- renderPlotly({
    shinyjs::show("custom-spinner") # Se muestra el spinner al iniciar el calculo
    
    # Se elige el tipo de trámite
    tram <- input$tipo_tram_dto
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    año_sele <- input$años_dto
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_edo }else{ln_edo}
    padron_o_lista2 <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto
    
    # Datos del NACIONAL
    tram_tip_año_nac <- mov_exit_dto %>%
      group_by(AAAA) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # Se calculan los totales
    todo_mov_nac <- c(tram_tip_año_nac$'Total de movimientos')
    
    tot_tram_nac <- cbind(tram_tip_año_nac, todo_mov_nac) %>% 
      as.data.frame()
    
    # Información de la lista nominal a nivel nacional
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col2 <- paste0("20",substr(nombres_col, 4,7))
    
    ln_tram_nac <- padron_o_lista %>% 
      select(-all_of("ESTADO")) %>% 
      group_by(PD_LN) %>% 
      dplyr::summarise(across(all_of(nombres_col), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    
    colnames(ln_tram_nac) <- c("PD_LN",nombres_col2)
    
    ln_tram_nac <- reshape2::melt(ln_tram_nac, id.vars = "PD_LN")
    
    ln_tram_nac$variable <- as.numeric(as.character(ln_tram_nac$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_tram_nac %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))))
    
    ln_tram_nac <- meses_años %>% 
      left_join(ln_tram_nac, by = c("año_mes" = "variable"))
    
    ln_tram_nac <- ln_tram_nac %>% 
      select(all_of(c(LN = "value")))
    
    tot_tram_nac <- cbind(tot_tram_nac, ln_tram_nac)
    
    sup_nac <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie))
    
    sup_nac <- as.numeric(rep(sup_nac$Superficie,length(param$años))) %>% 
      as.data.frame()
    
    colnames(sup_nac) <- c("Superficie")
    
    # Se une el dataframe con la superficie Nacional
    tot_tram_nac <- cbind(tot_tram_nac, sup_nac)
    
    
    tot_tram_nac <- tot_tram_nac %>% 
      mutate("Densidad electoral" = round((LN/Superficie),2),
             "Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(tot_tram_nac) <- c("AAAA", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                "Emigrantes", "saldodtal", "Intra",
                                "Inter", "todo_mov", "LN", "Superficie", "Densidad electoral", 
                                "Tasa de Atracción-Expulsión", "Tasa de Empadronamiento por Inscripción",
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV", 
                                "Tasa de reemplazo de la CPV","SNM ponderado")
    
    
    selec_nac <- tot_tram_nac  %>% 
      select(all_of(c(Tram_sele_nac = tram,
                      tod_mov = "Total de movimientos")))
    
    tot_tram_nac <- cbind(tot_tram_nac, selec_nac)
    
    tot_tram_nac <- tot_tram_nac %>% 
      select(all_of(c("AAAA", "Tram_sele_nac")))
    
    # Datos del ESTADO
    tram_tip_año_Edo <- mov_exit_dto %>%
      filter(distrito != 0) %>% 
      group_by(AAAA, estado) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # # Se calculan los totales
    # todo_mov <- c(tram_tip_año$`Total de movimientos`)
    
    tot_tram_Edo <- tram_tip_año_Edo %>% 
      as.data.frame()
    
    # Información de la lista nominal a nivel nacional
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col2 <- paste0("20",substr(nombres_col, 4,7))
    
    ln_tram_Edo <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO <= 32)
    
    colnames(ln_tram_Edo) <- c("ESTADO",nombres_col2)
    
    ln_tram_Edo <- reshape2::melt(ln_tram_Edo, id.vars = "ESTADO")
    
    ln_tram_Edo$variable <- as.numeric(as.character(ln_tram_Edo$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_tram_Edo %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))))
    
    ln_tram_Edo <- meses_años %>% 
      left_join(ln_tram_Edo, by = c("año_mes" = "variable"))
    
    ln_tram_Edo <- ln_tram_Edo %>% 
      select(all_of(c(LN = "value")))
    
    tot_tram_Edo <- cbind(tot_tram_Edo, ln_tram_Edo)
    
    sup_Edo <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie))
    
    sup_Edo <- as.numeric(rep(sup_Edo$Superficie,length(param$años))) %>% 
      as.data.frame()
    
    colnames(sup_Edo) <- c("Superficie")
    
    
    # Se une el dataframe con la superficie Nacional
    tot_tram_Edo <- cbind(tot_tram_Edo, sup_Edo)
    
    tot_tram_Edo <- tot_tram_Edo %>% 
      mutate("Densidad electoral" = round((LN/Superficie),2),
             "Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(tot_tram_Edo) <- c("AAAA", "estado", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", "Emigrantes",
                                "saldodtal", "Intra", "Inter", "LN", "Superficie", 
                                "Densidad electoral", "Tasa de Atracción-Expulsión",
                                "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec_Edo <- tot_tram_Edo  %>% 
      select(all_of(c(Tram_sele_Edo = tram,
                      tod_mov_Edo = "Total de movimientos")))
    
    tot_tram_Edo <- cbind(tot_tram_Edo, selec_Edo)
    
    tot_tram_Edo <- tot_tram_Edo %>% 
      filter(estado %in% edo_ele)
    
    tot_tram_Edo <- tot_tram_Edo %>% 
      select(all_of(c("AAAA", "Tram_sele_Edo")))
    
    # Datos del DISTRITO
    tram_tip_año_dto <- mov_exit_dto %>% 
      mutate(EDODTO = paste0(estado, "_", distrito)) 
    
    tram_tip_año_dto <- tram_tip_año_dto %>%
      filter(estado %in% edo_ele,
             distrito != 0) %>% 
      group_by(AAAA, estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    tot_tram_dto <- tram_tip_año_dto %>% 
      arrange(AAAA, distrito) %>% 
      as.data.frame()
    
    # Información de la lista nominal a nivel nacional
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    
    # 
    ln_tram_dto <- padron_o_lista2 %>% 
      filter(ESTADO == edo_ele,
             DISTRITO != 0) %>% 
      select(-all_of("PD_LN"))
    
    colnames(ln_tram_dto) <- c("EDODTO", "ESTADO", "DISTRITO", nombres_col)
    
    ln_tram_dto <- reshape2::melt(ln_tram_dto, id.vars = c("EDODTO", "ESTADO", "DISTRITO"))
    
    ln_tram_dto$variable <- as.numeric(as.character(ln_tram_dto$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_tram_dto %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))))
    
    ln_tram_dto <- meses_años %>% 
      left_join(ln_tram_dto, by = c("año_mes" = "variable"))
    
    ln_tram_dto <- ln_tram_dto %>% 
      select(all_of(c(LN = "value")))
    
    tot_tram_dto <- cbind(tot_tram_dto, ln_tram_dto)
    
    # # Superficie por DISTRITO
    sup_dto <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c("CveDto", "Superficie")))
    
    colnames(sup_dto) <- c( "Distrito", "Superficie")
    
    # Se une el dataframe con la superficie Nacional
    tot_tram_dto <- left_join(tot_tram_dto, sup_dto, by = c("distrito" = "Distrito"))
    
    tot_tram_dto <- tot_tram_dto %>% 
      mutate("Densidad electoral" = round((LN/Superficie),2),
             "Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(tot_tram_dto) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", "Emigrantes",
                                "saldodtal", "Intra", "Inter", "LN", "Superficie", "Densidad electoral", "Tasa de Atracción-Expulsión",
                                "Tasa de Empadronamiento por Inscripción", 
                                "Tasa de Actualización por Inmigración", 
                                "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                "Tasa de reposición de la CPV",
                                "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                "SNM ponderado")
    
    selec_dto <- tot_tram_dto  %>% 
      select(all_of(c(Tram_sele_dto = tram)))
    
    tot_tram_dto <- cbind(tot_tram_dto, selec_dto)
    
    tot_tram_dto <- tot_tram_dto %>% 
      filter(distrito %in% dto_ele) %>% 
      select(all_of(c("AAAA", "Tram_sele_dto")))
    
    # Se unen los dataframes: Nacional, Estado y DISTRITO
    df_tram_año <- tot_tram_nac %>%
      inner_join(tot_tram_Edo, by = "AAAA") %>%
      inner_join(tot_tram_dto, by = "AAAA")
    
    #Se define el vector con los colores de las barras
    ind_año <- which(año_sele == param$años)
    colores <- rep(param_graficas$morado, length(param$años))
    colores[ind_año] <- param_graficas$azulCielo #Campaña elegida: azul
    
    colores_años <- rep('darkmagenta', length(df_tram_año$AAAA))  # Por defecto todos los años en gris
    colores_años[df_tram_año$AAAA == año_sele] <- param_graficas$azulCielo  # Año seleccionado en azul
    
    shinyjs::delay(1000, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    
    if(any(which(tram == param$tipo_tram_nac) == 1 | which(tram == param$tipo_tram_nac) == 8)){
      plot_ly(df_tram_año, x = ~AAAA, y = ~Tram_sele_nac, type = 'bar', 
              line = list(color = param_graficas$azulCielo, 
                          line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                     "black", "transparent"), 
                                      width = ifelse(df_tram_año$AAAA == año_sele, 4, 0))), 
              name = 'Nacional')  %>% 
        add_trace(y = ~Tram_sele_Edo, name = input$nom_Edo_dto, 
                  marker = list(color = "deeppink", 
                                line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                           "black", "transparent"), 
                                            width = ifelse(df_tram_año$AAAA == año_sele, 4, 0))))  %>%
        # add_trace(y = ~Tram_sele_dto, name = dto_ele, marker = list(color = colores_años))  %>%
        add_trace(y = ~Tram_sele_dto, name = dto_ele, 
                  marker = list(color = colores_años,
                                line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                           "black", "transparent"),
                                            width = ifelse(df_tram_año$AAAA == año_sele, 4, 0)))) %>% 
        layout(title = tram,
               xaxis = list(title = "Año", tickvals = tot_tram_Edo$AAAA, ticktext = tot_tram_Edo$AAAA ),
               yaxis = list(title = tram),
               legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
               barmode = 'overlay') %>%
        config(locale = "es")
    }else{
      if(any(which(tram == param$tipo_tram_nac) >= 2 & which(tram == param$tipo_tram_nac) <= 10)){
        # plot_ly(df_tram_año, x = ~AAAA, y = ~Tram_sele_nac, type = 'bar',
        #         line = list(color = param_graficas$azulCielo, 
        #                     line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
        #                                                "black", "transparent"), 
        #                                 width = ifelse(df_tram_año$AAAA == año_sele, 4, 0))), 
        #         name = 'Nacional')  %>% 
        
        plot_ly(df_tram_año, x = ~AAAA, y = ~Tram_sele_nac, type = 'bar',
                marker = list(color = param_graficas$azulCielo,
                              line = list(
                                color = ifelse(df_tram_año$AAAA == año_sele, 
                                               "black", "transparent"),
                                width = ifelse(df_tram_año$AAAA == año_sele, 4, 0))),
                name = 'Nacional') %>% 
          
          
          add_trace(y = ~Tram_sele_Edo, name = input$nom_Edo_dto, 
                    marker = list(color = colores_años, 
                                  line = list(
                                    color = ifelse(df_tram_año$AAAA == año_sele, 
                                                   "black", "transparent"), 
                                    width = ifelse(df_tram_año$AAAA == año_sele, 4, 0)))) %>% 
          add_trace(y = ~Tram_sele_dto, name = dto_ele, 
                    marker = list(color = "deeppink", 
                                  line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                             "black", "transparent"),
                                              width = ifelse(df_tram_año$AAAA == año_sele, 4, 0)))) %>% 
          layout(title = tram,
                 xaxis = list(title = "Año", tickvals = tot_tram_Edo$AAAA, ticktext = tot_tram_Edo$AAAA ),
                 yaxis = list(title = tram),
                 legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
                 barmode = 'overlay') %>%
          config(locale = "es")
      }else{
        plot_ly(df_tram_año, x = ~AAAA, y = ~Tram_sele_nac, type = 'bar',
                line = list(color = param_graficas$azulCielo,
                            line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                       "black", "transparent"), 
                                        width = ifelse(df_tram_año$AAAA == año_sele, 4, 0))), 
                name = 'Nacional')  %>% 
          add_trace(y = ~Tram_sele_Edo, name = input$nom_Edo_dto, 
                    marker = list(color = colores_años, 
                                  line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                             "black", "transparent"), 
                                              width = ifelse(df_tram_año$AAAA == año_sele, 4, 0)))) %>% 
          add_trace(y = ~Tram_sele_dto, name = dto_ele, 
                    marker = list(color = "deeppink", 
                                  line = list(color = ifelse(df_tram_año$AAAA == año_sele, 
                                                             "black", "transparent"),
                                              width = ifelse(df_tram_año$AAAA == año_sele, 4, 0)))) %>% 
          layout(title = tram,
                 xaxis = list(title = "Año", tickvals = tot_tram_Edo$AAAA, ticktext = tot_tram_Edo$AAAA ),
                 yaxis = list(title = tram),
                 legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
                 barmode = 'overlay') %>%
          config(locale = "es")
      }
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_tram_dto <- renderText({
    mov_sele <- input$tipo_tram_dto
    
    if(which(mov_sele == param$tipo_tram_nac) == 1){
      paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), ";
      donde se muestra el ", mov_sele,  ", en cada año.") # cuando se elige un trámite
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 1)){
        paste0("La gráfica de barras se construyó por año, desde 2008 hasta ", max(param$años), ";
      se hace la comparación de total de trámites (movimientos exitosos)
      con el total de ", mov_sele,  ", en cada año.") # cuando se elige un trámite
        
      } else{
        paste0("La gráfica muestra el porcentaje de ", mov_sele, " por año,
      desde 2008 hasta ", max(param$años), ".") #cuando se elige un indicador
      }
    }
  })
  
  #' Gráfica de barras por distrito, del movimiento seleccionado por año. Fig. 5==========================
  output$tipo_mov_dto_año <- renderPlotly({
    # Se selecciona año y tipo de movimiento
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    padron_o_lista2 <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_dto
    
    movs_año_tipo <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             estado %in% edo_ele,
             distrito != 0) %>%
      group_by(AAAA, estado, distrito) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>%
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista2 %>%
      select(-all_of(c("EDODTO", "PD_LN"))) %>%
      filter(DISTRITO != 0 & ESTADO == edo_ele,) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("ESTADO", "DISTRITO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("ESTADO", "DISTRITO"))
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("DISTRITO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("distrito" = "DISTRITO"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c(distrito = "CveDto", "Superficie")))
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- left_join(movs_año_tipo, sup_dto, by = "distrito")
    
    movs_año_tipo <- movs_año_tipo %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                                 "Emigrantes",  "saldodtal", "Intra", "Inter",
                                 "LN",  "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c(Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- cbind(movs_año_tipo, selec)
    
    # Se ordenan la variables de acuerdo al valor del tramite o indicador
    movs_año_tipo$distrito <- factor(movs_año_tipo$distrito,
                                     levels = movs_año_tipo$distrito[order(movs_año_tipo$Tram_sele,
                                                                           decreasing = F)])
    
    Med <- mean(movs_año_tipo$Tram_sele)
    
    #Se define el vector con los colores de las barras
    ind_dto <- which(dto_ele == movs_año_tipo$distrito)
    
    colores <- rep(param_graficas$morado,nrow(movs_año_tipo))
    colores[ind_dto] <- param_graficas$azulCielo #Estado elegido es azul
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      plot_ly(movs_año_tipo, x = ~distrito, y = ~Tram_sele,
              type = 'bar',
              name = mov_sele,
              marker = list(color = ifelse(movs_año_tipo$Tram_sele >= 0, colores, '#FA0751')))  %>% 
        add_trace(x = ~distrito, y = rep(Med, length(movs_año_tipo$distrito)), 
                  type = 'scatter', 
                  mode = 'lines+markers',              # Solo líneas, sin marcadores
                  line = list( color = 'black', width = 2), # Línea continua
                  name = 'Media',
                  marker = list(size = 0)) %>%
        layout(title = "",
               xaxis = list(title = dto_ele),
               yaxis = list(title = mov_sele),
               legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center", yanchor = "bottom"),
               barmode = 'overlay') %>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  output$text_graf_ind_tram_dto <- renderText({
    mov_sele <- input$tipo_tram_dto
    
    if(which(mov_sele == param$tipo_tram_nac) <= 10){
      "La gráfica se construyó con el número total del trámite seleccionado
        durante el año elegido, para cada Estado"# cuando se elige un trámite  
    } else{
      "La gráfica muestra el porcentaje del indicador seleccionado por Estado, durante 
          el año elegido" #cuando se elige un indicador
    }
  })
  
  # Texto del Mapa con el tipo de trámite y año seleccionado.
  output$map_or_message_dto_1 <- renderUI({
    # showNotification("Cargando datos, por favor espere...", duration = 10, closeButton = FALSE)
    
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014) {
      # Si no hay datos, muestra un mensaje
      tags$div(
        style = "display: flex; justify-content: center; align-items: center; height: 100%; font-size: 30px; color: red;",
        "Las Reincorporaciones se implementan a partir de 2015"
      )
    }else{
      # Si hay datos, muestra el mapa
      leafletOutput("map1_dto", height = 800)
    }
  })
  
  #' Mapa con el tipo de trámite y año seleccionado.      Fig. 6 ======
  output$map1_dto <- renderLeaflet({
    show_spinner()  # Muestra el spinner y mensaje al comenzar
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto
    
    movs_año_tipo <- mov_exit_dto %>% 
      mutate(edo_dto = paste0(estado, "_", distrito))
    
    movs_año_tipo <- movs_año_tipo %>% 
      filter(AAAA %in% año_sele, 
             estado %in% edo_ele,
             distrito != 0) %>% 
      group_by(AAAA, estado, edo_dto) %>% 
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des)) %>% 
      as.data.frame()
    
    # Seleccionamos el corte de la lista nominal con la 
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>% 
      select(-all_of("PD_LN")) %>% 
      filter(ESTADO == edo_ele,
             DISTRITO != 0) %>% 
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO", "ESTADO", "DISTRITO", nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("EDODTO", "ESTADO", "DISTRITO"))
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_año_tipo <- left_join(movs_año_tipo, ln_año_sele, 
                               by = c("edo_dto" = "EDODTO"))
    
    # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c(edo_dto ="CveEdo_CveDto", edo = "estado", "CveDto", "Superficie")))
    
    # Se unen los dataframes de movimientos y superficie
    movs_año_tipo <- left_join(movs_año_tipo, sup_dto, by = c("edo_dto"))
    
    movs_año_tipo <- movs_año_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_año_tipo) <- c("AAAA", "estado", "edo_dto", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes", 
                                 "Emigrantes", "saldodtal", "Intra", "Inter", 
                                 "LN", "edo", "CveDto", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    selec <- movs_año_tipo  %>% 
      select(all_of(c("edo_dto", Tram_sele = mov_sele,
                      tod_mov = "Total de movimientos")))
    
    movs_año_tipo <- left_join(movs_año_tipo, selec, by = "edo_dto")
    
    # Agregamos el shape
    num_año_el <- which(año_sele == param$años)
    
    if (num_año_el <= 15) { # La condición debe devolver TRUE o FALSE
      DTOS <- DTOS_2020
    } else {
      DTOS <- DTOS_2023
    } 
    
    #Se transforman los datos para tener la proyección adecuada
    DTO_INE_4326 <- DTOS %>% st_transform(4326) %>% 
      filter(ENTIDAD %in% edo_ele)
    
    DTO_INE_4326 <- ms_simplify(DTO_INE_4326, keep = 1) # keep reduce el número de vértices
    
    #Se relacionan las tablas con el SNM y el shape
    DTO_INE_4326 <- DTO_INE_4326 %>% 
      left_join(movs_año_tipo, by = "edo_dto")
    
    #' #' Se definen los rangos de acuerdo a los cuantiles (20,40,60,80),
    #' #' min y máx del tramite
    valores <- seq(min(DTO_INE_4326$Tram_sele), 
                   max(DTO_INE_4326$Tram_sele), length.out = 6)
    rangos <- colorBin(palette = param_graficas$pal_mapas,
                       bins = valores,
                       domain = DTO_INE_4326$Tram_sele)
    
    prom <- mean(DTO_INE_4326$Tram_sele)
    desv_std <- sd(DTO_INE_4326$Tram_sele)
    minimo <- min(DTO_INE_4326$Tram_sele)
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      # Rangos para Saldo Neto Migratorio
      DTO_INE_4326 <- DTO_INE_4326 %>% 
        mutate(
          rango = case_when(
            Tram_sele <= round(prom - desv_std, 0) ~ "Muy bajo",
            Tram_sele > round(prom - desv_std, 0) & Tram_sele <= round(prom - 0.5 * desv_std, 0) ~ "Bajo",
            Tram_sele > round(prom - 0.5 * desv_std, 0) & Tram_sele <= round(prom + 0.5 * desv_std, 0) ~ "Medio",
            Tram_sele > round(prom + 0.5 * desv_std, 0) & Tram_sele <= round(prom + desv_std, 0) ~ "Alto",
            Tram_sele > round(prom + desv_std, 0) ~ "Muy alto"
          )
        )
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        # Agregar una nueva columna descripcion usando mutate y case_when
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - (minimo * 2) ~ "Muy bajo",
              Tram_sele > prom - (minimo * 2) & Tram_sele <= prom - minimo ~ "Bajo",
              Tram_sele > prom - minimo & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + (desv_std * 2) ~ "Alto",
              Tram_sele > prom + (desv_std * 2) ~ "Muy alto"
            )
          )
      }else{
        DTO_INE_4326 <- DTO_INE_4326 %>%
          mutate(
            rango = case_when(
              Tram_sele <= prom - 2 * desv_std ~ "Muy bajo",
              Tram_sele > prom - 2 * desv_std & Tram_sele <= prom - desv_std ~ "Bajo",
              Tram_sele > prom - desv_std & Tram_sele <= prom + desv_std ~ "Medio",
              Tram_sele > prom + desv_std & Tram_sele <= prom + 2 * desv_std ~ "Alto",
              Tram_sele > prom + 2 * desv_std ~ "Muy alto"
            )
          )
      }
    }
    
    EDOS <- EDOS_2020
    
    # Selección del Estado
    Edo_INE_4326 <- EDOS %>% 
      filter(ENTIDAD %in% edo_ele) %>% 
      st_transform(4326)
    
    coordenadas_edo <- coord_edo %>% 
      filter(cve_Edo %in% edo_ele) %>% 
      select(-all_of("cve_Edo"))
    Edo_INE_4326 <- cbind(Edo_INE_4326, coordenadas_edo) %>% 
      select(all_of(c("longitud", "latitud")))
    
    # Etiquetas para Saldo Neto Migratorio
    
    if(which(mov_sele == param$tipo_tram_nac) == 8){
      labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                  paste0("(", prettyNum(round(prom - desv_std, 0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                  paste0("(", prettyNum(round(prom - 0.5 * desv_std, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                  paste0("(", prettyNum(round(prom + 0.5 * desv_std, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                  paste0("(", "Mayor a ", prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
    }else{
      if(any(which(mov_sele == param$tipo_tram_nac) <= 10 & param$tipo_tram_nac != 8)){
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - (minimo * 2),0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - minimo, 0), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std, 0), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + (desv_std * 2), 0), big.mark = ",", scientific = F),")", " ", "Muy alto"))
      }else{
        labels <- c(paste0("(", "Menor a ", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Muy bajo"), 
                    paste0("(", prettyNum(round(prom - 2 * desv_std, 2), big.mark = ",", scientific = F)," - ",  prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F),")", " ", "Bajo"), 
                    paste0("(", prettyNum(round(prom - desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F),")", " ", "Medio"), 
                    paste0("(", prettyNum(round(prom + desv_std, 2), big.mark = ",", scientific = F)," - ", prettyNum(round(prom + 2 * desv_std, 2), big.mark = ",", scientific = F),")", " ", "Alto"), 
                    paste0("(", "Mayor a ", prettyNum(round(prom + 2 * desv_std, 2), big.mark = ",", scientific = F),")", " Muy alto"))
      }
    }
    
    DTO_INE_4326 <- DTO_INE_4326 %>% 
      filter(DISTRITO_F %in% dto_ele)
    
    # Se generan las capas de los rangos 
    gpo1 <- DTO_INE_4326 %>% filter(rango %in% "Muy bajo")
    gpo2 <- DTO_INE_4326 %>% filter(rango %in% "Bajo")
    gpo3 <- DTO_INE_4326 %>% filter(rango %in% "Medio")
    gpo4 <- DTO_INE_4326 %>% filter(rango %in% "Alto")
    gpo5 <- DTO_INE_4326 %>% filter(rango %in% "Muy alto")
    
    # Agrupar los dataframes en una lista
    grupos_sf <- list(gpo1, gpo2, gpo3, gpo4, gpo5)
    
    # Definir los nombres de los grupos y los colores correspondientes
    nombres_grupos <- c("Muy Bajo", "Bajo", "Medio", "Alto", "Muy alto")
    colores <- c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177")
    
    #Se definen las etiquetas con el nombre del Estado y el valor del Trámite
    eti_gpo1 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo1$edo, gpo1$DISTRITO_F, prettyNum(gpo1$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo2 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo2$edo, gpo2$DISTRITO_F, prettyNum(gpo2$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo3 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo3$edo, gpo3$DISTRITO_F, prettyNum(gpo3$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo4 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo4$edo, gpo4$DISTRITO_F, prettyNum(gpo4$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    eti_gpo5 <- sprintf("<strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <strong><span style='font-size:16px;'>%s</span></strong><br/>
                     <span style='font-size:16px;'>Trámite: %s</span>",
                        gpo5$edo, gpo5$DISTRITO_F, prettyNum(gpo5$Tram_sele, 
                                                             big.mark = ",", scientific = FALSE)) %>%
      lapply(htmltools::HTML)
    
    # Agrupar las etiquetas en una lista
    etiquetas <- list(eti_gpo1, eti_gpo2, eti_gpo3, eti_gpo4, eti_gpo5)
    
    # Crear el mapa Leaflet
    mapa <- leaflet() %>% 
      setView(lng =  Edo_INE_4326$longitud, lat = Edo_INE_4326$latitud,zoom = 6.5) %>% #Centro de México
      addTiles() %>% 
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite",
                       options = providerTileOptions(opacity = 0.8))
    
    # Añadir los grupos al mapa, solo si tienen datos
    for (i in seq_along(grupos_sf)) {
      if (nrow(grupos_sf[[i]]) > 0) {  # Verificar si el grupo tiene registros
        mapa <- mapa %>%
          addPolygons(data = Edo_INE_4326,
                      weight = 4,
                      color = "Black",
                      fillOpacity = 0,
                      group = "contorno_edos") %>%
          addPolygons(data = grupos_sf[[i]], 
                      weight = 2,
                      fillColor = colores[i], 
                      fillOpacity = input$slide_dec,
                      color = "Purple", 
                      group = nombres_grupos[i],
                      label = etiquetas[[i]])
      }
    }
    
    # Filtrar los nombres de los grupos que realmente se añadieron al mapa
    grupos_con_datos <- nombres_grupos[sapply(grupos_sf, nrow) > 0]
    
    # Añadir control de capas
    mapa <- mapa %>%
      addLayersControl(baseGroups = c("Mapa", "Satélite"),
                       overlayGroups = grupos_con_datos, # Solo incluir grupos con datos
                       options = layersControlOptions(collapsed = FALSE) # Control expandido por defecto
      ) %>% 
      addLegend(pal = rangos,
                values = valores,
                opacity = 3,
                title = "Rangos:",
                position = "bottomleft",
                labFormat = function(type, cuts, p) {   #' Personaliza las etiquetas de la leyenda
                  labels
                })
    
    shinyjs::delay(500, shinyjs::hide("custom-spinner"))  # Se oculta el spinner al terminar el cálculo
    # Mostrar el mapa
    mapa
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Gráfica de Áreas por tipo de movimiento y año según mes. Fig. 7  ========================
  output$tipo_mov_mes_dto <- renderPlotly({
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto
    
    nom_dto <- cat_dtos %>% 
      filter(Cve_edo %in% edo_ele) %>% 
      select(all_of(c(edo_dto = "CveEdo_CveDto", "CveDto")))
    
    movs_mes_x_tipo <- mov_exit_dto %>% 
      filter(estado %in% edo_ele,
             AAAA %in% año_sele,
             distrito != 0) %>% 
      mutate(edo_dto = paste0(estado, "_", distrito))
    
    movs_mes_x_tipo <- mov_exit_dto %>% 
      filter(estado %in% edo_ele,
             AAAA %in% año_sele,
             distrito != 0) %>% 
      mutate(edo_dto = paste0(estado, "_", distrito))
    
    movs_mes_x_tipo <- movs_mes_x_tipo %>%
      filter(AAAA %in% año_sele,
             estado %in% edo_ele,
             distrito != 0) %>%
      mutate(Año_Mes = paste0(AAAA_MM, "01"),
             Año = as.numeric(substr(Año_Mes, 1, 4)),
             Mes = as.numeric(substr(Año_Mes, 5,6))) %>%
      mutate(Fecha = as.Date(Año_Mes, format = "%Y%m%d")) %>%
      group_by(Fecha) %>%
      dplyr::summarize(Inscripciones = sum(inscrip), 
                       "Cambios de domicilio" = sum(camdom),
                       Correcciones = sum(correccion),
                       Reposiciones = sum(reposicion),
                       Reincorporaciones = sum(reincorpo),
                       Reemplazos = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       SNM = sum(saldoest),
                       Inmigrantes = sum(sdo_dto_inm),
                       Emigrantes = sum(sdo_dto_emi),
                       saldodtal = sum(saldodtal),
                       Intra = sum(intra_des),
                       Inter = sum(inter_des))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(ESTADO %in% edo_ele,
             DISTRITO != 0) %>%
      select(-all_of(c("DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("edo_dto", "ESTADO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = c("edo_dto", "ESTADO"))
    
    meses_años <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008 & Año <= 2024) %>% 
      select(Año, Mes) %>%
      distinct() %>%
      group_by(Año) %>%
      # Seleccionar el mes más cercano a junio (6) por año
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      mutate(Año_mes =paste0(Año, "0", Mes)) %>% 
      ungroup()
    
    dic_2024 <- data.frame(Año = 2025, Mes = 12, Año_mes = 202412)
    
    meses_años <- rbind(meses_años, dic_2024)
    
    ln_año_sele <- left_join(meses_años, ln_año_sele, by = c("Año_mes" = "variable"))
    
    if(año_sele == 2025){
      ln_año_sele <- ln_año_sele %>% 
        filter(Año_mes == 202412) %>% 
        select(all_of(c("value", "Mes")))
    }else{
      ln_año_sele <- ln_año_sele %>% 
        filter(Año == año_sele) %>% 
        select(all_of(c("value", "Mes")))
    }
    
    colnames(ln_año_sele) <- c("LN","Mes")
    
    ln_año_sele <- sum(ln_año_sele[ , 1])
    ln_año_sele <- rep(ln_año_sele, nrow(movs_mes_x_tipo)) %>% 
      as.data.frame()
    
    colnames(ln_año_sele) <- c("LN")
    
    # Unimos la base de tipo de movimiento con la lista nominal
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, ln_año_sele)
    
    # Se agrega la superficie por estado
    sup_edo <- cat_dtos %>% 
      select(all_of("Superficie")) %>% 
      dplyr::summarize(Superficie = sum(Superficie)) %>% 
      ungroup() %>% 
      select(all_of("Superficie"))
    
    sup_edo <- as.numeric(rep(sup_edo$Superficie,dim(movs_mes_x_tipo)[1])) %>% 
      as.data.frame()
    
    colnames(sup_edo) <- "Superficie"
    
    # Se unen los dataframes de movimientos y superficie
    movs_mes_x_tipo <- cbind(movs_mes_x_tipo, sup_edo)
    
    movs_mes_tipo <- movs_mes_x_tipo %>% 
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(movs_mes_tipo) <- c("Fecha", "Inscripciones", "Cambios de domicilio", 
                                 "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                                 "Total de movimientos", "Saldo Neto Migratorio", "Inmigrantes",
                                 "Emigrantes", "saldodtal", "Intra",
                                 "Inter", "LN", "Superficie", "Tasa de Atracción-Expulsión",
                                 "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                                 "Tasa de Actualización por Inmigración", 
                                 "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                                 "Tasa de reposición de la CPV",
                                 "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                                 "SNM ponderado")
    
    # convierte la fecha a solo mes
    movs_mes_tipo <- movs_mes_tipo  %>% 
      mutate(Meses = lubridate::month(Fecha, label = TRUE, abbr = FALSE))
    
    selec <- movs_mes_tipo  %>% 
      select(all_of(c(mov_sele = mov_sele, tod_mov = "Total de movimientos")))
    
    movs_mes_tipo <- cbind(movs_mes_tipo, selec)
    
    # Crear el dataframe con todos los meses
    todos_los_meses <- data.frame(Meses = param$meses)
    
    # Convertir a caracter ambas columnas para evitar problemas de unión
    movs_mes_tipo$Meses <- as.character(movs_mes_tipo$Meses)
    todos_los_meses$Meses <- as.character(todos_los_meses$Meses)
    
    # Unir y asegurarse de mantener el orden correcto
    movs_mes_tipo <- todos_los_meses %>%
      left_join(movs_mes_tipo, by = "Meses") %>%
      mutate(Meses = factor(Meses, levels = param$meses)) %>%
      arrange(Meses)
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      if (which(mov_sele == param$tipo_tram_nac) != 1 & 
          which(mov_sele == param$tipo_tram_nac) != 8 & 
          which(mov_sele == param$tipo_tram_nac) <= 10){
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele)) %>%
          config(locale = "es")
      }else{
        plot_ly() %>%
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~mov_sele,
                    type = 'scatter', mode = 'lines+markers', fill = 'tozeroy', 
                    fillcolor = 'rgba(139, 0, 139, 0.2)',
                    line = list(color = 'darkmagenta', width = 4), name = mov_sele,
                    marker = list(size = 10)) %>%
          # Traza invisible para asegurar que el eje X muestre todos los meses
          add_trace(data = movs_mes_tipo, x = ~Meses, y = ~rep(0, length(Meses)),
                    type = 'scatter', mode = 'lines+markers',
                    line = list(color = 'rgba(0,0,0,0)'), showlegend = FALSE) %>% 
          layout(title = "",
                 xaxis = list(title = año_sele),
                 yaxis = list(title = mov_sele, tickformat = '.2s')) %>%
          config(locale = "es")
      }
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #' Caja: Número de estados según rango del trámite/LN (porcentaje). Fig. 8  ======================
  output$caja_dto <- renderPlotly({
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    # edo_ele <- which(param$Edos == input$nom_Edo_dto)
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    padron_o_lista2 <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto
    
    datos_aux <- mov_exit_dto %>% 
      filter(AAAA %in% año_sele,
             distrito != 0) %>% 
      select(-all_of(c("AAAA", "AAAA_MM"))) %>% 
      group_by(estado, distrito) %>% 
      dplyr::summarize("Inscripciones" = sum(inscrip),
                       "Cambios de domicilio" = sum(camdom),
                       "Correcciones" = sum(correccion),
                       "Reposiciones" = sum(reposicion),
                       "Reincorporaciones" = sum(reincorpo),
                       "Reemplazos" = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       "SNM" = sum(saldoest),
                       "saldodtal" = sum(saldodtal),
                       "Inmigrantes" = sum(sdo_dto_inm),
                       "Emigrantes" = sum(sdo_dto_emi),
                       "Intra" = sum(intra_des),
                       "Inter" = sum(inter_des)) %>% 
      ungroup() %>% 
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista2 %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c(edo_dto = "CveEdo_CveDto", edo = "estado", Distrito = "CveDto" , "Superficie")))
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "saldodtal", "Inmigrantes",
                             "Emigrantes", "Intra", "Inter", "edo_dto", "LN", "edo", "Distrito", "Superficie", "Tasa de Atracción-Expulsión",
                             "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                             "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>% 
      select(all_of(c("edo_dto", tram_sele = mov_sele)))
    
    datos_caja <- left_join(datos_aux, selec, by = "edo_dto") %>% 
      filter(tram_sele != 0)
    
    ind_dto <- match(paste0(edo_ele,"_",dto_ele), datos_caja$edo_dto) -1
    
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) 
    }else{
      plot_ly(datos_caja, y = ~tram_sele, type = "box", boxpoints = "all", 
              text = ~paste('Dto. ', distrito, '</br>', edo),
              jitter = 0.3, name = mov_sele, 
              fillcolor = param_graficas$rosaINE,
              line = list(color = param_graficas$morado, width = 2),
              selectedpoints = c(-1, ind_dto),
              unselected = list(marker = list(color = param_graficas$azulCielo,
                                              opacity = param_graficas$opac_marker)),
              selected = list(marker = list(color = param_graficas$rosaINE,
                                            size = param_graficas$size_marker)),
              pointpos = param_graficas$ub_puntos_boxplot) %>%
        layout(title = paste0("Distribución de ", mov_sele, " \ndurante ", año_sele, " a nivel Municipal"),
               font = list(size = param$font_size),
               margin = list(l = 0, r = 0, b = 15, t = 60, pad = 0),
               xaxis = list(title = '', zeroline = F),
               yaxis = list(title = mov_sele, zeroline = F)) %>%
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #'  Histograma: Distritoss por trámite y año. Fig. 9  ====================
  output$hist_dto <- renderPlotly({
    año_sele <- as.numeric(input$años_dto)
    mov_sele <- input$tipo_tram_dto
    edo_ele <- which(param$Edos == input$nom_Edo_dto)
    padron_o_lista <- if(input$tipo_pd_ln == "Padrón Electoral"){
      pd_dto }else{ln_dto}
    
    opc_dtos <- cat_dtos %>%
      filter(Cve_edo %in% edo_ele) %>%
      arrange(CveDto) %>%
      select(all_of("CveDto" )) %>%
      t()
    
    dto_ele <- input$un_Dto # cambio ya que tenia input$un_dto
    
    datos_aux <- mov_exit_dto %>%
      filter(AAAA %in% año_sele,
             distrito != 0) %>%
      select(-all_of(c("AAAA", "AAAA_MM"))) %>%
      group_by(estado, distrito) %>%
      dplyr::summarize("Inscripciones" = sum(inscrip),
                       "Cambios de domicilio" = sum(camdom),
                       "Correcciones" = sum(correccion),
                       "Reposiciones" = sum(reposicion),
                       "Reincorporaciones" = sum(reincorpo),
                       "Reemplazos" = sum(reemplazo),
                       "Total de movimientos" = sum(tod_mov),
                       "SNM" = sum(saldoest),
                       "saldodtal" = sum(saldodtal),
                       "Inmigrantes" = sum(sdo_dto_inm),
                       "Emigrantes" = sum(sdo_dto_emi),
                       "Intra" = sum(intra_des),
                       "Inter" = sum(inter_des)) %>%
      ungroup() %>%
      mutate(edo_dto = paste0(estado, "_",distrito))
    
    # Seleccionamos el corte de la lista nominal con la
    # que se hará la ponderación
    nombres_col <- colnames(ln_edo)[-c(1:2)]
    nombres_col <- paste0("20",substr(nombres_col, 4,7))
    
    ln_año_sele <- padron_o_lista %>%
      filter(DISTRITO != 0) %>% 
      select(-all_of(c("ESTADO", "DISTRITO", "PD_LN"))) %>%
      ungroup()
    
    colnames(ln_año_sele) <- c("EDODTO",nombres_col)
    
    ln_año_sele <- reshape2::melt(ln_año_sele, id.vars = "EDODTO")
    
    ln_año_sele$variable <- as.numeric(as.character(ln_año_sele$variable))
    
    # Paso 1: obtener todos los años y meses
    meses_años_base <- ln_año_sele %>%
      select(variable) %>%
      mutate(
        Año = as.numeric(substr(variable, 1, 4)),
        Mes = as.numeric(substr(variable, 5, 6))
      ) %>%
      filter(Año >= 2008) %>%
      select(Año, Mes) %>%
      distinct()
    
    # Paso 2: filtrar todos los años excepto 2025 y tomar el mes más cercano a junio
    meses_años <- meses_años_base %>%
      filter(Año != 2025) %>%
      group_by(Año) %>%
      slice_min(order_by = abs(Mes - 6), n = 1, with_ties = FALSE) %>%
      ungroup()
    
    # Paso 3: añadir diciembre de 2024 como representante de "2025"
    dic_2024 <- meses_años_base %>%
      filter(Año == 2024, Mes == 12)
    
    # Combinar todo
    meses_años <- bind_rows(meses_años, dic_2024)
    
    meses_años <- meses_años %>%
      mutate(
        año_mes = as.numeric(paste0(Año, sprintf("%02d", Mes))),
        AÑO = ifelse(Mes == 12, Año + 1, Año)) %>% 
      select(-all_of("Año"))
    
    ln_año_sele <- meses_años %>% 
      left_join(ln_año_sele, by = c("año_mes" = "variable"))
    
    ln_año_sele <- ln_año_sele %>%
      mutate(Año = as.numeric(substr(año_mes, 1,4)),
             Mes = as.numeric(substr(año_mes, 5,6))) %>%
      filter(AÑO == año_sele) %>%
      select(-all_of("Año"))
    
    ln_año_sele <- ln_año_sele %>% 
      select(all_of(c("EDODTO", LN = "value")))
    
    # Unimos la base de tipo de movimiento con la lista nominal
    datos_aux <- left_join(datos_aux, ln_año_sele, by = c("edo_dto" = "EDODTO"))
    
    # # Se agrega la superficie por estado
    sup_dto <- cat_dtos %>%
      select(all_of(c("CveEdo_CveDto", "CveDto", "Superficie")))
    
    colnames(sup_dto) <- c("edo_dto", "Distrito", "Superficie")
    
    # Se unen los dataframes de movimientos y superficie
    datos_aux <- left_join(datos_aux, sup_dto, by = "edo_dto")
    
    datos_aux <- datos_aux %>%
      mutate("Tasa de Atracción-Expulsión"  = round((saldodtal/LN)*100,2),
             "Densidad electoral" = round((Superficie/LN)*100, 2),
             "Tasa de Empadronamiento por Inscripción" = round((Inscripciones/LN)*100,2),
             "Tasa de Actualización por Inmigración" = round((Inmigrantes/LN)*100,2),
             "Tasa de Actualización por Emigración" = round((Emigrantes/LN)*100,2),
             "Tasa de Actualización por Cambio de domicilio" = round((`Cambios de domicilio`/LN)*100,2),
             "Tasa de reposición de la CPV" = round((Reposiciones/LN)*100,2),
             "Tasa de corrección de datos en CPV" = round((Correcciones/LN)*100,2),
             "Tasa de reemplazo de la CPV" = round((Reemplazos/LN)*100,2),
             "SNM ponderado" = round((SNM/LN)*100,2))
    
    # SE CAMBIA EL NOMBRE DE LAS COLUMNAS
    colnames(datos_aux) <- c("estado", "distrito", "Inscripciones", "Cambios de domicilio", 
                             "Correcciones", "Reposiciones", "Reincorporaciones", "Reemplazos", 
                             "Total de movimientos", "Saldo Neto Migratorio", "saldodtal", "Inmigrantes",
                             "Emigrantes", "Intra", "Inter", "edo_dto", "LN", "Distrito", "Superficie", "Tasa de Atracción-Expulsión",
                             "Densidad electoral", "Tasa de Empadronamiento por Inscripción", 
                             "Tasa de Actualización por Inmigración", 
                             "Tasa de Actualización por Emigración", "Tasa de Actualización por Cambio de domicilio",
                             "Tasa de reposición de la CPV",
                             "Tasa de corrección de datos en CPV","Tasa de reemplazo de la CPV",
                             "SNM ponderado")
    
    selec <- datos_aux %>%
      select(all_of(c("edo_dto", tram_sele = mov_sele))) 
    
    selec_dto <- datos_aux %>%
      filter(estado %in% edo_ele,
             Distrito %in% dto_ele) %>% 
      select(all_of(c("edo_dto", tram_sele_dto = mov_sele))) %>% 
      mutate( tram_sele_dto = as.numeric(tram_sele_dto))
    
    datos <- left_join(selec, selec_dto, by = "edo_dto")  
    
    datos_nac <- datos %>% 
      select(all_of(c(Tram = "tram_sele")))
    
    datos_dto <- datos %>% 
      select(all_of(c(Tram = "tram_sele_dto")))
    
    val_inf <- datos_nac %>% 
      filter(Tram  != Inf)
    
    # filtra los posibles errores al calcular
    datos_nac <- datos_nac %>% filter_all(all_vars(is.finite(.)))
    datos_dto <- datos_dto %>% filter_all(all_vars(is.finite(.)))
    
    # Se genera el histograma
    if(mov_sele == "Reincorporaciones" & año_sele <= 2014){
      plot_ly()  %>% 
        layout(
          annotations = list(
            x = 0.5,
            y = 0.5,
            text = "Las Reincorporaciones se implementan \n a partir de 2015",
            showarrow = FALSE,
            font = list(size = 25)
          ),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        )
    }else{
      # Se calcúla el PROMEDIO y DESVIACIÓN ESTANDAR
      prom <- mean(datos_nac$Tram)
      desv_std <- sd(datos_nac$Tram)
      
      # breaks <- switch (mov_sele,
      #                   "Inscripciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Cambios de domicilio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Correcciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Reposiciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Reincorporaciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Reemplazos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   # "Total de movimientos" = c(0, 10, 100, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500, 8000, 8500, 9000, 9500, 10000, 10500, 11000, 11500, max(datos_nac$Tram)),
      #                   "Total de movimientos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Saldo Neto Migratorio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Inmigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Emigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
      #                   "Densidad electoral" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram)),
      #                   "Tasa de Empadronamiento por Inscripción" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de Actualización por Inmigración" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de Actualización por Emigración" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de Actualización por Cambio de domicilio" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de reposición de la CPV" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de corrección de datos en CPV" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "Tasa de reemplazo de la CPV" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*1,
      #                   "SNM ponderado" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram))*10)
      
      breaks <- switch (mov_sele,
                        "Inscripciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Cambios de domicilio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Correcciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Reposiciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Reincorporaciones" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Reemplazos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        # "Total de movimientos" = c(0, 10, 100, 500, 1000, 1500, 2000, 2500, 3000, 3500, 4000, 4500, 5000, 5500, 6000, 6500, 7000, 7500, 8000, 8500, 9000, 9500, 10000, 10500, 11000, 11500, max(datos_nac$Tram)),
                        "Total de movimientos" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Saldo Neto Migratorio" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Inmigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        "Emigrantes" = c(0, round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25)), max(datos_nac$Tram)),
                        # "Densidad electoral" = c(min(datos_nac$Tram), round(seq(prom - 3*desv_std, prom + 3*desv_std, length.out = 25), 3), max(datos_nac$Tram)),
                        "Densidad electoral" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Empadronamiento por Inscripción" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Inmigración" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Emigración" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de Actualización por Cambio de domicilio" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de reposición de la CPV" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de corrección de datos en CPV" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "Tasa de reemplazo de la CPV" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3),
                        "SNM ponderado" = round(seq(from = max(min(datos_nac$Tram), prom - 3*desv_std), to   = min(max(datos_nac$Tram), prom + 3*desv_std), length.out = 25), 3))
      
      # Se generan las etiquetas
      labels <- paste(breaks[-length(breaks)], breaks[-1], sep = " a ")
      
      # Función para asignar datos a los rangos
      assign_to_range <- function(values, breaks, labels) { #'
        cut(values, breaks = breaks, labels = labels, include.lowest = TRUE, right = FALSE)
      }
      
      # Asignar los datos globales a los rangos
      ranges_globales_nac <- assign_to_range(datos_nac$Tram, breaks, labels)
      ranges_globales_dto <- assign_to_range(datos_dto$Tram, breaks, labels)
      
      # Crear un data frame con los datos y los rangos
      datos_nac <- data.frame(
        Rango = factor(ranges_globales_nac, levels = labels),  # Asegurar que los niveles están en el orden correcto
        Tram = datos_nac)
      
      datos_dto <- data.frame(
        Rango = factor(ranges_globales_dto, levels = labels),  # Asegurar que los niveles están en el orden correcto
        Tram = datos_dto)
      
      # Contar los valores por categoría
      datos_nac <- table(datos_nac$Rango)
      datos_nac <- as.data.frame(datos_nac)
      
      datos_dto <- table(datos_dto$Rango)
      datos_dto <- as.data.frame(datos_dto)
      
      # se genera el porcentaje dentro de los rangos
      num_dtos_nac <- dim(val_inf)[1]
      num_dtos_nac <- as.numeric(rep(num_dtos_nac,dim(datos_nac)[1]))
      
      datos_nac <- cbind(datos_nac, num_dtos_nac)
      
      datos_nac <- datos_nac %>% 
        mutate(porc = Freq / num_dtos_nac)
      
      num_dtos_dto <-  dim(datos_aux %>% 
                             filter(estado %in% edo_ele))[1]
      num_dtos_dto <- as.numeric(rep(num_dtos_dto,dim(datos_dto)[1]))
      
      datos_dto <- cbind(datos_dto, num_dtos_dto)
      
      datos_dto <- datos_dto %>% 
        mutate(porc = Freq / num_dtos_dto)
      
      linea <- list(
        type = "line",
        line = list(width = 3,
                    color = "black"),
        xref = "x",
        # yref = "y",
        yref = "paper",
        y0 = 0,
        y1 = 1
      )
      
      lineas <- list()
      for (i in match(1, datos_dto$Freq) -1) {
        linea[c("x0", "x1")] <- i
        lineas <- c(lineas, list(linea))
      }
      
      # Crear el gráfico de columnas
      plot_ly(datos_nac, x = ~Var1, y = ~porc, type = 'bar', name = "Nacional",
              color = I(param_graficas$moradoClaro)) %>% 
        add_trace(y = ~datos_dto$porc, name = paste0("Distrito ", dto_ele),
                  marker = list(line = list(color = 'black', width = 2)),
                  color = I(param_graficas$rosa),
                  opacity = 0.5) %>% 
        layout(shapes = lineas[[1]]) %>%
        layout(font = list(size = param$font_size),
               margin = list(l = 10,
                             r = 10,
                             b = 10,
                             t = 60,
                             pad = 0),
               xaxis = list(title = paste0("Rango del indicador: ", mov_sele),
                            tickangle = 90,
                            tickvals = labels),
               yaxis = list(title = "Porcentaje de distritos",
                            tickformat = '.2%'),
               barmode = 'overlay')%>% 
        config(locale = "es")
    }
  })
  
  gc() # Libera memoria después de la generación de la figura
  
  #27/08/2024
  # output$text_graf_ind_caja_hist_dto <- renderText({
  #   mov_sele <- input$tipo_tram_dto
  #   año_sele <- as.numeric(input$años_dto)
  #   
  #   if(which(mov_sele == param$tipo_tram_nac) <= 10){
  #     paste0("Se observa la comparación, de manera mensual, del ", mov_sele, 
  #            " con el total de movimientos realizados en ", año_sele)# cuando se elige un trámite  
  #   } else{
  #     paste0("Se observa el comportamiento, de manera mensual, de ", mov_sele, 
  #            " durante ", año_sele)# cuando se elige un trámite
  #   }
  # })
}# Fin de server

# Se genera el Dashboard --------------------------------------------------
#' Con el comando "runApp" se abre el Dashboard en un explorador y
#' se puede imprimir como cualquier página de internet.
runApp(shinyApp(ui, server),launch.browser = T)

