# Destino de PortalApps en Posit Connect ----
guid_portal <- "13f1f96f-4784-4455-bf7c-d7969919a1c9"
guid_solicitado <- Sys.getenv("CONTROLAPPS_TARGET_GUID")
if (nzchar(guid_solicitado) && !identical(guid_solicitado, guid_portal)) {
  stop("Este DataPrep publica PortalApps. El GUID solicitado no corresponde a PortalApps.", call. = FALSE)
}

tictoc::tic("Actualizacion")
print(paste0("*********** ", Sys.time(), " ***********"))
setwd("/home/compartido/APP/1_Analitica/PortalApps/")

suppressPackageStartupMessages({
  suppressWarnings({
    library(progressr)
    library(connectapi)
    library(tidyverse)
    library(lubridate)
    library(base64enc)
    library(furrr)
    library(magick)
    library(digest)
    library(cli)
  })
})

handlers(global = TRUE)
handlers("handler_txtprogressbar")

cli_h1("INICIO PROCESO DE ACTUALIZACIÓN DE APPS")
plan(multisession)

## 1. Conexion ----
cli_h2("Progreso paso 1 de 9 — Conexión con RStudio Connect")
cli_alert_info("Estableciendo conexión con el servidor...")
suppressMessages({
  suppressWarnings({
    cont <- connect(server  = Sys.getenv("CONNECT_SERVER"),
                    api_key = Sys.getenv("CONNECT_HCYT_KEY"))
  })
})
cli_alert_success("Conexión establecida correctamente.")

## 2. Usuarios y grupos ----
cli_h2("Progreso paso 2 de 9 — Obtención de usuarios y grupos")

cli_alert_info("Descargando grupos...")
grupos <- connectapi::get_groups(cont)
cli_alert_success(paste("Grupos descargados:", nrow(grupos)))
cli_alert_info("Descargando usuarios por grupo...")

with_progress({
  p <- progressor(steps = nrow(grupos))
  
  usrs <- future_map_dfr(
    grupos$guid,
    ~{
      p(message = paste("Procesando grupo:", .x))
      connectapi::get_group_members(cont, .x) %>%
        mutate(Idgrupo = .x)
    },
    .options = furrr::furrr_options(seed = TRUE)
  )
})

usrs <- usrs %>%
  left_join(grupos %>% select(Idgrupo = guid, NombreGrupo = name), by = "Idgrupo") %>%
  mutate(Nombre = paste(first_name, last_name)) %>%
  select(Idgrupo, NombreGrupo, Idusr = guid, username, Nombre)

cli_alert_success(paste("Usuarios consolidados:", nrow(usrs)))

usrs_distinct <- usrs %>% distinct(Idusr, username, Nombre)

## 3. Contenidos ----
cli_h2("Progreso paso 3 de 9 — Obtención de contenidos")

cli_alert_info("Descargando metadatos de contenidos...")
contenidos <- connectapi::get_content(cont) %>%
  mutate(link_guid = str_replace(content_url,
                                 "http://172.16.19.39:3939/",
                                 "https://analitica.racafe.com/")) %>%
  select(guid, title, description, created_time, last_deployed_time,
         link_guid, tags, owner_guid) %>%
  left_join(usrs_distinct %>% select(Idusr, dueno = username),
            by = c("owner_guid" = "Idusr")) %>%
  select(-owner_guid) %>%
  mutate(tags = purrr::map_chr(tags, function(tag_list) {
    if (length(tag_list) > 0 && !is.null(tag_list)) {
      tag_names <- purrr::map_chr(tag_list, function(tag) {
        if (is.list(tag) && "parent_id" %in% names(tag) &&
            tag$parent_id == "19") tag$name else NA_character_
      })
      tag_names <- tag_names[!is.na(tag_names)]
      if (length(tag_names) > 0) paste(tag_names, collapse = ", ") else ""
    } else ""
  }))

cli_alert_success(paste("Contenidos descargados:", nrow(contenidos)))

## 4. Vanity URLs ----
cli_h2("Progreso paso 4 de 9 — Obtención de Vanity URLs")
cli_alert_info("Buscando Vanity URLs...")

# Consulta la vanity url de un content_item, silenciando por completo las
# impresiones del paquete connectapi. Una unica llamada real (antes se
# duplicaba: una vez para "capturar output" y otra para el resultado),
# lo que reducia a la mitad las llamadas API en este paso
get_vanity_silencioso <- function(guid, cont) {
  suppressWarnings(
    suppressMessages({
      capture.output({
        obj <- tryCatch(connectapi::content_item(cont, guid = guid), error = function(e) NULL)
      }, type = "message")
      
      if (is.null(obj)) return(NULL)
      if (is.list(obj) && !is.null(obj$code) && obj$code == 4) return(NULL)
      
      out <- NULL
      capture.output({
        out <- tryCatch(connectapi::get_vanity_url(obj), error = function(e) NULL)
      }, type = "message")
      
      if (is.null(out)) return(NULL)
      
      tibble(
        guid = guid,
        link_vanity = paste0("https://analitica.racafe.com", out)
      )
    })
  )
}

with_progress({
  p <- progressor(steps = nrow(contenidos))
  
  vanities <- future_map_dfr(
    contenidos$guid,
    ~{
      p(message = paste("Procesando vanity:", .x))
      get_vanity_silencioso(.x, cont)
    },
    .options = furrr::furrr_options(seed = TRUE)
  )
})

cli_alert_success("Vanity URLs procesadas.")

## 5. Permisos ----
cli_h2("Progreso paso 5 de 9 — Permisos y consolidación")

cli_alert_info("Descargando permisos de contenido...")

permisos_df <- suppressWarnings(
  connectapi::content_list_with_permissions(cont)
) %>%
  select(permission) %>%
  unnest(permission) %>%
  filter(!is.na(principal_guid)) %>%
  select(principal_guid, content_guid) %>%
  distinct()

cli_alert_success(paste("Permisos descargados:", nrow(permisos_df)))

cli_alert_info("Consolidando dataset apps_base...")

# Union de vanity URLs y resolucion de link unico por contenido
contenidos <- contenidos %>%
  left_join(vanities, by = "guid") %>%
  mutate(link = coalesce(link_vanity, link_guid)) %>%
  select(-link_vanity, -link_guid)

apps_base <- permisos_df %>%
  left_join(usrs %>% select(Idgrupo, Idusr),
            by = c("principal_guid" = "Idgrupo"),
            relationship = "many-to-many") %>%
  mutate(IdUsr = coalesce(Idusr, principal_guid)) %>%
  select(IdUsr, IdApp = content_guid) %>%
  distinct() %>%
  left_join(usrs_distinct, by = c("IdUsr" = "Idusr")) %>%
  left_join(contenidos, by = c("IdApp" = "guid"))

cli_alert_success(paste("apps_base consolidado con", nrow(apps_base), "registros."))

## 6. AppsControl ----
cli_h2("Progreso paso 6 de 9 — AppsControl")

cli_alert_info("Cargando AppsControl.xlsx desde OneDrive...")
apps_ctrl <- racafeBD::CargarDatos("CONTROLAPPS") %>%
  select(guid) %>%
  distinct() %>%
  mutate(ReqVal = 1)

cli_alert_success(paste("apps_ctrl cargado con", nrow(apps_ctrl), "guids."))

## 7. Imágenes ----
cli_h2("Progreso paso 7 de 9 — Descarga y compresión de imágenes")
cli_alert_info("Procesando imágenes como archivos estáticos...")

# Directorio compartido de thumbnails, servido por la app via
# addResourcePath("app_thumbs", ...) en global.R. Vivir fuera de www/ evita
# que cada imagen nueva obligue a re-empaquetar y redesplegar la app
dir_thumbs <- "/home/compartido/APP/1_Analitica/PortalApps/thumbs"
if (!dir.exists(dir_thumbs)) dir.create(dir_thumbs, recursive = TRUE)

# Descarga y comprime el thumbnail de un content_item, escribiendolo como
# PNG en disco (nombrado por guid) en vez de codificarlo en base64 dentro
# del .RData. El thumbnail de una app practicamente nunca cambia una vez
# asignado, por lo que el skip es simplemente "el archivo ya existe": no
# se compara contra last_deployed_time, ya que un redespliegue de codigo
# no implica un thumbnail nuevo y comparar fechas solo agregaria descargas
# innecesarias. Para forzar una re-descarga puntual basta con borrar el
# PNG correspondiente del directorio compartido
guardar_thumbnail <- function(guid, dir_thumbs) {
  suppressWarnings(suppressMessages({
    
    destino <- file.path(dir_thumbs, paste0(guid, ".png"))
    ruta_relativa <- file.path("app_thumbs", paste0(guid, ".png"))
    
    # El archivo ya existe: se asume vigente, no se vuelve a descargar
    if (file.exists(destino)) {
      return(tibble(guid = guid, Img = ruta_relativa))
    }
    
    content_obj <- tryCatch(
      connectapi::content_item(cont, guid = guid),
      error = function(e) NULL
    )
    if (is.null(content_obj)) {
      unlink(destino)
      return(tibble(guid = guid, Img = NA_character_))
    }
    
    # get_thumbnail() retorna un path en disco o NA_character_ si no hay
    # imagen (HTTP 204)
    img_path <- tryCatch(
      connectapi::get_thumbnail(content_obj),
      error = function(e) NA_character_
    )
    if (is.na(img_path) || !file.exists(img_path)) {
      unlink(destino)
      return(tibble(guid = guid, Img = NA_character_))
    }
    
    # Redimensionamiento y escritura directa a disco como PNG comprimido
    tryCatch({
      magick::image_read(img_path) %>%
        magick::image_resize("300px") %>%
        magick::image_write(path = destino, format = "png", quality = 75)
    }, error = function(e) {
      file.copy(img_path, destino, overwrite = TRUE)
    })
    
    unlink(img_path)
    
    tibble(guid = guid, Img = ruta_relativa)
  }))
}

# Ruta del .RData final (se usa mas abajo en el paso 8 de guardado)
ruta_rdata <- "/home/compartido/APP/1_Analitica/PortalApps/APP/data/data.RData"

with_progress({
  p <- progressor(steps = nrow(contenidos))
  
  imagenes_unicas <- suppressWarnings(
    suppressMessages(
      future_map_dfr(
        contenidos$guid,
        ~{
          p(message = paste("Procesando imagen:", .x))
          guardar_thumbnail(.x, dir_thumbs)
        },
        .options = furrr::furrr_options(seed = TRUE)
      )
    )
  )
})

# Limpieza: eliminar del disco los thumbnails de contenidos que ya no
# existen en Connect, para que el directorio no crezca indefinidamente
archivos_actuales <- paste0(contenidos$guid, ".png")
archivos_en_disco <- list.files(dir_thumbs, pattern = "\\.png$")
huerfanos <- setdiff(archivos_en_disco, archivos_actuales)
if (length(huerfanos) > 0) {
  unlink(file.path(dir_thumbs, huerfanos))
  cli_alert_info(paste("Thumbnails huerfanos eliminados:", length(huerfanos)))
}

cli_alert_success(paste("Imágenes procesadas:", nrow(imagenes_unicas)))

## 8. Guardado ----
cli_h2("Progreso paso 8 de 9 — Guardado final")
cli_alert_info("Guardando archivo RData...")

# Escritura atomica: se guarda primero a un archivo temporal en el mismo
# filesystem y luego se renombra sobre el destino final. file.rename() es
# atomico en la mayoria de filesystems, evitando que reactiveFileReader
# en la app lea un archivo a medio escribir mientras este proceso corre
dir_destino <- dirname(ruta_rdata)
if (!dir.exists(dir_destino)) dir.create(dir_destino, recursive = TRUE)

archivo_temporal <- tempfile(pattern = "data_", tmpdir = dir_destino, fileext = ".RData")

save(apps_base, apps_ctrl, imagenes_unicas, usrs, contenidos, file = archivo_temporal)

exito_rename <- file.rename(archivo_temporal, ruta_rdata)
if (!exito_rename) {
  cli_alert_danger("No se pudo renombrar el archivo temporal sobre el destino final.")
  unlink(archivo_temporal)
  stop("Fallo la escritura atomica de data.RData")
}

cli_alert_success("Archivo data.RData guardado correctamente.")

## 9. Publicaciones ----
cli_h2("Progreso paso 9 de 9 — Publicación condicional en RStudio Connect")

# La app lee data.RData en vivo via reactiveFileReader y las imagenes via
# addResourcePath, ninguno de los dos requiere redeploy. Solo se publica
# cuando el CODIGO de la app cambio desde el ultimo deploy exitoso, lo que
# evita un bundle+deploy+poll completo (el tramo mas lento y mas fragil
# del job) cuando lo unico que cambio fueron datos o imagenes
ruta_app_codigo <- "/home/compartido/APP/1_Analitica/PortalApps/APP"
ruta_hash_previo <- file.path(dir_destino, ".last_deploy_hash")

cli_alert_info("Calculando huella del codigo actual...")

archivos_codigo <- list.files(ruta_app_codigo, recursive = TRUE, full.names = TRUE) %>%
  # Se excluyen manifest.json y rsconnect/, que se regeneran en cada deploy
  # y no reflejan cambios reales de codigo fuente
  purrr::keep(~ !stringr::str_detect(.x, "manifest\\.json$|/rsconnect/"))

hash_actual <- archivos_codigo %>%
  sort() %>%
  purrr::map_chr(~ digest::digest(file = .x)) %>%
  paste(collapse = "") %>%
  digest::digest()

hash_previo <- if (file.exists(ruta_hash_previo)) readLines(ruta_hash_previo, warn = FALSE) else ""

if (identical(hash_actual, hash_previo)) {
  
  cli_alert_info("Sin cambios de codigo desde el ultimo deploy. Se omite publicación.")
  
} else {
  
  cli_alert_info("Cambios de codigo detectados. Preparando proceso de publicación...")
  
  # Se reutiliza la conexion ya establecida en el paso 1 en lugar de crear
  # un segundo cliente identico
  client <- cont
  
  cli_alert_info("Validando manifest.json...")
  if (!file.exists("APP/manifest.json")) {
    rsconnect::writeManifest(ruta_app_codigo)
    cli_alert_info("manifest.json generado automáticamente.")
  }
  
  cli_alert_info("Empaquetando aplicación...")
  suppressMessages({
    suppressWarnings({
      bundle <- bundle_dir(ruta_app_codigo)
    })
  })
  
  cli_alert_info("Iniciando despliegue")
  
  deploy_silencioso <- function(client, bundle) {
    suppressWarnings(
      suppressMessages(
        invisible(
          capture.output({
            client %>%
              deploy(bundle, guid = guid_portal) %>%
              poll_task()
          })
        )
      )
    )
  }
  
  tryCatch({
    deploy_silencioso(client, bundle)
    writeLines(hash_actual, ruta_hash_previo)
    cli_alert_success("Publicación completada correctamente.")
  }, error = function(e) {
    cli_alert_danger("Error en la publicación:")
    stop(e)
  })
  
  rm(bundle, client)
}

# Cierre de los workers de plan(multisession) abiertos al inicio del script
plan(sequential)

tictoc::toc()
cli_h1("PROCESO COMPLETADO EXITOSAMENTE")