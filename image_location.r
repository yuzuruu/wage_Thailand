# 必要パッケージ
# install.packages(c("exifr", "dplyr", "tidyr", "readr", "stringr", "sf", "ggplot2"))
library(exifr)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(sf)
library(ggplot2)

# 1) 読み込む画像フォルダを指定（例）
img_dir <- "path/to/your/images"   # ←ここを書き換え

# 2) 画像ファイル一覧（拡張子は必要に応じて追加）
imgs <- list.files(
  img_dir, recursive = TRUE, full.names = TRUE,
  pattern = "\\.(jpe?g|heic|heif|png|tif?f|webp)$"
)

# 3) EXIFメタデータを読み込み
#    exifr::read_exif は多くの列を返すので、必要列だけ後で選びます
ex <- read_exif(imgs)

# 4) 列名の候補（機種や書き込み方で微妙に違うため、柔軟に拾う）
#    exifr では通常 GPSLatitude / GPSLongitude が小数度で入っています
candidate_lat <- c("GPSLatitude", "Composite.GPSLatitude", "EXIF.GPSLatitude")
candidate_lon <- c("GPSLongitude","Composite.GPSLongitude","EXIF.GPSLongitude")
candidate_dt  <- c("DateTimeOriginal", "CreateDate", "ModifyDate", "FileModifyDate")

pick_first <- function(df, candidates) {
  ok <- candidates[candidates %in% names(df)]
  if (length(ok) == 0) return(NULL)
  df[[ok[1]]]
}

ex2 <- ex %>%
  mutate(
    lat_raw = pick_first(cur_data(), candidate_lat),
    lon_raw = pick_first(cur_data(), candidate_lon),
    dt_raw  = pick_first(cur_data(), candidate_dt)
  )

# 5) 文字列（例：'35 deg 39' 12.34" N' 形式）を小数度に直す補助関数
dms_to_decimal <- function(x) {
  if (is.numeric(x)) return(x)
  if (is.na(x)) return(NA_real_)
  s <- tolower(x)
  # 例: "35 deg 39' 12.34\" N" / "35.6532 N"
  # 数字部分を抽出
  nums <- str_match(s, "([0-9\\.]+)\\D+([0-9\\.]+)?\\D*([0-9\\.]+)?")
  deg <- as.numeric(nums[,2])
  min <- as.numeric(nums[,3])
  sec <- as.numeric(nums[,4])
  deg[is.na(deg)] <- 0
  min[is.na(min)] <- 0
  sec[is.na(sec)] <- 0
  val <- deg + min/60 + sec/3600
  # 南(N/S)・西(E/W)の符号
  if (str_detect(s, "[sw]")) val <- -val
  val
}

# 6) 緯度経度を数値に統一
ex3 <- ex2 %>%
  mutate(
    latitude  = suppressWarnings(as.numeric(lat_raw)),
    longitude = suppressWarnings(as.numeric(lon_raw))
  ) %>%
  mutate(
    latitude  = ifelse(is.na(latitude),  dms_to_decimal(lat_raw), latitude),
    longitude = ifelse(is.na(longitude), dms_to_decimal(lon_raw), longitude)
  )

# 7) 撮影日時をPOSIXctに（タイムゾーンは必要なら調整）
parse_dt <- function(x) {
  # 典型: "2024:08:31 12:34:56" 形式など
  x <- as.character(x)
  x <- str_replace_all(x, "^([0-9]{4}):", "\\1-")
  x <- str_replace_all(x, "^([0-9]{4}-[0-9]{2}):", "\\1-")
  suppressWarnings(as.POSIXct(x, tz = "UTC"))
}

ex4 <- ex3 %>%
  mutate(
    taken_at_utc = parse_dt(dt_raw)
  ) %>%
  # 必要そうな列を整理
  transmute(
    source_file = SourceFile %||% FileName,
    camera_make = Make,
    camera_model = Model,
    latitude, longitude,
    altitude = GPSAltitude,
    taken_at_utc,
    orientation = Orientation,
    focal_len = FocalLength,
    iso = ISO
  ) %>%
  filter(!is.na(latitude), !is.na(longitude))

# 8) sfに変換（WGS84）
pts <- st_as_sf(ex4, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# 9) 結果の保存（CSV と GeoJSON）
out_csv <- file.path(img_dir, "image_gps_points.csv")
out_geojson <- file.path(img_dir, "image_gps_points.geojson")
write_csv(st_drop_geometry(pts), out_csv)
st_write(pts, out_geojson, delete_dsn = TRUE, quiet = TRUE)

# 10) クイック可視化（世界範囲）
ggplot(pts) +
  borders("world", colour = "grey60") +
  coord_sf(expand = FALSE) +
  geom_point(aes(x = longitude, y = latitude)) +
  labs(title = "Geotagged Photos", x = "Longitude", y = "Latitude")
