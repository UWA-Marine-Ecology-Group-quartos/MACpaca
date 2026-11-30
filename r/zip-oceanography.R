# Zip oceanography data

library(zip)

parks <- c("sw-coast", "geographe", "swc_westernarm", "eastern-recherche", "swc_easternarm")

zip::zip(
  zipfile = "E:/MACpaca/oceanography_data.zip",
  files = paste0("data/", parks, "/spatial/oceanography"),
  root = "E:/MACpaca",
  mode = "mirror",
  compression_level = 0
)
