relative_luminance <- function(hex) {
  channels <- grDevices::col2rgb(hex)[, 1] / 255
  linear <- ifelse(
    channels <= 0.03928,
    channels / 12.92,
    ((channels + 0.055) / 1.055)^2.4
  )
  sum(linear * c(0.2126, 0.7152, 0.0722))
}

contrast_ratio <- function(foreground, background) {
  luminances <- sort(
    c(relative_luminance(foreground), relative_luminance(background)),
    decreasing = TRUE
  )
  (luminances[1] + 0.05) / (luminances[2] + 0.05)
}

template_config <- function() {
  yaml::read_yaml(
    system.file("pkgdown", "BS5", "_pkgdown.yml", package = "capro.pkgdown")
  )
}

template_scss <- function() {
  readLines(
    system.file("pkgdown", "BS5", "extra.scss", package = "capro.pkgdown"),
    warn = FALSE
  )
}
