describe("CAPRO pkgdown template", {
  config <- template_config()
  bslib <- config$template$bslib

  it("keeps Bootstrap's `dark` colour equal to the page background", {
    # bslib swaps $black/$white for dark themes, so a derived $dark compiles to
    # a light grey and `.navbar.bg-dark` renders light text on light.
    expect_equal(tolower(bslib$dark), tolower(bslib$bg))
  })

  it("pairs the dark navbar background with light navbar text", {
    expect_equal(config$navbar$bg, "dark")
    expect_gte(contrast_ratio(bslib$fg, bslib$dark), 4.5)
  })

  it("keeps the navbar out of Bootstrap's inverted dark colour mode", {
    # `type: dark` scopes the bar to [data-bs-theme=dark], where the inverted
    # ramp makes --bs-emphasis-color the page background: 1.00:1 nav text and
    # a light-grey dropdown panel.
    expect_equal(config$navbar$type, "light")
  })

  it("meets WCAG AA for the active dropdown item", {
    expect_gte(
      contrast_ratio(bslib$`dropdown-link-active-color`, bslib$primary),
      4.5
    )
  })

  it("highlights code with a dark syntax theme", {
    expect_match(config$template$theme, "dark$")
  })

  it("meets WCAG AA for body text, links and inline code", {
    expect_gte(contrast_ratio(bslib$fg, bslib$bg), 4.5)
    expect_gte(contrast_ratio(bslib$`link-color`, bslib$bg), 4.5)
    expect_gte(contrast_ratio(bslib$`code-color`, bslib$`code-bg`), 4.5)
  })

  it("meets WCAG AA for every syntax token colour in extra.scss", {
    token_lines <- grep("span\\.", template_scss(), value = TRUE)
    colours <- unlist(regmatches(
      token_lines,
      gregexpr("#[0-9a-fA-F]{6}", token_lines)
    ))
    expect_gt(length(colours), 0)
    ratios <- vapply(colours, contrast_ratio, numeric(1), bslib$`code-bg`)
    failing <- names(ratios[ratios < 4.5])
    expect_true(all(ratios >= 4.5), info = toString(failing))
  })

  it("remaps every VGA console colour to one that meets WCAG AA", {
    palette_lines <- grep(
      '^\\s*"#[0-9A-F]{6}": #',
      template_scss(),
      value = TRUE
    )
    vga <- sub('^\\s*"(#[0-9A-F]{6})".*', "\\1", palette_lines)
    themed <- sub(".*: (#[0-9a-fA-F]{6}),?$", "\\1", palette_lines)
    expect_setequal(
      vga,
      c(
        "#000000",
        "#BB0000",
        "#00BB00",
        "#BBBB00",
        "#0000BB",
        "#BB00BB",
        "#00BBBB",
        "#BBBBBB",
        "#555555",
        "#FF5555",
        "#55FF55",
        "#FFFF55",
        "#5555FF",
        "#FF55FF",
        "#55FFFF",
        "#FFFFFF"
      )
    )
    ratios <- vapply(themed, contrast_ratio, numeric(1), bslib$`code-bg`)
    expect_true(all(ratios >= 4.5), info = toString(vga[ratios < 4.5]))
  })
})
