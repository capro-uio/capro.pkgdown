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
    expect_true(all(ratios >= 4.5), info = toString(names(ratios[ratios < 4.5])))
  })
})
