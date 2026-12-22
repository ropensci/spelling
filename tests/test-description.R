if (!("package:spelling" %in% search())) {
  library(spelling)
}

local({
  pkg_dir <- tempfile("spelling-doi-")
  dir.create(pkg_dir)
  on.exit(unlink(pkg_dir, recursive = TRUE), add = TRUE)

  writeLines(
    c(
      "Package: testdoi",
      "Title: Test Package with DOIs",
      "Version: 0.1.0",
      "Author: Test Author",
      "Language: en-US",
      "Description: References <doi:10.1007/3-540-44719-9_15>,",
      "    (<doi:10.1109/CEC.2006.1688440>), <DOI:10.1016/j.ejor.2014.07.032>.",
      "    Also <https://example.org/xyzzy>,<doi:10.1234/abcde> and xyzzytypo."
    ),
    file.path(pkg_dir, "DESCRIPTION")
  )

  res <- spell_check_package(pkg_dir, vignettes = FALSE)
  stopifnot(
    identical(res$word, "xyzzytypo"),
    identical(res$found[[1]], "description:3")
  )
})
