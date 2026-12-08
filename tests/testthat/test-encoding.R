# =============================================================================
# test-encoding.R
#
# Reproduces the "row of NAs" bug reported by users whose portal pages contain
# characters that are not valid UTF-8 (e.g. an accented device name stored in
# Windows-1252). No internet needed: the portal page is simulated as raw bytes.
# =============================================================================

# A fake portal page with one device whose name has an "é" stored as the single
# Windows-1252 byte 0xE9 -- which is NOT valid UTF-8.
fake_page_bytes <- c(
  charToRaw("title: '216417: Mouette "),
  as.raw(0xE9),
  charToRaw("\\nlast fix',\nid: '865000000000001'")
)

# -----------------------------------------------------------------------------
test_that("the old decoding gives NA for this page (the original bug)", {
  old_txt <- iconv(rawToChar(fake_page_bytes), from = "UTF-8", to = "UTF-8")
  expect_true(is.na(old_txt))
})

# -----------------------------------------------------------------------------
test_that(".gl_resp_text decodes Windows-1252 bytes instead of returning NA", {
  txt <- .gl_resp_text(fake_page_bytes)
  expect_false(is.na(txt))
  expect_true(validUTF8(txt))
  expect_true(grepl("Mouette é", txt))   # the é comes back as a real é
})

# -----------------------------------------------------------------------------
test_that(".gl_resp_text leaves valid UTF-8 untouched", {
  utf8 <- charToRaw(enc2utf8("Houbara קלח"))  # Hebrew letters
  expect_equal(.gl_resp_text(utf8), enc2utf8("Houbara קלח"))
})

# -----------------------------------------------------------------------------
test_that("device discovery works on a page with non-UTF-8 bytes", {
  page <- .gl_resp_text(fake_page_bytes)
  reg  <- .gl_discover(h = NULL, page_txt = page, verbose = FALSE)
  expect_equal(names(reg), "216417")
  expect_equal(reg[["216417"]]$imei, "865000000000001")
})

# -----------------------------------------------------------------------------
test_that("an undecodable page stops with an error, never a row of NAs", {
  expect_error(.gl_discover(h = NULL, page_txt = NA_character_, verbose = FALSE),
               "No devices found")
})
