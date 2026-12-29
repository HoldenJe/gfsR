library(gfsR)

# A minimal FN121 with out-of-order and repeated memo block numbers.
test_creel_memos <- function() {
  path <- tempfile()
  dir.create(path)
  old <- setwd(path)
  on.exit({
    setwd(old)
    unlink(path, recursive = TRUE)
  })

  # write.dbf only writes ordinary strings. Mark the first field as a
  # FoxPro memo (M), leaving a similarly named character field alone.
  rows <- data.frame(COMMENT1 = sprintf("%10s", c("10", "", "8", "10", "0")),
                     COMMENT = rep("8", 5))
  foreign::write.dbf(rows, "sample.dbf")
  stopifnot(file.rename("sample.dbf", "FN121.DBF"))
  dbf <- file("FN121.DBF", "r+b")
  writeBin(as.raw(0xf5), dbf)
  seek(dbf, 32 + 11, rw = "write")
  writeBin(charToRaw("M"), dbf)
  close(dbf)

  # A 512-byte header and three 64-byte blocks. The first memo spans two.
  block <- function(text, size) {
    bytes <- charToRaw(text)
    header <- writeBin(c(1L, length(bytes)), raw(), size = 4, endian = "big")
    c(header, bytes, raw(size - 8 - length(bytes)))
  }
  header <- raw(512)
  header[4] <- as.raw(11)
  header[8] <- as.raw(64)
  long <- paste0(strrep("a", 64), "\r\nsecond line")
  writeBin(c(header, block(long, 128), block("wind", 64)), "FN121.FPT")

  utils::zip("DATA.ZIP", c("FN121.DBF", "FN121.FPT"), flags = "-q")
  x <- suppressMessages(import_fn_creel("DATA.ZIP", convert_dates = FALSE))
  stopifnot(identical(x$FN121$COMMENT1, c("wind", NA, long, "wind", NA)),
            identical(x$FN121$COMMENT, rows$COMMENT))

  # A second project missing its FPT must never use the previous one's text.
  dir.create("next")
  utils::zip("next/DATA.ZIP", "FN121.DBF", flags = "-q")
  y <- suppressMessages(import_creel_series(c("DATA.ZIP", "next/DATA.ZIP"),
                                            convert_dates = FALSE))
  stopifnot(identical(y$FN121$COMMENT1, c(x$FN121$COMMENT1, rep(NA_character_, 5))))
}

if (nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip")))) test_creel_memos()
