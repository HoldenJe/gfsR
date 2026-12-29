# foreign::read.dbf returns the FoxPro block numbers for memo fields.
# Resolve these before dropping any columns, while data_types is aligned.
read_creel_memos <- function(data, fntable, directory) {
  fields <- which(attr(data, "data_types") == "M")
  if (!length(fields)) return(data)

  refs <- lapply(data[fields], trimws)
  blocks <- unique(unlist(refs, use.names = FALSE))
  blocks <- blocks[!is.na(blocks) & !grepl("^0*$", blocks)]
  text <- rep(NA_character_, length(blocks))

  fpt <- list.files(directory, pattern = paste0("^", fntable, "\\.FPT$"),
                    ignore.case = TRUE, full.names = TRUE)
  if (length(blocks) && length(fpt) == 1L && file.size(fpt) >= 512) {
    con <- file(fpt, "rb")
    on.exit(close(con))
    size <- file.size(fpt)

    # The 512-byte FPT header gives the block size at byte offset 6.
    seek(con, 6)
    block_size <- readBin(con, integer(), 1, size = 2, signed = FALSE, endian = "big")

    read_block <- function(block) {
      if (!grepl("^[0-9]+$", block)) return(NA_character_)
      offset <- as.numeric(block) * block_size
      if (offset < 512 || offset + 8 > size) return(NA_character_)

      # Text blocks have signature 1 and a byte count. A single memo
      # can span several blocks, including embedded line breaks.
      seek(con, offset)
      header <- readBin(con, integer(), 2, size = 4, endian = "big")
      if (length(header) != 2 || anyNA(header) || header[1] != 1 ||
          header[2] < 0 || header[2] > size - offset - 8) return(NA_character_)

      bytes <- readBin(con, raw(), header[2])
      if (length(bytes) != header[2] || any(bytes == as.raw(0))) return(NA_character_)
      rawToChar(bytes)
    }
    text <- vapply(blocks, read_block, character(1), USE.NAMES = FALSE)
  }

  if (anyNA(text)) {
    warning("Could not read some memos from ", fntable, ".FPT. Returning NA for these entries.",
            call. = FALSE)
  }
  data[fields] <- lapply(refs, function(x) text[match(x, blocks)])
  data
}
