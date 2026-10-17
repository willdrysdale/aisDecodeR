
decode_ais_string = function(aisString){

  aisData = tibble::tibble(aisString = stringr::str_sub(aisString, 2, nchar(aisString))) |> # remove leading character (! or $) as checksum is not calculated on this
    tidyr::separate_wider_delim(aisString, names = c("aisString", "checksumProvided"), delim = "*") |>
    dplyr::rowwise() |>
    dplyr::mutate(checksumCalculated = as.character(Reduce(xor, charToRaw(aisString))),
                  checksumMatch = toupper(checksumProvided) == toupper(checksumCalculated)) |>
    dplyr::filter(checksumMatch) |>
    dplyr::select(aisString) |>
    tidyr::separate_wider_delim(aisString, names = c("packet","totalFragments", "fragmentID", "multiSequenceID", "radioChannel", "payload", "fillBits"), delim = ",") |>
    dplyr::mutate(
      dplyr::across(
        c(totalFragments, fragmentID, multiSequenceID, fillBits), as.numeric
      )
    )|>
    dplyr::rowwise() |>
    dplyr::mutate(messageBits = list(payload_to_bits(payload, fillBits))) |>
    group_multiSequenceID() |>
    dplyr::rowwise() |>
    dplyr::mutate(
      payload = list(parse_message_bits(messageBits)),
      type = payload$type
    )

}

payload_to_bits = function(payload, fillBits){
  stage1 = strtoi(as.character(charToRaw(payload)), base = 16)

  stage2 = stage1-48
  stage3 = stage2
  stage3[stage3 > 40] = stage3[stage3 >40]-8

  bits = lapply(stage3, \(x) as.integer(intToBits(x))[6:1]) |>
    purrr::reduce(c)

  bits[1:(length(bits)-fillBits)]
}

group_multiSequenceID = function(aisData){

  df = aisData |>
    dplyr::ungroup() |>
    dplyr::mutate(
      originalIdx = dplyr::row_number(),
      multiFlag = !is.na(multiSequenceID)
    )

  dfMulti = df |>
    dplyr::filter(multiFlag)

  if(nrow(dfMulti) == 0){
    return(dplyr::select(aisData, messageBits))
  }

  rleObj = dfMulti$multiSequenceID |>
    rle()

  rleDf = tibble::tibble(
    lengths = rleObj$lengths,
    values = rleObj$values
  )

  groupIdx = rleDf |>
    dplyr::mutate(
      idxStart = cumsum(c(1, lengths))[1:nrow(rleDf)],
      idxEnd = cumsum(lengths)
    ) |>
    dplyr::mutate(id = dplyr::row_number()) |>
    purrr::pmap_df(~data.frame(idx = ..3:..4,multiSequenceUID = ..5)) |>
    dplyr::mutate(originalIdx = dfMulti$originalIdx) |>
    dplyr::select(multiSequenceUID, originalIdx)

  dfMulti |>
    dplyr::left_join(
      groupIdx,
      by = "originalIdx"
    ) |>
    dplyr::group_by(multiSequenceUID) |>
    dplyr::summarise(
      originalIdx = min(originalIdx),
      messageBits = list(purrr::flatten_int(messageBits))
    ) |>
    dplyr::select(-multiSequenceUID) |>
    dplyr::bind_rows(
      dplyr::filter(df, !multiFlag) |>
        dplyr::select(originalIdx, messageBits)
    ) |>
    dplyr::arrange(originalIdx) |>
    dplyr::select(-originalIdx)

}
