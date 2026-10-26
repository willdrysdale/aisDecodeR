#' Decode AIS Sentence
#'
#' Takes a complete AIVDM NMEA AIS Sentence from ! to checksum, removes the
#' armouring, and decodes it. This can be an individual sentence or vector of
#' many.
#'
#' Currently supports types:
#' \itemize{
#'   \item 1, 2, 3: Position Report Class A
#'   \item 4: Base station Report
#'   \item 11: Response to UTC inquiry
#'   \item 18: Standard Position Report Class B
#'   \item 19: Extended Position Report Class B
#'   \item 21: Aid-to-Navigation Report
#'   \item 24: Static Data Report
#'   \item 27: Long Range AIS Broadcast
#'
#' }
#'
#' @param aisSentence an individual or vector of AIS sentences
#' @param date optional vector of timestamp(s)
#'
#' @returns a tibble with three/four columns:
#'           \itemize{
#'            \item date: if supplied
#'            \item messageBits: a list column containing the binary structure
#'                  of the payload
#'            \item payload: a list column containing a list of the decoded message
#'                  if the message is of an unsupported type, a list is returned
#'                  containing just the message type. If the type is unrecognised,
#'                  the type is listed as -1
#'            \item type: a numeric column containing the message type
#'            }
#'
#' @author Will S. Drysdale
#'
#' @export
#'

decode_ais_sentence = function(aisSentence, date = NULL){

  aisData = tibble::tibble(aisSentence = stringr::str_sub(aisSentence, 2, nchar(aisSentence)), date = date) |> # remove leading character (! or $) as checksum is not calculated on this
    tidyr::separate_wider_delim(aisSentence, names = c("aisSentence", "checksumProvided"), delim = "*") |> # split off the checksum
    dplyr::rowwise() |>
    dplyr::mutate(
      checksumCalculated = as.character(Reduce(xor, charToRaw(aisSentence))),
      checksumMatch = toupper(.data$checksumProvided) == toupper(.data$checksumCalculated)) |>
    dplyr::filter(.data$checksumMatch) |> # drop messages where checksum does not match
    dplyr::select(tidyselect::any_of(c("date", "aisSentence"))) |>
    tidyr::separate_wider_delim(aisSentence, names = c("packet","totalFragments", "fragmentID", "multiSequenceID", "radioChannel", "payload", "fillBits"), delim = ",") |> # split out fields
    dplyr::mutate(
      dplyr::across(
        tidyselect::all_of(c("totalFragments", "fragmentID", "multiSequenceID", "fillBits")), as.numeric
      )
    )|>
    dplyr::rowwise() |>
    dplyr::mutate(messageBits = list(payload_to_bits(.data$payload, .data$fillBits))) |> # convert payload to binary, removing fill bits
    group_multiSequenceID() |> # combine multi-sequence fragments into single payloads
    dplyr::rowwise() |>
    dplyr::mutate(
      payload = list(parse_message_bits(.data$messageBits)), # decode payload
      type = .data$payload$type
    ) |>
    dplyr::ungroup()

  aisData
}

#' Payload to bits
#'
#' Given the payload of the AIS sentence (field 6), and the number of fill bits
#' (field 7), the binary representation of the payload is returned as a numeric
#' vector
#'
#' @param payload AIS payload as character string
#' @param fillBits integer number of fillBits

payload_to_bits = function(payload, fillBits){
  stage1 = strtoi(as.character(charToRaw(payload)), base = 16) # convert payload to hex values of characters

  # remove armouring
  stage2 = stage1-48
  stage3 = stage2
  stage3[stage3 > 40] = stage3[stage3 >40]-8

  # convert to bits
  bits = lapply(stage3, \(x) as.integer(intToBits(x))[6:1]) |>
    purrr::reduce(c)

  # remove trailing fill bits
  bits[1:(length(bits)-fillBits)]
}

#' Group Multi-sequence ID
#'
#' Upon receiving an multi-sequence message, an AIS receiver tags the message with
#' an ID shared across the message fragments. This takes a value between 0 and 9
#' and increments for each new multi-sequence message received (after 9 it starts
#' again from 0). This function creates a unique ID for every set of multi-sequence
#' messages, so that they can be combined using this via \code{dplyr::group_by()}.
#'
#' Should only really be used within \code{decode_ais_sentence()}.
#'
#' @param aisData data.frame containing ais sentences prepared by within decode_ais_sentence()
#'

group_multiSequenceID = function(aisData){

  # flag multi-sequence messages, and record original order for reconstruction later
  df = aisData |>
    dplyr::ungroup() |>
    dplyr::mutate(
      originalIdx = dplyr::row_number(),
      multiFlag = !is.na(.data$multiSequenceID)
    )

  dfMulti = df |>
    dplyr::filter(.data$multiFlag)

  # if there are no multi-sequence messages, just pass the bits back
  if(nrow(dfMulti) == 0){
    return(dplyr::select(aisData, tidyselect::any_of(c("date","messageBits"))))
  }

  # Otherwise, use RLE to get a unique group ID for each set of multi-sequence message fragments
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
    purrr::pmap_df(~data.frame(idx = ..3:..4, multiSequenceUID = ..5)) |>
    dplyr::mutate(originalIdx = dfMulti$originalIdx) |>
    dplyr::select("multiSequenceUID", "originalIdx")

  step1 = dfMulti |>
    dplyr::left_join(
      groupIdx,
      by = "originalIdx"
    ) |>
    dplyr::group_by(.data$multiSequenceUID)

  if("date" %in% names(step1)){
    step2 = step1 |>
      dplyr::summarise(
        date = min(.data$date),
        originalIdx = min(.data$originalIdx),
        messageBits = list(purrr::flatten_int(.data$messageBits)) # combine bits of fragments
      )
  }else{
    step2 = step1 |>
      dplyr::summarise(
        originalIdx = min(.data$originalIdx),
        messageBits = list(purrr::flatten_int(.data$messageBits)) # combine bits of fragments
      )
  }

  step2 |>
    dplyr::select(-"multiSequenceUID") |>
    dplyr::bind_rows(
      dplyr::filter(df, !.data$multiFlag) |> # rejoin single fragment messages and restore original order
        dplyr::select(tidyselect::any_of(c("date", "originalIdx", "messageBits")))
    ) |>
    dplyr::arrange(.data$originalIdx) |>
    dplyr::select(-"originalIdx")

}
