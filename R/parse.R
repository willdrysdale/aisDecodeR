#' Parse Message Bits
#'
#' Given a the AIS payload as a vector of numeric bits, pass it to
#' the specific \code{parse_type*()} function. These parse_type functions
#' select the relevant bits for each message of a field and pass them to the
#' relevant field conversion function.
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
#' @param messageBits the whole payload as bits in a numeric vector
#'
#' @returns a list containing a list of the decoded message
#'          if the message is of an unsupported type, a list is returned
#'          containing just the message type. If the type is unrecognised,
#'          the type is listed as -1

parse_message_bits = function(messageBits){

  type = field_unsigned(messageBits[1:6])

  if(type %in% 1:27){
    do.call(
      paste0("parse_type", type),
      args = list(messageBits = messageBits)
    )
  }else{
    warning(paste0("Unrecognised Type: ",type))
    list(type = -1)
  }

}

parse_type1 = function(messageBits){

  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    navigationStatus = field_navigationStatus(messageBits[39:41]),
    rateOfTurn = field_rateOfTurn(messageBits[43:50]),
    speedOverGround = field_unsigned_with_scale(messageBits[51:60], 1),
    positionAccuracy = messageBits[61],
    longitude = field_latlon(messageBits[62:89]),
    latitude = field_latlon(messageBits[90:116]),
    courseOverGround = field_unsigned_with_scale(messageBits[117:128], 1),
    trueHeading = field_unsigned(messageBits[129:137]),
    utcSeconds = field_unsigned(messageBits[138:142]),
    manoeuvreIndicator = c("NA", "No special manoeuvre", "Special manoeuvre")[field_unsigned(messageBits[144:145])],
    raim = messageBits[149],
    radioStatus = field_unsigned(messageBits[150:168])
  )

}

parse_type2 = parse_type1

parse_type3 = parse_type1

parse_type4 = function(messageBits){

  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    year = field_unsigned(messageBits[39:52]),
    month = field_unsigned(messageBits[53:56]),
    day = field_unsigned(messageBits[57:61]),
    hour = field_unsigned(messageBits[62:66]),
    minute = field_unsigned(messageBits[67:72]),
    second = field_unsigned(messageBits[73:78]),
    fixQuality = messageBits[79],
    longitude = field_latlon(messageBits[80:107]),
    latitude = field_latlon(messageBits[108:134]),
    epdf = messageBits[135:138], # TODO
    raim = messageBits[149],
    sotdma =  field_unsigned(messageBits[149:167])
  )

}


parse_type5 = function(messageBits){

  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    aisVersion = field_unsigned(messageBits[39:40]),
    imoNumber = field_unsigned(messageBits[41:70]),
    callSign = field_string(messageBits[71:112]),
    shipName = field_string(messageBits[113:232]),
    shipType = messageBits[233:239], # TODO
    dimensionToBow = field_unsigned(messageBits[241:249]),
    dimensionToStern = field_unsigned(messageBits[250:258]),
    dimensionToPort = field_unsigned(messageBits[259:264]),
    dimensionToStarboard = field_unsigned(messageBits[265:270]),
    positionFixType = messageBits[271:274], # TODO
    etaMonth = field_unsigned(messageBits[275:278]),
    etaDay = field_unsigned(messageBits[279:283]),
    etaHour = field_unsigned(messageBits[284:288]),
    etaMinute = field_unsigned(messageBits[289:294]),
    draught = field_unsigned_with_scale(messageBits[295:302],1),
    destination = field_string(messageBits[303:(length(messageBits)-2)]), # variable to attempt to cope with truncated field
    dte = messageBits[length(messageBits)-1]
  )

}

parse_type6 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type7 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type8 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type9 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type10 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type11 = parse_type4

parse_type12 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type13 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type14 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type15 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type16 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type17 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type18 = function(messageBits){
  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    speedOverGround = field_unsigned_with_scale(messageBits[47:56], 1),
    positionAccuracy = messageBits[57],
    longitude = field_latlon(messageBits[58:85]),
    latitude = field_latlon(messageBits[86:112]),
    courseOverGround = field_unsigned_with_scale(messageBits[113:124],1),
    trueHeading = field_unsigned(messageBits[125:133]),
    utcSeconds = field_unsigned(messageBits[134:139]),
    csUnit = messageBits[142],
    displayFlag = messageBits[143],
    dscFlag = messageBits[144],
    bandFlag = messageBits[145],
    message22Flag = messageBits[146],
    assignedFlag = messageBits[147],
    raim = messageBits[148],
    radioStatus = field_unsigned(149:167)
  )
}

parse_type19 = function(messageBits){
  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    speedOverGround = field_unsigned_with_scale(messageBits[47:56], 1),
    positionAccuracy = messageBits[57],
    longitude = field_latlon(messageBits[58:85]),
    latitude = field_latlon(messageBits[86:112]),
    courseOverGround = field_unsigned_with_scale(messageBits[113:124],1),
    trueHeading = field_unsigned(messageBits[125:133]),
    utcSeconds = field_unsigned(messageBits[134:139]),
    shipName = field_string(messageBits[144:263]),
    shipType = messageBits[264:271], # TODO
    dimensionToBow = field_unsigned(messageBits[272:280]),
    dimensionToStern = field_unsigned(messageBits[281:289]),
    dimensionToPort = field_unsigned(messageBits[290:295]),
    dimensionToStarboard = field_unsigned(messageBits[296:301]),
    positionFixType = messageBits[302:305], # TODO
    raim = messageBits[306],
    dte = messageBits[307],
    assignedFlag = messageBits[308]
  )
}

parse_type20 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type21 = function(messageBits){
  payload = list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    aidToNavigation = field_unsigned(messageBits[39:43]), # TODO
    name = field_string(messageBits[44:163]),
    postionAccuracy = messageBits[164],
    longitude = field_latlon(messageBits[165:192]),
    latitude = field_latlon(messageBits[193:219]),
    dimensionToBow = field_unsigned(messageBits[220:228]),
    dimensionToStern = field_unsigned(messageBits[229:237]),
    dimensionToPort = field_unsigned(messageBits[238:243]),
    dimensionToStarboard = field_unsigned(messageBits[244:289]),
    epdf = messageBits[250:253], # TODO
    utcSeconds = field_unsigned(messageBits[254:259]),
    offPostionIndicator = messageBits[260],
    raim = messageBits[269],
    virtualAidFlag = messageBits[270],
    assignedFlag = messageBits[271]
  )

  if(length(messageBits) > 272){
    payload$nameExtension = field_string(messageBits[273:length(messageBits)])
  }

  payload
}

parse_type22 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type23 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type24 = function(messageBits){

  # There are variations in what fields are included, so initialising them as
  # empty here, then filling them in as they are decoded.
  # This should make joining the data easier later

  payload = list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    shipName = NA_character_,
    shipType = NA,
    vendorID = NA,
    unitModelCode = NA,
    serialNumber = NA,
    callSign = NA_character_,
    mmsiMothership = NA,
    dimensionToBow = NA,
    dimensionToStern = NA,
    dimensionToPort = NA,
    dimensionToStarboard = NA
  )

  # part A
  if(field_unsigned(messageBits[39:40]) == 0){
    payload$shipName = field_string(messageBits[41:160])
  }else{ # Part B

    payload$shipType = messageBits[41:48] # TODO
    payload$vendorID = field_string(messageBits[49:66])
    payload$unitModelCode = field_unsigned(messageBits[67:70])
    payload$serialNumber = field_unsigned(messageBits[71:90])
    payload$callSign = field_string(messageBits[91:132])

    # Content Varies if the ship is an auxiliary craft or not
    # If it is, it contains the mmsi of its main craft "mothership"
    # Otherwise it contains its dimensions
    aux = stringr::str_sub(as.character(payload$mmsi),1,2) == "98"

    if(aux){

      payload$mmsiMothership = field_unsigned(messageBits[133:162])

    }else{

      payload$dimensionToBow = field_unsigned(messageBits[133:141])
      payload$dimensionToStern = field_unsigned(messageBits[142:150])
      payload$dimensionToPort = field_unsigned(messageBits[151:156])
      payload$dimensionToStarboard = field_unsigned(messageBits[157:162])

    }
  }

  payload

}

parse_type25 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))
}

parse_type26 = function(messageBits){
  list(type = field_unsigned(messageBits[1:6]))

  # list(
  #   type = field_unsigned(messageBits[1:6]),
  #   repeatIndicator = field_unsigned(messageBits[7:8]),
  #   mmsi = field_mmsi(messageBits[9:38]),
  #   destinationIndicator = messageBits[39],
  #   binaryDataFlag = messageBits[40],
  #   mmsiDestination = NA_character_,
  #   applicationID = NA,
  #   data = NA,
  #   radioStatus = field_unsigned(messageBits[(length(messageBits)-19):length(messageBits)])
  # )
  #
  # mmsiDestination = field_mmsi(messageBits[41:70])
}

parse_type27 = function(messageBits){
  list(
    type = field_unsigned(messageBits[1:6]),
    repeatIndicator = field_unsigned(messageBits[7:8]),
    mmsi = field_mmsi(messageBits[9:38]),
    positionAccuracy = messageBits[39],
    raim = messageBits[40],
    navigationStatus = field_navigationStatus(messageBits[41:44]),
    longitude = field_latlon(messageBits[45:62]),
    latitude = field_latlon(messageBits[63:79]),
    speedOverGround = field_unsigned(messageBits[80:85]),
    courseOverGround = field_unsigned(messageBits[86:94]),
    gnssPositionStatus = messageBits[95]
  )
}
