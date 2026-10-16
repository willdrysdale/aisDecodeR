read_ais = function(path){
  read.csv(path, header = FALSE) |>
    setNames(c("date", "totalFragments", "fragmentID", "multiSequenceID", "radioChannel", "payload", "fillBits")) |>
    tidyr::separate_wider_delim(cols = "date", names = c("date", "nmeaString"), delim = " ") |>
    tidyr::separate_wider_delim(cols = "fillBits", names = c("fillBits", "checkSum"), delim = "*") |>
    dplyr::mutate(fillBits = as.numeric(fillBits)) |>
    dplyr::rowwise() |>
    dplyr::mutate(messageBits = list(payload_to_bits(payload, fillBits)))
}

ais_text_lookup = function(){

  c(
    "@", "A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U", "V", "W", "X", "Y", "Z",
    "[", "\\","]", "^", "_", " ", "!", '"', "#", "$", "%", "&", "'", "(", ")", "*", "+", ",", "-", ".", "/", "0", "1", "2", "3", "4", "5",
    "6", "7", "8", "9", ":", "<", "=", ">", "?"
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

parse_message_bits = function(messageBits){

  type = parse_unsigned(messageBits[1:6])

  if(type %in% 1:27){
    do.call(
      paste0("parse_type", ),
      args = list(messageBits = messageBits)
    )
  }else{
    warning(paste0("Uncrecognised Type: ",type))
    list(type = -1)
  }

}

parse_unsigned = function(bits){

  sum(bits*rev(2^(0:(length(bits)-1))))

}

parse_signed = function(bits){

  key = rev(2^(0:(length(bits)-1)))
  key[1] = key[1]*-1
  sum(bits*key)

}

parse_signed_with_scale = function(bits, scale){
  parse_signed(bits)/(10^scale)
}

parse_unsigned_with_scale = function(bits, scale){
  parse_unsigned(bits)/(10^scale)
}


parse_latlon = function(bits){
  parse_signed_with_scale(bits, 4)/60
}

parse_string = function(bits){
  string = paste0(ais_text_lookup()[apply(matrix(bits, nrow = 6), 2, parse_unsigned)+1], collapse = "")

  firstAt = stringr::str_locate(string, "@")[1]

  if(!is.na(firstAt)){
    string = stringr::str_sub(string, 1, firstAt-1)
  }

  stringr::str_trim(string,side = "both")
}


parse_type1 = function(messageBits){

  list(
    type = parse_unsigned(messageBits[1:6]),
    repeatIndicator = parse_unsigned(messageBits[7:8]),
    mmsi = parse_unsigned(messageBits[9:38]),
    status = messageBits[39:41],
    rateOfTurn = parse_signed_with_scale(messageBits[43:50], 3),
    speedOverGround = parse_unsigned_with_scale(messageBits[51:60], 1),
    positionAccuracy = messageBits[61],
    longitude = parse_latlon(messageBits[62:89]),
    latitude = parse_latlon(messageBits[90:116]),
    courseOverGround = parse_unsigned_with_scale(messageBits[117:128], 1),
    trueHeading = parse_unsigned(messageBits[129:137]),
    timeStamp = parse_unsigned(messageBits[138:142]),
    maneuverIndicator = bits[144:145],
    raim = bits[149],
    radioStatus = parse_unsigned(messageBits[150:168])
  )

}

parse_type2 = parse_type1

parse_type3 = parse_type1

parse_type4 = function(messageBits){

  list(
    type = parse_unsigned(messageBits[1:6]),
    repeatIndicator = parse_numeric(messageBits[7:8]),
    mmsi = parse_unsigned(messageBits[9:38]),
    year = parse_unsigned(messageBits[39:52]),
    month = parse_unsigned(messageBits[53:56]),
    day = parse_unsigned(messageBits[57:61]),
    hour = parse_unsigned(messageBits[62:66]),
    minute = parse_unsigned(messageBits[67:72]),
    second = parse_unsigned(messageBits[73:78]),
    fixQuality = messageBits[79],
    longitude = parse_latlon(messageBits[80:107]),
    latitude = parse_latlon(messageBits[108:134]),
    epdf = messageBits[135:136],
    raim = messageBits[149],
    sotdma =  parse_unsigned(messageBits[149:167])
  )

}


parse_type5 = function(messageBits){

  list(
    type = parse_unsigned(messageBits[1:6]),
    repeatIndicator = parse_numeric(messageBits[7:8]),
    mmsi = parse_unsigned(messageBits[9:38]),
    aisVersion = parse_unsigned(messageBits[39:40]),
    imoNumber = parse_unsigned(messageBits[41:70]),
    callSign = parse_string(messageBits[71:112]),
    vesselName = parse_string(messageBits[113:232]),
    shipType = messageBits[233:239],
    dimensionToBow = parse_unsigned(messageBits[241:249]),
    dimensionToStern = parse_unsigned(messageBits[250:258]),
    dimensionToPort = parse_unsigned(messageBits[259:264]),
    dimensionToStarboard = parse_unsigned(messageBits[265:270]),
    positionFixType = messageBits[271:274],
    etaMonth = parse_unsigned(messageBits[275:278]),
    etaDay = parse_unsigned(messageBits[279:283]),
    etaHour = parse_unsigned(messageBits[284:288]),
    etaMinute = parse_unsigned(messageBits[289:294]),
    draught = parse_unsigned_with_scale(messageBits[295:302],1),
    destination = parse_string(messageBits[303:(length(messageBits)-2)]), # variable to attempt to cope with truncated field
    dte = messageBits[length(messageBits)-1]
  )

}

parse_type6 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type7 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type8 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type9 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type10 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type11 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type12 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type13 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type14 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type15 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type16 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type17 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type18 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type19 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type20 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}
parse_type21 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type22 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type23 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type24 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type25 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type26 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}

parse_type27 = function(messageBits){
  list(type = parse_unsigned(messageBits[1:6]))
}
