#' Field Conversions
#'
#' Convert different the bits from a field to a usable format based on type.
#' Most of these are simple conversions: signed or unsigned integers, their
#' scaled versions and strings. However, fields that require extra attention have
#' dedicated functions: mmsi, navigationStatus... which require more explicit
#' handling.
#'
#' @param bits binary bits of field as numeric vector
#' @param scale integer is divided by 10^scale to convert to float
#' @name fields
NULL
#> NULL

#' @rdname fields
field_unsigned = function(bits){

  sum(bits*rev(2^(0:(length(bits)-1))))

}

#' @rdname fields
field_unsigned_with_scale = function(bits, scale){
  field_unsigned(bits)/(10^scale)
}

#' @rdname fields
field_signed = function(bits){

  key = rev(2^(0:(length(bits)-1)))
  key[1] = key[1]*-1
  sum(bits*key)

}

#' @rdname fields
field_signed_with_scale = function(bits, scale){
  field_signed(bits)/(10^scale)
}

#' @rdname fields
field_latlon = function(bits){
  field_signed_with_scale(bits, 4)/60
}

#' @rdname fields
field_string = function(bits){

  charRef =   c(
    "@", "A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U", "V", "W", "X", "Y", "Z",
    "[", "\\","]", "^", "_", " ", "!", '"', "#", "$", "%", "&", "'", "(", ")", "*", "+", ",", "-", ".", "/", "0", "1", "2", "3", "4", "5",
    "6", "7", "8", "9", ":", "<", "=", ">", "?"
  )

  if(length(bits) %% 6 != 0){
    newLength = length(bits)-(length(bits) %% 6)
    bits = bits[1:newLength]
  }

  string = paste0(charRef[apply(matrix(bits, nrow = 6), 2, field_unsigned)+1], collapse = "")

  firstAt = stringr::str_locate(string, "@")[1]

  if(!is.na(firstAt)){
    string = stringr::str_sub(string, 1, firstAt-1)
  }

  stringr::str_trim(string,side = "both")
}

#' @rdname fields
field_mmsi = function(bits){
  # need to pad to 9 digits to retain leading zeros
  stringr::str_pad(field_unsigned(bits), 9, side = "left", pad = "0")

}

#' @rdname fields
field_navigationStatus = function(bits){

  navigationStatusRef = c(
    "Under way using engine", "At anchor", "Not under command", "Restricted manoeuverability",
    "Constrained by her draught", "Moored", "Aground", "Engaged in fishing",
    "Under way sailing", "Reserved", "Reserved", "Power-driven vessel towing astern",
    "Power-driven vessel pushing ahead or towing alongside", "Reserved", "AIS-SART Active", "Undefined"
  )

  navigationStatusRef[field_unsigned(bits)+1]
}

#' @rdname fields
field_rateOfTurn = function(bits){
  val = field_signed_with_scale(bits, 3)
  if(val < 0){
    coeff = -1
  }else{
    coeff = 1
  }

  ((val/4.733)^2)*coeff

}
