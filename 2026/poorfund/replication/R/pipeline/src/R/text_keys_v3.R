# FIX 8: ICU transliteration is independent of LC_CTYPE and the operating-system iconv.
# Record stringi/ICU versions with the release session; preserve NA rather than inventing names.
ascii_v3<-function(x) stringi::stri_trans_general(enc2utf8(as.character(x)), 'Any-Latin; Latin-ASCII')
