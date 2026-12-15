;;;; Heading anchors as GitHub computes them, following github-slugger 2.0.0.

(in-package #:prompt-generator)

;;; The code point ranges that github-slugger 2.0.0's regex.js removes from a lower-cased heading,
;;; as inclusive (start end) pairs in ascending order. The expression is generated from Unicode
;;; 13.0.0; it is copied as data so that the host's Unicode tables do not change the result.

(defparameter *slug-removed-ranges*
  (coerce
   '(#x0 #x1F #x21 #x2C #x2E #x2F #x3A #x40 #x5B #x5E #x60 #x60
    #x7B #xA9 #xAB #xB4 #xB6 #xB9 #xBB #xBF #xD7 #xD7 #xF7 #xF7
    #x2C2 #x2C5 #x2D2 #x2DF #x2E5 #x2EB #x2ED #x2ED #x2EF #x2FF #x375 #x375
    #x378 #x379 #x37E #x37E #x380 #x385 #x387 #x387 #x38B #x38B #x38D #x38D
    #x3A2 #x3A2 #x3F6 #x3F6 #x482 #x482 #x530 #x530 #x557 #x558 #x55A #x55F
    #x589 #x590 #x5BE #x5BE #x5C0 #x5C0 #x5C3 #x5C3 #x5C6 #x5C6 #x5C8 #x5CF
    #x5EB #x5EE #x5F3 #x60F #x61B #x61F #x66A #x66D #x6D4 #x6D4 #x6DD #x6DE
    #x6E9 #x6E9 #x6FD #x6FE #x700 #x70F #x74B #x74C #x7B2 #x7BF #x7F6 #x7F9
    #x7FB #x7FC #x7FE #x7FF #x82E #x83F #x85C #x85F #x86B #x89F #x8B5 #x8B5
    #x8C8 #x8D2 #x8E2 #x8E2 #x964 #x965 #x970 #x970 #x984 #x984 #x98D #x98E
    #x991 #x992 #x9A9 #x9A9 #x9B1 #x9B1 #x9B3 #x9B5 #x9BA #x9BB #x9C5 #x9C6
    #x9C9 #x9CA #x9CF #x9D6 #x9D8 #x9DB #x9DE #x9DE #x9E4 #x9E5 #x9F2 #x9FB
    #x9FD #x9FD #x9FF #xA00 #xA04 #xA04 #xA0B #xA0E #xA11 #xA12 #xA29 #xA29
    #xA31 #xA31 #xA34 #xA34 #xA37 #xA37 #xA3A #xA3B #xA3D #xA3D #xA43 #xA46
    #xA49 #xA4A #xA4E #xA50 #xA52 #xA58 #xA5D #xA5D #xA5F #xA65 #xA76 #xA80
    #xA84 #xA84 #xA8E #xA8E #xA92 #xA92 #xAA9 #xAA9 #xAB1 #xAB1 #xAB4 #xAB4
    #xABA #xABB #xAC6 #xAC6 #xACA #xACA #xACE #xACF #xAD1 #xADF #xAE4 #xAE5
    #xAF0 #xAF8 #xB00 #xB00 #xB04 #xB04 #xB0D #xB0E #xB11 #xB12 #xB29 #xB29
    #xB31 #xB31 #xB34 #xB34 #xB3A #xB3B #xB45 #xB46 #xB49 #xB4A #xB4E #xB54
    #xB58 #xB5B #xB5E #xB5E #xB64 #xB65 #xB70 #xB70 #xB72 #xB81 #xB84 #xB84
    #xB8B #xB8D #xB91 #xB91 #xB96 #xB98 #xB9B #xB9B #xB9D #xB9D #xBA0 #xBA2
    #xBA5 #xBA7 #xBAB #xBAD #xBBA #xBBD #xBC3 #xBC5 #xBC9 #xBC9 #xBCE #xBCF
    #xBD1 #xBD6 #xBD8 #xBE5 #xBF0 #xBFF #xC0D #xC0D #xC11 #xC11 #xC29 #xC29
    #xC3A #xC3C #xC45 #xC45 #xC49 #xC49 #xC4E #xC54 #xC57 #xC57 #xC5B #xC5F
    #xC64 #xC65 #xC70 #xC7F #xC84 #xC84 #xC8D #xC8D #xC91 #xC91 #xCA9 #xCA9
    #xCB4 #xCB4 #xCBA #xCBB #xCC5 #xCC5 #xCC9 #xCC9 #xCCE #xCD4 #xCD7 #xCDD
    #xCDF #xCDF #xCE4 #xCE5 #xCF0 #xCF0 #xCF3 #xCFF #xD0D #xD0D #xD11 #xD11
    #xD45 #xD45 #xD49 #xD49 #xD4F #xD53 #xD58 #xD5E #xD64 #xD65 #xD70 #xD79
    #xD80 #xD80 #xD84 #xD84 #xD97 #xD99 #xDB2 #xDB2 #xDBC #xDBC #xDBE #xDBF
    #xDC7 #xDC9 #xDCB #xDCE #xDD5 #xDD5 #xDD7 #xDD7 #xDE0 #xDE5 #xDF0 #xDF1
    #xDF4 #xE00 #xE3B #xE3F #xE4F #xE4F #xE5A #xE80 #xE83 #xE83 #xE85 #xE85
    #xE8B #xE8B #xEA4 #xEA4 #xEA6 #xEA6 #xEBE #xEBF #xEC5 #xEC5 #xEC7 #xEC7
    #xECE #xECF #xEDA #xEDB #xEE0 #xEFF #xF01 #xF17 #xF1A #xF1F #xF2A #xF34
    #xF36 #xF36 #xF38 #xF38 #xF3A #xF3D #xF48 #xF48 #xF6D #xF70 #xF85 #xF85
    #xF98 #xF98 #xFBD #xFC5 #xFC7 #xFFF #x104A #x104F #x109E #x109F #x10C6 #x10C6
    #x10C8 #x10CC #x10CE #x10CF #x10FB #x10FB #x1249 #x1249 #x124E #x124F #x1257 #x1257
    #x1259 #x1259 #x125E #x125F #x1289 #x1289 #x128E #x128F #x12B1 #x12B1 #x12B6 #x12B7
    #x12BF #x12BF #x12C1 #x12C1 #x12C6 #x12C7 #x12D7 #x12D7 #x1311 #x1311 #x1316 #x1317
    #x135B #x135C #x1360 #x137F #x1390 #x139F #x13F6 #x13F7 #x13FE #x1400 #x166D #x166E
    #x1680 #x1680 #x169B #x169F #x16EB #x16ED #x16F9 #x16FF #x170D #x170D #x1715 #x171F
    #x1735 #x173F #x1754 #x175F #x176D #x176D #x1771 #x1771 #x1774 #x177F #x17D4 #x17D6
    #x17D8 #x17DB #x17DE #x17DF #x17EA #x180A #x180E #x180F #x181A #x181F #x1879 #x187F
    #x18AB #x18AF #x18F6 #x18FF #x191F #x191F #x192C #x192F #x193C #x1945 #x196E #x196F
    #x1975 #x197F #x19AC #x19AF #x19CA #x19CF #x19DA #x19FF #x1A1C #x1A1F #x1A5F #x1A5F
    #x1A7D #x1A7E #x1A8A #x1A8F #x1A9A #x1AA6 #x1AA8 #x1AAF #x1AC1 #x1AFF #x1B4C #x1B4F
    #x1B5A #x1B6A #x1B74 #x1B7F #x1BF4 #x1BFF #x1C38 #x1C3F #x1C4A #x1C4C #x1C7E #x1C7F
    #x1C89 #x1C8F #x1CBB #x1CBC #x1CC0 #x1CCF #x1CD3 #x1CD3 #x1CFB #x1CFF #x1DFA #x1DFA
    #x1F16 #x1F17 #x1F1E #x1F1F #x1F46 #x1F47 #x1F4E #x1F4F #x1F58 #x1F58 #x1F5A #x1F5A
    #x1F5C #x1F5C #x1F5E #x1F5E #x1F7E #x1F7F #x1FB5 #x1FB5 #x1FBD #x1FBD #x1FBF #x1FC1
    #x1FC5 #x1FC5 #x1FCD #x1FCF #x1FD4 #x1FD5 #x1FDC #x1FDF #x1FED #x1FF1 #x1FF5 #x1FF5
    #x1FFD #x203E #x2041 #x2053 #x2055 #x2070 #x2072 #x207E #x2080 #x208F #x209D #x20CF
    #x20F1 #x2101 #x2103 #x2106 #x2108 #x2109 #x2114 #x2114 #x2116 #x2118 #x211E #x2123
    #x2125 #x2125 #x2127 #x2127 #x2129 #x2129 #x212E #x212E #x213A #x213B #x2140 #x2144
    #x214A #x214D #x214F #x215F #x2189 #x24B5 #x24EA #x2BFF #x2C2F #x2C2F #x2C5F #x2C5F
    #x2CE5 #x2CEA #x2CF4 #x2CFF #x2D26 #x2D26 #x2D28 #x2D2C #x2D2E #x2D2F #x2D68 #x2D6E
    #x2D70 #x2D7E #x2D97 #x2D9F #x2DA7 #x2DA7 #x2DAF #x2DAF #x2DB7 #x2DB7 #x2DBF #x2DBF
    #x2DC7 #x2DC7 #x2DCF #x2DCF #x2DD7 #x2DD7 #x2DDF #x2DDF #x2E00 #x2E2E #x2E30 #x3004
    #x3008 #x3020 #x3030 #x3030 #x3036 #x3037 #x303D #x3040 #x3097 #x3098 #x309B #x309C
    #x30A0 #x30A0 #x30FB #x30FB #x3100 #x3104 #x3130 #x3130 #x318F #x319F #x31C0 #x31EF
    #x3200 #x33FF #x4DC0 #x4DFF #x9FFD #x9FFF #xA48D #xA4CF #xA4FE #xA4FF #xA60D #xA60F
    #xA62C #xA63F #xA673 #xA673 #xA67E #xA67E #xA6F2 #xA716 #xA720 #xA721 #xA789 #xA78A
    #xA7C0 #xA7C1 #xA7CB #xA7F4 #xA828 #xA82B #xA82D #xA83F #xA874 #xA87F #xA8C6 #xA8CF
    #xA8DA #xA8DF #xA8F8 #xA8FA #xA8FC #xA8FC #xA92E #xA92F #xA954 #xA95F #xA97D #xA97F
    #xA9C1 #xA9CE #xA9DA #xA9DF #xA9FF #xA9FF #xAA37 #xAA3F #xAA4E #xAA4F #xAA5A #xAA5F
    #xAA77 #xAA79 #xAAC3 #xAADA #xAADE #xAADF #xAAF0 #xAAF1 #xAAF7 #xAB00 #xAB07 #xAB08
    #xAB0F #xAB10 #xAB17 #xAB1F #xAB27 #xAB27 #xAB2F #xAB2F #xAB5B #xAB5B #xAB6A #xAB6F
    #xABEB #xABEB #xABEE #xABEF #xABFA #xABFF #xD7A4 #xD7AF #xD7C7 #xD7CA #xD7FC #xD7FF
    #xE000 #xF8FF #xFA6E #xFA6F #xFADA #xFAFF #xFB07 #xFB12 #xFB18 #xFB1C #xFB29 #xFB29
    #xFB37 #xFB37 #xFB3D #xFB3D #xFB3F #xFB3F #xFB42 #xFB42 #xFB45 #xFB45 #xFBB2 #xFBD2
    #xFD3E #xFD4F #xFD90 #xFD91 #xFDC8 #xFDEF #xFDFC #xFDFF #xFE10 #xFE1F #xFE30 #xFE32
    #xFE35 #xFE4C #xFE50 #xFE6F #xFE75 #xFE75 #xFEFD #xFF0F #xFF1A #xFF20 #xFF3B #xFF3E
    #xFF40 #xFF40 #xFF5B #xFF65 #xFFBF #xFFC1 #xFFC8 #xFFC9 #xFFD0 #xFFD1 #xFFD8 #xFFD9
    #xFFDD #xFFFF #x1000C #x1000C #x10027 #x10027 #x1003B #x1003B #x1003E #x1003E #x1004E #x1004F
    #x1005E #x1007F #x100FB #x1013F #x10175 #x101FC #x101FE #x1027F #x1029D #x1029F #x102D1 #x102DF
    #x102E1 #x102FF #x10320 #x1032C #x1034B #x1034F #x1037B #x1037F #x1039E #x1039F #x103C4 #x103C7
    #x103D0 #x103D0 #x103D6 #x103FF #x1049E #x1049F #x104AA #x104AF #x104D4 #x104D7 #x104FC #x104FF
    #x10528 #x1052F #x10564 #x105FF #x10737 #x1073F #x10756 #x1075F #x10768 #x107FF #x10806 #x10807
    #x10809 #x10809 #x10836 #x10836 #x10839 #x1083B #x1083D #x1083E #x10856 #x1085F #x10877 #x1087F
    #x1089F #x108DF #x108F3 #x108F3 #x108F6 #x108FF #x10916 #x1091F #x1093A #x1097F #x109B8 #x109BD
    #x109C0 #x109FF #x10A04 #x10A04 #x10A07 #x10A0B #x10A14 #x10A14 #x10A18 #x10A18 #x10A36 #x10A37
    #x10A3B #x10A3E #x10A40 #x10A5F #x10A7D #x10A7F #x10A9D #x10ABF #x10AC8 #x10AC8 #x10AE7 #x10AFF
    #x10B36 #x10B3F #x10B56 #x10B5F #x10B73 #x10B7F #x10B92 #x10BFF #x10C49 #x10C7F #x10CB3 #x10CBF
    #x10CF3 #x10CFF #x10D28 #x10D2F #x10D3A #x10E7F #x10EAA #x10EAA #x10EAD #x10EAF #x10EB2 #x10EFF
    #x10F1D #x10F26 #x10F28 #x10F2F #x10F51 #x10FAF #x10FC5 #x10FDF #x10FF7 #x10FFF #x11047 #x11065
    #x11070 #x1107E #x110BB #x110CF #x110E9 #x110EF #x110FA #x110FF #x11135 #x11135 #x11140 #x11143
    #x11148 #x1114F #x11174 #x11175 #x11177 #x1117F #x111C5 #x111C8 #x111CD #x111CD #x111DB #x111DB
    #x111DD #x111FF #x11212 #x11212 #x11238 #x1123D #x1123F #x1127F #x11287 #x11287 #x11289 #x11289
    #x1128E #x1128E #x1129E #x1129E #x112A9 #x112AF #x112EB #x112EF #x112FA #x112FF #x11304 #x11304
    #x1130D #x1130E #x11311 #x11312 #x11329 #x11329 #x11331 #x11331 #x11334 #x11334 #x1133A #x1133A
    #x11345 #x11346 #x11349 #x1134A #x1134E #x1134F #x11351 #x11356 #x11358 #x1135C #x11364 #x11365
    #x1136D #x1136F #x11375 #x113FF #x1144B #x1144F #x1145A #x1145D #x11462 #x1147F #x114C6 #x114C6
    #x114C8 #x114CF #x114DA #x1157F #x115B6 #x115B7 #x115C1 #x115D7 #x115DE #x115FF #x11641 #x11643
    #x11645 #x1164F #x1165A #x1167F #x116B9 #x116BF #x116CA #x116FF #x1171B #x1171C #x1172C #x1172F
    #x1173A #x117FF #x1183B #x1189F #x118EA #x118FE #x11907 #x11908 #x1190A #x1190B #x11914 #x11914
    #x11917 #x11917 #x11936 #x11936 #x11939 #x1193A #x11944 #x1194F #x1195A #x1199F #x119A8 #x119A9
    #x119D8 #x119D9 #x119E2 #x119E2 #x119E5 #x119FF #x11A3F #x11A46 #x11A48 #x11A4F #x11A9A #x11A9C
    #x11A9E #x11ABF #x11AF9 #x11BFF #x11C09 #x11C09 #x11C37 #x11C37 #x11C41 #x11C4F #x11C5A #x11C71
    #x11C90 #x11C91 #x11CA8 #x11CA8 #x11CB7 #x11CFF #x11D07 #x11D07 #x11D0A #x11D0A #x11D37 #x11D39
    #x11D3B #x11D3B #x11D3E #x11D3E #x11D48 #x11D4F #x11D5A #x11D5F #x11D66 #x11D66 #x11D69 #x11D69
    #x11D8F #x11D8F #x11D92 #x11D92 #x11D99 #x11D9F #x11DAA #x11EDF #x11EF7 #x11FAF #x11FB1 #x11FFF
    #x1239A #x123FF #x1246F #x1247F #x12544 #x12FFF #x1342F #x143FF #x14647 #x167FF #x16A39 #x16A3F
    #x16A5F #x16A5F #x16A6A #x16ACF #x16AEE #x16AEF #x16AF5 #x16AFF #x16B37 #x16B3F #x16B44 #x16B4F
    #x16B5A #x16B62 #x16B78 #x16B7C #x16B90 #x16E3F #x16E80 #x16EFF #x16F4B #x16F4E #x16F88 #x16F8E
    #x16FA0 #x16FDF #x16FE2 #x16FE2 #x16FE5 #x16FEF #x16FF2 #x16FFF #x187F8 #x187FF #x18CD6 #x18CFF
    #x18D09 #x1AFFF #x1B11F #x1B14F #x1B153 #x1B163 #x1B168 #x1B16F #x1B2FC #x1BBFF #x1BC6B #x1BC6F
    #x1BC7D #x1BC7F #x1BC89 #x1BC8F #x1BC9A #x1BC9C #x1BC9F #x1D164 #x1D16A #x1D16C #x1D173 #x1D17A
    #x1D183 #x1D184 #x1D18C #x1D1A9 #x1D1AE #x1D241 #x1D245 #x1D3FF #x1D455 #x1D455 #x1D49D #x1D49D
    #x1D4A0 #x1D4A1 #x1D4A3 #x1D4A4 #x1D4A7 #x1D4A8 #x1D4AD #x1D4AD #x1D4BA #x1D4BA #x1D4BC #x1D4BC
    #x1D4C4 #x1D4C4 #x1D506 #x1D506 #x1D50B #x1D50C #x1D515 #x1D515 #x1D51D #x1D51D #x1D53A #x1D53A
    #x1D53F #x1D53F #x1D545 #x1D545 #x1D547 #x1D549 #x1D551 #x1D551 #x1D6A6 #x1D6A7 #x1D6C1 #x1D6C1
    #x1D6DB #x1D6DB #x1D6FB #x1D6FB #x1D715 #x1D715 #x1D735 #x1D735 #x1D74F #x1D74F #x1D76F #x1D76F
    #x1D789 #x1D789 #x1D7A9 #x1D7A9 #x1D7C3 #x1D7C3 #x1D7CC #x1D7CD #x1D800 #x1D9FF #x1DA37 #x1DA3A
    #x1DA6D #x1DA74 #x1DA76 #x1DA83 #x1DA85 #x1DA9A #x1DAA0 #x1DAA0 #x1DAB0 #x1DFFF #x1E007 #x1E007
    #x1E019 #x1E01A #x1E022 #x1E022 #x1E025 #x1E025 #x1E02B #x1E0FF #x1E12D #x1E12F #x1E13E #x1E13F
    #x1E14A #x1E14D #x1E14F #x1E2BF #x1E2FA #x1E7FF #x1E8C5 #x1E8CF #x1E8D7 #x1E8FF #x1E94C #x1E94F
    #x1E95A #x1EDFF #x1EE04 #x1EE04 #x1EE20 #x1EE20 #x1EE23 #x1EE23 #x1EE25 #x1EE26 #x1EE28 #x1EE28
    #x1EE33 #x1EE33 #x1EE38 #x1EE38 #x1EE3A #x1EE3A #x1EE3C #x1EE41 #x1EE43 #x1EE46 #x1EE48 #x1EE48
    #x1EE4A #x1EE4A #x1EE4C #x1EE4C #x1EE50 #x1EE50 #x1EE53 #x1EE53 #x1EE55 #x1EE56 #x1EE58 #x1EE58
    #x1EE5A #x1EE5A #x1EE5C #x1EE5C #x1EE5E #x1EE5E #x1EE60 #x1EE60 #x1EE63 #x1EE63 #x1EE65 #x1EE66
    #x1EE6B #x1EE6B #x1EE73 #x1EE73 #x1EE78 #x1EE78 #x1EE7D #x1EE7D #x1EE7F #x1EE7F #x1EE8A #x1EE8A
    #x1EE9C #x1EEA0 #x1EEA4 #x1EEA4 #x1EEAA #x1EEAA #x1EEBC #x1F12F #x1F14A #x1F14F #x1F16A #x1F16F
    #x1F18A #x1FBEF #x1FBFA #x1FFFF #x2A6DE #x2A6FF #x2B735 #x2B73F #x2B81E #x2B81F #x2CEA2 #x2CEAF
    #x2EBE1 #x2F7FF #x2FA1E #x2FFFF #x3134B #xE00FF #xE01F0 #x10FFFF)
   '(simple-array fixnum (*))))

(defun slug-removed-p (char)
  (let ((code (char-code char)) (low 0) (high (floor (length *slug-removed-ranges*) 2)))
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (cond ((< code (aref *slug-removed-ranges* (* 2 middle))) (setf high middle))
                     ((> code (aref *slug-removed-ranges* (1+ (* 2 middle)))) (setf low (1+ middle)))
                     (t (return-from slug-removed-p t)))))
    nil))

(defparameter *newer-lowercase* '((#xA7CB . #x0264) (#xA7DC . #x019B))
  "Letters of Unicode 16 that JavaScript lower-cases to letters github-slugger keeps, where the
host's Unicode tables predate them. Other newer letters and their lower case are both removed.")

(defun javascript-lowercase (text)
  (sb-unicode:lowercase
   (map 'string (lambda (char)
                  (let ((entry (assoc (char-code char) *newer-lowercase*)))
                    (if entry (code-char (cdr entry)) char)))
        text)))

(defun heading-slug (title)
  "TITLE as github-slugger's slug function writes it: lower-cased as JavaScript's toLowerCase does,
without the removed code points, and with each space replaced by -."
  (with-output-to-string (out)
    (loop for char across (javascript-lowercase title)
          do (cond ((char= char #\Space) (write-char #\- out))
                   ((slug-removed-p char))
                   (t (write-char char out))))))

(defun heading-anchors (titles)
  "The anchor of each heading in TITLES, in document order, numbering repeats as github-slugger
does: a taken anchor gets -1, -2, and so on, skipping every anchor already taken."
  (let ((occurrences (make-hash-table :test #'equal)))
    (loop for title in titles
          collect (let* ((base (heading-slug title)) (result base))
                    (loop while (nth-value 1 (gethash result occurrences))
                          do (setf result (format nil "~A-~D" base (incf (gethash base occurrences)))))
                    (setf (gethash result occurrences) 0)
                    result))))

(defun document-heading-titles (document)
  "The text of every heading DOCUMENT renders, the title first, in output order."
  (let ((titles (let ((title (document-option document :title))) (and title (list title)))))
    (walk-sections (lambda (section) (push (section-title section) titles))
                   (document-sections document))
    (nreverse titles)))

(defun section-anchor (document section)
  "The anchor of SECTION, one of DOCUMENT's sections."
  (let ((sections '()))
    (walk-sections (lambda (each) (push each sections)) (document-sections document))
    (let ((position (position section (nreverse sections)))
          (offset (if (document-option document :title) 1 0)))
      (nth (+ position offset) (heading-anchors (document-heading-titles document))))))

(defparameter *markup-characters* "`*_[]<>"
  "Characters GitHub may read as Markdown markup in a heading before it computes the anchor.")

(defun section-link-problem (title)
  "Why a link cannot address a section titled TITLE, or NIL."
  (cond ((find-if (lambda (char) (find char *markup-characters*)) title)
         "its title has Markdown markup characters")
        ((or (find (char title 0) '(#\Space #\Tab)) (find (char title (1- (length title))) '(#\Space #\Tab)))
         "its title starts or ends with whitespace")))
