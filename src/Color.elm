module Color exposing (..)

import Element exposing (..)


blue =
    rgb255 0x72 0x9F 0xCF



-- #729FCF


darkCharcoal =
    rgb255 0x2E 0x34 0x36



-- #2E3436


lightBlue =
    rgb255 0xC5 0xE8 0xF7



-- #C5E8F7


lightGrey =
    rgb255 0xE0 0xE0 0xE0



-- #E0E0E0


white =
    rgb255 0xFF 0xFF 0xFF



-- #FFFFFF


sboard =
    rgb255 0x2E 0x7B 0x35



-- #2E7B35


yellow =
    rgb255 0xF0 0xE1 0x10



-- #f0e110


black =
    rgb255 0x00 0x00 0x00



-- #000000

fieldGreen : Color
fieldGreen = rgb255 34 139 34

-- #228B22

endzoneColor : Color
endzoneColor = rgb255 0 100 0

-- #006400

{-
   color =
       { blue = rgb255 0x72 0x9F 0xCF -- #729FCF
       , darkCharcoal = rgb255 0x2E 0x34 0x36 -- #2E3436
       , lightBlue = rgb255 0xC5 0xE8 0xF7 -- #C5E8F7
       , lightGrey = rgb255 0xE0 0xE0 0xE0 -- #E0E0E0
       , white = rgb255 0xFF 0xFF 0xFF -- #FFFFFF
       , sboard = rgb255 0x2E 0x7B 0x35 -- #2E7B35
       , yellow = rgb255 0xF0 0xE1 0x10 -- #f0e110
       , black = rgb255 0x00 0x00 0x00 -- #000000
       }

       -- Colors
fieldGreen : Color
fieldGreen = rgb255 34 139 34

endzoneColor : Color
endzoneColor = rgb255 0 100 0

white : Color
white = rgb255 255 255 255

-- Dimensions
fieldWidth : Int
fieldWidth = 360

fieldHeight : Int
fieldHeight = 160
-}
