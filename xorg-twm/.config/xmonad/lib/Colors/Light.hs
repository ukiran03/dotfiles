module Colors.Current where
import XMonad

colorScheme = "light"

-- Surfaces
colorBgMain, colorBgDim, colorBgInactive, colorBgCompletion :: String
colorBgMain       = "#f2f2f2"
colorBgDim        = "#e0e0e0"
colorBgInactive   = "#c4c4c4"
colorBgCompletion = "#c0deff"

-- Foregrounds & accents
colorFgMain, colorFgDim, colorFgInactive :: String
colorFgMain     = "#000000"
colorFgDim      = "#595959"
colorFgInactive = colorFgMain

colorActive, colorInactive, colorUrgent :: String
colorActive   = "#531ab6" -- magenta-cooler
colorInactive = colorBgInactive
colorUrgent   = colorRed

-- Standard ANSI palette (unique values only)
colorRed, colorGreen, colorYellow :: String
colorRed    = "#a60000"
colorGreen  = "#006800"
colorYellow = "#6f5500"

colorBlue, colorCyan, colorWhite :: String
colorBlue  = "#0031a9"
colorCyan  = "#005e8b"
colorWhite = "#ffffff"

-- Convert "#rrggbb" to "0xrrggbb" for tools like trayer
toHex0x :: String -> String
toHex0x ('#' : rest) = "0x" ++ rest
toHex0x other        = other

colorTrayer :: String
colorTrayer = toHex0x colorBgMain

-- //

-- colorActive :: String = "#531ab6" -- magenta-cooler
-- colorInactive :: String = "#c4c4c4" -- bg-inactive
-- colorFgDim :: String = "#e0e0e0"
-- colorBgDim :: String = "#e0e0e0"

-- colorBlack :: String = "#000000"
-- colorRed :: String = "#a60000"
-- colorGreen :: String = "#006800"
-- colorYellow :: String = "#6f5500"
-- colorBlue :: String = "#0031a9"
-- colorMagenta :: String = "#531ab6" -- magenta-cooler
-- colorCyan :: String = "#005e8b"
-- colorWhite :: String = "#ffffff"

-- colorFgInactive :: String = "#000000" -- fg-inactive
-- colorBgCompletion :: String = "#c0deff"

-- colorDefText :: String = "#000000"
-- colorDefBg :: String = "#f2f2f2"

-- colorTrayer :: String
-- colorTrayer = "0xf2f2f2"
