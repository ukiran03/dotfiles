module Colors.Current where
import XMonad

colorScheme = "dark"

-- Surfaces (City Lights / dark)
colorBgMain, colorBgDim, colorBgInactive, colorBgCompletion :: String
colorBgMain       = "#0d0e1c"
colorBgDim        = "#3b3b3f"
colorBgInactive   = "#171d23" -- City Lights base
colorBgCompletion = "#483d8a"

-- Foregrounds & accents
colorFgMain, colorFgDim, colorFgInactive :: String
colorFgMain     = "#ffffff"
colorFgDim      = "#718ca1" -- City Lights muted slate (higher contrast than #3c4449)
colorFgInactive = "#d0d0d0"

colorActive, colorInactive, colorUrgent :: String
colorActive   = "#2fafff"
colorInactive = colorBgInactive
colorUrgent   = colorRed

-- Standard ANSI palette (unique values only)
colorRed, colorGreen, colorYellow :: String
colorRed    = "#ff5f59"
colorGreen  = "#8bd49c" -- City Lights green
colorYellow = "#ebbf83" -- City Lights yellow

colorBlue, colorMagenta, colorCyan :: String
colorBlue = "#2fafff"
colorMagenta = "#b62d65" -- City Lights magenta
colorCyan    = "#00fcfc"
colorWhite = "#000000"

-- Convert "#rrggbb" to "0xrrggbb" for tools like trayer
toHex0x :: String -> String
toHex0x ('#' : rest) = "0x" ++ rest
toHex0x other        = other

colorTrayer :: String
colorTrayer = toHex0x colorBgMain

-- //

-- colorActive :: String = "#2fafff"
-- colorInactive :: String = "#171D23"
-- colorFgDim :: String = "#3c4449"
-- colorBgDim :: String = "#3b3b3f"

-- colorBlack :: String = "#FFFFFF"
-- colorRed :: String = "#ff5f59"
-- colorGreen :: String = ""
-- colorYellow :: String = "#ebbf83"
-- colorBlue :: String = "#2fafff"
-- colorMagenta :: String = ""
-- colorCyan :: String = "#00fcfc"
-- colorWhite :: String = "#000000"

-- colorFgInactive :: String = "#d0d0d0"
-- colorBgCompletion :: String = "#483d8a"

-- colorText :: String = "#ffffff"

-- colorTrayer :: String
-- colorTrayer = "0x0d0e1c"
