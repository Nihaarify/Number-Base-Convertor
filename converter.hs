import qualified Graphics.UI.Threepenny as UI
import Graphics.UI.Threepenny.Core
import Numeric (showHex, showOct, showIntAtBase)
import Data.Char (intToDigit, isHexDigit, isOctDigit, isDigit, digitToInt)

-- Conversion Logic
parseNumber :: String -> String -> Maybe Int
parseNumber base input
  | null input = Nothing
  | base == "Decimal"     = if all isDigit input
                            then Just (read input)
                            else Nothing
  | base == "Binary"      = if all (`elem` "01") input
                            then Just (readBase 2 input)
                            else Nothing
  | base == "Octal"       = if all isOctDigit input
                            then Just (readBase 8 input)
                            else Nothing
  | base == "Hexadecimal" = if all isHexDigit input
                            then Just (readBase 16 input)
                            else Nothing
  | otherwise = Nothing

readBase :: Int -> String -> Int
readBase base = foldl (\acc c -> acc * base + digitToInt c) 0

convertAll :: Int -> [(String, String)]
convertAll n =
  [ ("Binary",      showIntAtBase 2 intToDigit n "")
  , ("Octal",       showOct n "")
  , ("Decimal",     show n)
  , ("Hexadecimal", showHex n "")
  ]

-- Main
main :: IO ()
main = startGUI defaultConfig { jsPort = Just 8023 } setup

-- CSS Styles
pageCSS :: String
pageCSS = unlines
  [ "* { margin: 0; padding: 0; box-sizing: border-box; }"
  , "body {"
  , "  min-height: 100vh;"
  , "  background: linear-gradient(135deg, #0f0c29, #302b63, #24243e);"
  , "  font-family: 'Segoe UI', sans-serif;"
  , "  display: flex;"
  , "  justify-content: center;"
  , "  align-items: center;"
  , "  overflow-x: hidden;"
  , "}"
  , ".container {"
  , "  background: rgba(255,255,255,0.08);"
  , "  backdrop-filter: blur(20px);"
  , "  -webkit-backdrop-filter: blur(20px);"
  , "  border: 1px solid rgba(255,255,255,0.18);"
  , "  border-radius: 24px;"
  , "  padding: 48px 40px;"
  , "  width: 520px;"
  , "  box-shadow: 0 8px 32px rgba(0,0,0,0.4);"
  , "  animation: fadeIn 0.8s ease;"
  , "}"
  , "@keyframes fadeIn {"
  , "  from { opacity: 0; transform: translateY(30px); }"
  , "  to   { opacity: 1; transform: translateY(0); }"
  , "}"
  , "@keyframes slideIn {"
  , "  from { opacity: 0; transform: translateX(-20px); }"
  , "  to   { opacity: 1; transform: translateX(0); }"
  , "}"
  , "@keyframes pulse {"
  , "  0%   { box-shadow: 0 0 0 0 rgba(130,80,255,0.6); }"
  , "  70%  { box-shadow: 0 0 0 12px rgba(130,80,255,0); }"
  , "  100% { box-shadow: 0 0 0 0 rgba(130,80,255,0); }"
  , "}"
  , "@keyframes shimmer {"
  , "  0%   { background-position: -200% center; }"
  , "  100% { background-position: 200% center; }"
  , "}"
  , "h1 {"
  , "  text-align: center;"
  , "  font-size: 2rem;"
  , "  font-weight: 700;"
  , "  background: linear-gradient(90deg, #a78bfa, #60a5fa, #f472b6, #a78bfa);"
  , "  background-size: 200% auto;"
  , "  -webkit-background-clip: text;"
  , "  -webkit-text-fill-color: transparent;"
  , "  animation: shimmer 3s linear infinite;"
  , "  margin-bottom: 8px;"
  , "}"
  , ".subtitle {"
  , "  text-align: center;"
  , "  color: rgba(255,255,255,0.45);"
  , "  font-size: 0.9rem;"
  , "  margin-bottom: 36px;"
  , "  letter-spacing: 1px;"
  , "}"
  , "label {"
  , "  display: block;"
  , "  color: rgba(255,255,255,0.7);"
  , "  font-size: 0.82rem;"
  , "  letter-spacing: 1.5px;"
  , "  text-transform: uppercase;"
  , "  margin-bottom: 8px;"
  , "  margin-top: 20px;"
  , "}"
  , "input, select {"
  , "  width: 100%;"
  , "  padding: 14px 18px;"
  , "  background: rgba(255,255,255,0.07);"
  , "  border: 1px solid rgba(255,255,255,0.2);"
  , "  border-radius: 12px;"
  , "  color: #fff;"
  , "  font-size: 1.05rem;"
  , "  outline: none;"
  , "  transition: all 0.3s ease;"
  , "}"
  , "input:focus, select:focus {"
  , "  border-color: #a78bfa;"
  , "  background: rgba(167,139,250,0.1);"
  , "  box-shadow: 0 0 16px rgba(167,139,250,0.3);"
  , "}"
  , "select option { background: #302b63; color: #fff; }"
  , "#convertBtn {"
  , "  width: 100%;"
  , "  margin-top: 28px;"
  , "  padding: 15px;"
  , "  border: none;"
  , "  border-radius: 14px;"
  , "  background: linear-gradient(135deg, #7c3aed, #2563eb);"
  , "  color: #fff;"
  , "  font-size: 1.1rem;"
  , "  font-weight: 600;"
  , "  letter-spacing: 1px;"
  , "  cursor: pointer;"
  , "  transition: transform 0.2s, box-shadow 0.2s;"
  , "  animation: pulse 2s infinite;"
  , "}"
  , "#convertBtn:hover {"
  , "  transform: translateY(-2px);"
  , "  box-shadow: 0 8px 25px rgba(124,58,237,0.5);"
  , "}"
  , "#convertBtn:active { transform: scale(0.97); }"
  , ".results-grid {"
  , "  display: grid;"
  , "  grid-template-columns: 1fr 1fr;"
  , "  gap: 14px;"
  , "  margin-top: 28px;"
  , "}"
  , ".result-card {"
  , "  background: rgba(255,255,255,0.06);"
  , "  border: 1px solid rgba(255,255,255,0.12);"
  , "  border-radius: 14px;"
  , "  padding: 16px 18px;"
  , "  transition: transform 0.3s, box-shadow 0.3s;"
  , "  animation: slideIn 0.5s ease;"
  , "}"
  , ".result-card:hover {"
  , "  transform: translateY(-3px);"
  , "  box-shadow: 0 6px 20px rgba(0,0,0,0.3);"
  , "}"
  , ".result-label {"
  , "  font-size: 0.72rem;"
  , "  letter-spacing: 2px;"
  , "  text-transform: uppercase;"
  , "  margin-bottom: 6px;"
  , "}"
  , ".result-value {"
  , "  font-size: 1.15rem;"
  , "  font-weight: 700;"
  , "  color: #fff;"
  , "  word-break: break-all;"
  , "}"
  , ".bin-card .result-label { color: #34d399; }"
  , ".oct-card .result-label { color: #60a5fa; }"
  , ".dec-card .result-label { color: #f472b6; }"
  , ".hex-card .result-label { color: #fbbf24; }"
  , ".bin-card { border-color: rgba(52,211,153,0.25); }"
  , ".oct-card { border-color: rgba(96,165,250,0.25); }"
  , ".dec-card { border-color: rgba(244,114,182,0.25); }"
  , ".hex-card { border-color: rgba(251,191,36,0.25); }"
  , ".error {"
  , "  color: #f87171;"
  , "  text-align: center;"
  , "  font-size: 0.88rem;"
  , "  margin-top: 14px;"
  , "  min-height: 20px;"
  , "}"
  , ".divider {"
  , "  height: 1px;"
  , "  background: linear-gradient(90deg, transparent, rgba(255,255,255,0.2), transparent);"
  , "  margin: 28px 0 0 0;"
  , "}"
  ]

-- Setup
setup :: Window -> UI ()
setup window = do
  return window # set UI.title "Number Base Converter"

  -- Inject CSS
  styleEl <- UI.mkElement "style" # set UI.text pageCSS
  getHead window #+ [return styleEl]

  -- Heading
  heading  <- UI.h1    # set UI.text "Base Converter"
  subtitle <- UI.span  # set UI.text "BINARY · OCTAL · DECIMAL · HEX"
                       # set (UI.attr "class") "subtitle"

  -- Input
  inputLbl <- UI.mkElement "label" # set UI.text "Enter Number"
  inputBox <- UI.input
    # set (UI.attr "placeholder") "e.g. 255"
    # set (UI.attr "id") "numInput"

  -- Dropdown
  baseLbl    <- UI.mkElement "label" # set UI.text "Select Input Base"
  baseSelect <- UI.select
  mapM_ (\b -> do
    opt <- UI.option # set UI.text b # set UI.value b
    element baseSelect #+ [return opt]
    ) ["Decimal", "Binary", "Octal", "Hexadecimal"]

  -- Convert Button
  convertBtn <- UI.button
    # set UI.text "CONVERT"
    # set (UI.attr "id") "convertBtn"

  -- Result Cards
  binLbl <- UI.span # set UI.text "Binary"    # set (UI.attr "class") "result-label"
  octLbl <- UI.span # set UI.text "Octal"     # set (UI.attr "class") "result-label"
  decLbl <- UI.span # set UI.text "Decimal"   # set (UI.attr "class") "result-label"
  hexLbl <- UI.span # set UI.text "Hex"       # set (UI.attr "class") "result-label"

  binVal <- UI.span # set UI.text "—" # set (UI.attr "class") "result-value"
  octVal <- UI.span # set UI.text "—" # set (UI.attr "class") "result-value"
  decVal <- UI.span # set UI.text "—" # set (UI.attr "class") "result-value"
  hexVal <- UI.span # set UI.text "—" # set (UI.attr "class") "result-value"

  binCard <- UI.div # set (UI.attr "class") "result-card bin-card"
    #+ [return binLbl, UI.br, return binVal]
  octCard <- UI.div # set (UI.attr "class") "result-card oct-card"
    #+ [return octLbl, UI.br, return octVal]
  decCard <- UI.div # set (UI.attr "class") "result-card dec-card"
    #+ [return decLbl, UI.br, return decVal]
  hexCard <- UI.div # set (UI.attr "class") "result-card hex-card"
    #+ [return hexLbl, UI.br, return hexVal]

  resultsGrid <- UI.div # set (UI.attr "class") "results-grid"
    #+ [return binCard, return octCard, return decCard, return hexCard]

  -- Error
  errLabel <- UI.div # set (UI.attr "class") "error" # set UI.text ""

  -- Divider
  divider <- UI.div # set (UI.attr "class") "divider"

  -- Button Event
  on UI.click convertBtn $ \_ -> do
    inputVal <- get UI.value inputBox
    baseVal  <- get UI.value baseSelect
    case parseNumber baseVal inputVal of
      Nothing -> do
        element errLabel # set UI.text ("⚠ Invalid input for base: " ++ baseVal)
        element binVal # set UI.text "—"
        element octVal # set UI.text "—"
        element decVal # set UI.text "—"
        element hexVal # set UI.text "—"
      Just n -> do
        element errLabel # set UI.text ""
        let results = convertAll n
        element binVal # set UI.text (snd (results !! 0))
        element octVal # set UI.text (snd (results !! 1))
        element decVal # set UI.text (snd (results !! 2))
        element hexVal # set UI.text (snd (results !! 3))

  -- Container
  container <- UI.div # set (UI.attr "class") "container"
    #+ [ return heading
       , return subtitle
       , return inputLbl
       , return inputBox
       , return baseLbl
       , return baseSelect
       , return convertBtn
       , return errLabel
       , return divider
       , return resultsGrid
       ]

  body <- getBody window
  element body #+ [return container]
  return ()