
module Main where

import Text.Printf (printf)

import System.Console.CmdArgs

import qualified Visa.Resources as VISA

deviceConnected :: String -> [String] -> Bool
deviceConnected myDevice = any (== myDevice) 

-- Potential CLI Args: GPIB Address, Voltage, Current
data Connected = Connected {
  query :: String,
  deviceInfo :: Bool
  } deriving (Data,Show,Eq)

device :: Connected
device = Connected {
  query = "?*::INSTR" &= help "Query string to pass to VISA. Default is '?*::INSTR'",
  deviceInfo = False &= help "Print addittional device information using '*IDN?'"
  } &= summary "Connected VISA Device Details"

basic :: VISA.Session -> [String] -> IO ()
basic _ = mapM_ putStrLn

showDeviceInfo :: VISA.Session -> [String] -> IO ()
showDeviceInfo s = mapM_ _info 
  where _info d = VISA.withResource s d (2000) (\r -> do
          putStrLn d
          resp <- VISA.query r "*IDN?"
          putStrLn resp
          )

main :: IO ()
main = do
  myArgs <- cmdArgs device

  VISA.withSession (\s -> do
    devices <- VISA.find s (query myArgs)

    -- List devices
    if (length devices) == 0
    then do 
      putStrLn "No Devices Found"
    else do
      printf "Found %d Devices\n" (length devices)
      if (deviceInfo myArgs)
      then showDeviceInfo s devices
      else basic s devices
    )
