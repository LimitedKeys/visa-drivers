

module Main where

import Text.Printf (printf)
import Control.Concurrent (threadDelay)

import System.Console.CmdArgs

import qualified Visa.Resources as VISA
-- import qualified Visa.Drivers.E3631A as PS

deviceConnected :: String -> [String] -> Bool
deviceConnected myDevice = any (== myDevice) 

deviceId :: String
deviceId = "USB0::0x0699::0x03C6::C020234::INSTR"

-- Potential CLI Args: GPIB Address, Voltage, Current
data Device = Device {
  address :: String,
  timeout :: Integer,
  connected :: Bool
  } deriving (Data,Show,Eq)

device :: Device
device = Device {
  address = deviceId &= name "a" &= name "address" &= help "VISA Address",
  timeout = 2000 &= name "t" &= name "timeout" &= help "Device Timeout - non zero is recommended",
  connected = False &= explicit &= name "l" &= name "list" &= help "List connected devices ONLY"
  } &= summary "TBS2000 Utility"

main :: IO ()
main = do
  args <- cmdArgs device

  VISA.withSession (\s -> do
    devices <- VISA.find s "?*::INSTR"

    -- List devices
    if (length devices) == 0
    then do 
      putStrLn "No Devices Found"
    else do
      putStrLn "Connected Devices"
      mapM_ putStrLn devices

      if (connected args)
      then return ()
      else 
        if any (== (address args)) devices
        then do 
          VISA.withResource s (address args) (timeout args) (\d -> do
            response <- VISA.query d "*IDN?"
            putStrLn response
            )
        else putStrLn ("Could not find " <> (address args))
    )
