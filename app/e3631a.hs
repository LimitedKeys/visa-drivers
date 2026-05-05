
module Main where

import Text.Printf (printf)
import Control.Concurrent (threadDelay)

import System.Console.CmdArgs

import qualified Visa.Resources as VISA
import qualified Visa.Drivers.E3631A as PS

deviceConnected :: String -> [String] -> Bool
deviceConnected myDevice = any (== myDevice) 

-- Potential CLI Args: GPIB Address, Voltage, Current
data Device = Device {
  voltage :: Float,
  current :: Float,
  address :: String,
  timeout :: Integer,
  connected :: Bool
  } deriving (Data,Show,Eq)

device :: Device
device = Device {
  voltage = 1.8 &= help "Voltage to apply",
  current = 0.1 &= help "Current to apply",
  address = "GPIB0::10::INSTR" &= name "a" &= name "address" &= help "GPIB Address",
  timeout = 2000 &= name "t" &= name "timeout" &= help "Device Timeout - non zero is recommended",
  connected = False &= explicit &= name "l" &= name "list" &= help "List connected devices ONLY"
  } &= summary "E3631A GPIB Utility"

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
            response <- PS.id d
            putStrLn response

            _ <- PS.apply d PS.P6V (PS.VFloat 0.6) (PS.VFloat 0.1)
            _ <- PS.output d PS.ON

            -- Wait for power supply to turn on
            threadDelay 100000 -- 100 ms

            v <- PS.measureV d PS.P6V
            i <- PS.measureI d PS.P6V

            printf "Voltage: %lf\n" v
            printf "Current: %lf\n" i
            )
        else putStrLn ("Could not find " <> (address args))
    )
