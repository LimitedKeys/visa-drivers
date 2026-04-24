
module Main where

import Text.Printf (printf)
import Control.Concurrent (threadDelay)

import qualified Visa.Resources as VISA
import qualified PowerSupply.E3631A as PS

-- GPIB0::10::INSTR
gpib_address :: String
gpib_address = "GPIB0::10::INSTR"

timeout :: Integer
timeout = 2000 -- ms

deviceConnected :: String -> [String] -> Bool
deviceConnected myDevice = any (== myDevice) 

-- Potential CLI Args: GPIB Address, Voltage, Current

main :: IO ()
main = do
  VISA.withSession (\s -> do
    devices <- VISA.find s "*::INSTR"

    -- List devices
    if (length devices) == 0
    then do 
      putStrLn "No Devices Found"
    else do
      putStrLn "Connected Devices"
      mapM_ putStrLn devices

      if any (== gpib_address) devices
      then do 
        VISA.withResource s gpib_address timeout (\d -> do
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
      else putStrLn ("Could not find " <> gpib_address)
    )
