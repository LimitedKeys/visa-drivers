
module Visa.Drivers.TBS2000 where

import qualified Visa.Resources as VISA

data Channel = CH1 | CH2 | CH3 | CH4 deriving (Show)

data Bandwidth = BWFull | BWOn | BWOff

instance Show Bandwidth where
  show BWFull = "FULL"
  show BWOn   = "ON"
  show BWOff  = "OFF"

data Coupling = AC | DC | GND deriving (Show)

-- Vertical Settings

channelEnable :: VISA.Session -> Channel -> IO ()
channelEnable s channel = do
  _ <- VISA.write s msg
  return ()
  where msg = "SELect:" <> show channel <> " ON"

channelDisable :: VISA.Session -> Channel -> IO ()
channelDisable s channel = do
  _ <- VISA.write s msg
  return ()
  where msg = "SELect:" <> show channel <> " OFF"

channelBandwidth :: VISA.Session -> Channel -> Bandwidth -> IO ()
channelBandwidth s channel bandwidth = do
  _ <- VISA.write s msg
  return ()
  where msg = show channel <> ":BANdwidth " <> show bandwidth

channelCoupling :: VISA.Session -> Channel -> Coupling -> IO ()
channelCoupling s channel coupling = do
  _ <- VISA.write s msg
  return ()
  where msg = show channel <> ":COUPling " <> show coupling

channelOffset :: VISA.Session -> Channel -> Double -> IO ()
channelOffset s channel offset = do
  _ <- VISA.write s msg
  return ()
  where msg = show channel <> ":OFFset " <> show offset

channelScale :: VISA.Session -> Channel -> Double -> IO ()
channelScale s channel sc = do
  _ <- VISA.write s msg
  return ()
  where msg = show channel <> ":SCAle " <> show sc

channelProbeGain :: VISA.Session -> Channel -> Double -> IO ()
channelProbeGain s channel gain = do
  _ <- VISA.write s msg
  return ()
  where msg = show channel <> ":PRObe:GAIN " <> show gain

-- Horizontal Settings

horizontalScale :: VISA.Session -> Double -> IO ()
horizontalScale s value = do
  _ <- VISA.write s msg
  return ()
  where msg = "HORizontal:SCAle " <> show value

-- Trigger
