
module Visa.Drivers.E3631A where

import qualified Visa.Resources as VISA

data Channel = P6V | P25V | N25V deriving (Show)
data Value = MIN | MAX | DEF | VString String | VFloat Float | VInt Int
data State = OFF | ON deriving (Show)
data Measurement = VOLTAGE | CURRENT

instance Show Value where
  show MIN = "MIN"
  show MAX = "MAX"
  show DEF = "DEF"
  show (VString x) = x
  show (VFloat x) = show x
  show (VInt x) = show x

instance Show Measurement where
  show VOLTAGE = "VOLTage"
  show CURRENT = "CURRent"

id :: VISA.Session -> IO (String)
id s = VISA.query s "*IDN?"

reset :: VISA.Session -> IO ()
reset s = do 
  _ <- VISA.query s "*RST"
  return ()

version :: VISA.Session -> IO (String)
version s = VISA.query s "SYSTem:VERSion?"

beep :: VISA.Session -> IO ()
beep s = do
  _ <- VISA.query s "SYSTem:BEEPer:IMMediate"
  return ()

error :: VISA.Session -> IO (String)
error s = VISA.query s "SYSTem:ERRor?"

-- Output settings and Operation Commands


-- Apply a voltage 
apply :: VISA.Session -> Channel -> Value -> Value -> IO (Integer)
apply s ch v i = VISA.write s msg
  where msg = "APPLy " <> show ch <> " " <> show v <> " " <> show i

-- Enable or Disable ALL device outputs
output :: VISA.Session -> State -> IO (Integer)
output s state = VISA.write s msg
  where msg = "OUTPut:STATe " <> (show state)

-- Measure 
measure :: VISA.Session -> Measurement -> Channel -> IO (String)
measure s m ch = VISA.query s msg
  where msg = "MEASure:" <> (show m) <> "? " <> (show ch)

-- Measure Voltage
measureV :: VISA.Session -> Channel -> IO (Float)
measureV s ch = do
  resp <- measure s VOLTAGE ch
  return (read resp)

-- Measure Current
measureI :: VISA.Session -> Channel -> IO (Float)
measureI s ch = do
  resp <- measure s CURRENT ch
  return (read resp)

-- Lower Level commands

-- Select the Channel to use
instr :: VISA.Session -> Channel -> IO (Integer)
instr s ch = VISA.write s msg 
  where msg = "INSTrument " <> show ch

-- Set Voltage of the channel
voltage :: VISA.Session -> Value -> IO (Integer) 
voltage s v = VISA.write s msg
  where msg = "VOLTage " <> (show v)

-- Set Current of the channel
current :: VISA.Session -> Value -> IO (Integer)
current s i = VISA.write s msg
  where msg = "CURRent " <> (show i)

