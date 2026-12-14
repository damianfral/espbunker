{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module Main (main) where

import Criterion.Main
import Data.Default
import ESPBunker
import ESPBunker.Examples (christmasExample)
import Relude hiding ((>>=))

-- | Build an ESPM similar to the christmas example, but with a script whose
-- size is parametrized by the number of relay on/off cycles.
mkScriptESPM :: Int -> ESPM ESP32C3 _ ()
mkScriptESPM n = do
  _ <- board @ESP32C3
  _ <-
    esphome @"christmas" $ def & addBootAction (Just (-100)) do
      log "Booted"
      delay 2000
  _ <- logger
  _ <-
    wifi
      $ def
      & addNetwork "GL-AR300M-b66" "!secret password-GL-AR300M-b66"
      & ap "christmas-hotspot" "!secret password-ap"
  _ <- api $ EncryptionKey "0123456789abcdef0123456789abcdef"
  _ <- ota [OTAOptions "esphome" "!secret password-ota"]
  _ <- webServer 80

  relay2 <- switch @"relay_2" @GPIO @19 def {switchInverted = Just True}
  relay3 <- switch @"relay_3" @GPIO @4 def {switchInverted = Just True}
  relay4 <- switch @"relay_4" @GPIO @5 def {switchInverted = Just True}
  relay5 <- switch @"relay_5" @GPIO @6 def {switchInverted = Just True}
  relay6 <- switch @"relay_6" @GPIO @7 def {switchInverted = Just True}
  relay7 <- switch @"relay_7" @GPIO @20 def {switchInverted = Just True}

  _ <-
    i2c @"nfc_i2c"
      $ def {i2cSda = "GPIO2", i2cScl = "GPIO3", i2cScan = Just True}
  _ <-
    pn532i2c @"nfc_reader"
      def
        { pn532I2CId = Just "nfc_i2c",
          pn532I2COnTag = Just (log "NFC tag detected")
        }

  relaySequenceOnRightScript <- script @"relay_sequence_on_right" $ do
    turnOn relay2
    delay 50
    turnOn relay3
    delay 50
    turnOn relay4
    delay 50
    turnOn relay5
    delay 50
    turnOn relay6
    delay 50
    log "All LED relays are ON."

  relaySequenceOnLeftScript <- script @"relay_sequence_on_left" $ do
    turnOn relay6
    delay 50
    turnOn relay5
    delay 50
    turnOn relay4
    delay 50
    turnOn relay3
    delay 50
    turnOn relay2
    delay 50
    log "All LED relays are ON."

  relaySequenceOffLeftScript <- script @"relay_sequence_off_left" $ do
    turnOff relay6
    delay 50
    turnOff relay5
    delay 50
    turnOff relay4
    delay 50
    turnOff relay3
    delay 50
    turnOff relay2
    delay 50
    log "All LED relays are OFF."

  relaySequenceOffRightScript <- script @"relay_sequence_off_right" $ do
    turnOff relay2
    delay 50
    turnOff relay3
    delay 50
    turnOff relay4
    delay 50
    turnOff relay5
    delay 50
    turnOff relay6
    delay 50
    log "All LED relays are OFF."

  relaySequenceOffScript <- script @"relay_sequence_off" $ do
    turnOff relay6
    turnOff relay5
    turnOff relay4
    turnOff relay3
    turnOff relay2

  nfcOnScript <- script @"nfc_on" $ do
    log "Turning on NFC..."
    turnOn relay7
    log "NFC turned on"

  nfcToggleScript <- script @"nfc_toggle" $ do
    log "NFC toggle script executed"

  relaySequenceScript <- script @"relay_sequence" $ do
    log "Starting relay activation sequence..."
    replicateM_ n $ do
      runScript relaySequenceOnRightScript
      delay 250
      runScript relaySequenceOffRightScript
      delay 250
      runScript relaySequenceOnLeftScript
      delay 250
      runScript relaySequenceOffLeftScript
      delay 250
    log "All LED relays are ON."
    delay 25000
    runScript relaySequenceOffScript
    log "All LED relays are OFF."
    runScript nfcOnScript

  _ <-
    binarySensor @"nfc_toggle_button" @GPIO @9
      def
        { onPress = runScript nfcToggleScript,
          binarySensorPinMode =
            Just
              $ PinMode
                { pinModeInput = True,
                  pinModeOutput = False,
                  pinModeOpenDrain = False,
                  pinModePullUp = True,
                  pinModePullDown = False
                }
        }
      def

  _ <-
    binarySensor @"run_leds" @GPIO @8
      def
        { onPress = runScript relaySequenceScript,
          binarySensorPinMode =
            Just
              $ PinMode
                { pinModeInput = True,
                  pinModeOutput = False,
                  pinModeOpenDrain = False,
                  pinModePullUp = True,
                  pinModePullDown = False
                }
        }
      def

  _ <-
    interval @"keepalive"
      $ def
        { intervalId = Nothing,
          intervalInterval = Just "10s",
          intervalAction = log "Running periodic interval task"
        }
  done

main :: IO ()
main =
  defaultMain
    [ bgroup
        "christmas"
        [bench "interpret/yaml" $ nf generateYAML christmasExample],
      bgroup
        "script-size/interpret-yaml"
        [ bench "8" $ nf (generateYAML . mkScriptESPM) 8,
          bench "64" $ nf (generateYAML . mkScriptESPM) 64,
          bench "512" $ nf (generateYAML . mkScriptESPM) 512,
          bench "1024" $ nf (generateYAML . mkScriptESPM) 1024
        ]
    ]
