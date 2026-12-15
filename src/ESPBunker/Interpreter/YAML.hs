{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE NoImplicitPrelude #-}

module ESPBunker.Interpreter.YAML (generateYAML) where

import Control.Monad.IxCodensity
import Control.Monad.Writer (Writer, execWriter, tell)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Proxy
import Data.Yaml qualified as YAML
import ESPBunker.Actions (interpretAction)
import ESPBunker.Boards ()
import ESPBunker.Components
import ESPBunker.DSL
import ESPBunker.Interpreter.Fold (ifoldFree)
import ESPBunker.KeyMapOptions (KeyMapOptions (..))
import ESPBunker.Options
import GHC.TypeLits (KnownSymbol, symbolVal)
import Relude

--------------------------------------------------------------------------------

interpretESP ::
  forall board board'.
  (KnownSymbol (GetBoardName board), KnownSymbol (GetBoardArch board)) =>
  ESPM board board' () -> [Node]
interpretESP = execWriter . ifoldFree go . lowerIxCodensity
  where
    go :: forall i j. ESPF i j (Writer [Node] ()) -> Writer [Node] ()
    go (MkESPHome @name options next) = do
      tell [NodeObject "esphome" (["name" .= nameOf @name] <> toKeyMap options)]
      next
    go (MkBoard next) = do
      let arch = symbolVal (Proxy @(GetBoardArch board))
          framework =
            if arch == "esp8266"
              then ["version" .= String "recommended"]
              else ["type" .= toJSON FrameworkArduino, "version" .= toJSON Latest]
      tell
        [ NodeObject
            (K.fromString arch)
            [ "board" .= symbolVal (Proxy @(GetBoardName board)),
              "framework" .= object framework
            ]
        ]
      next
    go (MkLogger next) = tell [NodeObject "logger" mempty] >> next
    go (MkSwitch @name @platform @pin opts next) = do
      tell
        [ NodeArray
            "switch"
            [ ["platform" .= platformOf @platform, "pin" .= pinToText @pin]
                <> named @name
                <> toKeyMap opts
            ]
        ]
      next
    go (MkCover @name @platform opts next) = do
      tell
        [ NodeArray
            "cover"
            [["platform" .= platformOf @platform] <> named @name <> toKeyMap opts]
        ]
        >> next
    go (MkButton @name @pin options next) = do
      let buttonNode =
            NodeArray
              "button"
              [["platform" .= ("template" :: Text)] <> named @name]
          binarySensorNode =
            NodeArray
              "binary_sensor"
              [ [ "platform" .= ("gpio" :: Text),
                  "pin" .= pinToText @pin,
                  "name" .= nameOf @name,
                  "id" .= (idOf @name <> "_binary_sensor")
                ]
                  <> toKeyMap options
              ]
      tell [buttonNode, binarySensorNode] >> next
    go (MkOutput @name @platform @pin opts next) = do
      tell
        [ NodeArray
            "output"
            [ [ "platform" .= platformOf @platform,
                "id" .= idOf @name,
                "pin" .= pinToText @pin
              ]
                <> toKeyMap opts
            ]
        ]
      next
    go (MkNumber @name options next) = do
      tell
        [ NodeArray
            "number"
            [["platform" .= ("template" :: Text)] <> named @name <> toKeyMap options]
        ]
      next
    go (MkSelect @name options next) = do
      tell
        [ NodeArray
            "select"
            [["platform" .= ("template" :: Text)] <> named @name <> toKeyMap options]
        ]
      next
    go (MkSensor @name @platform @pin options platformOptions next) = do
      tell
        [ NodeArray
            "sensor"
            [ ["platform" .= platformOf @platform, "pin" .= pinToText @pin]
                <> named @name
                <> toKeyMap options
                <> toKeyMap platformOptions
            ]
        ]
      next
    go (MkTextSensor @name next) = do
      tell
        [ NodeArray
            "text_sensor"
            [["platform" .= ("template" :: Text)] <> named @name]
        ]
      next
    go (MkBinarySensor @name @platform @pin options platformOptions next) = do
      let pinModeOpts = case binarySensorPinMode options of
            Nothing -> ["pin" .= pinToText @pin]
            Just mode ->
              [ "pin"
                  .= object
                    [ "number" .= pinToText @pin,
                      "mode"
                        .= object
                          ( catMaybes
                              [ ("input" .= True) <$ guard (pinModeInput mode),
                                ("output" .= True) <$ guard (pinModeOutput mode),
                                ("open_drain" .= True) <$ guard (pinModeOpenDrain mode),
                                ("pullup" .= True) <$ guard (pinModePullUp mode),
                                ("pulldown" .= True) <$ guard (pinModePullDown mode)
                              ]
                          )
                    ]
              ]
      tell
        [ NodeArray
            "binary_sensor"
            [ ["platform" .= platformOf @platform]
                <> named @name
                <> pinModeOpts
                <> toKeyMap options
                <> toKeyMap platformOptions
            ]
        ]
      next
    go (MkLight @name @platform options platformOptions next) = do
      tell
        [ NodeArray
            "light"
            [ ["platform" .= platformOf @platform]
                <> named @name
                <> toKeyMap options
                <> toKeyMap platformOptions
            ]
        ]
      next
    go (MkScript @name action next) = do
      tell
        [ NodeArray
            "script"
            [["id" .= idOf @name, "then" .= interpretAction action]]
        ]
      next
    go (MkWifi options next) = do
      tell [NodeObject "wifi" (toKeyMap options)]
      next
    go (MkAPI options next) = do
      tell [NodeObject "api" (toKeyMap options)]
      next
    go (MkOTA options next) = do
      forM_ (nonEmpty (toKeyMap <$> options)) $ \otas ->
        tell [NodeArray "ota" otas]
      next
    go (MkWebServer options next) =
      tell [NodeObject "web_server" (toKeyMap options)] >> next
    go (MkI2C @name options next) = do
      tell [NodeArray "i2c" [["id" .= nameOf @name] <> toKeyMap options]]
      next
    go (MkPN532I2C @name options next) = do
      tell [NodeArray "pn532_i2c" [["id" .= idOf @name] <> toKeyMap options]]
      next
    go (MkInterval @name options next) = do
      tell
        [ NodeArray
            "interval"
            [["id" .= fromMaybe (idOf @name) (intervalId options)] <> toKeyMap options]
        ]
      next

--------------------------------------------------------------------------------

generateYAML ::
  forall board board'.
  (KnownSymbol (GetBoardName board), KnownSymbol (GetBoardArch board)) =>
  ESPM board board' () -> ByteString
generateYAML prog =
  let nodes = interpretESP prog in YAML.encode $ nodesToKeyMap nodes
