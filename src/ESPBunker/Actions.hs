{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE NoImplicitPrelude #-}

{- HLINT ignore "Use record patterns" -}

module ESPBunker.Actions where

import Control.Monad.Codensity
import Control.Monad.Free (Free (..), foldFree, liftF)
import Control.Monad.Writer (MonadWriter (tell), Writer, execWriter)
import Data.Aeson
import Data.Aeson.Casing (snakeCase)
import Data.Proxy
import Data.Text qualified as T
import ESPBunker.Components
import GHC.TypeLits
import Relude

--------------------------------------------------------------------------------

data ESPActionF next where
  CloseCover ::
    (KnownSymbol name) =>
    Cover name platform -> next -> ESPActionF next
  DecrementNumber ::
    (KnownSymbol name) =>
    NumberComponent name -> Double -> next -> ESPActionF next
  Delay :: Int -> next -> ESPActionF next
  ComponentUpdate ::
    Text -> next -> ESPActionF next
  ComponentSuspend ::
    Text -> next -> ESPActionF next
  IfSwitchIsOn ::
    (KnownSymbol name) =>
    Switch name platform pin ->
    ESPAction () ->
    Maybe (ESPAction ()) ->
    next ->
    ESPActionF next
  IfSwitchIsOff ::
    (KnownSymbol name) =>
    Switch name platform pin ->
    ESPAction () ->
    Maybe (ESPAction ()) ->
    next ->
    ESPActionF next
  IncrementNumber ::
    (KnownSymbol name) =>
    NumberComponent name -> Double -> next -> ESPActionF next
  LogMsg :: Text -> next -> ESPActionF next
  OpenCover ::
    (KnownSymbol name) =>
    Cover name platform -> next -> ESPActionF next
  RunScript ::
    (KnownSymbol name) =>
    Script name -> next -> ESPActionF next
  SampleSensor ::
    (KnownSymbol name) =>
    Sensor name -> next -> ESPActionF next
  SampleTextSensor ::
    (KnownSymbol name) =>
    TextSensor name -> next -> ESPActionF next
  SetNumber ::
    (KnownSymbol name) =>
    NumberComponent name -> Double -> next -> ESPActionF next
  SetOutputValue ::
    (KnownSymbol name) =>
    Output name platform -> Double -> next -> ESPActionF next
  StopCover ::
    (KnownSymbol name) =>
    Cover name platform -> next -> ESPActionF next
  ToggleSwitch ::
    (KnownSymbol name) =>
    Switch name platform pin -> next -> ESPActionF next
  TurnOffLight ::
    (KnownSymbol name) =>
    Light name platform -> next -> ESPActionF next
  TurnOffOutput ::
    (KnownSymbol name) =>
    Output name platform -> next -> ESPActionF next
  TurnOffSwitch ::
    (KnownSymbol name) =>
    Switch name platform pin -> next -> ESPActionF next
  TurnOnLight ::
    (KnownSymbol name) =>
    Light name platform -> next -> ESPActionF next
  TurnOnOutput ::
    (KnownSymbol name) =>
    Output name platform -> next -> ESPActionF next
  TurnOnSwitch ::
    (KnownSymbol name) =>
    Switch name platform pin -> next -> ESPActionF next

instance Functor ESPActionF where
  fmap f (CloseCover n next) = CloseCover n $ f next
  fmap f (DecrementNumber n v next) = DecrementNumber n v $ f next
  fmap f (Delay ms next) = Delay ms $ f next
  fmap f (ComponentUpdate cID next) = ComponentUpdate cID $ f next
  fmap f (ComponentSuspend cID next) = ComponentSuspend cID $ f next
  fmap f (IfSwitchIsOn sw thenAct elseAct next) =
    IfSwitchIsOn sw thenAct elseAct $ f next
  fmap f (IfSwitchIsOff sw thenAct elseAct next) =
    IfSwitchIsOff sw thenAct elseAct $ f next
  fmap f (IncrementNumber n v next) = IncrementNumber n v $ f next
  fmap f (LogMsg msg next) = LogMsg msg $ f next
  fmap f (OpenCover n next) = OpenCover n $ f next
  fmap f (RunScript sc next) = RunScript sc $ f next
  fmap f (SampleSensor n next) = SampleSensor n $ f next
  fmap f (SampleTextSensor n next) = SampleTextSensor n $ f next
  fmap f (SetNumber n v next) = SetNumber n v $ f next
  fmap f (SetOutputValue n v next) = SetOutputValue n v $ f next
  fmap f (StopCover n next) = StopCover n $ f next
  fmap f (ToggleSwitch n next) = ToggleSwitch n $ f next
  fmap f (TurnOffLight l next) = TurnOffLight l $ f next
  fmap f (TurnOffOutput n next) = TurnOffOutput n $ f next
  fmap f (TurnOffSwitch s next) = TurnOffSwitch s $ f next
  fmap f (TurnOnLight l next) = TurnOnLight l $ f next
  fmap f (TurnOnOutput n next) = TurnOnOutput n $ f next
  fmap f (TurnOnSwitch s next) = TurnOnSwitch s $ f next

type ESPAction = Codensity (Free ESPActionF)

noAction :: ESPAction ()
noAction = pure ()

--------------------------------------------------------------------------------

turnOn :: (KnownSymbol name) => Switch name platform pin -> ESPAction ()
turnOn s = liftF $ TurnOnSwitch s ()

turnOff :: (KnownSymbol name) => Switch name platform pin -> ESPAction ()
turnOff s = liftF $ TurnOffSwitch s ()

turnOnL :: (KnownSymbol name) => Light name platform -> ESPAction ()
turnOnL l = liftF $ TurnOnLight l ()

turnOffL :: (KnownSymbol name) => Light name platform -> ESPAction ()
turnOffL l = liftF $ TurnOffLight l ()

runScript :: (KnownSymbol name) => Script name -> ESPAction ()
runScript s = liftF $ RunScript s ()

componentUpdate :: Text -> ESPAction ()
componentUpdate cID = liftF $ ComponentUpdate cID ()

componentSuspend :: Text -> ESPAction ()
componentSuspend cID = liftF $ ComponentSuspend cID ()

ifSwitchIsOn ::
  (KnownSymbol name) =>
  Switch name platform pin -> ESPAction () -> Maybe (ESPAction ()) -> ESPAction ()
ifSwitchIsOn sw thenAction elseAction = liftF $ IfSwitchIsOn sw thenAction elseAction ()

ifSwitchIsOff ::
  (KnownSymbol name) =>
  Switch name platform pin -> ESPAction () -> Maybe (ESPAction ()) -> ESPAction ()
ifSwitchIsOff sw thenAction elseAction = liftF $ IfSwitchIsOff sw thenAction elseAction ()

log :: Text -> ESPAction ()
log t = liftF $ LogMsg t ()

delay :: Int -> ESPAction ()
delay ms = liftF $ Delay ms ()

sampleSensor :: (KnownSymbol name) => Sensor name -> ESPAction ()
sampleSensor s = liftF $ SampleSensor s ()

sampleTextSensor :: (KnownSymbol name) => TextSensor name -> ESPAction ()
sampleTextSensor s = liftF $ SampleTextSensor s ()

openCover :: (KnownSymbol name) => Cover name platform -> ESPAction ()
openCover c = liftF $ OpenCover c ()

closeCover :: (KnownSymbol name) => Cover name platform -> ESPAction ()
closeCover c = liftF $ CloseCover c ()

stopCover :: (KnownSymbol name) => Cover name platform -> ESPAction ()
stopCover c = liftF $ StopCover c ()

toggleSwitch :: (KnownSymbol name) => Switch name platform pin -> ESPAction ()
toggleSwitch s = liftF $ ToggleSwitch s ()

turnOnOutput :: (KnownSymbol name) => Output name platform -> ESPAction ()
turnOnOutput o = liftF $ TurnOnOutput o ()

turnOffOutput :: (KnownSymbol name) => Output name platform -> ESPAction ()
turnOffOutput o = liftF $ TurnOffOutput o ()

setOutputValue :: (KnownSymbol name) => Output name platform -> Double -> ESPAction ()
setOutputValue o v = liftF $ SetOutputValue o v ()

setNumber :: (KnownSymbol name) => NumberComponent name -> Double -> ESPAction ()
setNumber n v = liftF $ SetNumber n v ()

incrementNumber :: (KnownSymbol name) => NumberComponent name -> Double -> ESPAction ()
incrementNumber n v = liftF $ IncrementNumber n v ()

decrementNumber :: (KnownSymbol name) => NumberComponent name -> Double -> ESPAction ()
decrementNumber n v = liftF $ DecrementNumber n v ()

--------------------------------------------------------------------------------

interpretAction :: ESPAction () -> Array
interpretAction = execWriter . foldFree go . lowerCodensity
  where
    go :: ESPActionF x -> Writer Array x
    go action = do
      tell $ step action
      pure $ nextOf action

    nextOf :: ESPActionF x -> x
    nextOf = \case
      CloseCover _ next -> next
      DecrementNumber _ _ next -> next
      Delay _ next -> next
      ComponentUpdate _ next -> next
      ComponentSuspend _ next -> next
      IfSwitchIsOn _ _ _ next -> next
      IfSwitchIsOff _ _ _ next -> next
      IncrementNumber _ _ next -> next
      LogMsg _ next -> next
      OpenCover _ next -> next
      RunScript _ next -> next
      SampleSensor _ next -> next
      SampleTextSensor _ next -> next
      SetNumber _ _ next -> next
      SetOutputValue _ _ next -> next
      StopCover _ next -> next
      ToggleSwitch _ next -> next
      TurnOffLight _ next -> next
      TurnOffOutput _ next -> next
      TurnOffSwitch _ next -> next
      TurnOnLight _ next -> next
      TurnOnOutput _ next -> next
      TurnOnSwitch _ next -> next

    step :: ESPActionF x -> Array
    step = \case
      ToggleSwitch @name _ _ -> named "switch.toggle" (Proxy @name)
      TurnOnSwitch @name _ _ -> named "switch.turn_on" (Proxy @name)
      TurnOffSwitch @name _ _ -> named "switch.turn_off" (Proxy @name)
      TurnOnLight @name _ _ -> named "light.turn_on" (Proxy @name)
      TurnOffLight @name _ _ -> named "light.turn_off" (Proxy @name)
      LogMsg msg _ -> [object ["logger.log" .= msg]]
      Delay ms _ -> [object ["delay" .= (show @Text ms <> "ms")]]
      ComponentUpdate cID _ -> [object ["component.update" .= cID]]
      ComponentSuspend cID _ -> [object ["component.suspend" .= cID]]
      IfSwitchIsOn sw thenAction elseAction _ -> ifAction "switch.is_on" sw thenAction elseAction
      IfSwitchIsOff sw thenAction elseAction _ -> ifAction "switch.is_off" sw thenAction elseAction
      RunScript @name _ _ -> named "script.execute" (Proxy @name)
      SetNumber @name _ val _ ->
        [object ["number.set" .= object ["id" .= nameOf (Proxy @name), "value" .= val]]]
      IncrementNumber @name _ _ _ -> named "number.increment" (Proxy @name)
      DecrementNumber @name _ _ _ -> named "number.decrement" (Proxy @name)
      SetOutputValue @name _ val _ ->
        [object ["output.set_level" .= object ["id" .= nameOf (Proxy @name), "level" .= val]]]
      TurnOnOutput @name _ _ -> named "output.turn_on" (Proxy @name)
      TurnOffOutput @name _ _ -> named "output.turn_off" (Proxy @name)
      OpenCover @name _ _ -> named "cover.open" (Proxy @name)
      CloseCover @name _ _ -> named "cover.close" (Proxy @name)
      StopCover @name _ _ -> named "cover.stop" (Proxy @name)
      SampleSensor @name _ _ -> named "component.update" (Proxy @name)
      SampleTextSensor @name _ _ -> named "component.update" (Proxy @name)

    named :: forall name. (KnownSymbol name) => Key -> Proxy name -> Array
    named key p = [object [key .= nameOf p]]

    nameOf :: forall name. (KnownSymbol name) => Proxy name -> Text
    nameOf = T.pack . snakeCase . symbolVal

actionBranch :: Key -> ESPAction () -> [(Key, Value)]
actionBranch key action =
  let interpreted = interpretAction action
   in [key .= interpreted | not $ null interpreted]

ifAction ::
  forall name platform pin.
  (KnownSymbol name) =>
  Key ->
  Switch name platform pin ->
  ESPAction () ->
  Maybe (ESPAction ()) ->
  Array
ifAction condName _switch thenAction elseAction =
  let n = symbolVal (Proxy @name)
      conditionPart = object [condName .= snakeCase n]
      thenPart = interpretAction thenAction
      elseMaybe = maybe [] (actionBranch "else") elseAction
      ifBody = ["condition" .= conditionPart, "then" .= thenPart] <> elseMaybe
   in [object ["if" .= object ifBody]]
