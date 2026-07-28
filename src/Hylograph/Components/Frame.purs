-- | Generic Halogen wrapper for any pure `input -> Tree` chart renderer.
-- |
-- | Every preset in this library uses the same pattern — an empty `<div>`
-- | with a caller-supplied id, an `Initialize` effect that calls HATS
-- | `rerender` into that container, and a `Receive` hook that reruns the
-- | render when input changes. `mkFrame` captures all of that once; each
-- | chart module just says `frame = mkFrame <its-render-fn>`.
-- |
-- | The generic parameter is the renderer's own Input type — there is no
-- | constraint on its shape. BarChart, ScatterPlot, LinePlot, PieChart all
-- | flow through the same component with their respective Input types
-- | threaded through.
module Hylograph.Components.Frame
  ( FrameInput
  , mkFrame
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Hylograph.HATS (Tree)
import Hylograph.HATS.InterpreterTick (rerender)

type FrameInput input = { containerId :: String, chart :: input }

data Action input
  = Initialize
  | Receive (FrameInput input)

mkFrame
  :: forall query output input m
   . MonadAff m
  => (input -> Tree)
  -> H.Component query (FrameInput input) output m
mkFrame renderChart =
  H.mkComponent
    { initialState: identity
    , render: \state -> HH.div [ HP.id state.containerId ] []
    , eval: H.mkEval H.defaultEval
        { handleAction = handleAction
        , initialize = Just Initialize
        , receive = Just <<< Receive
        }
    }
  where
  handleAction
    :: Action input
    -> H.HalogenM (FrameInput input) (Action input) () output m Unit
  handleAction = case _ of
    Initialize -> do
      state <- H.get
      liftEffect $ void $ rerender ("#" <> state.containerId) (renderChart state.chart)

    Receive next -> do
      H.put next
      liftEffect $ void $ rerender ("#" <> next.containerId) (renderChart next.chart)
