-- DebugRenderable.hs
module DebugRenderable (DebugRenderable(..)) where

class DebugRenderable a where
  renderDebug :: a -> String
