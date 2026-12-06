{-# LANGUAGE FlexibleInstances #-}

module Helpers.Display where

class Display b where
  display :: b -> String

instance Display Integer where display = show

instance Display Int where display = show

instance Display [Char] where display = id