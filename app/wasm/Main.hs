{-# LANGUAGE ForeignFunctionInterface #-}

-- | The generator, callable from JavaScript. See android/assets/index.html.
module Main where

import GHC.Wasm.Prim

import Infinity
import Routes
import Shader

foreign export javascript "routeNames" routeNames :: IO JSString
foreign export javascript "single" single :: JSString -> IO JSString
foreign export javascript "infinity" infinity :: IO JSString

-- One per line
routeNames :: IO JSString
routeNames = return $ toJSString $ unlines $ map fst routes

-- The fragment shader for a route; empty if there is no such route.
single :: JSString -> IO JSString
single name =
  case lookupRoute (fromJSString name) of
    Right gen -> toJSString . singleShader WebGL2 <$> gen
    Left _ -> return $ toJSString ""

-- The next shader for infinity
infinity :: IO JSString
infinity = toJSString . singleShader WebGL2 <$> infinityShape

main :: IO ()
main = return ()
