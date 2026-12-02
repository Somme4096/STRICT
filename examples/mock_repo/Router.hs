module Router
  ( HttpRouter (..)
  , UserEndpoint (..)
  , RingBuffer (..)
  , PayloadCodec (..)
  , ErrNotFound (..)
  , ErrInvalidSchema (..)
  , routeRequest
  ) where

data HttpRouter = HttpRouter
data UserEndpoint = UserEndpoint
data RingBuffer = RingBuffer
data PayloadCodec = PayloadCodec
data ErrNotFound = ErrNotFound
data ErrInvalidSchema = ErrInvalidSchema

routeRequest :: HttpRouter -> String -> Either ErrNotFound String
routeRequest _ "/v1/users" = Right "ok"
routeRequest _ _           = Left ErrNotFound
