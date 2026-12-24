module Main

import Logging
import Graph
import Hedgehog

%default total

main : IO ()
main =
  test
    [ Logging.props
    , Graph.props
    ]
