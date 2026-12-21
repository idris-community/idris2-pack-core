module Main

import Logging
import Hedgehog

%default total

main : IO ()
main =
  test
    [ Logging.props
    ]
