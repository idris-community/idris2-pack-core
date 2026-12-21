module Logging

import Data.Vect
import Hedgehog
import Pack.Test.Mock

%default total

%hint
logRef : LogRef
logRef = MkLogRef Debug

logLvls : Gen LogLevel
logLvls = element [Debug,Build,Info,Cache,Warning]

asciiStrings : Gen String
asciiStrings = string (linear 0 10) printableAscii

asciiStrings1 : Gen String
asciiStrings1 = string (linear 1 10) printableAscii

prop_log : Property
prop_log =
  property $ do
    [m,l] <- forAll $ hlist [asciiStrings,logLvls]
    mock' (log l m) === R ["[ \{l} ] \{m}\n"] (Right ())

prop_logML : Property
prop_logML =
  property $ do
    [m1,m2] <- forAll $ hlist [asciiStrings1,asciiStrings1]
    let msg := "\{m1}\n\{m2}"
        lg  :=
          """
          [ debug ] \{m1}
                    \{m2}

          """
    mock' (debug msg) === R [lg] (Right ())

prop_logMany : Property
prop_logMany =
  property $ do
    [m1,m2,m3] <- forAll $ hlist [asciiStrings1,asciiStrings1,asciiStrings1]
    let lg  :=
          """
          [ debug ] \{m1}
                    - \{m2}
                    - \{m3}

          """
    mock' (logMany Debug m1 [m2,m3]) === R [lg] (Right ())

export
props : Group
props =
  MkGroup "Pack.Logging"
    [ ("prop_log", prop_log)
    , ("prop_logML", prop_logML)
    , ("prop_logMany", prop_logMany)
    ]
