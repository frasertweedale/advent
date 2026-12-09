module Y2026 (days) where

import qualified Y2026.D09
import qualified Y2026.D08
import qualified Y2026.D07
import qualified Y2026.D06
import qualified Y2026.D05
import qualified Y2026.D04
import qualified Y2026.D03
import qualified Y2026.D02
import qualified Y2026.D01

days :: [[IO ()]]
days = reverse $ drop 1
  [ []  -- simplify editing;
  , Y2026.D09.solutions
  , Y2026.D08.solutions
  , Y2026.D07.solutions
  , Y2026.D06.solutions
  , Y2026.D05.solutions
  , Y2026.D04.solutions
  , Y2026.D03.solutions
  , Y2026.D02.solutions
  , Y2026.D01.solutions
  ]
