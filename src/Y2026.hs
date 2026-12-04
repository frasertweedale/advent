module Y2026 (days) where

import qualified Y2026.D03
import qualified Y2026.D01

days :: [[IO ()]]
days = reverse $ drop 1
  [ []  -- simplify editing;
  , Y2026.D03.solutions
  , []  -- D02
  , Y2026.D01.solutions
  ]
