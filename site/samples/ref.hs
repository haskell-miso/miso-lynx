dragRef :: MainThreadRef Int
dragRef = mainThreadRef 0
{-# NOINLINE dragRef #-}
