#r "nuget:RProvider,3.0.0"

open RProvider
open RProvider.``base``
open RProvider.zoo

R.c (1., 2., 3)

R.as_zoo (R.c (1, 2, 3))
