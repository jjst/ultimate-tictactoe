module ReviewConfig exposing (config)

import NoUnused.CustomTypeConstructorArgs
import NoUnused.Dependencies
import NoUnused.Patterns
import NoUnused.Variables
import Review.Rule exposing (Rule)


config : List Rule
config =
    [ NoUnused.CustomTypeConstructorArgs.rule
    , NoUnused.Dependencies.rule
    , NoUnused.Patterns.rule
    , NoUnused.Variables.rule
    ]
