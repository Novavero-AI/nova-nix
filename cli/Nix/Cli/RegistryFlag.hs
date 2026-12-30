-- | The command line's flags that map flakes to others, as entries of the
-- flake registries that are looked at before all others.
module Nix.Cli.RegistryFlag
  ( RegistryFlag (..),
    registryFlag,
  )
where

-- | A flag that maps flakes, its values as the command line spells them.
data RegistryFlag
  = -- | @--override-flake FROM TO@: what refers to the one flake refers to the
    -- other.
    OverrideFlake !String !String
  | -- | @--inputs-from REF@: each input of a flake, by its name, is what the
    -- flake locks it to.
    InputsFrom !String
  deriving (Eq, Show)

-- | The flag at the head of the arguments, where it is one of these: with the
-- arguments after it, or refused where it is short of a value.
registryFlag :: [String] -> Maybe (Either String (RegistryFlag, [String]))
registryFlag arguments = case arguments of
  "--override-flake" : from : to : rest -> Just (Right (OverrideFlake from to, rest))
  "--override-flake" : _ -> Just (Left "--override-flake requires two flake references")
  "--inputs-from" : ref : rest -> Just (Right (InputsFrom ref, rest))
  ["--inputs-from"] -> Just (Left "--inputs-from requires a value")
  _ -> Nothing
