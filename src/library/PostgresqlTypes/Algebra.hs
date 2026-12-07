module PostgresqlTypes.Algebra where

import qualified Data.Attoparsec.Text as Attoparsec
import Data.ByteString (ByteString)
import Data.Tagged (Tagged (..), untag)
import Data.Text (Text)
import Data.Word (Word32)
import Prelude
import qualified PtrPeeker
import qualified PtrPoker.Write as Write
import TextBuilder (TextBuilder)
import qualified TextBuilder

-- | Evidence that a type maps to a PostgreSQL primitive type.
class IsPrimitive a where
  -- | PostgreSQL schema name, if applicable.
  schemaName :: Tagged a (Maybe Text)

  -- | PostgreSQL type name.
  typeName :: Tagged a Text

  -- | PostgreSQL type OID, if known at compile time.
  baseOid :: Tagged a (Maybe Word32)
  baseOid = Tagged Nothing

  -- | PostgreSQL array type OID, if known at compile time.
  arrayOid :: Tagged a (Maybe Word32)
  arrayOid = Tagged Nothing

  -- | Static type parameters. E.g., the @n@ in @char(n)@.
  typeParams :: Tagged a [Text]
  typeParams = Tagged []

  -- | Get the PostgreSQL type signature for a given Haskell type.
  --
  -- In case of parameterized types, the type parameters are included in the signature.
  --
  -- Examples:
  --
  -- - @int8@
  -- - @bpchar(10)@
  -- - @"char"@
  typeSignature :: Tagged a Text
  typeSignature =
    let params = untag (typeParams @a)
        name = untag (typeName @a)
     in Tagged
          if null params
            then name
            else
              TextBuilder.toText
                ( mconcat
                    [ TextBuilder.text name,
                      "(",
                      TextBuilder.intercalateMap ", " TextBuilder.text params,
                      ")"
                    ]
                )

  -- | Represent the value in PostgreSQL textual format.
  textualEncoder :: a -> TextBuilder.TextBuilder

  -- | Decode the value from PostgreSQL textual format.
  textualDecoder :: Attoparsec.Parser a

-- | Evidence that a type has a PostgreSQL binary wire format.
--
-- Not every PostgreSQL type supports binary transmission - some only have
-- textual @send@\/@receive@ functions registered on the server. The absence
-- of an instance of this class signals that the type is textual-only.
class (IsPrimitive a) => IsBinaryPrimitive a where
  -- | Encode the value in PostgreSQL binary format.
  binaryEncoder :: a -> Write.Write

  -- | Decode the value from PostgreSQL binary format.
  binaryDecoder :: PtrPeeker.Variable (Either DecodingError a)

-- | Evidence that a type can be used as an element of a PostgreSQL range type.
class (IsPrimitive a, Ord a) => IsRangeElement a where
  -- | PostgreSQL range type name.
  rangeTypeName :: Tagged a Text

  -- | Statically known OID for the range type.
  rangeBaseOid :: Tagged a (Maybe Word32)

  -- | Statically known OID for the range array-type.
  rangeArrayOid :: Tagged a (Maybe Word32)

  -- | Successor of an element of a discrete subtype.
  --
  -- PostgreSQL normalizes ranges of discrete subtypes (e.g., @int4range@, @daterange@) to the
  -- @[lower,upper)@ form by replacing an exclusive bound with the inclusive one at its successor.
  -- Continuous subtypes (e.g., @numrange@, @tsrange@) are not normalized and thus have no answer here,
  -- which is what the default of 'Nothing' signals.
  --
  -- The inner 'Maybe' is 'Nothing' when the element has no successor,
  -- in which case the canonical bound becomes unbounded.
  rangeElementSuccessor :: Maybe (a -> Maybe a)
  rangeElementSuccessor = Nothing

-- | Evidence that a type can be used as an element of a PostgreSQL multirange type.
class (IsRangeElement a) => IsMultirangeElement a where
  -- | PostgreSQL multirange type name.
  multirangeTypeName :: Tagged a Text

  -- | Statically known OID for the multirange type.
  multirangeBaseOid :: Tagged a (Maybe Word32)

  -- | Statically known OID for the multirange array-type.
  multirangeArrayOid :: Tagged a (Maybe Word32)

data DecodingError = DecodingError
  { location :: [Text],
    reason :: DecodingErrorReason
  }
  deriving stock (Show, Eq)

data DecodingErrorReason
  = ParsingDecodingErrorReason
      -- | Details.
      Text
      -- | Input.
      ByteString
  | UnexpectedValueDecodingErrorReason
      -- | Expected.
      Text
      -- | Actual.
      Text
  | -- | Unsupported server-side value.
    --
    -- Useful for defining decoders on a narrower type than the underlying PostgreSQL type.
    --
    -- This one does not signal a problem with the data itself, but rather that the data does not meet
    -- the additional constraints imposed by the refinement.
    UnsupportedValueDecodingErrorReason
      -- | Details.
      Text
      -- | Value.
      Text
  deriving stock (Show, Eq)
