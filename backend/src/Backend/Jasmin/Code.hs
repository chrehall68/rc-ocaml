-- Fragments of Jasmin method bodies, and the JVM limits on whole methods.
module Backend.Jasmin.Code
  ( Code,
    instruction,
    label,
    alternatives,
    method,
  )
where

import Control.Monad (when)
import Data.List (isSuffixOf)
import qualified Data.Map.Strict as Map
import Text.Read (readMaybe)

-- Stack heights are measured in JVM slots. Double and long use two slots.
-- Each compiled expression leaves only its result above the incoming stack.
data Code = Code {delta :: Int, peak :: Int, render :: [String] -> [String]}

instance Semigroup Code where
  first <> second =
    Code
      (delta first + delta second)
      (max (peak first) (delta first + peak second))
      (render first . render second)

instance Monoid Code where
  mempty = Code 0 0 id

instruction :: Int -> String -> Code
instruction change name = Code change (max 0 change) (("  " ++ name) :)

label :: String -> Code
label name = Code 0 0 ((name ++ ":") :)

-- The first arm ends in a jump. The second starts at the same incoming
-- height as the first, and their result types agree at the join.
alternatives :: Code -> Code -> Code
alternatives first second =
  Code
    (delta second)
    (max (peak first) (peak second))
    (render first . render second)

-- Render one method, checking it against the JVM's limits.
method :: String -> Int -> Code -> String -> Either String [String]
method signature locals code returnInstruction = do
  when (locals > 65535 || peak code > 65535) $ Left "JVM method exceeds the stack or locals limit"
  let body = render code ["  " ++ returnInstruction]
  validateBytecode body
  pure $
    [ ".method " ++ signature,
      "  .limit stack " ++ show (peak code),
      "  .limit locals " ++ show locals
    ]
      ++ body
      ++ [".end method"]

-- JVM methods may contain at most 65,535 bytes of code, and the branches we
-- emit use signed 16-bit offsets. Use upper bounds for ldc and local access
-- sizes where Jasmin chooses the final instruction encoding.
validateBytecode :: [String] -> Either String ()
validateBytecode body = do
  sizes <- mapM bytecodeSize body
  let positions = init (scanl (+) 0 sizes)
      total = sum sizes
      targets = Map.fromList [(init line, offset) | (line, offset) <- zip body positions, ":" `isSuffixOf` line]
  when (total > 65535) $ Left "JVM method exceeds the 65,535-byte code limit"
  mapM_ (checkBranch targets) (zip body positions)
  where
    checkBranch targets (line, offset) = case words line of
      [op, target] | op `elem` branches -> case Map.lookup target targets of
        Nothing -> Left ("Missing JVM branch label " ++ target)
        Just destination ->
          when (destination - offset < -32768 || destination - offset > 32767) $
            Left ("JVM branch to " ++ target ++ " exceeds the 16-bit offset limit")
      _ -> Right ()

-- the instructions that jump to a label
branches :: [String]
branches =
  ["goto"]
    ++ ["if" ++ condition | condition <- conditions]
    ++ ["if_icmp" ++ condition | condition <- conditions]
    ++ ["if_acmpeq", "if_acmpne"]
  where
    conditions = ["eq", "ne", "lt", "le", "gt", "ge"]

bytecodeSize :: String -> Either String Int
bytecodeSize line
  | ":" `isSuffixOf` line = Right 0
  | otherwise = case words line of
      [op] | op `elem` oneByte -> Right 1
      [op, _] | op `elem` branches -> Right 3
      [op, slot] | op `elem` localAccess -> case readMaybe slot of
        Just n | n >= (0 :: Int) && n <= 65535 -> Right (if n <= 255 then 2 else 4)
        _ -> Left ("Invalid JVM local index " ++ slot)
      (op : _) | op `elem` ["ldc", "ldc2_w", "getstatic", "invokevirtual", "invokestatic", "invokespecial", "anewarray", "new", "checkcast", "getfield", "putfield"] -> Right 3
      _ -> Left ("Unknown JVM instruction size for " ++ line)
  where
    oneByte =
      [ "return",
        "pop",
        "pop2",
        "lcmp",
        "dcmpl",
        "dcmpg",
        "ixor",
        "ladd",
        "lsub",
        "lmul",
        "ldiv",
        "dadd",
        "dsub",
        "dmul",
        "ddiv",
        "dneg",
        "lneg",
        "lrem",
        "lxor",
        "d2l",
        "l2d",
        "lshl",
        "lshr",
        "lconst_1",
        "dconst_0",
        "dconst_1",
        "iconst_0",
        "iconst_1",
        "aconst_null",
        "areturn",
        "dup",
        "aastore",
        "aaload",
        "arraylength"
      ]
    localAccess = ["iload", "istore", "lload", "lstore", "dload", "dstore", "aload", "astore"]
