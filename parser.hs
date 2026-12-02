module Main (main, parseProgram, Instruction(..)) where

import Control.Exception (IOException, try)
import Data.Bits ((.|.))
import Data.Char (isDigit, isSpace)
import Data.List (find, isPrefixOf)
import Numeric (readDec, readHex)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout, utf8)

data Instruction
  = R String Int Int Int Int Int Int
  | I String Int Int Int Int Int
  | S String Int Int Int Int
  | B String Int Int Int Int
  | U String Int Int Int
  | J String Int Int
  | Fence Int Int
  | System String Int
  deriving (Eq, Show)

registerNames :: [(String, Int)]
registerNames =
  zip ["zero", "ra", "sp", "gp", "tp", "t0", "t1", "t2", "s0", "s1"] [0..9]
  ++ [("fp", 8)]
  ++ zip ["a" ++ show n | n <- [0 :: Int .. 7]] [10..17]
  ++ zip ["s" ++ show n | n <- [2 :: Int .. 11]] [18..27]
  ++ zip ["t" ++ show n | n <- [3 :: Int .. 6]] [28..31]

parseRegister :: String -> Either String Int
parseRegister name =
  case lookup name registerNames of
    Just number -> Right number
    Nothing -> case name of
      prefix:digits | prefix `elem` "xr" && not (null digits) && all isDigit digits ->
        case readDec digits of
          [(number, "")] | number <= 31 -> Right number
          _ -> bad
      _ -> bad
  where bad = Left ("неизвестный регистр '" ++ name ++ "'")

parseNumber :: String -> Either String Int
parseNumber input =
  case input of
    '-':rest -> negate <$> unsigned 2147483648 rest
    '+':rest -> unsigned 2147483647 rest
    _ -> unsigned 2147483647 input
  where
    unsigned limit text =
      let parsed = if "0x" `isPrefixOf` text || "0X" `isPrefixOf` text
                     then readHex (drop 2 text) else readDec text :: [(Integer, String)]
      in case parsed of
           [(value, "")] | value <= limit -> Right (fromInteger value)
           _ -> Left ("некорректное число '" ++ input ++ "'")

range :: String -> Int -> Int -> Int -> Either String Int
range message minimumValue maximumValue value
  | value >= minimumValue && value <= maximumValue = Right value
  | otherwise = Left message

immediate :: Int -> Int -> String -> Either String Int
immediate lo hi token = parseNumber token >>= range
  ("непосредственное значение должно быть от " ++ show lo ++ " до " ++ show hi) lo hi

offset :: Int -> Int -> String -> Either String Int
offset lo hi token = do
  value <- parseNumber token
  value' <- range "смещение перехода вне диапазона или не кратно 2" lo hi value
  if even value' then Right value' else Left "смещение перехода вне диапазона или не кратно 2"

fenceArg :: String -> Either String Int
fenceArg token
  | not (null token) && all isDigit token = parseNumber token >>= range "аргумент fence должен быть от 0 до 15" 0 15
  | not (null token) && all (`elem` "iorw") token = Right (foldr (.|.) 0 (map flag token))
  | otherwise = Left ("некорректный аргумент fence '" ++ token ++ "'")
  where
    flag 'w' = 1
    flag 'r' = 2
    flag 'o' = 4
    flag 'i' = 8
    flag _ = 0

rCodes :: [(String, (Int, Int))]
rCodes =
  zip ["add", "sll", "slt", "sltu", "xor", "srl", "or", "and"] [(n, 0) | n <- [0..7]]
  ++ [("sub", (0, 32)), ("sra", (5, 32))]
  ++ zip ["mul", "mulh", "mulhsu", "mulhu", "div", "divu", "rem", "remu"] [(n, 1) | n <- [0..7]]

iCodes :: [(String, Int)]
iCodes = zip ["addi", "slti", "sltiu", "xori", "ori", "andi", "slli", "srli", "srai"] [0, 2, 3, 4, 6, 7, 1, 5, 5]

branchCodes :: [(String, Int)]
branchCodes = zip ["beq", "bne", "blt", "bge", "bltu", "bgeu"] [0, 1, 4, 5, 6, 7]

loadCodes :: [(String, Int)]
loadCodes = zip ["lb", "lh", "lw", "lbu", "lhu"] [0, 1, 2, 4, 5]

storeCodes :: [(String, Int)]
storeCodes = zip ["sb", "sh", "sw"] [0, 1, 2]

parseInstruction :: String -> [String] -> Either String Instruction
parseInstruction name operands
  | Just (f3, f7) <- lookup name rCodes = do
      (rd, rs1, rs2) <- args3
      R name 51 <$> parseRegister rd <*> pure f3 <*> parseRegister rs1 <*> parseRegister rs2 <*> pure f7
  | Just f3 <- lookup name iCodes = do
      (rd, rs1, imm) <- args3
      shift <- if name `elem` ["slli", "srli", "srai"]
                 then immediate 0 31 imm else immediate (-2048) 2047 imm
      I name 19 <$> parseRegister rd <*> pure f3 <*> parseRegister rs1
        <*> pure (if name == "srai" then shift + 1024 else shift)
  | Just f3 <- lookup name branchCodes = do
      (rs1, rs2, imm) <- args3
      B name f3 <$> parseRegister rs1 <*> parseRegister rs2 <*> offset (-4096) 4094 imm
  | Just f3 <- lookup name loadCodes = do
      (rd, imm, rs1) <- args3
      I name 3 <$> parseRegister rd <*> pure f3 <*> parseRegister rs1 <*> immediate (-2048) 2047 imm
  | Just f3 <- lookup name storeCodes = do
      (rs2, imm, rs1) <- args3
      S name f3 <$> parseRegister rs1 <*> parseRegister rs2 <*> immediate (-2048) 2047 imm
  | name == "lui" || name == "auipc" = do
      (rd, imm) <- args2
      U name (if name == "lui" then 55 else 23) <$> parseRegister rd <*> immediate (-524288) 1048575 imm
  | name == "jal" = do
      (rd, imm) <- args2
      J name <$> parseRegister rd <*> offset (-1048576) 1048574 imm
  | name == "jalr" = do
      (rd, rs1, imm) <- args3
      I name 103 <$> parseRegister rd <*> pure 0 <*> parseRegister rs1 <*> immediate (-2048) 2047 imm
  | name == "fence" = do
      case operands of
        [] -> Right (Fence 15 15)
        _ -> do
          (predFlags, succFlags) <- args2
          Fence <$> fenceArg predFlags <*> fenceArg succFlags
  | name `elem` ["ecall", "ebreak", "pause", "fence.tso", "nop"] = do
      _ <- count 0
      Right (System name (if name `elem` ["ecall", "ebreak"] then 115 else 15))
  | otherwise = Left ("неизвестная инструкция '" ++ name ++ "'")
  where
    args2 = do
      _ <- count 2
      case operands of
        [first, second] -> Right (first, second)
        _ -> Left "внутренняя ошибка разбора"
    args3 = do
      _ <- count 3
      case operands of
        [first, second, third] -> Right (first, second, third)
        _ -> Left "внутренняя ошибка разбора"
    count expected
      | length operands == expected = Right operands
      | otherwise = Left ("инструкция '" ++ name ++ "': ожидается " ++ show expected
                          ++ " операнд(а), получено " ++ show (length operands))

tokens :: String -> [String]
tokens = words . map separator . takeComment
  where
    separator c | isSpace c || c `elem` ",()" = ' '
                | otherwise = c
    takeComment line =
      let positions = [length prefix | marker <- ["#", "//", ";"],
                       prefix <- maybe [] pure (maybePrefix marker line)]
      in take (if null positions then length line else minimum positions) line
    maybePrefix marker line =
      case find (isPrefixOf marker . (`drop` line)) [0..length line] of
        Just index -> Just (take index line)
        Nothing -> Nothing

parseProgram :: String -> Either String [Instruction]
parseProgram source = traverse parseLine (filter (not . null . snd . snd) numbered)
  where
    numbered = zip [1 :: Int ..] [(line, tokens line) | line <- lines source]
    parseLine (number, (line, name:operands)) =
      let actual = case operands of
            [rd, imm, rs1] | name == "jalr" && '(' `elem` line -> [rd, rs1, imm]
            _ -> operands
      in case parseInstruction name actual of
        Left message -> Left ("строка " ++ show number ++ ": " ++ message)
        Right instruction -> Right instruction
    parseLine _ = Left "пустая строка"

main :: IO ()
main = do
  hSetEncoding stderr utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["--asm", filename] -> do
      result <- try (readFile filename >>= \source -> length source `seq` pure source) :: IO (Either IOException String)
      case result of
        Left _ -> failWith ("не удалось открыть или прочитать файл '" ++ filename ++ "'")
        Right source -> case parseProgram source of
          Left message -> failWith message
          Right instructions -> mapM_ print instructions
    _ -> failWith "укажите файл программы: --asm <файл>"
  where
    failWith message = hPutStrLn stderr ("Ошибка: " ++ message) >> exitFailure
