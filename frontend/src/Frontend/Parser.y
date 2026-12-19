{
-- job of parser = create an AST that represents the source
-- and desugar any names so that the intermediate tier doesn't need to know
-- about any name desugaring (ie with prefixes)

module Frontend.Parser where
-- Import any AST or token types needed here
import Frontend.Ast
import Frontend.Tokens
import Data.Char
import Data.Maybe
import Data.List.NonEmpty (NonEmpty(..), (<|))
import qualified Data.List.NonEmpty  as NonEmpty
}

%monad { ParseResult } { (>>=) } { return }
%name parseRaw Program
%name parsePatternRaw Pattern
%tokentype { Token }
%error { parseError }
%expect 0

-- lowest precedence first
-- see https://ocaml.org/manual/5.3/expr.html#ss%3Aprecedence-and-associativity
-- and see https://github.com/ocaml/ocaml/blob/a76fb1de949d320f35ce29d84d8181a7e2541f22/parsing/parser.mly#L893
%nonassoc BELOW_COMMA
%nonassoc below_SEMI  -- for SeqExpr -> Expr, so an Expr at the end of a SeqExpr grabs as much as it can
%nonassoc ';'
%nonassoc WITH  -- below '|'
%nonassoc THEN                          -- below ELSE
%nonassoc ELSE                          -- this forces else to go with closest unmatched then
%right ':=' '<-'
%nonassoc below_BAR  -- for PatternMatching -> MatchCase, so a `|` goes to the innermost match
%left '|'
%left ','
%right PREC_OR OR '||'
%right PREC_AND '&' '&&'
%left PREC_INFIX0 INFIXOP0 '=' '<' '>' '!='
%right PREC_INFIX1 INFIXOP1
%right '::'
%left PREC_INFIX2 INFIXOP2 '+' '+.' '-' '-.'
%left PREC_INFIX3 INFIXOP3 '*' MOD LAND LOR LXOR
%right PREC_INFIX4 INFIXOP4 LSL LSR ASR
%nonassoc NEGATE_OP -- for prefix negation
%nonassoc CONSTR_APPLICATION -- for constructors, polymorphic variants, and function applications
%left HASHOP
%nonassoc BELOW_DOT -- for module paths followed by a `.`
%left '.'
%nonassoc PREC_PREFIX -- prefix operators bind tighter than `.`, so `!r.x` is `(!r).x`

%token
      -- literals and identifiers
      INT         { Token { token_type = TokenInt $$ } }
      DOUBLE      { Token { token_type = TokenDouble $$ } }
      CHAR        { Token { token_type = TokenChar $$ } }
      STRING      { Token { token_type = TokenString $$ } }
      LABEL       { Token { token_type = TokenLabel $$ } }
      OPTLABEL    { Token { token_type = TokenOptionalLabel $$ } }
      UIDENT      { Token { token_type = TokenCapitalizedIdentifier $$ } }
      LIDENT      { Token { token_type = TokenLowercaseIdentifier $$ } }
      INFIXOP0    { Token { token_type = TokenInfix0 $$ } }
      INFIXOP1    { Token { token_type = TokenInfix1 $$ } }
      INFIXOP2    { Token { token_type = TokenInfix2 $$ } }
      INFIXOP3    { Token { token_type = TokenInfix3 $$ } }
      INFIXOP4    { Token { token_type = TokenInfix4 $$ } }
      HASHOP      { Token { token_type = TokenHashOp $$ } }
      PREFIX      { Token { token_type = TokenPrefix $$ } }

      -- keywords
      AND         { Token { token_type = TokenAnd } }
      AS          { Token { token_type = TokenAs } }
      ASR         { Token { token_type = TokenAsr } }
      ASSERT      { Token { token_type = TokenAssert } }
      BEGIN       { Token { token_type = TokenBegin } }
      CLASS       { Token { token_type = TokenClass } }
      CONSTRAINT  { Token { token_type = TokenConstraint } }
      DO          { Token { token_type = TokenDo } }
      DONE        { Token { token_type = TokenDone } }
      DOWNTO      { Token { token_type = TokenDownto } }
      ELSE        { Token { token_type = TokenElse } }
      END         { Token { token_type = TokenEnd } }
      EXCEPTION   { Token { token_type = TokenException } }
      EXTERNAL    { Token { token_type = TokenExternal } }
      FALSE       { Token { token_type = TokenFalse } }
      FOR         { Token { token_type = TokenFor } }
      FUN         { Token { token_type = TokenFun } }
      FUNCTION    { Token { token_type = TokenFunction } }
      FUNCTOR     { Token { token_type = TokenFunctor } }
      IF          { Token { token_type = TokenIf } }
      IN          { Token { token_type = TokenIn } }
      INCLUDE     { Token { token_type = TokenInclude } }
      INHERIT     { Token { token_type = TokenInherit } }
      INITIALIZER { Token { token_type = TokenInitializer } }
      LAND        { Token { token_type = TokenLand } }
      LAZY        { Token { token_type = TokenLazy } }
      LET         { Token { token_type = TokenLet } }
      LOR         { Token { token_type = TokenLor } }
      LSL         { Token { token_type = TokenLsl } }
      LSR         { Token { token_type = TokenLsr } }
      LXOR        { Token { token_type = TokenLxor } }
      MATCH       { Token { token_type = TokenMatch } }
      METHOD      { Token { token_type = TokenMethod } }
      MOD         { Token { token_type = TokenMod } }
      MODULE      { Token { token_type = TokenModule } }
      MUTABLE     { Token { token_type = TokenMutable } }
      NEW         { Token { token_type = TokenNew } }
      NONREC      { Token { token_type = TokenNonrec } }
      OBJECT      { Token { token_type = TokenObject } }
      OF          { Token { token_type = TokenOf } }
      OPEN        { Token { token_type = TokenOpen } }
      OR          { Token { token_type = TokenOr } }
      PRIVATE     { Token { token_type = TokenPrivate } }
      REC         { Token { token_type = TokenRec } }
      SIG         { Token { token_type = TokenSig } }
      STRUCT      { Token { token_type = TokenStruct } }
      THEN        { Token { token_type = TokenThen } }
      TO          { Token { token_type = TokenTo } }
      TRUE        { Token { token_type = TokenTrue } }
      TRY         { Token { token_type = TokenTry } }
      TYPE        { Token { token_type = TokenType } }
      VAL         { Token { token_type = TokenVal } }
      VIRTUAL     { Token { token_type = TokenVirtual } }
      WHEN        { Token { token_type = TokenWhen } }
      WHILE       { Token { token_type = TokenWhile } }
      WITH        { Token { token_type = TokenWith } }

      -- keyword symbols
      '!='        { Token { token_type = TokenPhysicalNE } }
      '#'         { Token { token_type = TokenHash } }
      '&'         { Token { token_type = TokenAmpersand } }
      '&&'        { Token { token_type = TokenAmpersandAmpersand } }
      QUOTE       { Token { token_type = TokenQuote } } -- single quote
      '('         { Token { token_type = TokenLParen } }
      ')'         { Token { token_type = TokenRParen } }
      '*'         { Token { token_type = TokenStar } }
      '+'         { Token { token_type = TokenPlus } }
      '+.'        { Token { token_type = TokenPlusDot } }
      ','         { Token { token_type = TokenComma } }
      '-'         { Token { token_type = TokenMinus } }
      '-.'        { Token { token_type = TokenMinusDot } }
      '->'        { Token { token_type = TokenArrow } }
      '.'         { Token { token_type = TokenDot } }
      '..'        { Token { token_type = TokenDotDot } }
      '.~'        { Token { token_type = TokenDotTilde } }
      ':'         { Token { token_type = TokenColon } }
      '::'        { Token { token_type = TokenColonColon } }
      ':='        { Token { token_type = TokenColonEq } }
      ':>'        { Token { token_type = TokenColonGt } }
      ';'         { Token { token_type = TokenSemi } }
      ';;'        { Token { token_type = TokenSemiSemi } }
      '<'         { Token { token_type = TokenLt } }
      '<-'        { Token { token_type = TokenLeftArrow } }
      '='         { Token { token_type = TokenEq } }
      '>'         { Token { token_type = TokenGt } }
      '>]'        { Token { token_type = TokenGtRBracket } }
      '>}'        { Token { token_type = TokenGtRBrace } }
      '?'         { Token { token_type = TokenQuestion } }
      '['         { Token { token_type = TokenLBracket } }
      '[<'        { Token { token_type = TokenLBracketLt } }
      '[>'        { Token { token_type = TokenLBracketGt } }
      '[|'        { Token { token_type = TokenLBracketPipe } }
      ']'         { Token { token_type = TokenRBracket } }
      '_'         { Token { token_type = TokenUnderscore } }
      BACKTICK    { Token { token_type = TokenBacktick } }
      '{'         { Token { token_type = TokenLBrace } }
      '{<'        { Token { token_type = TokenLBraceLt } }
      '|'         { Token { token_type = TokenPipe } }
      '|]'        { Token { token_type = TokenPipeRBracket } }
      '||'        { Token { token_type = TokenPipePipe } }
      '}'         { Token { token_type = TokenRBrace } }
      '~'         { Token { token_type = TokenTilde } }

      EOF         { Token { token_type = TokenEOF } }

%%

-- Define your BNF grammar rules here

-- Macros for faster development
-- allows equivalent of p?
opt(p)
  : p          { Just $1 }
  | {- empty -} { Nothing }

-- allows equivalent of p*
many(p) 
  :  {- empty -}   { [] }
  | p many(p)  { $1 : $2 }

-- allows equivalent of p+
many1(p)
  : p              { [$1] }
  | p many1(p) { $1 : $2 }

-- 11.3 Names (https://ocaml.org/manual/5.3/names.html)

-- naming objects
ValueName
  : LIDENT                      { $1 }
  | '(' OperatorName ')'        { $2 }

OperatorName
  : PREFIX                      { $1 }
  | InfixOp                     { $1 }

-- infix operators, grouped by precedence level (see precedence table at
-- the top, and https://ocaml.org/manual/5.3/expr.html#ss:precedence-and-associativity).
-- Each level is its own nonterminal so that expressions can give each level a precedence
InfixOp
  : InfixOpOr                   { $1 }
  | InfixOpAnd                  { $1 }
  | InfixOp0                    { $1 }
  | InfixOp1                    { $1 }
  | InfixOp2                    { $1 }
  | InfixOp3                    { $1 }
  | InfixOp4                    { $1 }
  | ':='                        { ":=" }
  | HASHOP                      { $1 }

InfixOpOr
  : OR                          { "or" }
  | '||'                        { "||" }

InfixOpAnd
  : '&'                         { "&" }
  | '&&'                        { "&&" }

InfixOp0
  : INFIXOP0                    { $1 }
  | '='                         { "=" }
  | '!='                        { "!=" }
  | '<'                         { "<" }
  | '>'                         { ">" }

InfixOp1
  : INFIXOP1                    { $1 }

InfixOp2
  : INFIXOP2                    { $1 }
  | '+'                         { "+" }
  | '+.'                        { "+." }
  | '-'                         { "-" }
  | '-.'                        { "-." }

InfixOp3
  : INFIXOP3                    { $1 }
  | '*'                         { "*" }
  | MOD                         { "mod" }
  | LAND                        { "land" }
  | LOR                         { "lor" }
  | LXOR                        { "lxor" }

InfixOp4
  : INFIXOP4                    { $1 }
  | LSL                         { "lsl" }
  | LSR                         { "lsr" }
  | ASR                         { "asr" }

ConstrName      : UIDENT        { $1 }
TagName         : UIDENT        { $1 }
TypeconstrName  : LIDENT        { $1 }
FieldName       : LIDENT        { $1 }
ModuleName      : UIDENT        { $1 }
ModtypeName     : UIDENT        { $1 }
                | LIDENT        { $1 }
ClassName       : LIDENT        { $1 }
InstVarName     : LIDENT        { $1 }
MethodName      : LIDENT        { $1 }

-- referring to named objects
-- ValuePath and Constr both start with a module path, so they share ModulePath
-- and only diverge after the last `.` (LIDENT/operator => value, otherwise the
-- final UIDENT of the path is the constructor)
ValuePath
  : ValueName                   { Path Nothing $1 }
  | ModulePath '.' ValueName    { Path (Just $1) $3 }

Constr
  : ModulePath %prec BELOW_DOT  { constrOfPath $1 }

Typeconstr
  : TypeconstrName                          { ExtendedPath Nothing $1 }
  | ExtendedModuleName '.' Typeconstr       { qualifyType $1 $3 }

Field
  : FieldName                   { Path Nothing $1 }
  | ModulePath '.' FieldName    { Path (Just $1) $3 }

ModtypePath
  : ModtypeName                             { ExtendedPath Nothing $1 }
  | ExtendedModulePath '.' ModtypeName      { ExtendedPath (Just $1) $3 }

ClassPath
  : ClassName                   { Path Nothing $1 }
  | ModulePath '.' ClassName    { Path (Just $1) $3 }

ClasstypePath
  : ClassName                               { ExtendedPath Nothing $1 }
  | ExtendedModulePath '.' ClassName        { ExtendedPath (Just $1) $3 }

ModulePath
  : ModuleName                  { ModulePath [$1] }
  | ModulePath '.' ModuleName   { appendModule $1 $3 }

DotExtendedModuleName : '.' ExtendedModuleName { $2 }
ExtendedModulePath
  : ExtendedModuleName many(DotExtendedModuleName)                  { ExtendedModulePath ($1 : $2) }

ExtendedModuleName
  : ModuleName                                      { ExtendedModuleName $1 [] }
  | ExtendedModuleName '(' ExtendedModulePath ')'   { applyFunctor $1 $3 }

-- 11.4 Type Expressions (https://ocaml.org/manual/5.3/types.html)
-- These forms allow type constraints in expressions, patterns, and records.
-- Additional type forms can be added here as they are implemented.
TypeExpr
  : ArrowType                          { $1 }

ArrowType
  : TupleType '->' ArrowType           { TypeArrow $1 $3 }
  | TupleType                          { $1 }

TupleType
  : AppliedType                         { $1 }
  | AppliedType '*' AppliedType TypeTupleTail { TypeTuple ($1 : $3 : $4) }

TypeTupleTail
  : {- empty -}                         { [] }
  | '*' AppliedType TypeTupleTail       { $2 : $3 }

AppliedType
  : AtomicType                          { $1 }
  | AppliedType Typeconstr              { TypeApplication [$1] $2 }

AtomicType
  : Typeconstr                          { TypeName $1 }
  | '_'                                 { TypeExprWildcard }
  | QUOTE LIDENT                        { TypeVariable $2 }
  | '(' TypeExpr ')'                    { $2 }
  | '(' TypeExpr ',' TypeExpr TypeArgumentsTail ')' Typeconstr
                                        { TypeApplication ($2 : $4 : $5) $7 }

TypeArgumentsTail
  : {- empty -}                         { [] }
  | ',' TypeExpr TypeArgumentsTail      { $2 : $3 }

-- 11.5 Constants (https://ocaml.org/manual/5.3/const.html)
-- had to break this up into multiple rules to avoid ambiguity
Constant
  : LiteralConstant      { $1 }
  | BACKTICK TagName     { ConstantPolymorphicVariant $2 }
  | Constr               { ConstantVariant $1 }

-- constants that can't be confused with constructor application
LiteralConstant
  : INT                  { ConstantInt $1 }
  | DOUBLE               { ConstantDouble $1 }
  | CHAR                 { ConstantChar $1 }
  | STRING               { ConstantString $1 }
  | FALSE                { ConstantBool False }
  | TRUE                 { ConstantBool True }
  | '(' ')'              { ConstantUnit }
  | BEGIN END            { ConstantUnit }
  | '[' ']'              { ConstantList }
  | '[|' '|]'            { ConstantArray }

-- 11.6 Patterns (https://ocaml.org/manual/5.3/patterns.html)
-- Each tier follows the OCaml precedence table: lazy binds tighter than
-- constructor/tag application, which binds tighter than ::, tuples, |, and as.
Pattern
  : OrPattern                           { $1 }
  | OrPattern AS ValueName              { PatternAlias $1 $3 }

OrPattern
  : TuplePattern                        { $1 }
  | OrPattern '|' TuplePattern          { PatternOr $1 $3 }

TuplePattern
  : ConsPattern                         { $1 }
  | ConsPattern ',' ConsPattern PatternTupleTail
                                        { PatternTuple ($1 : $3 : $4) }

PatternTupleTail
  : {- empty -}                         { [] }
  | ',' ConsPattern PatternTupleTail    { $2 : $3 }

ConsPattern
  : AppliedPattern                      { $1 }
  | AppliedPattern '::' ConsPattern     { PatternCons $1 $3 }

AppliedPattern
  : SimplePattern                       { $1 }
  | Constr AppliedPattern               { PatternVariant $1 $2 }
  | BACKTICK TagName AppliedPattern     { PatternPolymorphicVariant $2 $3 }
  | '#' Typeconstr                      { PatternType $2 }
  | LAZY SimplePattern                  { PatternLazy $2 }
  | EXCEPTION AppliedPattern            { PatternException $2 }

SimplePattern
  : ValueName                           { PatternVariable $1 }
  | '_'                                 { PatternWildcard }
  | INT                                 { PatternConstant (ConstantInt $1) }
  | '-' INT                             { PatternConstant (ConstantInt (negativeInt $2)) }
  | DOUBLE                              { PatternConstant (ConstantDouble $1) }
  | '-' DOUBLE                          { PatternConstant (ConstantDouble (negate $2)) }
  | CHAR                                { PatternConstant (ConstantChar $1) }
  | CHAR '..' CHAR                      { PatternRange $1 $3 }
  | STRING                              { PatternConstant (ConstantString $1) }
  | TRUE                                { PatternConstant (ConstantBool True) }
  | FALSE                               { PatternConstant (ConstantBool False) }
  | '(' ')'                             { PatternConstant ConstantUnit }
  -- Prefer an argument when another pattern starts immediately after a
  -- constructor/tag (e.g. Some Some x), including in function parameters.
  | Constr %shift                       { PatternConstant (ConstantVariant $1) }
  | BACKTICK TagName %shift             { PatternConstant (ConstantPolymorphicVariant $2) }
  | '(' Pattern ')'                     { $2 }
  | '(' Pattern ':' TypeExpr ')'        { PatternAnnotated $2 $4 }
  | '[' PatternElements ']'             { PatternList $2 }
  | '[|' PatternElements '|]'           { PatternArray $2 }
  | '{' RecordPatternFields '}'         { PatternRecord (fst $2) (snd $2) }
  | ModulePath '.' '(' ')'              { PatternLocalOpen $1 (PatternConstant ConstantUnit) }
  | ModulePath '.' '(' Pattern ')'      { PatternLocalOpen $1 $4 }
  | ModulePath '.' '[' PatternElements ']'  { PatternLocalOpen $1 (PatternList $4) }
  | ModulePath '.' '[|' PatternElements '|]' { PatternLocalOpen $1 (PatternArray $4) }
  | ModulePath '.' '{' RecordPatternFields '}' { PatternLocalOpen $1 (PatternRecord (fst $4) (snd $4)) }

PatternElements
  : {- empty -}                         { [] }
  | PatternElementList opt(';')         { $1 }

PatternElementList
  : Pattern                             { [$1] }
  | PatternElementList ';' Pattern      { $1 ++ [$3] }

RecordPatternFields
  : RecordPatternField RecordPatternTail
                                        { let (fields, open) = $2 in ($1 : fields, open) }

RecordPatternTail
  : {- empty -}                         { ([], False) }
  | ';'                                 { ([], False) }
  | ';' '_'                             { ([], True) }
  | ';' '_' ';'                         { ([], True) }
  | ';' RecordPatternField RecordPatternTail
                                        { let (fields, open) = $3 in ($2 : fields, open) }

RecordPatternField
  : Field                               { PatternField $1 Nothing (PatternVariable (pathName $1)) }
  | Field ':' TypeExpr                  { PatternField $1 (Just $3) (PatternVariable (pathName $1)) }
  | Field '=' Pattern                   { PatternField $1 Nothing $3 }
  | Field ':' TypeExpr '=' Pattern      { PatternField $1 (Just $3) $5 }
PolyTypeExpr
  : '}'             { TypeExprWildcard }

-- 11.7 Expressions (https://ocaml.org/manual/5.3/expr.html)
-- To avoid ambiguity, we've broken expressions up into tiers:
--   AtomExpr   - can be the head of a function application
--   SimpleExpr - can be an argument (an atom, or a nullary constructor/tag)
--   Expr       - everything else
--   SeqExpr    - one+ expressions separated by `;`
-- Arguments and constructor arguments are SimpleExprs, so that `f a b` can't
-- be read as `f (a b)`, `(f a) b`, or `f a b`. Also, nullary constructors aren't atoms,
-- so `C 1` can only be constructor application.
-- Sequences get their own tier too since `;` also separates lists, arrays, and record items.
-- thus to avoid ambiguity, we have to break Expr up into SeqExpr and Expr, and we
-- should use SeqExpr whenever `;` can only mean sequencing, and Expr everywhere else.
SeqExpr
  : Expr %prec below_SEMI     { $1 }
  -- At the top level, `e; let ...` could either end the sequence and start a
  -- `let` definition or continue it with a `let ... in` expression. Like OCaml,
  -- we always continue the sequence (OCaml rejects `x; let y = 1`).
  | Expr ';' %shift           { $1 }
  | Expr ';' SeqExpr          { ExprSequence $1 $3 }

Expr
  : SimpleExpr                { $1 }
  | ExprCommaList %prec BELOW_COMMA  { case reverse $1 of (a : b : rest) -> ExprTuple a b rest }
  | Constr SimpleExpr %prec CONSTR_APPLICATION  { ExprNonconstantVariant $1 $2 }
  | BACKTICK TagName SimpleExpr %prec CONSTR_APPLICATION  { ExprNonconstantPolymorphicVariant $2 $3 }
  | ExprConsList %prec BELOW_COMMA                  { ExprCons $1 }
  -- function application
  | AtomExpr many1(Argument)  { ExprFunctionApplication $1 $2 }
  -- unary minus and plus are named ~- and ~+ (and ~-. and ~+.) like in ocaml,
  -- so they can't be confused with the infix operators
  | '+' Expr %prec NEGATE_OP    { ExprPrefix "~+" $2 }
  | '+.' Expr %prec NEGATE_OP   { ExprPrefix "~+." $2 }
  | '-' Expr %prec NEGATE_OP    { ExprPrefix "~-" $2 }
  | '-.' Expr %prec NEGATE_OP  { ExprPrefix "~-." $2 }
  -- infix operators; need to list them all out to get precendence right
  | Expr ':=' Expr                       { ExprInfix ":=" $1 $3 }
  | Expr InfixOpOr Expr  %prec PREC_OR   { ExprInfix $2 $1 $3 }
  | Expr InfixOpAnd Expr %prec PREC_AND  { ExprInfix $2 $1 $3 }
  | Expr InfixOp0 Expr   %prec PREC_INFIX0  { ExprInfix $2 $1 $3 }
  | Expr InfixOp1 Expr   %prec PREC_INFIX1  { ExprInfix $2 $1 $3 }
  | Expr InfixOp2 Expr   %prec PREC_INFIX2  { ExprInfix $2 $1 $3 }
  | Expr InfixOp3 Expr   %prec PREC_INFIX3  { ExprInfix $2 $1 $3 }
  | Expr InfixOp4 Expr   %prec PREC_INFIX4  { ExprInfix $2 $1 $3 }
  | Expr HASHOP Expr                     { ExprInfix $2 $1 $3 }
  -- assignments to records and arrays (the reads are in AtomExpr, so they can be arguments)
  | AtomExpr '.' Field '<-' Expr    { ExprFieldAssignment $1 $3 $5 }
  | AtomExpr '.' '(' SeqExpr ')' '<-' Expr    { ExprArrayAssignment $1 $4 $7 }
  -- no need for the string assignment since that's now deprecated and a syntax error
  | IF SeqExpr THEN Expr              { ExprIf $2 $4 Nothing }
  | IF SeqExpr THEN Expr ELSE Expr    { ExprIf $2 $4 (Just $6) }
  | WHILE SeqExpr DO SeqExpr DONE     { ExprWhile $2 $4 }
  | FOR ValueName '=' SeqExpr TO SeqExpr DO SeqExpr DONE { ExprFor $2 $4 $6 $8 True }
  | FOR ValueName '=' SeqExpr DOWNTO SeqExpr DO SeqExpr DONE { ExprFor $2 $4 $6 $8 False }
  | MATCH SeqExpr WITH opt('|') PatternMatching { ExprMatch $2 $5 }
  | FUNCTION opt('|') PatternMatching { ExprFunction $3 }
  | FUN many1(Parameter) opt(ReturnTypeAnnotation) '->' SeqExpr { ExprLambda $2 $3 $5 }
  | TRY SeqExpr WITH opt('|') PatternMatching { ExprTry $2 $5 }
  | LetProduction IN SeqExpr { let (isRec, bindings) = $1 in ExprLet isRec bindings $3 }

LetBinding
  : Pattern '=' SeqExpr { letBindingFromPattern $1 $3 }
  | ValueName many1(Parameter) opt(AnnotatedTypeExpr) opt(AnnotatedTypeCoersionExpr) '=' SeqExpr { LetBindingTyped $1 $2 $3 $4 $6 }
  -- A bare name is already handled by Pattern. An unparameterized named
  -- binding takes this path only when a type constraint or coercion follows.
  | ValueName AnnotatedTypeExpr opt(AnnotatedTypeCoersionExpr) '=' SeqExpr { LetBindingTyped $1 [] (Just $2) $3 $5 }
  | ValueName AnnotatedTypeCoersionExpr '=' SeqExpr { LetBindingTyped $1 [] Nothing (Just $2) $4 }
  -- TODO: use poly type expr here once that poly type expr's get implemented
  -- but since that would cause shift reduce conflicts, we should only use the 'a 'b ... branch
  -- of poly type expr
  | ValueName ':' PolyTypeExpr '=' SeqExpr { LetBindingTyped $1 [] (Just $3) Nothing $5 }

LetBindingAnd
  : AND LetBinding { $2 }

LetProduction : LET opt(REC) LetBinding many(LetBindingAnd) { ((isJust $2), ($3 : $4)) }

SimpleExpr
  : AtomExpr                  { $1 }
  | Constr                    { ExprConstant (ConstantVariant $1) }
  | BACKTICK TagName          { ExprConstant (ConstantPolymorphicVariant $2) }

AtomExpr
  : LiteralConstant            { ExprConstant $1 }
  -- putting prefix here ensures that we get `(!f) x` from `!f x`
  | PREFIX AtomExpr %prec PREC_PREFIX  { ExprPrefix $1 $2 }
  | ValuePath                  { ExprPath $1 }
  | '(' SeqExpr ')'            { $2 }
  | BEGIN SeqExpr END          { $2 }
  | '(' SeqExpr ':' TypeExpr ')'  { ExprAnnotated $2 $4 }
  -- accessors for records, arrays, and strings; these bind tighter than function
  -- application, so `f r.x a.(0)` is `f (r.x) (a.(0))`
  | AtomExpr '.' Field                { ExprFieldAccess $1 $3 }
  | AtomExpr '.' '(' SeqExpr ')'      { ExprArrayAccess $1 $4 }
  | AtomExpr '.' '[' SeqExpr ']'      { ExprStringAccess $1 $4 }
  | '[' ExprList ']'   { ExprCons (NonEmpty.appendList $2 [(ExprConstant ConstantList)]) }
  | '[|' ExprList '|]' { ExprArray $2 }
  | '{' ExprFieldList '}'  { ExprRecord Nothing $2 }
  -- since `=` is an infix operator, `{ x = e ... }` would be ambiguous with `{ (x = e) with ... }`
  -- so we put this rule here instead
  | '{' SimpleExpr WITH ExprFieldList '}'  { ExprRecord (Just $2) $4 }

-- the resulting list is in reverse order of appearance in the tuple
ExprCommaList
  : Expr ',' Expr               { [$3, $1] }
  | ExprCommaList ',' Expr      { $3 : $1 }

ExprConsList
  : Expr '::' Expr                       { $1 :| [$3] }
  | Expr '::' ExprConsList               { $1 <| $3 }

ExprList
  : Expr ';' ExprList  { $1 <| $3 }
  | Expr ';'           { NonEmpty.singleton $1 }  -- it's ok to have a trailing `;`
  | Expr               { NonEmpty.singleton $1 }

AnnotatedTypeExpr
  : ':' TypeExpr { $2 }

-- The unparenthesized arrow ends a function's return type constraint.
-- Parenthesize an arrow type here: fun x : (int -> int) -> ...
ReturnTypeAnnotation
  : ':' TupleType { $2 }
AnnotatedTypeCoersionExpr
  : ':>' TypeExpr { $2 }

RecordField
  : Field          { RecordField $1 Nothing (ExprPath $1) }
  | Field AnnotatedTypeExpr { RecordField $1 (Just $2) (ExprPath $1) }
  | Field opt(AnnotatedTypeExpr) '=' Expr { RecordField $1 $2 $4 }
ExprFieldList
  : RecordField ';' ExprFieldList  { $1 : $3 }
  | RecordField ';'                 { [$1] } -- it's ok to have a trailing `;`
  | RecordField                     { [$1] }

-- LABEL/OPTLABEL already include the trailing `:` (`~x:`)
Argument
  : SimpleExpr           { UnlabeledArgument $1 }
  | '~' LIDENT           { LabeledArgument $2 Nothing }
  | LABEL SimpleExpr     { LabeledArgument $1 (Just $2) }
  | '?' LIDENT           { OptionalArgument $2 Nothing }
  | OPTLABEL SimpleExpr  { OptionalArgument $1 (Just $2) }

PatternMatching
  : MatchCase %prec below_BAR      { [$1] }
  | MatchCase '|' PatternMatching  { $1 : $3 }

MatchCase
  : Pattern '->' SeqExpr               { ($1, Nothing, $3) }
  | Pattern WHEN SeqExpr '->' SeqExpr  { ($1, Just $3, $5) }


ParameterExpr
 : '=' SeqExpr { $2 }
Parameter
  : Pattern    { ParameterPattern $1}
  | '~' LIDENT { ParameterLabel $2 Nothing Nothing }
  | '~' '(' LIDENT ')' { ParameterLabel $3 Nothing Nothing }
  | '~' '(' LIDENT ':' TypeExpr ')' { ParameterLabel $3 (Just $5) Nothing }
  | LABEL Pattern { ParameterLabel $1 Nothing (Just $2) }
  | '?' LIDENT  { ParameterOptional $2 Nothing Nothing }
  | '?' '(' LIDENT opt(AnnotatedTypeExpr) opt(ParameterExpr) ')'  { ParameterOptional $3 $4 $5 }
  | OPTLABEL Pattern { optionalPatternParameter $1 $2 }
  | OPTLABEL '(' Pattern '=' SeqExpr ')' { ParameterOptionalPattern $1 $3 Nothing (Just $5) }
  | OPTLABEL '(' Pattern ':' TypeExpr '=' SeqExpr ')' { ParameterOptionalPattern $1 $3 (Just $5) (Just $7) }


-- 11.8 Types and Exception Definitions (https://ocaml.org/manual/5.3/typedecl.html)
-- TODO: left out variance/injectivity annotations and the language extensions (private types, GADTs,
-- inline records, extensible variants). If we get time, come back and add these
TypeDefinition
  : TYPE opt(NONREC) TypeDef many(TypeDefAnd)    { TypeDefinition (isJust $2) ($3 : $4) }

TypeDefAnd
  : AND TypeDef                                  { $2 }

TypeDef
  : TypeParams TypeconstrName TypeInformation
      { let (eq, repr, cs) = $3 in TypeDef $1 $2 eq repr cs }

TypeParams
  : {- empty -}                                  { [] }
  | TypeParam                                    { [$1] }
  | '(' TypeParam many(CommaTypeParam) ')'       { $2 : $3 }

CommaTypeParam
  : ',' TypeParam                                { $2 }

TypeParam
  : QUOTE LIDENT                                 { $2 }

-- Have to spell out each combination here to avoid shift/reduce conflicts
TypeInformation
  : many(TypeConstraint)                                         { (Nothing, Nothing, $1) }
  | '=' TypeExpr many(TypeConstraint)                            { (Just $2, Nothing, $3) }
  | '=' TypeRepresentation many(TypeConstraint)                  { (Nothing, Just $2, $3) }
  | '=' TypeExpr '=' TypeRepresentation many(TypeConstraint)     { (Just $2, Just $4, $5) }

-- the leading `=` is consumed by TypeInformation.
-- the optional leading `|` is written out instead of using opt('|'), since an
-- empty opt('|') would have to be reduced before knowing whether a type
-- expression or a constructor follows the `=`
TypeRepresentation
  : ConstrDecls                                  { TypeVariant $1 }
  | '|' ConstrDecls                              { TypeVariant $2 }
  | '|'                                          { TypeVariant [] }  -- empty variant type
  | '{' FieldDecls '}'                           { TypeRecord $2 }

ConstrDecls
  : ConstrDecl                                   { [$1] }
  | ConstrDecls '|' ConstrDecl                   { $1 ++ [$3] }

ConstrDecl
  : ConstrDeclName                               { ConstrDecl $1 [] }
  | ConstrDeclName OF ConstrArgs                 { ConstrDecl $1 $3 }

ConstrDeclName
  : ConstrName                                   { $1 }
  | '[' ']'                                      { "[]" }
  | '(' '::' ')'                                 { "::" }

-- `of int * int` is two arguments, while `of (int * int)` is one tuple argument,
-- so each argument is an AppliedType rather than a full TypeExpr. This matches
-- OCaml, which also rejects an unparenthesized arrow such as `A of int -> int`.
ConstrArgs
  : AppliedType                                  { [$1] }
  | ConstrArgs '*' AppliedType                   { $1 ++ [$3] }

FieldDecls
  : FieldDecl                                    { [$1] }
  | FieldDecl ';'                                { [$1] }  -- trailing `;` is allowed
  | FieldDecl ';' FieldDecls                     { $1 : $3 }

-- TODO: once we have PolyTypeExprs, use those instead
FieldDecl
  : opt(MUTABLE) FieldName ':' TypeExpr          { FieldDecl (isJust $1) $2 $4 }

TypeConstraint
  : CONSTRAINT TypeExpr '=' TypeExpr             { TypeConstraint $2 $4 }

-- 11.9 Classes (https://ocaml.org/manual/5.3/classes.html)
-- TODO: fill out this section

-- 11.10 Module Types (https://ocaml.org/manual/5.3/modtypes.html)
-- TODO: fill out this section

-- 11.11 Module Expressions (https://ocaml.org/manual/5.3/modules.html)
-- The manual writes this as
--   { ;; } ( definition | expr ) { { ;; } definition | ;; expr } { ;; }
-- but written out literally it is ambiguous: in `;; ;; expr` the parser
-- can't tell which `;;` belongs to the `{ ;; }` run and which to `;; expr`.
-- so, instead, each run of `;;`s is attached to the item that follows it
-- (or ends the program).
ModuleItems
  : many(';;') DefinitionOrExpr ModuleItemTail { ModuleItems ($2 : $3) }

ModuleItemTail
  : {- empty -}                                 { [] }
  | many1(';;')                                 { [] }  -- allow for the trailing `;;`
  | Definition ModuleItemTail                   { (Definition $1) : $2 }
  | many1(';;') DefinitionOrExpr ModuleItemTail { $2 : $3 }


DefinitionOrExpr
  : Definition        { Definition $1 }
  | SeqExpr           { Expr $1 }

-- TODO: add the remaining definitions (let, external, exception, module, ...)
Definition
  : TypeDefinition    { DefinitionType $1 }
  | LetProduction     { let (isRec, bindings) = $1 in DefinitionLet isRec bindings }


-- 11.12 Compilation Units (https://ocaml.org/manual/5.3/compunit.html)

Program
  : UnitInterface UnitImplementation           { Program $1 $2 }

-- UnitInterface : many(Specification opt(';;'))             { $1 }
UnitInterface :                               { UnitInterface }

UnitImplementation : opt(ModuleItems)         { UnitImplementation $1 }


{

type ParseResult a = Either [Token] a
parseError :: [Token] -> ParseResult a
parseError = Left

parse :: [Token] -> Either String Program
parse = either (Left . renderParseError) Right . parseRaw

parsePattern :: [Token] -> Either String Pattern
parsePattern = either (Left . renderParseError) Right . parsePatternRaw

renderParseError :: [Token] -> String
renderParseError [] = "Parse error at end of input"
renderParseError (tok : _) = renderTokenError tok

renderTokenError :: Token -> String
renderTokenError tok =
  let (startLine, startCol) = start_position tok
      (endLine, endCol) = end_position tok
  in "Parse error on " ++ show (token_type tok) ++
     " at line " ++ show startLine ++ ", column " ++ show startCol ++
     " to line " ++ show endLine ++ ", column " ++ show endCol

-- Preserve complete items before an error, then resume at a possible module
-- item boundary. Delimiters prevent synchronization inside nested constructs.
parseRecovering :: [Token] -> ([String], Program)
parseRecovering tokens =
  let (errors, items) = recover tokens
      implementation = if null items then Nothing else Just (ModuleItems items)
  in (errors, Program UnitInterface (UnitImplementation implementation))
  where
    itemsOf (Program _ (UnitImplementation Nothing)) = []
    itemsOf (Program _ (UnitImplementation (Just (ModuleItems items))) ) = items

    recover [] = ([], [])
    recover ts = case parseRaw ts of
      Right program -> ([], itemsOf program)
      Left remaining ->
        let errorIndex = length ts - length remaining
            boundaries = itemBoundaries ts
            prefixes = [(n, p) | n <- boundaries, n > 0, n <= errorIndex,
                                  Right p <- [parseRaw (take n ts)]]
            (start, good) = case reverse prefixes of
              (n, p) : _ -> (n, itemsOf p)
              [] -> (0, [])
            next = [n | n <- boundaries, n > start, n >= errorIndex]
            diagnostic = case remaining of
              Token { token_type = TokenInvalid } : _ -> []
              [] -> ["Parse error at end of input"]
              tok : _ -> [renderTokenError tok]
            (moreErrors, moreItems) = case next of
              n : _ -> recover (drop n ts)
              [] -> ([], [])
        in (diagnostic ++ moreErrors, good ++ moreItems)

-- The grammar accepts adjacent definitions without ;;. A definition starter
-- outside delimiters is a candidate; the parser validates retained prefixes.
itemBoundaries :: [Token] -> [Int]
itemBoundaries = go 0 0 Nothing
  where
    go _ _ _ [] = []
    go index depth previous (Token { token_type = tok } : rest) =
      let startsExpression = previous `elem` map Just
            [TokenEq, TokenArrow, TokenIn, TokenThen, TokenElse, TokenDo,
             TokenSemi, TokenComma, TokenPipe, TokenLeftArrow]
          boundary = tok == TokenSemiSemi ||
            (depth == 0 && (tok == TokenType || (tok == TokenLet && not startsExpression)))
          depth' = case tok of
            TokenSemiSemi -> 0
            TokenLParen -> depth + 1
            TokenLBracket -> depth + 1
            TokenLBracketPipe -> depth + 1
            TokenLBrace -> depth + 1
            TokenBegin -> depth + 1
            TokenDo -> depth + 1
            TokenRParen -> max 0 (depth - 1)
            TokenRBracket -> max 0 (depth - 1)
            TokenPipeRBracket -> max 0 (depth - 1)
            TokenRBrace -> max 0 (depth - 1)
            TokenEnd -> max 0 (depth - 1)
            TokenDone -> max 0 (depth - 1)
            _ -> depth
      in (if boundary then [index] else []) ++ go (index + 1) depth' (Just tok) rest

appendModule :: ModulePath -> String -> ModulePath
appendModule (ModulePath ms) m = ModulePath (ms ++ [m])

-- A.B.C -> the constructor C qualified by A.B
constrOfPath :: ModulePath -> Path
constrOfPath (ModulePath ms) = case reverse ms of
  [c] -> Path Nothing c
  c : rest -> Path (Just (ModulePath (reverse rest))) c
  [] -> error "empty module path"

applyFunctor :: ExtendedModuleName -> ExtendedModulePath -> ExtendedModuleName
applyFunctor (ExtendedModuleName m args) arg = ExtendedModuleName m (args ++ [arg])

qualifyType :: ExtendedModuleName -> ExtendedPath -> ExtendedPath
qualifyType m (ExtendedPath path name) =
  let modules = case path of
        Nothing -> []
        Just (ExtendedModulePath ms) -> ms
   in ExtendedPath (Just (ExtendedModulePath (m : modules))) name

pathName :: Path -> String
pathName (Path _ n) = n

negativeInt :: IntLiteral -> IntLiteral
negativeInt n = n { Frontend.Tokens.value = negate (Frontend.Tokens.value n) }

-- Preserve the named-binding AST for simple names while allowing the full
-- pattern grammar to handle destructuring (including parenthesized patterns).
letBindingFromPattern :: Pattern -> Expr -> LetBinding
letBindingFromPattern (PatternVariable name) rhs = LetBindingTyped name [] Nothing Nothing rhs
letBindingFromPattern pat rhs = LetBindingPattern pat rhs

-- The annotation on a parenthesized optional pattern belongs to the
-- parameter, rather than becoming another PatternAnnotated node.
optionalPatternParameter :: String -> Pattern -> Parameter
optionalPatternParameter name (PatternAnnotated pat typ) = ParameterOptionalPattern name pat (Just typ) Nothing
optionalPatternParameter name pat = ParameterOptionalPattern name pat Nothing Nothing

}
