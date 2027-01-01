#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct Token {
    pub kind: SyntaxKind,
    pub len: usize,
}

#[derive(Debug, Clone, Copy, Eq, PartialEq, PartialOrd, Ord, Hash)]
#[repr(u16)]
#[allow(non_camel_case_types)]
pub enum SyntaxKind {
    // Keywords
    LET_KW,
    FN_KW,
    FUNCTION_KW,
    TYPE_CONSTRUCTOR_KW,
    RECURSIVE_KW,
    TYPE_KW,
    OPAQUE_KW,
    MODULE_KW,
    MOD_KW,
    IMPORT_KW,
    AS_KW,
    USE_KW,
    TEST_KW,
    LIBRARY_KW,
    EMBED_KW,
    INTERFACE_KW,
    CLASS_KW,
    JS_KW,
    RETURN_KW,
    BREAK_KW,
    NEXT_KW,
    MATCH_KW,
    EXTERN_KW,
    R_KW,
    DATA_FRAME_KW,
    EXACT_KW,
    LENGTH_KW,

    // Record identifiers
    RECORD_KW,
    OBJECT_KW,
    LIST_KW,

    ANY_KW,
    SELF_KW,
    EMPTY_KW,

    // Conditional
    IF_KW,
    ELSE_KW,

    // Types keywords
    DATAFRAME_KW,
    NUM_KW,
    INT_KW,
    BOOL_KW,
    TUPLE_KW,
    CHAR_KW,
    VEC_KW,
    ARRAY_KW,
    UNKNOWN_FUNCTION,
    RECORD_TYPE_KW,
    TUPLE_TYPE_KW,

    // Dynamic tokens
    IDENT,
    STRING,
    NUMBER,

    // Value keywords
    TRUE_KW,
    FALSE_KW,
    NULL_KW,
    NA_KW,

    // Loops
    FOR_KW,
    WHILE_KW,
    LOOP_KW,

    // Annotations
    AT_EXPORT,
    AT_PUB,
    AT_TESTABLE,
    AT_IMPORT_FROM,

    // Operators
    ADD,
    MINUS,
    MUL,
    DIV,
    DIV2,
    AT,
    MODULO,
    PIPE,
    DOLLAR,
    EQ,
    EQ2,
    DOT,
    DOT2,
    DOT3,
    NOT_EQ,
    LESSER_OR_EQUAL,
    GREATER_OR_EQUAL,
    LESSER_THAN,
    GREATER_THAN,
    IN_OP,
    AND,
    AND2,
    OR,
    OR2,
    CUSTOM,
    AS_EXCL,
    L_ARROW, // <-
    R_ARROW, // ->

    // Punctuation
    L_CURLY,
    R_CURLY,
    L_BRACK,
    R_BRACK,
    L_PAREN,
    R_PAREN,
    L_VECTORIAL,
    R_VECTORIAL,
    SEMICOLON,
    COLON,
    COLON2,
    COMMA,
    STAR, // *
    EXCLAMATION,
    CARET, // ^
    QUESTION_MARK,
    UNDERSCORE,
    BACKSLASH,

    // Trivia
    WHITESPACE,
    COMMENT,

    // Special
    ERROR,
    EOF,

    // Nodes
    SOURCE_FILE,
    LITERAL_EXPR,
    IDENT_EXPR,
    BINARY_EXPR,
    PREFIX_EXPR,
    PAREN_EXPR,
    CALL_EXPR,
    ARRAY_EXPR,
    LET_STMT,
    EXPR_STMT,
    BLOCK_EXPR,
    INDEX_EXPR,
}

impl SyntaxKind {
    pub fn from_keyword(text: &str) -> Option<Self> {
        match text {
            "NA" | "na" => Some(Self::NA_KW),
            "and" => Some(Self::AND2),
            "break" => Some(Self::BREAK_KW),
            "else" => Some(Self::ELSE_KW),
            "false" | "FALSE" => Some(Self::FALSE_KW),
            "fn" => Some(Self::FN_KW),
            "for" => Some(Self::FOR_KW),
            "function" => Some(Self::FUNCTION_KW),
            "if" => Some(Self::IF_KW),
            "in" => Some(Self::IN_OP),
            "let" => Some(Self::LET_KW),
            "null" | "NULL" => Some(Self::NULL_KW),
            "or" => Some(Self::OR2),
            "true" | "TRUE" => Some(Self::TRUE_KW),
            "while" => Some(Self::WHILE_KW),
            _ => None,
        }
    }

    pub fn from_contextual_keyword(text: &str) -> Option<Self> {
        match text {
            "Any" => Some(Self::ANY_KW),
            "Array" => Some(Self::ARRAY_KW),
            "Class" => Some(Self::CLASS_KW),
            "Empty" => Some(Self::EMPTY_KW),
            "JS" => Some(Self::JS_KW),
            "R" => Some(Self::R_KW),
            "Self" => Some(Self::SELF_KW),
            "Test" => Some(Self::TEST_KW),
            "UnknownFunction" => Some(Self::UNKNOWN_FUNCTION),
            "Vec" => Some(Self::VEC_KW),
            "as" => Some(Self::AS_KW),
            "bool" | "boolean" | "logic" | "logical" => Some(Self::BOOL_KW),
            "char" | "character" => Some(Self::CHAR_KW),
            "data_frame" => Some(Self::DATA_FRAME_KW),
            "df" | "dataframe" => Some(Self::DATAFRAME_KW),
            "embed" => Some(Self::EMBED_KW),
            "exact" => Some(Self::EXACT_KW),
            "extern" => Some(Self::EXTERN_KW),
            "import" => Some(Self::IMPORT_KW),
            "int" | "integer" => Some(Self::INT_KW),
            "interface" => Some(Self::INTERFACE_KW),
            "length" => Some(Self::LENGTH_KW),
            "library" => Some(Self::LIBRARY_KW),
            "list" => Some(Self::LIST_KW),
            "loop" => Some(Self::LOOP_KW),
            "match" => Some(Self::MATCH_KW),
            "mod" => Some(Self::MOD_KW),
            "module" => Some(Self::MODULE_KW),
            "next" => Some(Self::NEXT_KW),
            "num" | "numeric" => Some(Self::NUM_KW),
            "object" => Some(Self::OBJECT_KW),
            "opaque" => Some(Self::OPAQUE_KW),
            "record" => Some(Self::RECORD_KW),
            "Record" => Some(Self::RECORD_TYPE_KW),
            "recursive" => Some(Self::RECURSIVE_KW),
            "return" => Some(Self::RETURN_KW),
            "tuple" => Some(Self::TUPLE_KW),
            "Tuple" => Some(Self::TUPLE_TYPE_KW),
            "type" => Some(Self::TYPE_KW),
            "typeconstructor" => Some(Self::TYPE_CONSTRUCTOR_KW),
            "use" => Some(Self::USE_KW),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contextual_keywords_have_the_right_kind() {
        let cases = [
            ("type", SyntaxKind::TYPE_KW),
            ("exact", SyntaxKind::EXACT_KW),
            ("length", SyntaxKind::LENGTH_KW),
            // Synonyms share a kind.
            ("int", SyntaxKind::INT_KW),
            ("integer", SyntaxKind::INT_KW),
            ("num", SyntaxKind::NUM_KW),
            ("numeric", SyntaxKind::NUM_KW),
            ("bool", SyntaxKind::BOOL_KW),
            ("logical", SyntaxKind::BOOL_KW),
            ("df", SyntaxKind::DATAFRAME_KW),
            ("dataframe", SyntaxKind::DATAFRAME_KW),
            // `record{..}` and `Record[..]` take different brackets.
            ("record", SyntaxKind::RECORD_KW),
            ("Record", SyntaxKind::RECORD_TYPE_KW),
            ("tuple", SyntaxKind::TUPLE_KW),
            ("Tuple", SyntaxKind::TUPLE_TYPE_KW),
            // Builds a value, unlike the type `dataframe`.
            ("data_frame", SyntaxKind::DATA_FRAME_KW),
        ];
        for (text, kind) in cases {
            assert_eq!(SyntaxKind::from_contextual_keyword(text), Some(kind), "{text}");
        }
    }
}
