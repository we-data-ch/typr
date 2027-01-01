use crate::{
    components::language::syntax::syntax_kind::SyntaxKind, processes::lexing::lexer::Lexer,
};

pub struct LexedStr<'src> {
    pub text: &'src str,
    pub kinds: Vec<SyntaxKind>,
    pub starts: Vec<usize>,
}

impl<'src> LexedStr<'src> {
    pub fn new(text: &'src str) -> Self {
        let mut lexer = Lexer::new(text);
        let mut kinds = Vec::new();
        let mut starts = Vec::new();
        let mut offset = 0;

        loop {
            let token = lexer.next_token();
            starts.push(offset);

            let final_kind = if token.kind == SyntaxKind::IDENT {
                let token_text = &text[offset..offset + token.len];
                SyntaxKind::from_keyword(token_text).unwrap_or(SyntaxKind::IDENT)
            } else {
                token.kind
            };
            kinds.push(final_kind);
            offset += token.len;
            if final_kind == SyntaxKind::EOF {
                starts.push(offset);
                break;
            }
        }

        Self {
            text,
            kinds,
            starts,
        }
    }

    pub fn kind(&self, index: usize) -> SyntaxKind {
        self.kinds.get(index).copied().unwrap_or(SyntaxKind::EOF)
    }

    pub fn text_for_token(&self, index: usize) -> &'src str {
        // Safety: `starts` should have enough elements because
        // we pushed an extra offset when the lexer hit the end of the file
        let start = self.starts[index];
        let end = self.starts[index + 1];
        &self.text[start..end]
    }

    pub fn len(&self) -> usize {
        self.kinds.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contextual_keywords_are_names() {
        for text in ["list", "int", "type", "df", "recursive"] {
            assert_eq!(LexedStr::new(text).kind(0), SyntaxKind::IDENT, "{text}");
        }
    }

    #[test]
    fn literals_are_keywords_in_both_spellings() {
        let cases = [
            ("true", SyntaxKind::TRUE_KW),
            ("TRUE", SyntaxKind::TRUE_KW),
            ("false", SyntaxKind::FALSE_KW),
            ("FALSE", SyntaxKind::FALSE_KW),
            ("null", SyntaxKind::NULL_KW),
            ("NULL", SyntaxKind::NULL_KW),
            ("na", SyntaxKind::NA_KW),
            ("NA", SyntaxKind::NA_KW),
        ];
        for (text, kind) in cases {
            assert_eq!(LexedStr::new(text).kind(0), kind, "{text}");
        }
    }
}
