use crate::{components::language::syntax::syntax_kind::SyntaxKind, processes::lexing::lexed_str::LexedStr};

pub struct Input {
    pub tokens: Vec<SyntaxKind>,
    pub contextual_kinds: Vec<SyntaxKind>,
}

impl Input {
    pub fn new(lexed_str: &LexedStr) -> Self {
        let mut tokens = Vec::with_capacity(lexed_str.len());
        let mut contextual_kinds = Vec::with_capacity(lexed_str.len());
        for i in 0..lexed_str.len() {
            let token = lexed_str.kind(i);
            match token {
                SyntaxKind::COMMENT | SyntaxKind::WHITESPACE => continue,
                SyntaxKind::IDENT => {
                    tokens.push(token);
                    contextual_kinds.push(
                        SyntaxKind::from_contextual_keyword(lexed_str.text_for_token(i)).unwrap_or(SyntaxKind::IDENT),
                    );
                }
                _ => {
                    tokens.push(token);
                    contextual_kinds.push(token);
                }
            }
        }
        Self {
            tokens,
            contextual_kinds,
        }
    }

    pub fn kind(&self, index: usize) -> SyntaxKind {
        self.tokens.get(index).copied().unwrap_or(SyntaxKind::EOF)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contextual_kinds_line_up_with_tokens() {
        let input = Input::new(&LexedStr::new("a  type 1"));

        assert_eq!(
            input.tokens,
            [
                SyntaxKind::IDENT,
                SyntaxKind::IDENT,
                SyntaxKind::NUMBER,
                SyntaxKind::EOF
            ]
        );
        assert_eq!(
            input.contextual_kinds,
            [
                SyntaxKind::IDENT,
                SyntaxKind::TYPE_KW,
                SyntaxKind::NUMBER,
                SyntaxKind::EOF
            ]
        );
    }
}
