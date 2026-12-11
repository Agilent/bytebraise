use thiserror::Error;

pub fn make_fixed_str_token(kind: TokenKind) -> Token {
    Token {
        kind,
        len: kind.get_fixed_str().unwrap().len(),
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Token {
    pub kind: TokenKind,
    /// Byte length of token
    pub len: usize,
}

impl Token {
    pub fn is_whitespace(&self) -> bool {
        self.kind.is_whitespace()
    }

    pub fn is_end_of_input(&self) -> bool {
        self.kind.is_end_of_input()
    }

    pub fn is_assignment_operator(&self) -> bool {
        self.kind.is_assignment_operator()
    }

    pub fn get_fixed_str(&self) -> Option<&'static str> {
        self.kind.get_fixed_str()
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum TokenKind {
    Error(LexerError),

    AddHandler,
    AddTask,
    AddPyLib,
    After,
    Before,
    CloseParenthesis,
    Colon,
    ColonEquals,
    Comment,
    DefaultEquals,
    DelTask,
    DotEquals,
    DoubleQuote,
    DoubleQuotedValue,
    EndOfInput,
    Equals,
    EqualsDot,
    EqualsPlus,
    EscapedNewline,
    Export,
    ExportFunctions,
    Fakeroot,
    Identifier,
    DirectiveArgument,
    Include,
    Inherit,
    Newline,
    OpenParenthesis,
    PlusEquals,
    Python,
    PythonDefKeyword,
    PythonDefFunctionName,
    PythonDefFunctionArgs,
    PythonDefFunctionBody,
    Require,
    SingleQuote,
    SingleQuotedValue,
    SquareCloseBracket,
    SquareOpenBracket,
    Task,
    UnquotedValue,
    Unset,
    Varflag,
    WeakEquals,
    Whitespace,
}

impl TokenKind {
    pub fn is_whitespace(&self) -> bool {
        matches!(self, TokenKind::Whitespace | TokenKind::Newline)
    }

    pub fn is_end_of_input(&self) -> bool {
        matches!(self, TokenKind::EndOfInput)
    }

    pub fn is_assignment_operator(&self) -> bool {
        matches!(
            self,
            TokenKind::Equals
                | TokenKind::EqualsPlus
                | TokenKind::EqualsDot
                | TokenKind::WeakEquals
                | TokenKind::DefaultEquals
                | TokenKind::DotEquals
                | TokenKind::PlusEquals
                | TokenKind::ColonEquals
        )
    }

    pub fn get_fixed_str(&self) -> Option<&'static str> {
        let ret = match self {
            TokenKind::AddHandler => "addhandler",
            TokenKind::AddTask => "addtask",
            TokenKind::After => "after",
            TokenKind::Before => "before",
            TokenKind::CloseParenthesis => ")",
            TokenKind::Colon => ":",
            TokenKind::ColonEquals => ":=",
            TokenKind::DefaultEquals => "?=",
            TokenKind::DelTask => "deltask",
            TokenKind::DotEquals => ".=",
            TokenKind::DoubleQuote => "\"",
            TokenKind::Equals => "=",
            TokenKind::EqualsDot => "=.",
            TokenKind::EqualsPlus => "=+",
            TokenKind::EscapedNewline => "\\\n",
            TokenKind::Export => "export",
            TokenKind::ExportFunctions => "EXPORT_FUNCTIONS",
            TokenKind::Fakeroot => "fakeroot",
            TokenKind::Include => "include",
            TokenKind::Inherit => "inherit",
            TokenKind::Newline => "\n",
            TokenKind::OpenParenthesis => "(",
            TokenKind::PlusEquals => "+=",
            TokenKind::Python => "python",
            TokenKind::PythonDefKeyword => "def",
            TokenKind::Require => "require",
            TokenKind::SingleQuote => "'",
            TokenKind::SquareCloseBracket => "]",
            TokenKind::SquareOpenBracket => "[",
            TokenKind::Unset => "unset",
            TokenKind::WeakEquals => "??=",
            _ => return None,
        };

        Some(ret)
    }
}

#[derive(Clone, Copy, Debug, Eq, Error, Hash, PartialEq)]
#[error("{kind}")]
pub struct LexerError {
    pub(super) kind: LexerErrorKind,
}

#[derive(Clone, Copy, Debug, Eq, Error, Hash, PartialEq)]
pub enum LexerErrorKind {
    #[error("invalid variable flag")]
    InvalidVarflag,
    #[error("TODO")]
    UnterminatedPythonDefDeclaration,
    #[error("TODO")]
    UnterminatedQuotedValue,
    #[error("TODO")]
    UnterminatedLineContinuation,
    #[error("TODO")]
    UnparsedEmbeddedQuotes,
}

#[macro_export]
macro_rules! T {
    ['('] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::OpenParenthesis) } ;
    [')'] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::CloseParenthesis) } ;
    [=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Equals) } ;
    [+=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::PlusEquals) } ;
    [=+] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::EqualsPlus) } ;
    [.=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::DotEquals) } ;
    [=.] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::EqualsDot) } ;
    [:=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::ColonEquals) } ;
    [?=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::DefaultEquals) } ;
    [??=] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::WeakEquals) } ;
    [def] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::PythonDefKeyword) } ;
    [:] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Colon) } ;
    [addhandler] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::AddHandler) } ;
    [addtask] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::AddTask) } ;
    [deltask] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::DelTask) } ;
    [inherit] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Inherit) } ;
    [include] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Include) } ;
    [require] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Require) } ;
    [export] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Export) } ;
    [unset] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Unset) } ;
    [after] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::After) } ;
    [before] => { $crate::token::make_fixed_str_token($crate::token::TokenKind::Before) } ;

}

pub use T;
