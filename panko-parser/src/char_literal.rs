use std::str::Chars;

use ariadne::Color::Red;
use ariadne::Fmt as _;
use itertools::Either;
use itertools::Itertools as _;
use panko_lex::EncodingPrefix;
use panko_lex::Token;
use panko_lex::TokenKind;
use panko_report::Report;
use panko_report::Sliced as _;

use crate::ast::FromError;
use crate::ast::Session;

#[derive(Debug, Report)]
#[exit_code(1)]
enum Diagnostic<'a> {
    #[error("empty character constant")]
    #[diagnostics(at(colour = Red, label = "this character constant is empty"))]
    EmptyCharConstant { at: Token<'a> },

    #[error("{kind} character constant may not contain multiple characters")]
    #[diagnostics(at(colour = Red, label = "this character constant contains {len} characters"))]
    #[with(
        kind = prefix.encoding(),
        len = len.fg(Red),
    )]
    UnicodeCharConstantWithMoreThanOneCharacter {
        at: Token<'a>,
        prefix: EncodingPrefix,
        len: usize,
    },

    #[error(
        "{kind} character constant contains character that is not encodable in a single {kind} code unit"
    )]
    #[diagnostics(
        at(
            colour = Red,
            label = "`{char}` (U+{codepoint:X}) is encoded as {len} code units in {kind}",
        ),
    )]
    #[with(
        kind = prefix.encoding(),
        codepoint = u32::from(*char),
        char = char.fg(Red),
        len = len.fg(Red),
    )]
    UnicodeCharLiteralNotEncodableInSingleCodeUnit {
        at: Token<'a>,
        char: char,
        len: usize,
        prefix: EncodingPrefix,
    },
}

#[derive(Debug, Clone, Copy)]
pub enum Char {
    Codepoint(char),
    // TODO: this hardcodes the assumption that `wchar_t` will be at most 32 bit long
    EscapeSequence(u32),
}

impl Char {
    fn unwrap_codepoint(self) -> char {
        match self {
            Char::Codepoint(c) => c,
            Char::EscapeSequence(_) => panic!(),
        }
    }

    fn len_utf8(self) -> usize {
        match self {
            Char::Codepoint(c) => c.len_utf8(),
            Char::EscapeSequence(_) => 1,
        }
    }

    fn len_utf16(self) -> usize {
        match self {
            Char::Codepoint(c) => c.len_utf16(),
            Char::EscapeSequence(_) => 1,
        }
    }

    pub fn encode_utf8(self) -> impl Iterator<Item = u8> {
        match self {
            Char::Codepoint(c) => {
                let mut storage = [0; char::MAX_LEN_UTF8];
                let encoded = c.encode_utf8(&mut storage);
                let len = encoded.len();
                Either::Left(storage.into_iter().take(len))
            }
            Char::EscapeSequence(value) =>
                #[expect(
                    clippy::as_conversions,
                    reason = "\
                        this should truncate; the value is checked to be in range for \
                        non-prefixed string literals in `parse_escape_sequences`\
                    "
                )]
                Either::Right(std::iter::once(value as u8)),
        }
    }
}

impl From<Char> for u64 {
    fn from(value: Char) -> Self {
        match value {
            Char::Codepoint(c) => Self::from(c),
            Char::EscapeSequence(value) => Self::from(value),
        }
    }
}

pub gen fn parse_escape_sequences(
    mut chars: Chars<'_>,
    char_from_escape_sequence: impl Fn(u32) -> Char,
) -> Char {
    while let Some(c) = chars.next() {
        match c {
            '\\' =>
                yield match chars.next() {
                    None => unreachable!(),
                    Some('\'') => Char::Codepoint('\''),
                    Some('"') => Char::Codepoint('"'),
                    Some('?') => Char::Codepoint('?'),
                    Some('\\') => Char::Codepoint('\\'),
                    Some('a') => Char::Codepoint('\x07'),
                    Some('b') => Char::Codepoint('\x08'),
                    Some('f') => Char::Codepoint('\x0c'),
                    Some('n') => Char::Codepoint('\n'),
                    Some('r') => Char::Codepoint('\r'),
                    Some('t') => Char::Codepoint('\t'),
                    Some('v') => Char::Codepoint('\x0b'),
                    Some(oct_digit @ '0'..='7') => {
                        let value = oct_digit.to_digit(8).unwrap();
                        match chars.next() {
                            None => char_from_escape_sequence(value),
                            Some(oct_digit @ '0'..='7') => {
                                let value = value * 8 + oct_digit.to_digit(8).unwrap();
                                match chars.next() {
                                    None => char_from_escape_sequence(value),
                                    Some(oct_digit @ '0'..='7') => {
                                        let value = value * 8 + oct_digit.to_digit(8).unwrap();
                                        char_from_escape_sequence(value)
                                    }
                                    Some(c) => {
                                        yield char_from_escape_sequence(value);
                                        Char::Codepoint(c)
                                    }
                                }
                            }
                            Some(c) => {
                                yield char_from_escape_sequence(value);
                                Char::Codepoint(c)
                            }
                        }
                    }
                    Some('x') => {
                        let s = chars.as_str();
                        let split_point =
                            s.find(|c: char| !c.is_ascii_hexdigit()).unwrap_or(s.len());
                        let (digits, rest) = s.split_at(split_point);
                        chars = rest.chars();
                        match u32::from_str_radix(digits, 16) {
                            Ok(codepoint) => char_from_escape_sequence(codepoint),
                            Err(_) => unreachable!(),
                        }
                    }
                    Some(_) => todo!("error: invalid escape sequence"),
                },
            c => yield Char::Codepoint(c),
        }
    }
}

pub fn parse_char_literal<'a, E: FromError<'a>>(
    sess: &Session<'a>,
    char: &Token<'a>,
    char_from_escape_sequence: impl Fn(u32) -> Char,
    okay: impl FnOnce(u64) -> E,
) -> E {
    let TokenKind::CharConstant(encoding_prefix) = char.kind
    else {
        unreachable!()
    };
    let values = parse_escape_sequences(
        char.slice()[encoding_prefix.len() + 1..char.slice().len() - 1].chars(),
        char_from_escape_sequence,
    )
    .collect_vec();

    if let EncodingPrefix::Utf8 | EncodingPrefix::Utf16 | EncodingPrefix::Utf32 = encoding_prefix
        && values.len() > 1
    {
        sess.emit(Diagnostic::UnicodeCharConstantWithMoreThanOneCharacter {
            at: *char,
            prefix: encoding_prefix,
            len: values.len(),
        })
    }
    else {
        match values.first() {
            Some(value) => match encoding_prefix {
                EncodingPrefix::Utf8 if value.len_utf8() > 1 =>
                    sess.emit(Diagnostic::UnicodeCharLiteralNotEncodableInSingleCodeUnit {
                        at: *char,
                        char: value.unwrap_codepoint(),
                        len: value.len_utf8(),
                        prefix: encoding_prefix,
                    }),
                EncodingPrefix::Utf16 if value.len_utf16() > 1 =>
                    sess.emit(Diagnostic::UnicodeCharLiteralNotEncodableInSingleCodeUnit {
                        at: *char,
                        char: value.unwrap_codepoint(),
                        len: value.len_utf16(),
                        prefix: encoding_prefix,
                    }),
                // TODO: handle multichar character constants
                _ => okay(u64::from(*value)),
            },
            None => sess.emit(Diagnostic::EmptyCharConstant { at: *char }),
        }
    }
}
