// TODO: this whole module somewhat duplicates `panko_sema::typecheck::literal::parse_char_literal`

use std::str::Chars;

use itertools::Itertools as _;
use panko_lex::EncodingPrefix;
use panko_lex::Token;
use panko_lex::TokenKind;

use crate::error_todo;
use crate::preprocess::eval::Value;

#[derive(Debug, Clone, Copy)]
pub(crate) enum Char {
    Codepoint(char),
    // TODO: this hardcodes the assumption that `wchar_t` will be at most 32 bit long
    EscapeSequence(u32),
}

impl Char {
    pub(crate) fn len_utf8(self) -> usize {
        match self {
            Char::Codepoint(c) => c.len_utf8(),
            Char::EscapeSequence(_) => 1,
        }
    }

    pub(crate) fn len_utf16(self) -> usize {
        match self {
            Char::Codepoint(c) => c.len_utf16(),
            Char::EscapeSequence(_) => 1,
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

pub(crate) gen fn parse_escape_sequences(
    mut chars: Chars<'_>,
    encoding_prefix: EncodingPrefix,
) -> Char {
    let char_from_escape_sequence = move |value| {
        let codepoint = try {
            match encoding_prefix {
                EncodingPrefix::None =>
                    i32::from(u8::try_from(value).ok()?.cast_signed()).cast_unsigned(),
                EncodingPrefix::Utf8 => u32::from(u8::try_from(value).ok()?),
                EncodingPrefix::Utf16 => u32::from(u16::try_from(value).ok()?),
                EncodingPrefix::Utf32 => value,
                EncodingPrefix::Wchar => value,
            }
        };
        Char::EscapeSequence(codepoint.unwrap_or_else(|| todo!("error message: escape sequence value {value} out of range for type `<preprocessor does not have types>` of {encoding_prefix:?}-prefixed literal")))
    };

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

pub(crate) fn parse_literal<'a>(char: &Token<'a>) -> Value<'a> {
    let TokenKind::CharConstant(encoding_prefix) = char.kind
    else {
        unreachable!()
    };

    let values = parse_escape_sequences(
        char.slice()[encoding_prefix.len() + 1..char.slice().len() - 1].chars(),
        encoding_prefix,
    )
    .collect_vec();

    if let EncodingPrefix::Utf8 | EncodingPrefix::Utf16 | EncodingPrefix::Utf32 = encoding_prefix
        && values.len() > 1
    {
        error_todo!(
            *char,
            "unicode character constant with more than once character in preprocessor expression",
        )
    }
    else {
        match values.first() {
            Some(value) => match encoding_prefix {
                EncodingPrefix::Utf8 if value.len_utf8() > 1 => error_todo!(
                    *char,
                    "unicode character constant not encodable in a single code unit",
                ),
                EncodingPrefix::Utf16 if value.len_utf16() > 1 => error_todo!(
                    *char,
                    "unicode character constant not encodable in a single code unit",
                ),
                // TODO: handle multichar character constants
                EncodingPrefix::Utf8 | EncodingPrefix::Utf16 | EncodingPrefix::Utf32 =>
                    Value::Unsigned(u64::from(*value)),
                EncodingPrefix::None | EncodingPrefix::Wchar =>
                    Value::Signed(u64::from(*value).cast_signed()),
            },
            None => error_todo!(*char, "empty character constant"),
        }
    }
}
