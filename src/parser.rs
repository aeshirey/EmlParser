use std::{
    fs,
    io::{self, BufRead, BufReader, Read, Seek},
    iter::Peekable,
    path::Path,
    sync::LazyLock,
};

use regex::Regex;

use crate::eml::*;
use crate::errors::EmlError;

#[allow(non_camel_case_types, clippy::upper_case_acronyms)]
#[derive(Debug)]
enum LwspState {
    ReadingContent,
    LF,     // Found a line feed (without first seeing a carriage return). EOLs are messed up.
    CR,     // Found a carriage return
    CRLF,   // Found a carriage return followed by a line feed
    CRLFCR, // Found a CRLF followed by a new CR
    EndOfHeader_LFLF,
    EndOfHeader_CRCR,
    EndOfHeader_CRLFCRLF,
}

#[allow(clippy::upper_case_acronyms)]
#[derive(Debug)]
enum InputType {
    CR,
    LF,
    WSP,
    NonWsp,
}

#[derive(Debug)]
enum BodyHandling {
    None,
    Preview(usize),
    All,
}

#[derive(Debug)]
pub struct EmlParser {
    content: String,
    position: usize,
    file_reader: Option<BufReader<fs::File>>,
    file_started: bool,

    body_handling: BodyHandling,
}

/// For matching: `"John Smith" <jsmith@example.com>` or `John Smith <jsmith@example.com>`
///
/// According to [RFC 5322 Section 3.2.5](https://www.rfc-editor.org/info/rfc5322/#section-3.2.5), it appears that
/// the display name may be quoted or unquoted.
///
/// See [Issue 17](https://github.com/aeshirey/EmlParser/issues/17) / [PR 18](https://github.com/aeshirey/EmlParser/pull/18/)
static NAME_ADDR_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"^(?:"([^"]+?)"|([^"]+?)) <\s*([^>]+)\s*>[ ,]*"#).unwrap());

/// for matching the email in brackets without name: <jsmith@example.com>
static ADDR_RE1: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"^\s*<\s*([^>]+)\s*>[ ,]*"#).unwrap());

/// for matching the email without brackets: jsmith@example.com
static ADDR_RE2: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"^\s*([^"<>@]+@[^"<>@\s,]+)[ ,]*"#).unwrap());

impl EmlParser {
    /// Open an .eml file. Parsing reads the header and the requested body bytes.
    pub fn from_file(filename: impl AsRef<Path>) -> Result<Self, EmlError> {
        Ok(EmlParser {
            content: String::new(),
            position: 0,
            file_reader: Some(BufReader::new(fs::File::open(filename)?)),
            file_started: false,
            body_handling: BodyHandling::All,
        })
    }

    pub fn from_string(content: String) -> Self {
        EmlParser {
            content,
            position: 0,
            file_reader: None,
            file_started: false,
            body_handling: BodyHandling::All,
        }
    }

    // Builder pattern methods
    pub fn ignore_body(mut self) -> Self {
        self.body_handling = BodyHandling::None;
        self
    }

    pub fn with_body(mut self) -> Self {
        self.body_handling = BodyHandling::All;
        self
    }

    pub fn with_body_preview(mut self, bytes: usize) -> Self {
        self.body_handling = BodyHandling::Preview(bytes);
        self
    }

    pub fn parse(&mut self) -> Result<Eml, EmlError> {
        self.position = 0;
        if let Some(reader) = self.file_reader.as_mut() {
            if self.file_started {
                reader.rewind()?;
            }
            self.file_started = true;
            self.content = read_message_header(reader)?;
        }

        if self.content.is_empty() {
            return Err(EmlError::UnexpectedEndOfStream(String::from("Empty input")));
        }

        let content = self.content.to_string(); // making a copy so we can have a mutable reference
        let chars = content.chars();
        let mut char_input = chars.peekable();
        let mut eml = self.parse_email(&mut char_input)?;
        eml.body = self.parse_body()?;

        Ok(eml)
    }

    fn parse_email<T: Iterator<Item = char>>(
        &mut self,
        char_input: &mut Peekable<T>,
    ) -> Result<Eml, EmlError> {
        let headers = self.parse_header_fields(char_input)?;

        let mut result = Eml::default();

        for header in headers {
            match (&header.name[..], &header.value) {
                ("To", _) => result.to = Some(header.value),
                ("From", _) => result.from = Some(header.value),
                ("Subject", HeaderFieldValue::Unstructured(subj)) => {
                    result.subject = Some((*subj).to_string())
                }
                _ => result.headers.push(header),
            }
        }

        Ok(result)
    }

    fn parse_header_fields<T: Iterator<Item = char>>(
        &mut self,
        char_input: &mut Peekable<T>,
    ) -> Result<Vec<HeaderField>, EmlError> {
        use HeaderFieldValue::*;
        let mut headers = Vec::new();

        while let Some((name, value, eoh)) = self.read_raw_header_field(char_input)? {
            // Attempt to structure this header value
            let value = match (&name[..], value) {
                ("From", v)
                | ("To", v)
                | ("Reply-To", v)
                | ("Delivered-To", v)
                | ("X-Original-To", v)
                | ("Return-Path", v) => EmlParser::parse_email_address(v),
                (_, v) if v.is_empty() => Empty,
                (_, v) => match rfc2047_decoder::decode(&v) {
                    Ok(decoded) => Unstructured(decoded),
                    Err(_) => Unstructured(v),
                },
            };
            headers.push(HeaderField { name, value });

            if eoh {
                break;
            }
        }
        Ok(headers)
    }

    fn parse_email_address(value: String) -> HeaderFieldValue {
        // Email address header values can span multiple lines. Clean those up first
        let mut remaining = value.replace(['\n', '\r'], "");

        let mut found_addresses = Vec::new();

        while !remaining.is_empty() {
            if let Some(cap) = NAME_ADDR_RE.captures(&remaining) {
                let name_match = cap.get(1).unwrap_or_else(|| cap.get(2).unwrap());
                let name = name_match.as_str().to_string();

                let address = cap.get(3).unwrap().as_str().to_string();
                found_addresses.push(EmailAddress::NameAndEmailAddress { name, address });

                let entire_match = cap.get(0).unwrap();
                remaining = remaining[entire_match.end()..].to_string();
            } else if let Some(cap) = ADDR_RE1.captures(&remaining) {
                let address = cap.get(1).unwrap().as_str().to_string();
                found_addresses.push(EmailAddress::AddressOnly { address });

                let entire_match = cap.get(0).unwrap();
                remaining = remaining[entire_match.end()..].to_string();
            } else if let Some(cap) = ADDR_RE2.captures(&remaining) {
                let address = cap.get(1).unwrap().as_str().to_string();
                found_addresses.push(EmailAddress::AddressOnly { address });

                let entire_match = cap.get(0).unwrap();
                remaining = remaining[entire_match.end()..].to_string();
            } else {
                // Something weird
                return HeaderFieldValue::Unstructured(value);
            }
        }

        //match found_addresses {
        if found_addresses.len() == 1 {
            HeaderFieldValue::SingleEmailAddress(found_addresses.into_iter().next().unwrap())
        } else {
            HeaderFieldValue::MultipleEmailAddresses(found_addresses)
        }
    }

    fn read_raw_header_field<T: Iterator<Item = char>>(
        &mut self,
        char_input: &mut Peekable<T>,
    ) -> Result<Option<(String, String, bool)>, EmlError> {
        match char_input.peek() {
            Some('\n') | Some('\r') => return Ok(None), // finding a CR or LF when looking for a header means the body is about to start
            Some(_) => {}
            None => {
                return Err(EmlError::UnexpectedEndOfStream(String::from(
                    "Expected the beginning of a header field name",
                )))
            }
        };

        if let Some(name) = self.read_field_name(char_input)? {
            match char_input.peek() {
                Some(':') => {
                    self.position += 1;
                    char_input.next();
                }
                Some(c) => {
                    return Err(EmlError::UnexpectedContent(format!(
                        "Expected ':' to terminate header field '{}'; got '{}' (byte value {})",
                        name, c, *c as u8
                    )))
                }
                None => {
                    return Err(EmlError::UnexpectedEndOfStream(format!(
                        "Expected ':' to terminate header field '{}'",
                        name
                    )))
                }
            };

            match char_input.peek() {
                Some(' ') => {
                    self.position += 1;
                    char_input.next();
                }
                Some(_) => {}
                None => {
                    return Err(EmlError::UnexpectedEndOfStream(format!(
                        "Expected non-empty content for header field '{}'",
                        name
                    )))
                }
            };

            let (value, eoh) = self.read_field_body(char_input)?;

            Ok(Some((name, value, eoh)))
        } else {
            Ok(None)
        }
    }

    // 1*<any CHAR, excluding CTLs, SPACE, and ":">
    fn read_field_name<T: Iterator<Item = char>>(
        &mut self,
        char_input: &mut Peekable<T>,
    ) -> Result<Option<String>, EmlError> {
        let start_position = self.position;
        let mut end_position = self.position;

        while let Some(c) = char_input.peek() {
            if c == &'\n' || c == &'\r' {
                // we shouldn't see CR or LF in a field name; if we do, it's likely the end of the
                // header
                return Ok(None);
            } else if c != &' ' && c != &':' && !c.is_control() {
                end_position += c.len_utf8();
                char_input.next();
            } else {
                break;
            }
        }

        if end_position == self.content.len() {
            Err(EmlError::UnexpectedEndOfStream(String::from(
                "Expected content for header field",
            )))
        } else {
            self.position = end_position;
            Ok(Some(String::from(
                &self.content[start_position..end_position],
            )))
        }
    }

    /// Read until we've found a CRLF that does NOT have white whitespace after it.
    ///
    /// On success, this returns the body and a bool indicating end-of-header.
    fn read_field_body<T: Iterator<Item = char>>(
        &mut self,
        char_input: &mut Peekable<T>,
    ) -> Result<(String, bool), EmlError> {
        let start_position = self.position;
        let mut end_position = self.position;
        let mut state = LwspState::ReadingContent;

        while let Some(next_char) = char_input.peek() {
            let ws = EmlParser::next_char_type(*next_char);
            let len = next_char.len_utf8();

            match (&state, ws) {
                (LwspState::ReadingContent, InputType::WSP)
                | (LwspState::ReadingContent, InputType::NonWsp) => {
                    // While reading input, anything not CR or LF gets included
                    char_input.next();
                    end_position += len;
                }

                (LwspState::ReadingContent, InputType::CR) => {
                    state = LwspState::CR;
                    char_input.next();
                    end_position += len;
                }

                (LwspState::ReadingContent, InputType::LF) => {
                    state = LwspState::LF;
                    char_input.next();
                    end_position += len;
                }

                (LwspState::LF, InputType::WSP)
                | (LwspState::CR, InputType::WSP)
                | (LwspState::CRLF, InputType::WSP) => {
                    // A newline followed by whitespace is the definition of linear whitespace.
                    // This is an input that spans multiple lines; for example:
                    //       X-Received: by 0000:111:222e:: with SMTP id abcdef;
                    //               Mon, 13 Apr 2020 14:04:07 -0700 (PDT)
                    // In this case, we return to the ReadingContent state
                    state = LwspState::ReadingContent;
                    char_input.next();
                    end_position += len;
                }

                (LwspState::LF, InputType::NonWsp)
                | (LwspState::CR, InputType::NonWsp)
                | (LwspState::CRLF, InputType::NonWsp) => {
                    // A newline followed by non-whitespace means we're at the end of this
                    // header item.
                    break;
                }

                (LwspState::LF, InputType::LF) => {
                    // Found the end of the header in the form of LF + LF
                    state = LwspState::EndOfHeader_LFLF;
                    char_input.next();
                    end_position += len;
                    break;
                }
                (LwspState::CR, InputType::CR) => {
                    // Found the end of the header in the form of CR + CR
                    state = LwspState::EndOfHeader_CRCR;
                    char_input.next();
                    end_position += len;
                    break;
                }
                (LwspState::CRLFCR, InputType::LF) => {
                    // Found the end of the header in the form of CRLF + CRLF
                    state = LwspState::EndOfHeader_CRLFCRLF;
                    char_input.next();
                    end_position += len;
                    break;
                }

                (LwspState::CR, InputType::LF) => {
                    // CR+LF will probably lead to CRLF+CRLF
                    state = LwspState::CRLF;
                    char_input.next();
                    end_position += len;
                }

                (LwspState::CRLF, InputType::CR) => {
                    // Approaching CRLF+CRLF
                    state = LwspState::CRLFCR;
                    char_input.next();
                    end_position += len;
                }

                // Rather strict handling of line endings when we're at the border of the header
                // and body. According to RFC0822, the body "is separated from the headers by a
                // null line (i.e., a line with nothing preceding the CRLF)."
                // In reality, we'll see "\n\n" or possibly even "\r\r" separating lines.
                // It's not unreasonable to think that we'd see other unusual input such as
                // "\r\n\n" separating the header from the body, but for now, I'm only accepting
                // "\r\r", "\n\n", and "\r\n\r\n". The following situations are all erroneous:
                // We should really just see
                (LwspState::CRLFCR, _) => {
                    // CRLF + CR shouldn't be followed by anything but a line feed.
                    return Err(EmlError::UnexpectedContent(String::from(
                        "Found CRLF+CR in header without expected LF",
                    )));
                }

                (LwspState::CRLF, InputType::LF) => {
                    // CRLF should have had an additional CR before the LF.
                    return Err(EmlError::UnexpectedContent(String::from(
                        "Found CRLF+LF in header without expected CR first",
                    )));
                }

                (LwspState::LF, InputType::CR) => {
                    // LF after non-breaking character should be followed by another LF, not CR.
                    return Err(EmlError::UnexpectedContent(String::from(
                        "Found LF+CR in header as line delimeter",
                    )));
                }

                // These match arms won't be hit because we only set the state above before breaking from the loop
                (LwspState::EndOfHeader_LFLF, _)
                | (LwspState::EndOfHeader_CRCR, _)
                | (LwspState::EndOfHeader_CRLFCRLF, _) => unreachable!(),
            }
        }

        self.position = end_position;

        // Depending on the state (end of individual header value or the full thing, type of line ending), the return value
        // has a different end position
        let value_end = end_position
            - match state {
                LwspState::LF => 1,
                LwspState::CR => 1,
                LwspState::CRLF => 2,
                LwspState::EndOfHeader_LFLF => 2,
                LwspState::EndOfHeader_CRCR => 2,
                LwspState::EndOfHeader_CRLFCRLF => 4,
                LwspState::ReadingContent | LwspState::CRLFCR => unreachable!(),
            };

        let end_of_header = matches!(
            state,
            LwspState::EndOfHeader_LFLF
                | LwspState::EndOfHeader_CRCR
                | LwspState::EndOfHeader_CRLFCRLF
        );

        Ok((
            String::from(&self.content[start_position..value_end]),
            end_of_header,
        ))
    }

    fn next_char_type(c: char) -> InputType {
        match c {
            '\n' => InputType::LF,
            '\r' => InputType::CR,
            ' ' | '\t' => InputType::WSP,
            // According to RFC0822, linear whitespace is CRLF + (space or tab).
            // There's no clear indication how a form feed (0xC, dec 12) should play into this.
            // Hopefully this isn't an issue, but I am explicitly defining non-CR, non-LF
            // whitespace as being no different than space and tab.
            c if c.is_ascii_whitespace() => InputType::WSP,
            _ => InputType::NonWsp,
        }
    }

    fn parse_body(&mut self) -> Result<Option<String>, EmlError> {
        if let Some(file) = self.file_reader.as_mut() {
            // Any bytes the header parser left unconsumed precede the file's remaining bytes.
            let prefix = &self.content.as_bytes()[self.position..];
            let mut body_reader = prefix.chain(file);
            return match self.body_handling {
                BodyHandling::None => Ok(None),
                BodyHandling::Preview(bytes) => Ok(Some(read_body_preview(body_reader, bytes)?)),
                BodyHandling::All => {
                    let mut body = String::new();
                    body_reader.read_to_string(&mut body)?;
                    Ok(Some(body))
                }
            };
        }

        Ok(match self.body_handling {
            BodyHandling::None => None,
            BodyHandling::Preview(bytes) => {
                let bytes_remaining = self.content.len() - self.position;
                let bytes = bytes.min(bytes_remaining);

                Some(String::from(
                    &self.content
                        [self.position..self.content.floor_char_boundary(self.position + bytes)],
                ))
            }
            BodyHandling::All => Some(String::from(&self.content[self.position..])),
        })
    }
}

// Keep the original delimiter bytes so the header parser can validate line endings.
fn read_message_header(reader: &mut impl BufRead) -> io::Result<String> {
    let mut header = Vec::new();
    loop {
        let buffer = reader.fill_buf()?;
        if buffer.is_empty() {
            break;
        }

        let end = buffer.iter().position(|&byte| {
            let starts_with_newline = header.is_empty() && matches!(byte, b'\n' | b'\r');
            header.push(byte);
            starts_with_newline
                || header.ends_with(b"\r\n\r\n")
                || header.ends_with(b"\n\n")
                || header.ends_with(b"\r\r")
        });
        let consumed = end.map_or(buffer.len(), |index| index + 1);
        reader.consume(consumed);
        if end.is_some() {
            break;
        }
    }

    String::from_utf8(header).map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))
}

fn read_body_preview(reader: impl Read, max_bytes: usize) -> io::Result<String> {
    let mut bytes = Vec::new();
    reader.take(max_bytes as u64).read_to_end(&mut bytes)?;
    let read = bytes.len();
    match String::from_utf8(bytes) {
        Ok(text) => Ok(text),
        Err(err) if read == max_bytes && err.utf8_error().error_len().is_none() => {
            // A byte budget can end inside a Unicode character. Keep its complete prefix.
            let valid_len = err.utf8_error().valid_up_to();
            let mut bytes = err.into_bytes();
            bytes.truncate(valid_len);
            String::from_utf8(bytes).map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))
        }
        Err(err) => Err(io::Error::new(io::ErrorKind::InvalidData, err)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const TEST_HEADER: &str = r#"Delivered-To: john.public@example.com
Received: by 2002:ac9:700e:0:0:0:0:0 with SMTP id w14csp4493771ocr;
        Mon, 13 Apr 2020 14:04:07 -0700 (PDT)
X-Google-Smtp-Source: APiQypIbRnWumT0t4TOJHlvDOVkxfqZ8A8HBzdR39kgdjVQQfKUsY/DkKFeZI53Ux1Z3reMRqaCl
X-Received: by 2002:a37:aa8e:: with SMTP id t136mr9744838qke.175.1586811847065;
        Mon, 13 Apr 2020 14:04:07 -0700 (PDT)
foo: bar

This is the start of the body
"#;

    #[test]
    fn basic_test() {
        let eml = EmlParser::from_string(TEST_HEADER.to_string())
            .with_body()
            .parse();

        assert!(eml.is_ok());
        let eml = eml.unwrap();

        assert_eq!(5, eml.headers.len());

        let delivered_to: &HeaderField = &eml.headers[0];
        assert_eq!("Delivered-To", delivered_to.name);
        assert_eq!(
            HeaderFieldValue::SingleEmailAddress(EmailAddress::AddressOnly {
                address: ("john.public@example.com".to_string())
            }),
            delivered_to.value
        );

        let received: &HeaderField = &eml.headers[1];
        assert_eq!("Received", received.name);
        assert_eq!(
            HeaderFieldValue::Unstructured(
                r#"by 2002:ac9:700e:0:0:0:0:0 with SMTP id w14csp4493771ocr;
        Mon, 13 Apr 2020 14:04:07 -0700 (PDT)"#
                    .to_string()
            ),
            received.value
        );

        assert_eq!("X-Google-Smtp-Source".to_string(), eml.headers[2].name);
        assert_eq!(
            HeaderFieldValue::Unstructured(
                "APiQypIbRnWumT0t4TOJHlvDOVkxfqZ8A8HBzdR39kgdjVQQfKUsY/DkKFeZI53Ux1Z3reMRqaCl"
                    .to_string()
            ),
            eml.headers[2].value
        );

        assert_eq!("X-Received".to_string(), eml.headers[3].name);
        assert_eq!(
            HeaderFieldValue::Unstructured(
                r#"by 2002:a37:aa8e:: with SMTP id t136mr9744838qke.175.1586811847065;
        Mon, 13 Apr 2020 14:04:07 -0700 (PDT)"#
                    .to_string()
            ),
            eml.headers[3].value
        );

        assert_eq!("foo".to_string(), eml.headers[4].name);
        assert_eq!(
            HeaderFieldValue::Unstructured("bar".to_string()),
            eml.headers[4].value
        );

        assert!(eml.body.is_some());
        let body = eml.body.unwrap();
        assert_eq!("This is the start of the body\n", body);
    }

    #[test]
    fn basic_test_with_truncated_body() {
        let eml: Eml = EmlParser::from_string(TEST_HEADER.to_string())
            .with_body_preview(15)
            .parse()
            .unwrap(); // Result

        let body = eml.body.unwrap();
        let expected = &"This is the start of the body\n"[0..15];
        assert_eq!(expected, body);
    }

    #[test]
    fn basic_test_with_truncation_gt_body_length() {
        let eml: Eml = EmlParser::from_string(TEST_HEADER.to_string())
            .with_body_preview(150)
            .parse()
            .unwrap(); // Result

        assert_eq!(5, eml.headers.len());

        let body = eml.body.unwrap();
        assert_eq!("This is the start of the body\n", body);
    }

    #[test]
    fn body_truncated_in_multibyte_char() {
        let result = EmlParser::from_string("Foo: ok\n\nBá".to_string())
            .with_body_preview(2)
            .parse()
            .unwrap();

        let body = result.body.unwrap();
        assert_eq!("B", body);
    }

    #[test]
    fn file_body_modes_read_only_the_requested_text() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("message.eml");
        let mut bytes = "Subject: Café\r\n\r\nBá".as_bytes().to_vec();
        bytes.push(0xff);
        fs::write(&file, bytes).unwrap();

        let header_only = EmlParser::from_file(&file)
            .unwrap()
            .ignore_body()
            .parse()
            .unwrap();
        assert_eq!(header_only.subject.as_deref(), Some("Café"));
        assert!(header_only.body.is_none());

        let preview = EmlParser::from_file(&file)
            .unwrap()
            .with_body_preview(2)
            .parse()
            .unwrap();
        assert_eq!(preview.body.as_deref(), Some("B"));

        let mut all = EmlParser::from_file(&file).unwrap().with_body();
        assert!(
            matches!(all.parse(), Err(EmlError::IoError(error)) if error.kind() == io::ErrorKind::InvalidData)
        );
    }

    #[test]
    fn header_only_parsing_stops_before_a_large_file_body() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("large.eml");
        let header = b"Subject: Example\r\n\r\n";
        let mut data = header.to_vec();
        data.extend(std::iter::repeat_n(b'x', 128 * 1024));
        fs::write(&file, data).unwrap();

        let mut parser = EmlParser::from_file(&file).unwrap().ignore_body();
        assert!(parser.parse().unwrap().body.is_none());
        assert_eq!(parser.content.len(), header.len());
        let position = parser
            .file_reader
            .as_mut()
            .unwrap()
            .stream_position()
            .unwrap();
        assert_eq!(position, header.len() as u64);
    }

    #[test]
    fn file_without_headers_preserves_the_body_prefix() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("message.eml");
        fs::write(&file, "\r\nUnstructured body").unwrap();

        let actual = EmlParser::from_file(&file).unwrap().parse().unwrap();
        assert!(actual.headers.is_empty());
        assert_eq!(actual.body.as_deref(), Some("\r\nUnstructured body"));
    }

    #[test]
    fn file_and_string_parsing_agree_for_supported_line_endings() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("message.eml");
        for newline in ["\r\n", "\n", "\r"] {
            let source = format!(
                "Subject: Café{newline}Example: first{newline} continuation{newline}{newline}Body"
            );
            fs::write(&file, &source).unwrap();
            let expected = EmlParser::from_string(source).parse().unwrap();
            let mut parser = EmlParser::from_file(&file).unwrap();
            for _ in 0..2 {
                let actual = parser.parse().unwrap();
                assert_eq!(actual.subject, expected.subject);
                assert_eq!(actual.body, expected.body);
                assert_eq!(actual.headers[0].value, expected.headers[0].value);
            }
        }
    }

    #[test]
    fn parse_emails() {
        let parsed =
            EmlParser::parse_email_address(r#""John Smith" <jsmith@example.com>"#.to_string());

        let jsmith = EmailAddress::NameAndEmailAddress {
            name: "John Smith".to_string(),
            address: "jsmith@example.com".to_string(),
        };
        let expected = HeaderFieldValue::SingleEmailAddress(jsmith);

        assert_eq!(parsed, expected);
    }

    #[test]
    fn parse_and_display_emails() {
        // The same email twice, but once uses the quoted version ("John Q. Public")
        // and the other uses unquoted (John Q. Public), both of which are allowed.
        let singles = [
            r#""John Q. Public" < john@example.com>, "#.to_string(),
            r#"John Q. Public < john@example.com>, "#.to_string(),
        ];

        for single in singles {
            let parsed = EmlParser::parse_email_address(single);

            match &parsed {
                HeaderFieldValue::SingleEmailAddress(EmailAddress::NameAndEmailAddress {
                    name,
                    address,
                }) => {
                    assert_eq!(name, "John Q. Public");
                    assert_eq!(address, "john@example.com");
                }
                _ => panic!("Expected SingleEmailAddress, got something else"),
            };

            assert_eq!(parsed.to_string(), r#""John Q. Public" <john@example.com>"#);
        }
    }

    #[test]
    fn quoted_display_must_be_balanced() {
        // The same email twice, but once uses the quoted version ("John Q. Public")
        // and the other uses unquoted (John Q. Public), both of which are allowed.
        let singles = [
            r#"John Q. Public" < john@example.com>, "#.to_string(),
            r#""John Q. Public < john@example.com>, "#.to_string(),
        ];

        for single in singles {
            let parsed = EmlParser::parse_email_address(single);

            if !matches!(parsed, HeaderFieldValue::Unstructured(_)) {
                panic!("Expected Unstructured, got something else");
            }
        }
    }

    #[test]
    fn test_errors() {
        let filename = "nonexistent.eml";
        let parsed = EmlParser::from_file(filename);
        assert!(parsed.is_err());

        let errval = parsed.unwrap_err();
        assert!(matches!(errval, EmlError::IoError(_inner)));
    }

    #[test]
    fn last_header_empty() {
        let eml: Eml = EmlParser::from_string("Foo: ok\nBar: \n\nHello".to_string())
            .with_body()
            .parse()
            .unwrap();

        assert_eq!(2, eml.headers.len());

        let foo = &eml.headers[0];
        let HeaderField { name, value } = foo;
        assert_eq!("Foo", name);
        assert_eq!(&HeaderFieldValue::Unstructured("ok".to_string()), value);

        let bar = &eml.headers[1];
        let HeaderField { name, value } = bar;
        assert_eq!("Bar", name);
        assert_eq!(&HeaderFieldValue::Empty, value);

        assert_eq!(Some("Hello".to_string()), eml.body);
    }

    #[test]
    fn last_header_get_full_value() {
        let eml: Eml = EmlParser::from_string("Foo: ok\nBar: super\n\nHello".to_string())
            .with_body()
            .parse()
            .unwrap();

        assert_eq!(2, eml.headers.len());

        let foo = &eml.headers[0];
        let HeaderField { name, value } = foo;
        assert_eq!("Foo", name);
        assert_eq!(&HeaderFieldValue::Unstructured("ok".to_string()), value);

        let bar = &eml.headers[1];
        let HeaderField { name, value } = bar;
        assert_eq!("Bar", name);
        assert_eq!(&HeaderFieldValue::Unstructured("super".to_string()), value);

        assert_eq!(Some("Hello".to_string()), eml.body);
    }

    /// See https://github.com/aeshirey/EmlParser/issues/14
    #[test]
    fn nonascii() {
        // This previously gave a incorrect results of "tés" and " ba"
        let result = EmlParser::from_string("Foo: tést\nBar: bar\n\nHello".to_string())
            .ignore_body()
            .parse()
            .expect("Should parse");

        let headers = result.headers;
        assert_eq!(2, headers.len());

        let HeaderField { name, value } = &headers[0];
        assert_eq!("Foo", name);
        assert_eq!("tést", value.to_string());

        let HeaderField { name, value } = &headers[1];
        assert_eq!("Bar", name);
        assert_eq!("bar", value.to_string());

        // This previously crashed due to the letter + diacritic being at the end of a header value
        let result = EmlParser::from_string("Foo: testé\nBar: bar\n\nHello".to_string())
            .ignore_body()
            .parse()
            .expect("Should parse");

        let headers = result.headers;
        assert_eq!(2, headers.len());

        let HeaderField { name, value } = &headers[0];
        assert_eq!("Foo", name);
        assert_eq!("testé", value.to_string());

        let HeaderField { name, value } = &headers[1];
        assert_eq!("Bar", name);
        assert_eq!("bar", value.to_string());

        // This previously crashed due to the letter + diacritic being at the end of a header name
        let result = EmlParser::from_string("ō: test\n\n".to_string())
            .ignore_body()
            .parse()
            .unwrap();

        let headers = result.headers;
        assert_eq!(1, headers.len());

        let HeaderField { name, value } = &headers[0];
        assert_eq!("ō", name);
        assert_eq!("test", value.to_string());
    }

    #[test]
    fn test_parse_phishing_emails() {
        for n in 0..10 {
            let filename = format!("test_emails/{n}.eml");

            let mut e = EmlParser::from_file(&filename).expect("Load file");
            let _parsed = e.parse().expect("Parse file");
        }
    }

    #[test]
    fn test_parse_rfc2047() {
        let mut e = EmlParser::from_file("test_emails/rfc2047.eml").unwrap();
        let parsed = e.parse().expect("Parse rfc2047.eml");
        let schöne = HeaderFieldValue::Unstructured("Schöne Grüße".to_string());

        for h in parsed.headers {
            if h.name == "Salutation" {
                assert_eq!(h.value, schöne);
            }
        }
    }
}
