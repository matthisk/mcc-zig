//! A lexer (scanner) for the C language.
//!
//! Covers the C17 token set plus the C23 additions (new keywords, `::`,
//! digit separators, `u8` character constants). It works on a source buffer
//! and never allocates: every token refers back into the source by byte
//! offset, so `Token.slice` recovers its text.
//!
//! The lexer is meant to run on preprocessed source, but it still emits `#`
//! and `##` (and their digraph spellings) as tokens, so a preprocessor can
//! be built on top of it. Comments, whitespace and backslash-newline line
//! splices are skipped.
//!
//! Numbers are scanned as C "preprocessing numbers" and then classified as
//! `integer_literal` or `float_literal`. Checking that the digits and
//! suffixes are valid (for example rejecting `09` or `1uu`) is left to
//! whoever converts the literal to a value.
//!
//! Errors never stop the lexer. Bad input comes back as an `invalid` token
//! and lexing carries on after it.

const std = @import("std");

pub const Token = struct {
    tag: Tag,
    loc: Loc,

    pub const Loc = struct {
        /// Byte offset of the first character of the token.
        start: usize,
        /// Byte offset one past the last character of the token.
        end: usize,
        /// 1-based line number of the first character.
        line: u32,
        /// 1-based byte column of the first character.
        column: u32,
    };

    pub const Tag = enum {
        invalid,
        eof,

        identifier,
        integer_literal,
        float_literal,
        /// Includes any encoding prefix: `'a'`, `L'a'`, `u'a'`, `U'a'`, `u8'a'`.
        char_literal,
        /// Includes any encoding prefix: `"s"`, `L"s"`, `u"s"`, `U"s"`, `u8"s"`.
        string_literal,

        // Punctuators.
        l_bracket, // [ <:
        r_bracket, // ] :>
        l_paren, // (
        r_paren, // )
        l_brace, // { <%
        r_brace, // } %>
        period, // .
        ellipsis, // ...
        arrow, // ->
        plus_plus, // ++
        minus_minus, // --
        ampersand, // &
        asterisk, // *
        plus, // +
        minus, // -
        tilde, // ~
        bang, // !
        slash, // /
        percent, // %
        angle_angle_left, // <<
        angle_angle_right, // >>
        angle_left, // <
        angle_right, // >
        angle_left_equal, // <=
        angle_right_equal, // >=
        equal_equal, // ==
        bang_equal, // !=
        caret, // ^
        pipe, // |
        ampersand_ampersand, // &&
        pipe_pipe, // ||
        question_mark, // ?
        colon, // :
        colon_colon, // :: (C23)
        semicolon, // ;
        equal, // =
        asterisk_equal, // *=
        slash_equal, // /=
        percent_equal, // %=
        plus_equal, // +=
        minus_equal, // -=
        angle_angle_left_equal, // <<=
        angle_angle_right_equal, // >>=
        ampersand_equal, // &=
        caret_equal, // ^=
        pipe_equal, // |=
        comma, // ,
        hash, // # %:
        hash_hash, // ## %:%:

        // Keywords (C17).
        keyword_auto,
        keyword_break,
        keyword_case,
        keyword_char,
        keyword_const,
        keyword_continue,
        keyword_default,
        keyword_do,
        keyword_double,
        keyword_else,
        keyword_enum,
        keyword_extern,
        keyword_float,
        keyword_for,
        keyword_goto,
        keyword_if,
        keyword_inline,
        keyword_int,
        keyword_long,
        keyword_register,
        keyword_restrict,
        keyword_return,
        keyword_short,
        keyword_signed,
        keyword_sizeof,
        keyword_static,
        keyword_struct,
        keyword_switch,
        keyword_typedef,
        keyword_union,
        keyword_unsigned,
        keyword_void,
        keyword_volatile,
        keyword_while,
        keyword__Alignas,
        keyword__Alignof,
        keyword__Atomic,
        keyword__Bool,
        keyword__Complex,
        keyword__Generic,
        keyword__Imaginary,
        keyword__Noreturn,
        keyword__Static_assert,
        keyword__Thread_local,

        // Keywords (C23).
        keyword_alignas,
        keyword_alignof,
        keyword_bool,
        keyword_constexpr,
        keyword_false,
        keyword_nullptr,
        keyword_static_assert,
        keyword_thread_local,
        keyword_true,
        keyword_typeof,
        keyword_typeof_unqual,
        keyword__BitInt,
        keyword__Decimal128,
        keyword__Decimal32,
        keyword__Decimal64,

        /// The fixed spelling of a punctuator or keyword, or null for tokens
        /// whose text varies (identifiers, literals, `invalid`, `eof`).
        /// Digraphs report their primary spelling, e.g. `<:` gives `[`.
        pub fn lexeme(tag: Tag) ?[]const u8 {
            return switch (tag) {
                .invalid, .eof, .identifier, .integer_literal, .float_literal, .char_literal, .string_literal => null,

                .l_bracket => "[",
                .r_bracket => "]",
                .l_paren => "(",
                .r_paren => ")",
                .l_brace => "{",
                .r_brace => "}",
                .period => ".",
                .ellipsis => "...",
                .arrow => "->",
                .plus_plus => "++",
                .minus_minus => "--",
                .ampersand => "&",
                .asterisk => "*",
                .plus => "+",
                .minus => "-",
                .tilde => "~",
                .bang => "!",
                .slash => "/",
                .percent => "%",
                .angle_angle_left => "<<",
                .angle_angle_right => ">>",
                .angle_left => "<",
                .angle_right => ">",
                .angle_left_equal => "<=",
                .angle_right_equal => ">=",
                .equal_equal => "==",
                .bang_equal => "!=",
                .caret => "^",
                .pipe => "|",
                .ampersand_ampersand => "&&",
                .pipe_pipe => "||",
                .question_mark => "?",
                .colon => ":",
                .colon_colon => "::",
                .semicolon => ";",
                .equal => "=",
                .asterisk_equal => "*=",
                .slash_equal => "/=",
                .percent_equal => "%=",
                .plus_equal => "+=",
                .minus_equal => "-=",
                .angle_angle_left_equal => "<<=",
                .angle_angle_right_equal => ">>=",
                .ampersand_equal => "&=",
                .caret_equal => "^=",
                .pipe_equal => "|=",
                .comma => ",",
                .hash => "#",
                .hash_hash => "##",

                // Every keyword tag is named `keyword_<spelling>`.
                inline else => |t| @tagName(t)["keyword_".len..],
            };
        }

        /// A human readable name for diagnostics, e.g. "'->'" or "an identifier".
        pub fn symbol(tag: Tag) []const u8 {
            return switch (tag) {
                .invalid => "an invalid token",
                .eof => "end of file",
                .identifier => "an identifier",
                .integer_literal => "an integer constant",
                .float_literal => "a floating constant",
                .char_literal => "a character constant",
                .string_literal => "a string literal",
                inline else => |t| "'" ++ comptime t.lexeme().? ++ "'",
            };
        }
    };

    pub const keywords = std.StaticStringMap(Tag).initComptime(kvs: {
        const tags = std.enums.values(Tag);
        var list: [tags.len]struct { []const u8, Tag } = undefined;
        var n: usize = 0;
        for (tags) |tag| {
            const name = @tagName(tag);
            if (std.mem.startsWith(u8, name, "keyword_")) {
                list[n] = .{ name["keyword_".len..], tag };
                n += 1;
            }
        }
        const final = list[0..n].*;
        break :kvs &final;
    });

    pub fn getKeyword(bytes: []const u8) ?Tag {
        return keywords.get(bytes);
    }

    /// The source text of this token.
    pub fn slice(token: Token, source: []const u8) []const u8 {
        return source[token.loc.start..token.loc.end];
    }
};

pub const Lexer = struct {
    source: []const u8,
    /// Byte offset of the next character to look at.
    index: usize,
    /// Current 1-based line number.
    line: u32,
    /// Byte offset where the current line starts.
    line_start: usize,

    pub fn init(source: []const u8) Lexer {
        // Skip a UTF-8 byte order mark.
        const start: usize = if (std.mem.startsWith(u8, source, "\xEF\xBB\xBF")) 3 else 0;
        return .{
            .source = source,
            .index = start,
            .line = 1,
            .line_start = start,
        };
    }

    /// Return the next token. At the end of the input this returns an `eof`
    /// token, and keeps returning one if called again.
    pub fn next(self: *Lexer) Token {
        if (self.skipTrivia()) |unterminated_comment| return unterminated_comment;

        var token: Token = .{
            .tag = undefined,
            .loc = .{
                .start = self.index,
                .end = undefined,
                .line = self.line,
                .column = self.column(),
            },
        };

        token.tag = self.lexToken();
        token.loc.end = self.index;
        return token;
    }

    /// Lex one token starting at `self.index`, which is not on whitespace or
    /// a comment. Leaves `self.index` just past the token.
    fn lexToken(self: *Lexer) Token.Tag {
        if (self.index >= self.source.len) return .eof;

        const c = self.source[self.index];
        self.advance();

        switch (c) {
            'a'...'z', 'A'...'Z', '_', 0x80...0xFF => {
                const start = self.index - 1;
                while (self.index < self.source.len and isIdentifierChar(self.source[self.index])) {
                    self.advance();
                }
                const text = self.source[start..self.index];

                // An encoding prefix directly followed by a quote starts a
                // character constant or string literal.
                if (isEncodingPrefix(text)) switch (self.peek(0)) {
                    '"' => {
                        self.advance();
                        return self.lexQuoted('"', .string_literal);
                    },
                    '\'' => {
                        self.advance();
                        return self.lexQuoted('\'', .char_literal);
                    },
                    else => {},
                };

                return Token.getKeyword(text) orelse .identifier;
            },
            '0'...'9' => return self.lexNumber(c),
            '"' => return self.lexQuoted('"', .string_literal),
            '\'' => return self.lexQuoted('\'', .char_literal),

            '[' => return .l_bracket,
            ']' => return .r_bracket,
            '(' => return .l_paren,
            ')' => return .r_paren,
            '{' => return .l_brace,
            '}' => return .r_brace,
            '~' => return .tilde,
            '?' => return .question_mark,
            ';' => return .semicolon,
            ',' => return .comma,

            '.' => {
                if (isDigit(self.peek(0))) return self.lexNumber('.');
                if (self.peek(0) == '.' and self.peek(1) == '.') {
                    self.advanceBy(2);
                    return .ellipsis;
                }
                return .period;
            },
            '-' => return switch (self.peek(0)) {
                '>' => self.take(.arrow),
                '-' => self.take(.minus_minus),
                '=' => self.take(.minus_equal),
                else => .minus,
            },
            '+' => return switch (self.peek(0)) {
                '+' => self.take(.plus_plus),
                '=' => self.take(.plus_equal),
                else => .plus,
            },
            '&' => return switch (self.peek(0)) {
                '&' => self.take(.ampersand_ampersand),
                '=' => self.take(.ampersand_equal),
                else => .ampersand,
            },
            '|' => return switch (self.peek(0)) {
                '|' => self.take(.pipe_pipe),
                '=' => self.take(.pipe_equal),
                else => .pipe,
            },
            '*' => return self.withEqual(.asterisk, .asterisk_equal),
            '/' => return self.withEqual(.slash, .slash_equal),
            '=' => return self.withEqual(.equal, .equal_equal),
            '!' => return self.withEqual(.bang, .bang_equal),
            '^' => return self.withEqual(.caret, .caret_equal),
            '<' => return switch (self.peek(0)) {
                '<' => if (self.peek(1) == '=') self.takeN(2, .angle_angle_left_equal) else self.take(.angle_angle_left),
                '=' => self.take(.angle_left_equal),
                ':' => self.take(.l_bracket),
                '%' => self.take(.l_brace),
                else => .angle_left,
            },
            '>' => return switch (self.peek(0)) {
                '>' => if (self.peek(1) == '=') self.takeN(2, .angle_angle_right_equal) else self.take(.angle_angle_right),
                '=' => self.take(.angle_right_equal),
                else => .angle_right,
            },
            '%' => return switch (self.peek(0)) {
                '=' => self.take(.percent_equal),
                '>' => self.take(.r_brace),
                ':' => if (self.peek(1) == '%' and self.peek(2) == ':') self.takeN(3, .hash_hash) else self.take(.hash),
                else => .percent,
            },
            ':' => return switch (self.peek(0)) {
                '>' => self.take(.r_bracket),
                ':' => self.take(.colon_colon),
                else => .colon,
            },
            '#' => return if (self.peek(0) == '#') self.take(.hash_hash) else .hash,

            else => return .invalid,
        }
    }

    /// Lex the rest of a character constant or string literal. The opening
    /// quote has been consumed. Escape sequences are skipped, not checked.
    fn lexQuoted(self: *Lexer, comptime quote: u8, comptime tag: Token.Tag) Token.Tag {
        const content_start = self.index;
        while (self.index < self.source.len) {
            switch (self.source[self.index]) {
                '\n' => return .invalid, // Unterminated; the newline is not part of the token.
                '\\' => {
                    self.advance();
                    if (self.index < self.source.len) self.advance();
                },
                quote => {
                    // An empty character constant `''` is not valid C.
                    if (quote == '\'' and self.index == content_start) {
                        self.advance();
                        return .invalid;
                    }
                    self.advance();
                    return tag;
                },
                else => self.advance(),
            }
        }
        return .invalid; // Unterminated at end of file.
    }

    /// Lex a preprocessing number whose first character (`first`, a digit or
    /// `.`) has been consumed, then classify it as an integer or a float.
    fn lexNumber(self: *Lexer, first: u8) Token.Tag {
        var is_float = first == '.';
        var is_hex = false;

        if (first == '0' and (self.peek(0) == 'x' or self.peek(0) == 'X') and
            (isHexDigit(self.peek(1)) or self.peek(1) == '.'))
        {
            is_hex = true;
            self.advance();
        }

        while (self.index < self.source.len) {
            const c = self.source[self.index];
            switch (c) {
                'e', 'E', 'p', 'P' => {
                    self.advance();
                    // `e`/`E` is a hex digit in hex constants; `p`/`P` is the
                    // exponent there instead.
                    const is_exponent = if (c == 'e' or c == 'E') !is_hex else is_hex;
                    if (is_exponent) {
                        is_float = true;
                        if (self.peek(0) == '+' or self.peek(0) == '-') self.advance();
                    }
                },
                '.' => {
                    is_float = true;
                    self.advance();
                },
                // C23 digit separator, e.g. 1'000'000.
                '\'' => {
                    if (!isIdentifierChar(self.peek(1))) break;
                    self.advance();
                },
                else => {
                    if (!isIdentifierChar(c)) break;
                    self.advance();
                },
            }
        }

        return if (is_float) .float_literal else .integer_literal;
    }

    /// Skip whitespace, comments and line splices. Returns an `invalid`
    /// token if a block comment is not terminated.
    fn skipTrivia(self: *Lexer) ?Token {
        while (self.index < self.source.len) {
            switch (self.source[self.index]) {
                ' ', '\t', '\n', '\r', 0x0B, 0x0C => self.advance(),
                '\\' => {
                    const splice_len = self.lineSpliceLen();
                    if (splice_len == 0) return null;
                    self.advanceBy(splice_len);
                },
                '/' => switch (self.peek(1)) {
                    '/' => self.skipLineComment(),
                    '*' => {
                        const start = self.index;
                        const line = self.line;
                        const col = self.column();
                        if (!self.skipBlockComment()) return .{
                            .tag = .invalid,
                            .loc = .{ .start = start, .end = self.index, .line = line, .column = col },
                        };
                    },
                    else => return null,
                },
                else => return null,
            }
        }
        return null;
    }

    fn skipLineComment(self: *Lexer) void {
        self.advanceBy(2);
        while (self.index < self.source.len) {
            switch (self.source[self.index]) {
                '\n' => return,
                '\\' => {
                    // A line splice continues the comment onto the next line.
                    const splice_len = self.lineSpliceLen();
                    self.advanceBy(if (splice_len == 0) 1 else splice_len);
                },
                else => self.advance(),
            }
        }
    }

    /// Returns false if the comment runs to the end of the input.
    fn skipBlockComment(self: *Lexer) bool {
        self.advanceBy(2);
        while (self.index < self.source.len) {
            if (self.source[self.index] == '*' and self.peek(1) == '/') {
                self.advanceBy(2);
                return true;
            }
            self.advance();
        }
        return false;
    }

    /// Length of a backslash-newline at `self.index` (also accepting
    /// `\` `\r\n`), or 0 if there is none.
    fn lineSpliceLen(self: *Lexer) usize {
        if (self.peek(0) != '\\') return 0;
        if (self.peek(1) == '\n') return 2;
        if (self.peek(1) == '\r' and self.peek(2) == '\n') return 3;
        return 0;
    }

    fn peek(self: *const Lexer, offset: usize) u8 {
        const i = self.index + offset;
        return if (i < self.source.len) self.source[i] else 0;
    }

    fn advance(self: *Lexer) void {
        if (self.source[self.index] == '\n') {
            self.line += 1;
            self.line_start = self.index + 1;
        }
        self.index += 1;
    }

    fn advanceBy(self: *Lexer, n: usize) void {
        for (0..n) |_| self.advance();
    }

    fn take(self: *Lexer, tag: Token.Tag) Token.Tag {
        self.advance();
        return tag;
    }

    fn takeN(self: *Lexer, n: usize, tag: Token.Tag) Token.Tag {
        self.advanceBy(n);
        return tag;
    }

    fn withEqual(self: *Lexer, plain: Token.Tag, with_equal: Token.Tag) Token.Tag {
        return if (self.peek(0) == '=') self.take(with_equal) else plain;
    }

    fn column(self: *const Lexer) u32 {
        return @intCast(self.index - self.line_start + 1);
    }
};

fn isDigit(c: u8) bool {
    return c >= '0' and c <= '9';
}

fn isHexDigit(c: u8) bool {
    return std.ascii.isHex(c);
}

/// Bytes 0x80 and above are accepted so UTF-8 identifiers lex as one token.
fn isIdentifierChar(c: u8) bool {
    return std.ascii.isAlphanumeric(c) or c == '_' or c >= 0x80;
}

fn isEncodingPrefix(text: []const u8) bool {
    return std.mem.eql(u8, text, "L") or std.mem.eql(u8, text, "u") or
        std.mem.eql(u8, text, "U") or std.mem.eql(u8, text, "u8");
}

// Tests

const testing = std.testing;

fn expectTags(source: []const u8, expected: []const Token.Tag) !void {
    var lexer = Lexer.init(source);
    for (expected) |tag| {
        const token = lexer.next();
        testing.expectEqual(tag, token.tag) catch |err| {
            std.debug.print("unexpected token '{s}' at {d}:{d}\n", .{
                token.slice(source), token.loc.line, token.loc.column,
            });
            return err;
        };
    }
    try testing.expectEqual(Token.Tag.eof, lexer.next().tag);
}

fn expectTexts(source: []const u8, expected: []const []const u8) !void {
    var lexer = Lexer.init(source);
    for (expected) |text| {
        try testing.expectEqualStrings(text, lexer.next().slice(source));
    }
    try testing.expectEqual(Token.Tag.eof, lexer.next().tag);
}

test "empty input" {
    try expectTags("", &.{});
    try expectTags("   \n\t  ", &.{});
    var lexer = Lexer.init("");
    try testing.expectEqual(Token.Tag.eof, lexer.next().tag);
    try testing.expectEqual(Token.Tag.eof, lexer.next().tag);
}

test "keywords and identifiers" {
    try expectTags("int main void return x _foo foo123 Int _Bool bool _Static_assert typeof_unqual", &.{
        .keyword_int, .identifier, .keyword_void,  .keyword_return, .identifier,             .identifier,
        .identifier,  .identifier, .keyword__Bool, .keyword_bool,   .keyword__Static_assert, .keyword_typeof_unqual,
    });
    // Prefix letters that are not followed by a quote are plain identifiers.
    try expectTags("L u U u8 u16 Lx", &.{ .identifier, .identifier, .identifier, .identifier, .identifier, .identifier });
    // UTF-8 identifiers.
    try expectTexts("größe = 1;", &.{ "größe", "=", "1", ";" });
}

test "punctuators" {
    try expectTags("[ ] ( ) { } . ... -> ++ -- & * + - ~ ! / % << >> < > <= >= == != ^ | && || ? : :: ; = *= /= %= += -= <<= >>= &= ^= |= , # ##", &.{
        .l_bracket,         .r_bracket,              .l_paren,                 .r_paren,          .l_brace,
        .r_brace,           .period,                 .ellipsis,                .arrow,            .plus_plus,
        .minus_minus,       .ampersand,              .asterisk,                .plus,             .minus,
        .tilde,             .bang,                   .slash,                   .percent,          .angle_angle_left,
        .angle_angle_right, .angle_left,             .angle_right,             .angle_left_equal, .angle_right_equal,
        .equal_equal,       .bang_equal,             .caret,                   .pipe,             .ampersand_ampersand,
        .pipe_pipe,         .question_mark,          .colon,                   .colon_colon,      .semicolon,
        .equal,             .asterisk_equal,         .slash_equal,             .percent_equal,    .plus_equal,
        .minus_equal,       .angle_angle_left_equal, .angle_angle_right_equal, .ampersand_equal,  .caret_equal,
        .pipe_equal,        .comma,                  .hash,                    .hash_hash,
    });
}

test "punctuators without spaces use maximal munch" {
    try expectTexts("a+++++b", &.{ "a", "++", "++", "+", "b" });
    try expectTexts("x<<=y>>=z", &.{ "x", "<<=", "y", ">>=", "z" });
    try expectTexts("p->q..r...", &.{ "p", "->", "q", ".", ".", "r", "..." });
    try expectTexts("a&&b||!c", &.{ "a", "&&", "b", "||", "!", "c" });
}

test "digraphs" {
    try expectTags("<: :> <% %> %: %:%:", &.{ .l_bracket, .r_bracket, .l_brace, .r_brace, .hash, .hash_hash });
}

test "integer literals" {
    try expectTags("0 42 0777 0x1F 0XdeadBEEF 0b1010 42u 42UL 42ll 42ULL 1'000'000 0x1e 100wb", &.{
        .integer_literal, .integer_literal, .integer_literal, .integer_literal, .integer_literal,
        .integer_literal, .integer_literal, .integer_literal, .integer_literal, .integer_literal,
        .integer_literal, .integer_literal, .integer_literal,
    });
    try expectTexts("1'000'000", &.{"1'000'000"});
}

test "float literals" {
    try expectTags("1.0 .5 5. 1e10 1E-3 2.5e+7 1.0f 1.0L 0x1p3 0x1.8P-2 0x.8p0 1e10f", &.{
        .float_literal, .float_literal, .float_literal, .float_literal, .float_literal, .float_literal,
        .float_literal, .float_literal, .float_literal, .float_literal, .float_literal, .float_literal,
    });
    try expectTexts("1e-3-2", &.{ "1e-3", "-", "2" });
    try expectTexts("0x1e-3", &.{ "0x1e", "-", "3" });
}

test "character constants" {
    try expectTags("'a' '\\n' '\\'' '\\\\' '\\x41' L'a' u'a' U'a' u8'a' 'ab'", &.{
        .char_literal, .char_literal, .char_literal, .char_literal, .char_literal,
        .char_literal, .char_literal, .char_literal, .char_literal, .char_literal,
    });
    try expectTexts("u8'a'", &.{"u8'a'"});
}

test "string literals" {
    try expectTags("\"\" \"hello\" \"a\\\"b\" \"tab\\t\" L\"wide\" u\"16\" U\"32\" u8\"utf8\"", &.{
        .string_literal, .string_literal, .string_literal, .string_literal,
        .string_literal, .string_literal, .string_literal, .string_literal,
    });
    try expectTexts("puts(\"a\\\"b\");", &.{ "puts", "(", "\"a\\\"b\"", ")", ";" });
    // An escaped newline continues the literal on the next line.
    try expectTexts("\"ab\\\ncd\" x", &.{ "\"ab\\\ncd\"", "x" });
}

test "comments are skipped" {
    try expectTexts(
        \\int /* block */ x; // line comment
        \\/* multi
        \\   line * / comment */ y
        \\// continued \
        \\   still comment
        \\z
    , &.{ "int", "x", ";", "y", "z" });
    try expectTexts("a/**/b", &.{ "a", "b" });
    try expectTexts("a / b /= c", &.{ "a", "/", "b", "/=", "c" });
}

test "line splices are skipped between tokens" {
    try expectTexts("a \\\n b \\\r\n c", &.{ "a", "b", "c" });
}

test "line and column numbers" {
    const source =
        \\int main(void) {
        \\    /* a
        \\       b */ return 0;
        \\}
    ;
    var lexer = Lexer.init(source);
    const expected = [_]struct { []const u8, u32, u32 }{
        .{ "int", 1, 1 }, .{ "main", 1, 5 }, .{ "(", 1, 9 },       .{ "void", 1, 10 },
        .{ ")", 1, 14 },  .{ "{", 1, 16 },   .{ "return", 3, 13 }, .{ "0", 3, 20 },
        .{ ";", 3, 21 },  .{ "}", 4, 1 },
    };
    for (expected) |e| {
        const token = lexer.next();
        try testing.expectEqualStrings(e[0], token.slice(source));
        try testing.expectEqual(e[1], token.loc.line);
        try testing.expectEqual(e[2], token.loc.column);
    }
    const eof = lexer.next();
    try testing.expectEqual(Token.Tag.eof, eof.tag);
    try testing.expectEqual(@as(u32, 4), eof.loc.line);
    try testing.expectEqual(source.len, eof.loc.start);
}

test "byte order mark is skipped" {
    var lexer = Lexer.init("\xEF\xBB\xBFint");
    const token = lexer.next();
    try testing.expectEqual(Token.Tag.keyword_int, token.tag);
    try testing.expectEqual(@as(u32, 1), token.loc.column);
}

test "invalid input produces invalid tokens and lexing continues" {
    // Characters outside the C source character set.
    try expectTags("a @ b ` c $", &.{ .identifier, .invalid, .identifier, .invalid, .identifier, .invalid });
    // Unterminated string stops at the newline.
    try expectTags("\"abc\nx", &.{ .invalid, .identifier });
    try expectTexts("\"abc\nx", &.{ "\"abc", "x" });
    // Unterminated at end of file.
    try expectTags("'a", &.{.invalid});
    try expectTags("\"abc\\", &.{.invalid});
    // Empty character constant.
    try expectTags("'' x", &.{ .invalid, .identifier });
    // Unterminated block comment.
    try expectTags("x /* never closed", &.{ .identifier, .invalid });
    // A stray backslash.
    try expectTags("a \\ b", &.{ .identifier, .invalid, .identifier });
}

test "a small program" {
    const source =
        \\#include <stdio.h>
        \\
        \\static int square(int n) { return n * n; }
        \\
        \\int main(int argc, char **argv) {
        \\    for (int i = 0; i < argc; ++i)
        \\        printf("%d: %s\n", square(i), argv[i]);
        \\    return 0;
        \\}
    ;
    try expectTexts(source, &.{
        "#",             "include", "<",      "stdio", ".",    "h",      ">",
        "static",        "int",     "square", "(",     "int",  "n",      ")",
        "{",             "return",  "n",      "*",     "n",    ";",      "}",
        "int",           "main",    "(",      "int",   "argc", ",",      "char",
        "*",             "*",       "argv",   ")",     "{",    "for",    "(",
        "int",           "i",       "=",      "0",     ";",    "i",      "<",
        "argc",          ";",       "++",     "i",     ")",    "printf", "(",
        "\"%d: %s\\n\"", ",",       "square", "(",     "i",    ")",      ",",
        "argv",          "[",       "i",      "]",     ")",    ";",      "return",
        "0",             ";",       "}",
    });
}

test "symbol names" {
    try testing.expectEqualStrings("'->'", Token.Tag.arrow.symbol());
    try testing.expectEqualStrings("'while'", Token.Tag.keyword_while.symbol());
    try testing.expectEqualStrings("an identifier", Token.Tag.identifier.symbol());
}

test "every keyword and punctuator round trips through its lexeme" {
    for (std.enums.values(Token.Tag)) |tag| {
        if (tag.lexeme()) |text| {
            var lexer = Lexer.init(text);
            try testing.expectEqual(tag, lexer.next().tag);
            try testing.expectEqual(Token.Tag.eof, lexer.next().tag);
        }
    }
}
