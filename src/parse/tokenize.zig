//! Tokenization functionality for the Roc parser.
//!
//! This module provides the tokenizer that converts Roc source code into
//! a stream of tokens for parsing. It handles all Roc language tokens including
//! keywords, identifiers, literals, operators, and punctuation, representing
//! them as offsets into the source code with additional metadata.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const tracy = @import("tracy");
const NumericLiteral = @import("NumericLiteral.zig");
const escape_table = @import("escape.zig");

const DataSpan = base.DataSpan;
const CommonEnv = base.CommonEnv;

/// representation of a token in the source code, like '+', 'foo', '=', '{'
/// these are represented by an offset into the bytes of the source code
/// and an extra field that stores either the length of the token or
/// an index into the string interner
pub const Token = struct {
    tag: Tag,
    region: base.Region,
    extra: Extra,

    pub const Extra = union {
        interned: base.Ident.Idx,
        /// An `Int` or `Float` token's index in `TokenizedBuffer.numbers`.
        number: u32,
        none: u32,
    };

    pub const List = std.MultiArrayList(@This());

    pub const Idx = u32;
    pub const Span = struct { span: DataSpan };

    pub const Tag = enum(u8) {
        EndOfFile,

        // primitives
        Float,
        StringStart, // the " that starts a string
        StringEnd, // the " that ends a string
        MultilineStringStart, // the """ or \\ that starts a multiline string
        StringPart,
        MalformedStringPart, // malformed, but should be treated similar to a StringPart in the parser
        SingleQuote,
        MalformedSingleQuote, // malformed, but should be treated similar to a SingleQuote in the parser
        Int,
        MalformedNumberBadSuffix, // malformed, but should be treated similar to an int in the parser
        MalformedNumberUnicodeSuffix, // malformed, but should be treated similar to an int in the parser
        MalformedNumberNoDigits, // malformed, but should be treated similar to an int in the parser
        MalformedNumberNoExponentDigits, // malformed, but should be treated similar to an int in the parser
        MalformedNumberMisplacedSeparator, // malformed, but should be treated similar to an int in the parser

        // Should be treated as StringPart in the parser, but we forward the error to the ast
        MalformedInvalidUnicodeEscapeSequence,
        MalformedInvalidEscapeSequence,

        UpperIdent,
        LowerIdent,
        MalformedUnicodeIdent,
        Underscore,
        // Keep these dot-suffix classes contiguous and in this order. The hot
        // parser kernel uses range branches over them; changing the order must
        // be followed by the ReleaseFast assembly audit required by design.md.
        DotInt,
        NoSpaceDotInt,
        DotLowerIdent,
        NoSpaceDotLowerIdent,
        DotQuestionLowerIdent,
        NoSpaceDotQuestionLowerIdent,
        DotUpperIdent,
        NoSpaceDotUpperIdent,
        MalformedDotUnicodeIdent,
        MalformedNoSpaceDotUnicodeIdent,
        MalformedDotQuestionUnicodeIdent,
        MalformedNoSpaceDotQuestionUnicodeIdent,

        NamedUnderscore,
        MalformedNamedUnderscoreUnicode,

        OpaqueName,
        MalformedOpaqueNameUnicode,
        MalformedOpaqueNameWithoutName,

        OpenRound,
        CloseRound,
        OpenSquare,
        CloseSquare,
        OpenCurly,
        CloseCurly,
        OpenStringInterpolation,
        CloseStringInterpolation,
        NoSpaceOpenRound,
        // NoSpaceOpenCurly,

        OpPlus,
        OpStar,
        OpPizza,
        OpAssign,
        OpBinaryMinus, // trailing whitespace
        OpUnaryMinus, // no trailing whitespace
        OpNotEquals,
        OpBang,
        OpAnd,
        OpAmpersand,
        OpQuestion,
        OpDoubleQuestion,
        OpOr,
        OpBar,
        OpDoubleSlash,
        OpSlash,
        OpPercent,
        OpCaret,
        OpGreaterThanOrEq,
        OpGreaterThan,
        OpLessThanOrEq,
        OpBackArrow,
        OpLessThan,
        OpDoubleDotLessThan, // ..<  (exclusive range)
        OpDoubleDotEquals, // ..=  (inclusive range)
        OpEquals,
        OpColonEqual,
        OpDoubleColon,
        NoSpaceOpQuestion,

        Comma,
        Dot,
        DoubleDot,
        TripleDot,
        DotStar,
        OpColon,
        OpArrow,
        OpFatArrow,
        OpBackslash,

        // Keywords
        KwApp,
        KwAs,
        KwCrash,
        KwDbg,
        KwElse,
        KwExpect,
        KwExpectBang,
        KwExposes,
        KwExposing,
        KwFor,
        KwForBang,
        KwHosted,
        KwIf,
        KwImport,
        KwIn,
        KwMatch,
        KwModule,
        KwPackage,
        KwPackages,
        KwPlatform,
        KwProvides,
        KwRequires,
        KwReturn,
        KwTargets,
        KwVar,
        KwWhere,
        KwWhile,
        KwBreak,
        KwContinue,

        MalformedUnknownToken,

        /// Returns true if the node is malformed.
        pub fn isMalformed(tok: Tag) bool {
            // This function explicitly lists all variants to ensure new malformed nodes aren't missed.
            return switch (tok) {
                .EndOfFile,
                .Float,
                .StringStart,
                .StringEnd,
                .MultilineStringStart,
                .StringPart,
                .SingleQuote,
                .Int,
                .UpperIdent,
                .LowerIdent,
                .Underscore,
                .DotLowerIdent,
                .DotQuestionLowerIdent,
                .DotInt,
                .DotUpperIdent,
                .NoSpaceDotInt,
                .NoSpaceDotLowerIdent,
                .NoSpaceDotQuestionLowerIdent,
                .NoSpaceDotUpperIdent,
                .NamedUnderscore,
                .OpaqueName,
                .OpenRound,
                .CloseRound,
                .OpenSquare,
                .CloseSquare,
                .OpenCurly,
                .CloseCurly,
                .OpenStringInterpolation,
                .CloseStringInterpolation,
                .NoSpaceOpenRound,
                .OpPlus,
                .OpStar,
                .OpPizza,
                .OpAssign,
                .OpBinaryMinus,
                .OpUnaryMinus,
                .OpNotEquals,
                .OpBang,
                .OpAnd,
                .OpAmpersand,
                .OpQuestion,
                .OpDoubleQuestion,
                .OpOr,
                .OpBar,
                .OpDoubleSlash,
                .OpSlash,
                .OpPercent,
                .OpCaret,
                .OpGreaterThanOrEq,
                .OpGreaterThan,
                .OpLessThanOrEq,
                .OpBackArrow,
                .OpLessThan,
                .OpDoubleDotLessThan,
                .OpDoubleDotEquals,
                .OpEquals,
                .OpColonEqual,
                .OpDoubleColon,
                .NoSpaceOpQuestion,
                .Comma,
                .Dot,
                .DoubleDot,
                .TripleDot,
                .DotStar,
                .OpColon,
                .OpArrow,
                .OpFatArrow,
                .OpBackslash,
                .KwApp,
                .KwAs,
                .KwCrash,
                .KwDbg,
                .KwElse,
                .KwExpect,
                .KwExpectBang,
                .KwExposes,
                .KwExposing,
                .KwFor,
                .KwForBang,
                .KwHosted,
                .KwIf,
                .KwImport,
                .KwIn,
                .KwMatch,
                .KwModule,
                .KwPackage,
                .KwPackages,
                .KwPlatform,
                .KwProvides,
                .KwRequires,
                .KwReturn,
                .KwTargets,
                .KwVar,
                .KwWhere,
                .KwWhile,
                .KwBreak,
                .KwContinue,
                => false,

                .MalformedDotUnicodeIdent,
                .MalformedDotQuestionUnicodeIdent,
                .MalformedInvalidEscapeSequence,
                .MalformedInvalidUnicodeEscapeSequence,
                .MalformedNamedUnderscoreUnicode,
                .MalformedNoSpaceDotUnicodeIdent,
                .MalformedNoSpaceDotQuestionUnicodeIdent,
                .MalformedNumberBadSuffix,
                .MalformedNumberNoDigits,
                .MalformedNumberNoExponentDigits,
                .MalformedNumberMisplacedSeparator,
                .MalformedNumberUnicodeSuffix,
                .MalformedOpaqueNameUnicode,
                .MalformedOpaqueNameWithoutName,
                .MalformedUnicodeIdent,
                .MalformedUnknownToken,
                .MalformedSingleQuote,
                .MalformedStringPart,
                => true,
            };
        }

        pub fn isInterned(tok: Tag) bool {
            return tok == .UpperIdent or
                tok == .LowerIdent or
                tok == .DotLowerIdent or
                tok == .DotUpperIdent or
                tok == .NoSpaceDotLowerIdent or
                tok == .NoSpaceDotUpperIdent or
                tok == .NamedUnderscore or
                tok == .MalformedNamedUnderscoreUnicode or
                tok == .MalformedNoSpaceDotUnicodeIdent or
                tok == .MalformedUnicodeIdent or
                tok == .MalformedDotUnicodeIdent or
                tok == .MalformedOpaqueNameUnicode or
                tok == .OpaqueName or
                tok == .DotQuestionLowerIdent or
                tok == .NoSpaceDotQuestionLowerIdent or
                tok == .MalformedNoSpaceDotQuestionUnicodeIdent or
                tok == .MalformedDotQuestionUnicodeIdent;
        }

        /// Returns true if this token can end an expression, meaning a following
        /// minus sign should be treated as a binary operator rather than unary.
        /// For example, in `x-1`, the minus after `x` (LowerIdent) should be binary.
        pub fn canEndExpression(tok: Tag) bool {
            return tok == .LowerIdent or
                tok == .UpperIdent or
                tok == .MalformedUnicodeIdent or
                tok == .NamedUnderscore or
                tok == .MalformedNamedUnderscoreUnicode or
                tok == .OpaqueName or
                tok == .MalformedOpaqueNameUnicode or
                tok == .DotLowerIdent or
                tok == .DotUpperIdent or
                tok == .DotInt or
                tok == .NoSpaceDotLowerIdent or
                tok == .NoSpaceDotUpperIdent or
                tok == .NoSpaceDotInt or
                tok == .MalformedDotUnicodeIdent or
                tok == .MalformedNoSpaceDotUnicodeIdent or
                tok == .Int or
                tok == .Float or
                tok == .MalformedNumberBadSuffix or
                tok == .MalformedNumberUnicodeSuffix or
                tok == .MalformedNumberNoDigits or
                tok == .MalformedNumberNoExponentDigits or
                tok == .MalformedNumberMisplacedSeparator or
                tok == .CloseRound or
                tok == .CloseSquare or
                tok == .CloseCurly or
                tok == .CloseStringInterpolation or
                tok == .TripleDot or
                tok == .StringEnd or
                tok == .SingleQuote or
                tok == .MalformedSingleQuote or
                tok == .DotQuestionLowerIdent or
                tok == .NoSpaceDotQuestionLowerIdent or
                tok == .MalformedDotQuestionUnicodeIdent or
                tok == .MalformedNoSpaceDotQuestionUnicodeIdent;
        }

        /// This function is used to keep around the first malformed node.
        /// For example, if an integer has no digits and a bad suffix `0bu22`,
        /// we keep the first malformed node that the integer has no digits instead of pointing out the bad suffix.
        fn updateIfNotMalformed(tok: Tag, next: Tag) Tag {
            if (tok.isMalformed()) {
                return tok;
            }
            return next;
        }

        /// A broad syntax-highlight category for a token tag. This is the single
        /// source of truth that both the LSP semantic-token provider and the
        /// playground's HTML token view classify against, so a new token tag is
        /// classified in exactly one place.
        pub const HighlightCategory = enum {
            /// Language keywords such as `if`, `match`, and `while`.
            keyword,
            /// Type and opaque names (uppercase identifiers).
            type,
            /// Value-level identifiers (lowercase identifiers and named underscores).
            variable,
            /// Record field access such as `.name`.
            field,
            /// Tag access such as `.Ok`.
            tag,
            /// Numeric literals.
            number,
            /// String and single-quote literals.
            string,
            /// Operators.
            operator,
            /// Grouping brackets: parentheses, square brackets, and curly braces.
            bracket,
            /// Structural punctuation such as commas, dots, and underscores.
            punctuation,
            /// Tokens that receive no special highlighting (end of file, unknown tokens).
            default,
        };

        /// Classify a token tag into its `HighlightCategory`. Highlight consumers
        /// switch over the returned category rather than over individual tags, so
        /// this exhaustive switch is the one place that assigns a category to each tag.
        pub fn highlightCategory(tok: Tag) HighlightCategory {
            return switch (tok) {
                .KwApp,
                .KwAs,
                .KwCrash,
                .KwDbg,
                .KwElse,
                .KwExpect,
                .KwExpectBang,
                .KwExposes,
                .KwExposing,
                .KwFor,
                .KwForBang,
                .KwHosted,
                .KwIf,
                .KwImport,
                .KwIn,
                .KwMatch,
                .KwModule,
                .KwPackage,
                .KwPackages,
                .KwPlatform,
                .KwProvides,
                .KwRequires,
                .KwReturn,
                .KwTargets,
                .KwVar,
                .KwWhere,
                .KwWhile,
                .KwBreak,
                .KwContinue,
                => .keyword,

                .UpperIdent,
                .OpaqueName,
                .MalformedOpaqueNameUnicode,
                .MalformedOpaqueNameWithoutName,
                => .type,

                .LowerIdent,
                .NamedUnderscore,
                .MalformedNamedUnderscoreUnicode,
                .MalformedUnicodeIdent,
                .MalformedDotUnicodeIdent,
                .MalformedDotQuestionUnicodeIdent,
                .MalformedNoSpaceDotUnicodeIdent,
                .MalformedNoSpaceDotQuestionUnicodeIdent,
                => .variable,

                .DotLowerIdent,
                .DotQuestionLowerIdent,
                .NoSpaceDotLowerIdent,
                .NoSpaceDotQuestionLowerIdent,
                => .field,

                .DotUpperIdent,
                .NoSpaceDotUpperIdent,
                => .tag,

                .Int,
                .Float,
                .DotInt,
                .NoSpaceDotInt,
                .MalformedNumberBadSuffix,
                .MalformedNumberUnicodeSuffix,
                .MalformedNumberNoDigits,
                .MalformedNumberNoExponentDigits,
                .MalformedNumberMisplacedSeparator,
                => .number,

                .StringStart,
                .StringEnd,
                .StringPart,
                .MultilineStringStart,
                .SingleQuote,
                .MalformedSingleQuote,
                .MalformedStringPart,
                .MalformedInvalidUnicodeEscapeSequence,
                .MalformedInvalidEscapeSequence,
                => .string,

                .OpPlus,
                .OpStar,
                .OpPizza,
                .OpAssign,
                .OpBinaryMinus,
                .OpUnaryMinus,
                .OpNotEquals,
                .OpBang,
                .OpAnd,
                .OpAmpersand,
                .OpQuestion,
                .OpDoubleQuestion,
                .OpOr,
                .OpBar,
                .OpDoubleSlash,
                .OpSlash,
                .OpPercent,
                .OpCaret,
                .OpGreaterThanOrEq,
                .OpGreaterThan,
                .OpLessThanOrEq,
                .OpBackArrow,
                .OpLessThan,
                .OpDoubleDotLessThan,
                .OpDoubleDotEquals,
                .OpEquals,
                .OpColonEqual,
                .OpDoubleColon,
                .NoSpaceOpQuestion,
                .OpColon,
                .OpArrow,
                .OpFatArrow,
                .OpBackslash,
                .DoubleDot,
                .TripleDot,
                .DotStar,
                => .operator,

                .OpenRound,
                .CloseRound,
                .OpenSquare,
                .CloseSquare,
                .OpenCurly,
                .CloseCurly,
                .OpenStringInterpolation,
                .CloseStringInterpolation,
                .NoSpaceOpenRound,
                => .bracket,

                .Comma,
                .Dot,
                .Underscore,
                => .punctuation,

                .EndOfFile,
                .MalformedUnknownToken,
                => .default,
            };
        }
    };

    comptime {
        const ordered_dot_suffix_tags = [_]Tag{
            .DotInt,
            .NoSpaceDotInt,
            .DotLowerIdent,
            .NoSpaceDotLowerIdent,
            .DotQuestionLowerIdent,
            .NoSpaceDotQuestionLowerIdent,
            .DotUpperIdent,
            .NoSpaceDotUpperIdent,
            .MalformedDotUnicodeIdent,
            .MalformedNoSpaceDotUnicodeIdent,
            .MalformedDotQuestionUnicodeIdent,
            .MalformedNoSpaceDotQuestionUnicodeIdent,
        };
        const first = @backingInt(ordered_dot_suffix_tags[0]);
        for (ordered_dot_suffix_tags, 0..) |tag, offset| {
            if (@backingInt(tag) != first + offset) {
                @compileError("dot suffix token tags must remain contiguous for parser dispatch");
            }
        }
    }

    /// Words reserved everywhere in a file. The tokenizer turns each into its
    /// keyword token, so none of them can be used as a name.
    pub const keywords = std.StaticStringMap(Tag).initComptime(.{
        .{ "and", .OpAnd },
        .{ "as", .KwAs },
        .{ "break", .KwBreak },
        .{ "continue", .KwContinue },
        .{ "crash", .KwCrash },
        .{ "dbg", .KwDbg },
        .{ "else", .KwElse },
        .{ "expect", .KwExpect },
        .{ "expect!", .KwExpectBang },
        .{ "exposing", .KwExposing },
        .{ "for", .KwFor },
        .{ "for!", .KwForBang },
        .{ "if", .KwIf },
        .{ "import", .KwImport },
        .{ "in", .KwIn },
        .{ "match", .KwMatch },
        .{ "or", .OpOr },
        .{ "return", .KwReturn },
        .{ "var", .KwVar },
        .{ "where", .KwWhere },
        .{ "while", .KwWhile },
    });

    /// Words that are keywords only in a module header. The tokenizer emits
    /// each of them as a `LowerIdent`, so they are ordinary names everywhere
    /// else in the file. When the header parser accepts one of them as a
    /// keyword, it retags that token with the keyword tag here, so the token
    /// buffer records exactly which occurrences are header keywords.
    pub const header_keywords = std.StaticStringMap(Tag).initComptime(.{
        .{ "app", .KwApp },
        .{ "exposes", .KwExposes },
        .{ "hosted", .KwHosted },
        .{ "module", .KwModule },
        .{ "package", .KwPackage },
        .{ "packages", .KwPackages },
        .{ "platform", .KwPlatform },
        .{ "provides", .KwProvides },
        .{ "requires", .KwRequires },
        .{ "targets", .KwTargets },
    });

    /// The source spelling of a keyword token, or null for any other token.
    /// Read from `keywords` and `header_keywords`, so the recognizers and every
    /// writer of keyword text share those tables.
    pub fn keywordText(tag: Tag) ?[]const u8 {
        for (keywords.keys(), keywords.values()) |text, keyword_tag| {
            if (keyword_tag == tag) return text;
        }
        for (header_keywords.keys(), header_keywords.values()) |text, keyword_tag| {
            if (keyword_tag == tag) return text;
        }
        return null;
    }

    comptime {
        @setEvalBranchQuota(100_000);
        // A keyword token tag without a spelling in `keywords` or
        // `header_keywords` could be neither recognized nor written back out.
        for (std.meta.fieldNames(Tag)) |name| {
            if (std.mem.startsWith(u8, name, "Kw") and keywordText(@field(Tag, name)) == null) {
                @compileError("keyword token " ++ name ++ " has no spelling in Token.keywords or Token.header_keywords");
            }
        }
        // `base` knows these words without depending on the tokenizer.
        if (keywords.keys().len != base.Ident.reserved_words.len) @compileError("base.Ident.reserved_words differs from Token.keywords");
        for (base.Ident.reserved_words) |word| {
            if (!keywords.has(word)) @compileError("reserved word " ++ word ++ " is not in Token.keywords");
        }
    }

    /// The numeric-literal suffixes the tokenizer accepts, derived at comptime
    /// from `NumericLiteral.DeprecatedSuffix` so the accepted set and the set the
    /// parser can interpret are equal by construction.
    pub const valid_number_suffixes = blk: {
        const Suffix = NumericLiteral.DeprecatedSuffix;
        const fields = @typeInfo(Suffix).@"enum".field_values;
        var kvs: [fields.len - 1]struct { []const u8, Suffix } = undefined;
        var i: usize = 0;
        for (fields) |field| {
            const suffix: Suffix = @fromBackingInt(@intCast(field));
            if (suffix.oldText()) |text| {
                kvs[i] = .{ text, suffix };
                i += 1;
            }
        }
        break :blk std.StaticStringMap(Suffix).initComptime(kvs);
    };
};

/// The buffer that accumulates tokens.
pub const TokenizedBuffer = struct {
    tokens: Token.List,
    /// The value facts of each `Int` and `Float` token, in token order.
    numbers: std.ArrayList(NumericLiteral.Scanned) = .empty,
    env: *CommonEnv,

    pub fn initCapacity(env: *CommonEnv, gpa: std.mem.Allocator, capacity: usize) std.mem.Allocator.Error!TokenizedBuffer {
        var tokens = Token.List{};
        try tokens.ensureTotalCapacity(gpa, capacity);
        return TokenizedBuffer{
            .tokens = tokens,
            .env = env,
        };
    }

    pub fn deinit(self: *TokenizedBuffer, gpa: std.mem.Allocator) void {
        self.tokens.deinit(gpa);
        self.numbers.deinit(gpa);
    }

    /// The value facts the tokenizer recorded for an `Int` or `Float` token.
    pub fn scannedNumber(self: *const TokenizedBuffer, token: Token.Idx) NumericLiteral.Scanned {
        const tag = self.tokens.items(.tag)[@intCast(token)];
        std.debug.assert(tag == .Int or tag == .Float);
        return self.numbers.items[self.tokens.items(.extra)[@intCast(token)].number];
    }

    pub fn resolve(self: *const TokenizedBuffer, idx: usize) base.Region {
        return self.tokens.items(.region)[idx];
    }

    /// Loads the current token if it is an identifier.
    /// Otherwise returns null.
    /// Returns the tag of the token at the given index.
    pub fn tokenTag(self: *const TokenizedBuffer, token: Token.Idx) Token.Tag {
        return self.tokens.items(.tag)[@intCast(token)];
    }

    pub fn resolveIdentifier(self: *const TokenizedBuffer, token: Token.Idx) ?base.Ident.Idx {
        const tag = self.tokens.items(.tag)[@intCast(token)];
        const extra = self.tokens.items(.extra)[@intCast(token)];
        if (tag.isInterned()) {
            return extra.interned;
        } else {
            return null;
        }
    }
};

/// Represents a diagnostic message including its position in the source.
pub const Diagnostic = struct {
    tag: Tag,
    region: base.Region,

    /// Represents the type of diagnostic message.
    pub const Tag = enum {
        MisplacedCarriageReturn,
        AsciiControl,
        LeadingZero,
        UppercaseBase,
        InvalidUnicodeEscapeSequence,
        InvalidEscapeSequence,
        UnclosedString,
        NonPrintableUnicodeInStrLiteral,
        InvalidUtf8InSource,
        DollarInMiddleOfIdentifier,
        SingleQuoteTooLong,
        SingleQuoteEmpty,
        SingleQuoteUnclosed,
        BidiControlInSource,
        TooManyTokenizationErrors,
        Utf8ByteOrderMark,
    };
};

/// Accumulates a number token's `NumericLiteral.Scanned` record as the
/// cursor consumes the token's digits.
pub const NumberScanner = struct {
    scanned: NumericLiteral.Scanned = .{ .significand = 0, .exponent10 = 0, .suffix = .none, .flags = .{} },
    /// Decimal digits in `scanned.significand`, counted from the first
    /// nonzero one.
    significant_digits: u8 = 0,
    /// Mantissa digits written after the decimal point.
    fraction_digits: u32 = 0,
    /// The written exponent, applied by `finish`.
    written_exponent: i64 = 0,

    fn decimalDigit(self: *NumberScanner, digit: u8) void {
        if (self.significant_digits == 0 and digit == 0) return;
        if (self.significant_digits == NumericLiteral.Scanned.max_significant_digits) {
            self.scanned.flags.exact = false;
            return;
        }
        self.scanned.significand = self.scanned.significand * 10 + digit;
        self.significant_digits += 1;
    }

    fn radixDigit(self: *NumberScanner, comptime radix: u8, digit: u8) void {
        const shifted = @mulWithOverflow(self.scanned.significand, radix);
        const added = @addWithOverflow(shifted[0], digit);
        if (shifted[1] != 0 or added[1] != 0) {
            self.scanned.flags.exact = false;
            return;
        }
        self.scanned.significand = added[0];
    }

    fn exponent(self: *NumberScanner, magnitude: u32, negative: bool) void {
        if (magnitude > NumericLiteral.Scanned.max_written_exponent) {
            self.scanned.flags.exact = false;
            return;
        }
        self.written_exponent = if (negative) -@as(i64, magnitude) else magnitude;
    }

    fn finish(self: *NumberScanner) void {
        const exponent10 = self.written_exponent - self.fraction_digits;
        if (exponent10 > NumericLiteral.Scanned.max_exponent10 or exponent10 < std.math.minInt(i32)) {
            self.scanned.flags.exact = false;
            return;
        }
        self.scanned.exponent10 = @intCast(exponent10);
    }
};

/// The cursor is our current position in the input text, and it collects messages.
/// Note that instead of allocating its own message list, the caller must pass in a pre-allocated
/// slice of Message. The field `message_count` tracks how many messages have been written.
/// This can grow beyond the length of the slice, and if so, it means there are more messages
/// than the caller has allocated space for. The caller can either ignore these messages or
/// allocate a larger slice and tokenize again.
pub const Cursor = struct {
    buf: []const u8,
    pos: u32,
    messages: []Diagnostic,
    message_count: u32,
    has_non_carriage_return_errors: bool = false,
    /// Where the first diagnostic that did not fit in `messages` points.
    /// Meaningful only once `message_count` exceeds `messages.len`.
    first_dropped_region: base.Region = base.Region.zero(),
    tab_width: u8 = 4, // TODO: make this configurable
    /// The value facts of the number token `chompNumber` scanned last.
    number: NumberScanner = .{},
    /// Whether the number token `chompNumber` is scanning has a digit
    /// separator without a digit of its radix on both sides.
    misplaced_separator: bool = false,

    /// Initialize a Cursor with the given input buffer and a pre-allocated messages slice.
    pub fn init(buf: []const u8, messages: []Diagnostic) Cursor {
        return Cursor{
            .buf = buf,
            .pos = 0,
            .messages = messages,
            .message_count = 0,
        };
    }

    /// Record a diagnostic for the source bytes `begin..end`. Every
    /// diagnostic covers at least one byte, so a report always has source
    /// text to point at.
    fn pushMessage(self: *Cursor, tag: Diagnostic.Tag, begin: u32, end: u32) void {
        std.debug.assert(begin < end and end <= self.buf.len);
        if (tag != .MisplacedCarriageReturn) self.has_non_carriage_return_errors = true;
        const region = base.Region.from_raw_offsets(begin, end);
        if (self.message_count < self.messages.len) {
            self.messages[self.message_count] = Diagnostic{ .tag = tag, .region = region };
        } else if (self.message_count == self.messages.len) {
            self.first_dropped_region = region;
        }
        self.message_count += 1;
    }

    /// Returns the current byte, or null if at the end.
    pub fn peek(self: *Cursor) ?u8 {
        if (self.pos < self.buf.len) {
            return self.buf[self.pos];
        }
        return null;
    }

    /// Returns the byte at the given lookahead offset.
    pub fn peekAt(self: *Cursor, lookahead: u32) ?u8 {
        if (self.pos + lookahead < self.buf.len) {
            return self.buf[self.pos + lookahead];
        }
        return null;
    }

    pub fn isPeekedCharInRange(self: *Cursor, lookahead: u32, start: u8, end: u8) bool {
        const peeked = self.peekAt(lookahead);

        return if (peeked) |c|
            c >= start and c <= end
        else
            false;
    }

    /// Chomps "trivia" (whitespace, comments, etc.).
    pub fn chompTrivia(self: *Cursor) void {
        while (self.pos < self.buf.len) {
            const b = self.buf[self.pos];
            if (b == ' ') {
                self.pos += 1;
            } else if (b == '\t') {
                self.pos += 1;
            } else if (b == '\n') {
                self.pos += 1;
            } else if (b == '\r') {
                self.pos += 1;
                if (self.pos < self.buf.len and self.buf[self.pos] == '\n') {
                    self.pos += 1;
                } else {
                    self.pushMessage(.MisplacedCarriageReturn, self.pos - 1, self.pos);
                }
            } else if (b == '#') {
                self.pos += 1;
                while (self.pos < self.buf.len and self.buf[self.pos] != '\n' and self.buf[self.pos] != '\r') {
                    self.pos += 1;
                }
            } else if (b >= 0 and b <= 31) {
                self.pushMessage(.AsciiControl, self.pos, self.pos + 1);
                self.pos += 1;
            } else {
                break;
            }
        }
    }

    /// Chomp a number token starting at its first digit, recording its value
    /// facts in `self.number`.
    pub fn chompNumber(self: *Cursor) Token.Tag {
        const start = self.pos;
        const initialDigit = self.buf[start];
        self.pos += 1;
        self.number = .{};
        self.misplaced_separator = false;
        self.number.decimalDigit(initialDigit - '0');

        var tok = Token.Tag.Int;
        if (initialDigit == '0') {
            var saw_separator = false;
            while (true) {
                const c = self.peek() orelse 0;
                // A base prefix is the two characters `0x`, `0o` or `0b`
                // with nothing between them. After a separator the letter
                // is not a prefix, so `0_x10` ends in the bad suffix `x10`.
                if (!saw_separator) {
                    if (self.chompBasePrefixedInteger(c)) |prefixed| {
                        tok = prefixed;
                        break;
                    }
                }
                switch (c) {
                    '0'...'9' => {
                        tok = self.chompNumberBase10();
                        tok = self.chompNumberSuffix(tok);
                        self.pushMessage(.LeadingZero, start, self.pos);
                        break;
                    },
                    NumericLiteral.digit_separator => {
                        saw_separator = true;
                        self.chompDigitSeparator(10);
                        continue;
                    },
                    '.' => {
                        self.pos -= 1; // Go back to the initial 0
                        tok = self.chompNumberBase10();
                        tok = self.chompNumberSuffix(tok);
                        break;
                    },
                    else => {
                        tok = self.chompNumberSuffix(tok);
                        break;
                    },
                }
            }
        } else {
            tok = self.chompNumberBase10();
            tok = self.chompNumberSuffix(tok);
        }
        if (self.misplaced_separator) {
            tok = tok.updateIfNotMalformed(.MalformedNumberMisplacedSeparator);
        }
        self.number.finish();
        return tok;
    }

    /// Chomp the digit separator at the cursor, recording whether it lacks a
    /// digit of `radix` on either side. A base prefix letter, a decimal point,
    /// an exponent marker or sign, another separator, or the end of the
    /// number is not a digit, so `0x_10`, `1_`, `1__0`, `1_.5` and `1e_5` each
    /// have a misplaced separator.
    fn chompDigitSeparator(self: *Cursor, comptime radix: u8) void {
        std.debug.assert(self.buf[self.pos] == NumericLiteral.digit_separator);
        const digit_before = self.pos > 0 and NumericLiteral.isDigitInRadix(self.buf[self.pos - 1], radix);
        const digit_after = self.pos + 1 < self.buf.len and NumericLiteral.isDigitInRadix(self.buf[self.pos + 1], radix);
        if (!digit_before or !digit_after) self.misplaced_separator = true;
        self.pos += 1;
    }

    /// Chomp a base prefix letter and the integer it introduces, if `c` (the
    /// byte after a leading `0`) is one. Returns the resulting token tag.
    fn chompBasePrefixedInteger(self: *Cursor, c: u8) ?Token.Tag {
        inline for (NumericLiteral.base_prefixes) |prefix| {
            if (c == prefix.lower or c == prefix.upper) {
                if (c == prefix.upper) {
                    self.pushMessage(.UppercaseBase, self.pos, self.pos + 1);
                }
                self.pos += 1;
                var tok = Token.Tag.Int;
                self.chompRadixDigits(prefix.radix) catch {
                    tok = .MalformedNumberNoDigits;
                };
                return self.chompNumberSuffix(tok);
            }
        }
        return null;
    }

    /// Chomps an exponent including sign and digits, if one if found.
    /// Returns true if an exponent was chomped.
    /// Will error if the exponent has no digits.
    pub fn chompExponent(self: *Cursor) error{EmptyExponent}!bool {
        if (NumericLiteral.isExponentMarker(self.peek() orelse 0)) {
            self.pos += 1;
            // Optional sign
            var negative = false;
            if (self.peek() orelse 0 == '+' or self.peek() orelse 0 == '-') {
                negative = self.buf[self.pos] == '-';
                self.pos += 1;
            }
            var magnitude: u32 = 0;
            var contains_digits = false;
            while (self.peek()) |c| {
                if (c >= '0' and c <= '9') {
                    contains_digits = true;
                    if (magnitude <= NumericLiteral.Scanned.max_written_exponent / 10) {
                        magnitude = magnitude * 10 + (c - '0');
                    } else {
                        magnitude = NumericLiteral.Scanned.max_written_exponent + 1;
                    }
                    self.pos += 1;
                } else if (c == NumericLiteral.digit_separator) {
                    self.chompDigitSeparator(10);
                } else {
                    break;
                }
            }
            if (!contains_digits) return error.EmptyExponent;
            self.number.exponent(magnitude, negative);
            return true;
        }
        return false;
    }

    /// Chomp what's expected to be the suffix of a number.
    /// Returns either the original token hypothesis, or a malformed token tag.
    pub fn chompNumberSuffix(self: *Cursor, hypothesis: Token.Tag) Token.Tag {
        if (self.peek()) |c| {
            const is_ident_char = (c >= 'a' and c <= 'z') or (c >= 'A' and c <= 'Z') or (c >= '0' and c <= '9') or c == '_' or c == '$' or c >= 0x80;
            if (!is_ident_char) {
                return hypothesis;
            }
        } else {
            return hypothesis;
        }
        const start = self.pos;
        if (!self.chompIdentGeneral()) {
            return hypothesis.updateIfNotMalformed(.MalformedNumberUnicodeSuffix);
        }
        const suffix = self.buf[start..self.pos];
        if (Token.valid_number_suffixes.get(suffix)) |deprecated_suffix| {
            self.number.scanned.suffix = deprecated_suffix;
            return hypothesis;
        } else {
            return hypothesis.updateIfNotMalformed(.MalformedNumberBadSuffix);
        }
    }

    /// Chomp a number in base 10. The number can be an int or float.
    /// Returns the tag of the number type.
    /// Will return a malformed node if the exponent is malformed.
    /// Before calling this method, a valid leading digit must have been parsed.
    pub fn chompNumberBase10(self: *Cursor) Token.Tag {
        var token_type: Token.Tag = .Int;
        self.chompDecimalDigits(.before_point);
        if (self.peek() orelse 0 == '.' and (self.isPeekedCharInRange(1, '0', '9') or NumericLiteral.isExponentMarker(self.peekAt(1) orelse 0))) {
            self.pos += 1;
            self.number.scanned.flags.had_decimal_point = true;
            self.chompDecimalDigits(.after_point);
            token_type = .Float;
        }
        const has_exponent = self.chompExponent() catch {
            return .MalformedNumberNoExponentDigits;
        };
        if (has_exponent) {
            token_type = .Float;
        }
        return token_type;
    }

    /// Chomp a run of decimal mantissa digits, with any digit separators
    /// among them, recording them in `self.number`.
    fn chompDecimalDigits(self: *Cursor, comptime position: enum { before_point, after_point }) void {
        while (self.pos < self.buf.len) {
            const c = self.buf[self.pos];
            if (c >= '0' and c <= '9') {
                self.number.decimalDigit(c - '0');
                if (position == .after_point) self.number.fraction_digits += 1;
                self.pos += 1;
            } else if (c == NumericLiteral.digit_separator) {
                self.chompDigitSeparator(10);
            } else {
                break;
            }
        }
    }

    /// Chomp the digits of an integer in `radix`, with any digit separators
    /// among them, recording their value in `self.number`. Will error if the
    /// integer has no digits.
    fn chompRadixDigits(self: *Cursor, comptime radix: u8) error{EmptyInteger}!void {
        var contains_digits = false;
        while (self.peek()) |c| {
            if (NumericLiteral.digitInRadix(c, radix)) |digit| {
                contains_digits = true;
                self.number.radixDigit(radix, digit);
                self.pos += 1;
            } else if (c == NumericLiteral.digit_separator) {
                self.chompDigitSeparator(radix);
            } else {
                break;
            }
        }
        if (!contains_digits) {
            return error.EmptyInteger;
        }
    }

    /// Chomps an identifier starting with a lowercase letter.
    /// Also checks if the resulting identifier is a keyword.
    /// Returns the token type - LowerIdent or Kw*
    pub fn chompIdentLower(self: *Cursor) Token.Tag {
        const start = self.pos;
        if (!self.chompIdentGeneral()) {
            return .MalformedUnicodeIdent;
        }
        const ident = self.buf[start..self.pos];
        const kw = Token.keywords.get(ident);
        return kw orelse .LowerIdent;
    }

    /// Chomps a general identifier - either upper or lower case.
    /// Doesn't check if the identifier is a keyword, since we assume the caller already
    /// determined that was impossible (e.g. because the first character was uppercase),
    /// or otherwise not relevant.
    ///
    /// Returns whether the chomped identifier was valid - i.e. didn't contain any non-ascii characters.
    pub fn chompIdentGeneral(self: *Cursor) bool {
        var valid = true;
        const start_pos = self.pos;
        while (self.pos < self.buf.len) {
            const c = self.buf[self.pos];
            if ((c >= 'a' and c <= 'z') or (c >= 'A' and c <= 'Z') or (c >= '0' and c <= '9') or c == '_' or c == '!' or c == '$') {
                // Allow $ as a valid identifier character
                if (c == '$' and self.pos > start_pos) {
                    // But warn if it's not at the start (pos > start_pos means we've moved)
                    // Use pushMessage to specify the exact location of the $ character
                    self.pushMessage(.DollarInMiddleOfIdentifier, self.pos, self.pos + 1);
                }
                self.pos += 1;
            } else if (c >= 0x80) {
                valid = false;
                self.pos += 1;
            } else {
                break;
            }
        }
        return valid;
    }

    pub fn chompInteger(self: *Cursor) void {
        while (self.pos < self.buf.len) {
            const c = self.buf[self.pos];
            if (c >= '0' and c <= '9') {
                self.pos += 1;
            } else {
                break;
            }
        }
    }

    pub fn chompEscapeSequenceWithQuote(self: *Cursor, quote_char: ?u8) error{ InvalidUnicodeEscapeSequence, InvalidEscapeSequence }!void {
        // Store the start position of the escape sequence (before the backslash)
        const escape_start = if (self.pos > 0) self.pos - 1 else self.pos;

        const escape_byte = self.peek() orelse 0;
        const interpretation = escape_table.lookup(escape_byte) orelse {
            // Include the character after the backslash in the error region
            const end_pos = if (self.peek() != null) self.pos + 1 else self.pos;
            self.pushMessage(.InvalidEscapeSequence, escape_start, end_pos);
            return error.InvalidEscapeSequence;
        };
        switch (interpretation) {
            .byte => {
                self.pos += 1;
            },
            .unicode => {
                self.pos += 1;

                if (self.peek() == '(') {
                    self.pos += 1;
                } else {
                    self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos);
                    return error.InvalidUnicodeEscapeSequence;
                }

                const hex_start = self.pos;
                while (true) {
                    if (self.peek() == ')') {
                        if (self.pos == hex_start) {
                            // Empty unicode escape sequence
                            self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos + 1);
                            self.pos += 1;
                            return error.InvalidUnicodeEscapeSequence;
                        }
                        self.pos += 1;
                        break;
                    } else if (self.peek() != null) {
                        const next = self.peek() orelse 0;
                        if ((next >= '0' and next <= '9') or
                            (next >= 'a' and next <= 'f') or
                            (next >= 'A' and next <= 'F'))
                        {
                            self.pos += 1;
                        } else {
                            // Invalid hex character - advance to the closing paren if possible
                            // to include the full escape sequence in the error region, but stop
                            // if we encounter the closing quote or newline
                            while (self.pos < self.buf.len) {
                                const next_char = self.peek() orelse 0;
                                if (next_char == ')' or next_char == '\n') {
                                    break;
                                }
                                if (quote_char) |qc| {
                                    if (next_char == qc) {
                                        break;
                                    }
                                }
                                self.pos += 1;
                            }
                            if (self.pos < self.buf.len and self.peek() == ')') {
                                self.pos += 1;
                            }
                            self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos);
                            return error.InvalidUnicodeEscapeSequence;
                        }
                    } else {
                        self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos);
                        return error.InvalidUnicodeEscapeSequence;
                    }
                }
                const hex_code = self.buf[hex_start .. self.pos - 1];
                const codepoint = std.fmt.parseInt(u21, hex_code, 16) catch {
                    self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos);
                    return error.InvalidUnicodeEscapeSequence;
                };

                if (!std.unicode.utf8ValidCodepoint(codepoint)) {
                    self.pushMessage(.InvalidUnicodeEscapeSequence, escape_start, self.pos);
                    return error.InvalidUnicodeEscapeSequence;
                }
            },
        }
    }

    pub fn chompSingleQuoteLiteral(self: *Cursor) Token.Tag {
        const State = union(enum) {
            Empty,
            Enough,
            TooLong,
            Invalid,
        };

        std.debug.assert(self.peek() == '\'');
        const start = self.pos;

        // Skip the initial quote.
        self.pos += 1;
        var state: State = .Empty;

        while (self.pos < self.buf.len) {
            const c = self.buf[self.pos];

            if (c == '\n') {
                break;
            }

            self.pos += 1;

            switch (state) {
                .Empty => switch (c) {
                    '\'' => {
                        self.pushMessage(.SingleQuoteEmpty, start, self.pos);
                        return .MalformedSingleQuote;
                    },
                    '\\' => {
                        state = .Enough;
                        self.chompEscapeSequenceWithQuote('\'') catch {
                            state = .Invalid;
                        };
                    },
                    else => {
                        self.pos -= 1;
                        state = if (self.chompUTF8CodepointWithValidation() == null) .Invalid else .Enough;
                    },
                },
                .Enough => switch (c) {
                    '\'' => {
                        return .SingleQuote;
                    },
                    else => {
                        state = .TooLong;
                    },
                },
                .TooLong => switch (c) {
                    '\'' => {
                        self.pushMessage(.SingleQuoteTooLong, start, self.pos);
                        return .MalformedSingleQuote;
                    },
                    else => {},
                },
                .Invalid => switch (c) {
                    '\'' => {
                        return .MalformedSingleQuote;
                    },
                    else => {},
                },
            }
        }

        self.pushMessage(.SingleQuoteUnclosed, start, self.pos);
        return .MalformedSingleQuote;
    }

    /// Chomps a UTF-8 codepoint and advances the cursor position.
    /// Reports InvalidUtf8InSource diagnostic if the sequence is invalid or incomplete.
    /// Reports NonPrintableUnicodeInStrLiteral for non-printable characters.
    /// Returns the decoded codepoint if valid, null if invalid.
    fn chompUTF8CodepointWithValidation(self: *Cursor) ?u21 {
        std.debug.assert(self.pos < self.buf.len);
        const c = self.buf[self.pos];

        if (c < 0x80) {
            // Single-byte UTF-8 (ASCII)
            // Allow tab (0x09) in addition to standard printable ASCII
            if (!std.ascii.isPrint(c) and c != '\t') {
                self.pushMessage(.NonPrintableUnicodeInStrLiteral, self.pos, self.pos + 1);
            }
            self.pos += 1;
            return c;
        }

        const utf8_len = std.unicode.utf8ByteSequenceLength(c) catch {
            self.pushMessage(.InvalidUtf8InSource, self.pos, self.pos + 1);
            self.pos += 1;
            return null;
        };
        if (self.pos + utf8_len > self.buf.len) {
            // Incomplete UTF-8 sequence at end of input
            self.pushMessage(.InvalidUtf8InSource, self.pos, self.pos + 1);
            self.pos += 1;
            return null;
        }
        const utf8_bytes = self.buf[self.pos .. self.pos + utf8_len];
        const codepoint = std.unicode.utf8Decode(utf8_bytes) catch {
            self.pushMessage(.InvalidUtf8InSource, self.pos, self.pos + 1);
            self.pos += 1;
            return null;
        };

        // Check if the Unicode codepoint is printable
        // Unicode categories: Cc (control), Cn (unassigned), Co (private use), Cs (surrogate)
        if (codepoint < 0x20 or // C0 control characters
            (codepoint >= 0x7F and codepoint <= 0x9F) or // C1 control characters
            (codepoint >= 0xD800 and codepoint <= 0xDFFF) or // Surrogate pairs (invalid in UTF-8)
            codepoint == 0xFFFE or codepoint == 0xFFFF) // Non-characters
        {
            self.pushMessage(.NonPrintableUnicodeInStrLiteral, self.pos, self.pos + utf8_len);
        }

        // Valid UTF-8 sequence - advance by the full sequence length
        self.pos += utf8_len;
        return codepoint;
    }
};

/// The output of the tokenizer.
pub const TokenOutput = struct {
    tokens: TokenizedBuffer,
    messages: []Diagnostic,
    extra_messages_dropped: usize,
    /// Where the first dropped diagnostic points. Meaningful only when
    /// `extra_messages_dropped` is nonzero.
    first_dropped_region: base.Region,
    /// Fatal status survives diagnostic buffer exhaustion.
    has_errors: bool,
    /// Formatting eligibility is independent of the diagnostic buffer capacity.
    has_non_carriage_return_errors: bool,
    /// Literal bidi controls reject the whole module, independently of recovery.
    source_rejected: bool,
};

const StringKind = enum {
    single_line,
    multi_line,
};

const StringInterpolationState = struct {
    kind: StringKind,
    curly_depth: u32,
    /// Where the string literal this interpolation interrupts begins.
    opening_quote_pos: u32,
};

/// The tokenizer that uses a Cursor and produces a TokenizedBuffer.
pub const Tokenizer = struct {
    cursor: Cursor,
    output: TokenizedBuffer,
    string_interpolation_stack: std.array_list.Managed(StringInterpolationState),
    env: *CommonEnv,
    source_rejected: bool = false,

    /// Creates a new Tokenizer.
    /// Note that the caller must also provide a pre-allocated messages buffer.
    pub fn init(env: *CommonEnv, gpa: std.mem.Allocator, text: []const u8, messages: []Diagnostic) std.mem.Allocator.Error!Tokenizer {
        const cursor = Cursor.init(text, messages);
        // Even the densest syntax averages three bytes per token, and most code
        // is sparser; a file that has more tokens grows the buffer as usual.
        const output = try TokenizedBuffer.initCapacity(env, gpa, text.len / 3 + 16);
        return Tokenizer{
            .cursor = cursor,
            .output = output,
            .string_interpolation_stack = std.array_list.Managed(StringInterpolationState).init(gpa),
            .env = env,
        };
    }

    pub fn deinit(self: *Tokenizer, gpa: std.mem.Allocator) void {
        self.output.deinit(gpa);
        self.string_interpolation_stack.deinit();
    }

    pub fn finishAndDeinit(self: *Tokenizer) TokenOutput {
        self.string_interpolation_stack.deinit();
        const actual_message_count = @min(self.cursor.message_count, self.cursor.messages.len);
        return .{
            .tokens = self.output,
            .messages = self.cursor.messages[0..actual_message_count],
            .extra_messages_dropped = self.cursor.message_count - actual_message_count,
            .first_dropped_region = self.cursor.first_dropped_region,
            .has_errors = self.cursor.message_count != 0,
            .has_non_carriage_return_errors = self.cursor.has_non_carriage_return_errors,
            .source_rejected = self.source_rejected,
        };
    }

    /// Returns the tag of the last token pushed, or null if no tokens have been pushed yet.
    fn lastTokenTag(self: *const Tokenizer) ?Token.Tag {
        const len = self.output.tokens.len;
        if (len == 0) return null;
        return self.output.tokens.items(.tag)[len - 1];
    }

    /// Pushes a token with the given tag, token offset, and extra.
    fn pushTokenNormalHere(self: *Tokenizer, gpa: std.mem.Allocator, tag: Token.Tag, tok_offset: Token.Idx) std.mem.Allocator.Error!void {
        std.debug.assert(!tag.isInterned());
        try self.output.tokens.append(gpa, .{
            .tag = tag,
            .region = base.Region.from_raw_offsets(tok_offset, self.cursor.pos),
            .extra = .{ .none = 0 },
        });
    }

    /// Pushes a number token `chompNumber` just scanned. An `Int` or `Float`
    /// token carries the index of its `NumericLiteral.Scanned` record.
    fn pushNumberTokenHere(self: *Tokenizer, gpa: std.mem.Allocator, tag: Token.Tag, tok_offset: Token.Idx) std.mem.Allocator.Error!void {
        if (tag != .Int and tag != .Float) return self.pushTokenNormalHere(gpa, tag, tok_offset);
        const number_idx = std.math.cast(u32, self.output.numbers.items.len) orelse return error.OutOfMemory;
        try self.output.numbers.append(gpa, self.cursor.number.scanned);
        errdefer _ = self.output.numbers.pop();
        try self.output.tokens.append(gpa, .{
            .tag = tag,
            .region = base.Region.from_raw_offsets(tok_offset, self.cursor.pos),
            .extra = .{ .number = number_idx },
        });
    }

    fn pushTokenInternedHere(
        self: *Tokenizer,
        gpa: std.mem.Allocator,
        tag: Token.Tag,
        tok_offset: Token.Idx,
        text_offset: Token.Idx,
    ) Allocator.Error!void {
        const text = self.cursor.buf[text_offset..self.cursor.pos];
        const id = try self.env.insertIdent(gpa, base.Ident.for_text(text));

        std.debug.assert(tag.isInterned());
        try self.output.tokens.append(gpa, .{
            .tag = tag,
            .extra = .{ .interned = id },
            .region = base.Region.from_raw_offsets(tok_offset, self.cursor.pos),
        });
    }

    /// The main tokenize loop. This loops over the whole input buffer, tokenizing as it goes.
    pub fn tokenize(self: *Tokenizer, gpa: std.mem.Allocator) std.mem.Allocator.Error!void {
        const trace = tracy.trace(@src());
        defer trace.end();

        // Diagnose the file encoding marker separately from ordinary syntax.
        if (std.mem.startsWith(u8, self.cursor.buf, "\xEF\xBB\xBF")) {
            self.cursor.pushMessage(.Utf8ByteOrderMark, 0, 3);
            self.cursor.pos = 3;
        }

        // Scan the complete source before recovery or a bounded diagnostic buffer
        // can hide a control. Escaped literal values are not source characters.
        var bidi_controls = base.bidi.Iterator{ .bytes = self.cursor.buf };
        while (bidi_controls.next()) |occurrence| {
            self.source_rejected = true;
            self.cursor.pushMessage(.BidiControlInSource, @intCast(occurrence.offset), @intCast(occurrence.offset + occurrence.control.utf8.len));
        }

        var sawWhitespace: bool = true;
        while (self.cursor.pos < self.cursor.buf.len) {
            const start = self.cursor.pos;
            const sp = sawWhitespace;
            sawWhitespace = false;
            const b = self.cursor.buf[self.cursor.pos];
            switch (b) {
                // Whitespace & control characters
                0...32, '#' => {
                    self.cursor.chompTrivia();
                    sawWhitespace = true;
                },

                // Dot (.)
                '.' => {
                    const next = self.cursor.peekAt(1);
                    if (next) |n| {
                        if (n == '.') {
                            if (self.cursor.peekAt(2) == '.') {
                                self.cursor.pos += 3;
                                try self.pushTokenNormalHere(gpa, .TripleDot, start);
                            } else if (self.cursor.peekAt(2) == '<') {
                                self.cursor.pos += 3;
                                try self.pushTokenNormalHere(gpa, .OpDoubleDotLessThan, start);
                            } else if (self.cursor.peekAt(2) == '=') {
                                self.cursor.pos += 3;
                                try self.pushTokenNormalHere(gpa, .OpDoubleDotEquals, start);
                            } else {
                                self.cursor.pos += 2;
                                try self.pushTokenNormalHere(gpa, .DoubleDot, start);
                            }
                        } else if (n >= '0' and n <= '9') {
                            self.cursor.pos += 1;
                            self.cursor.chompInteger();
                            var tag: Token.Tag = if (sp) .DotInt else .NoSpaceDotInt;
                            const suffix_start = self.cursor.pos;
                            const suffix_tag = self.cursor.chompNumberSuffix(tag);
                            if (self.cursor.pos != suffix_start) {
                                tag = if (suffix_tag == .MalformedNumberUnicodeSuffix)
                                    .MalformedNumberUnicodeSuffix
                                else
                                    .MalformedNumberBadSuffix;
                            }
                            try self.pushTokenNormalHere(gpa, tag, start);
                        } else if (n == '?') {
                            const var_prefix_len = self.varSpelledPrefixLenAt(2);
                            const begins_field = var_prefix_len > 0 or if (self.cursor.peekAt(2)) |c|
                                (c >= 'a' and c <= 'z') or c >= 0x80
                            else
                                false;

                            if (begins_field) {
                                // Optional record-field access is one lexical unit, just like
                                // ordinary `.field` access. Only trivia before the dot is
                                // permitted; `.`/`?`/the lowercase field name stay adjacent.
                                self.cursor.pos += 2;
                                const text_start = self.cursor.pos;
                                self.cursor.pos += var_prefix_len;
                                const valid = self.cursor.chompIdentGeneral();
                                const tag: Token.Tag = if (valid)
                                    if (sp) .DotQuestionLowerIdent else .NoSpaceDotQuestionLowerIdent
                                else if (sp)
                                    .MalformedDotQuestionUnicodeIdent
                                else
                                    .MalformedNoSpaceDotQuestionUnicodeIdent;
                                try self.pushTokenInternedHere(gpa, tag, start, text_start);
                            } else {
                                self.cursor.pos += 1;
                                try self.pushTokenNormalHere(gpa, .Dot, start);
                            }
                        } else if ((n >= 'a' and n <= 'z') or self.varSpelledPrefixLenAt(1) > 0) {
                            // A `.$name` or `._$name` field is tokenized like any other so
                            // the parser can report its name once.
                            const var_prefix_len = self.varSpelledPrefixLenAt(1);
                            var tag: Token.Tag = if (sp) .DotLowerIdent else .NoSpaceDotLowerIdent;
                            self.cursor.pos += 1;
                            const text_start = self.cursor.pos;
                            self.cursor.pos += var_prefix_len;
                            if (!self.cursor.chompIdentGeneral()) {
                                tag = .MalformedDotUnicodeIdent;
                            }
                            try self.pushTokenInternedHere(gpa, tag, start, text_start);
                        } else if (n >= 'A' and n <= 'Z') {
                            var tag: Token.Tag = if (sp) .DotUpperIdent else .NoSpaceDotUpperIdent;
                            self.cursor.pos += 1;
                            const text_start = self.cursor.pos;
                            if (!self.cursor.chompIdentGeneral()) {
                                tag = .MalformedDotUnicodeIdent;
                            }
                            try self.pushTokenInternedHere(gpa, tag, start, text_start);
                        } else if (n >= 0x80 and n <= 0xff) {
                            self.cursor.pos += 1;
                            const text_start = self.cursor.pos;
                            const ok = self.cursor.chompIdentGeneral();
                            if (!ok) {
                                // malformed unicode ident remains malformed
                            }
                            try self.pushTokenInternedHere(gpa, .MalformedDotUnicodeIdent, start, text_start);
                        } else if (n == open_curly) {
                            self.cursor.pos += 1;
                            try self.pushTokenNormalHere(gpa, .Dot, start);
                        } else if (n == '*') {
                            self.cursor.pos += 2;
                            try self.pushTokenNormalHere(gpa, .DotStar, start);
                        } else {
                            self.cursor.pos += 1;
                            try self.pushTokenNormalHere(gpa, .Dot, start);
                        }
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .Dot, start);
                    }
                },

                // Minus (-)
                '-' => {
                    const next = self.cursor.peekAt(1);
                    if (next) |n| {
                        if (n == '>') {
                            self.cursor.pos += 2;
                            try self.pushTokenNormalHere(gpa, .OpArrow, start);
                        } else if (n == ' ' or n == '\t' or n == '\n' or n == '\r' or n == '#') {
                            self.cursor.pos += 1;
                            try self.pushTokenNormalHere(gpa, .OpBinaryMinus, start);
                        } else if (n >= '0' and n <= '9') {
                            // When there's no whitespace before the minus (sp == false) and
                            // the previous token can end an expression, this is binary minus
                            // followed by a number (e.g., x-1), not a negative number literal.
                            // When there is whitespace before minus (sp == true), treat -N as
                            // a negative literal (e.g., `if True -10 else x`).
                            const prev_can_end_expr = if (self.lastTokenTag()) |prev| prev.canEndExpression() else false;
                            if (!sp and prev_can_end_expr) {
                                self.cursor.pos += 1;
                                try self.pushTokenNormalHere(gpa, .OpBinaryMinus, start);
                            } else {
                                self.cursor.pos += 1;
                                const tag = self.cursor.chompNumber();
                                self.cursor.number.scanned.flags.is_negative = true;
                                try self.pushNumberTokenHere(gpa, tag, start);
                            }
                        } else {
                            // A minus is unary when an expression starts right after it and
                            // it does not continue a preceding expression. This is the same
                            // rule as a minus before a number: `x-y`, `x-$y`, and `x-...` are
                            // subtraction, while `-y`, `-$y`, and `-...` are negation.
                            const starts_operand = canFollowUnaryMinus(n) or
                                (n == '.' and self.cursor.peekAt(2) == '.' and self.cursor.peekAt(3) == '.');
                            const prev_can_end_expr = if (self.lastTokenTag()) |prev| prev.canEndExpression() else false;
                            self.cursor.pos += 1;
                            const tokenType: Token.Tag = if (starts_operand and (sp or !prev_can_end_expr)) .OpUnaryMinus else .OpBinaryMinus;
                            try self.pushTokenNormalHere(gpa, tokenType, start);
                        }
                    } else {
                        self.cursor.pos += 1;
                        // No next character - default to unary
                        try self.pushTokenNormalHere(gpa, .OpUnaryMinus, start);
                    }
                },

                // Exclamation (!)
                '!' => {
                    if (self.cursor.peekAt(1) == '=') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpNotEquals, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpBang, start);
                    }
                },

                // Ampersand (&)
                '&' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpAmpersand, start);
                },

                // Comma (,)
                ',' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .Comma, start);
                },

                // Question mark (?)
                '?' => {
                    if (self.cursor.peekAt(1) == '?') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpDoubleQuestion, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, if (sp) .OpQuestion else .NoSpaceOpQuestion, start);
                    }
                },

                // Pipe (|)
                '|' => {
                    if (self.cursor.peekAt(1) == '>') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpPizza, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpBar, start);
                    }
                },

                // Plus (+)
                '+' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpPlus, start);
                },

                // Star (*)
                '*' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpStar, start);
                },

                // Slash (/)
                '/' => {
                    if (self.cursor.peekAt(1) == '/') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpDoubleSlash, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpSlash, start);
                    }
                },

                // Backslash (\)
                '\\' => {
                    if (self.cursor.peekAt(1) == '\\') {
                        try self.tokenizeMultilineStringLiteral(gpa);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpBackslash, start);
                    }
                },

                // Percent (%)
                '%' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpPercent, start);
                },

                // Caret (^)
                '^' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpCaret, start);
                },

                // Greater-than (>)
                '>' => {
                    if (self.cursor.peekAt(1) == '=') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpGreaterThanOrEq, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpGreaterThan, start);
                    }
                },

                // Less-than (<)
                '<' => {
                    if (self.cursor.peekAt(1) == '=') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpLessThanOrEq, start);
                    } else if (self.cursor.peekAt(1) == '-') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpBackArrow, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpLessThan, start);
                    }
                },

                // Equals (=)
                '=' => {
                    if (self.cursor.peekAt(1) == '=') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpEquals, start);
                    } else if (self.cursor.peekAt(1) == '>') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpFatArrow, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpAssign, start);
                    }
                },

                // Colon (:)
                ':' => {
                    if (self.cursor.peekAt(1) == '=') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpColonEqual, start);
                    } else if (self.cursor.peekAt(1) == ':') {
                        self.cursor.pos += 2;
                        try self.pushTokenNormalHere(gpa, .OpDoubleColon, start);
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .OpColon, start);
                    }
                },

                '(' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, if (sp) .OpenRound else .NoSpaceOpenRound, start);
                },
                '[' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .OpenSquare, start);
                },
                open_curly => {
                    self.cursor.pos += 1;
                    if (self.string_interpolation_stack.items.len > 0) {
                        const top = &self.string_interpolation_stack.items[self.string_interpolation_stack.items.len - 1];
                        top.curly_depth += 1;
                    }
                    try self.pushTokenNormalHere(gpa, .OpenCurly, start);
                },

                ')' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .CloseRound, start);
                },
                ']' => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .CloseSquare, start);
                },
                close_curly => {
                    self.cursor.pos += 1;
                    if (self.string_interpolation_stack.items.len > 0) {
                        const top = &self.string_interpolation_stack.items[self.string_interpolation_stack.items.len - 1];
                        if (top.curly_depth > 0) {
                            top.curly_depth -= 1;
                            try self.pushTokenNormalHere(gpa, .CloseCurly, start);
                            continue;
                        }

                        const last = self.string_interpolation_stack.pop() orelse unreachable; // the enclosing branch checked the stack is non-empty
                        try self.pushTokenNormalHere(gpa, .CloseStringInterpolation, start);
                        try self.tokenizeStringLikeLiteralBody(gpa, last.kind, last.opening_quote_pos);
                    } else {
                        try self.pushTokenNormalHere(gpa, .CloseCurly, start);
                    }
                },

                '_' => {
                    const next = self.cursor.peekAt(1);
                    if (next) |n| {
                        if ((n >= 'a' and n <= 'z') or (n >= 'A' and n <= 'Z') or (n >= '0' and n <= '9')) {
                            var tok: Token.Tag = .NamedUnderscore;
                            self.cursor.pos += 2;
                            if (!self.cursor.chompIdentGeneral()) {
                                tok = .MalformedNamedUnderscoreUnicode;
                            }
                            try self.pushTokenInternedHere(gpa, tok, start, start);
                        } else if (self.varSpelledPrefixLenAt(0) == 2) {
                            // `_$name`: an intentionally unused `var`
                            var tag: Token.Tag = .LowerIdent;
                            self.cursor.pos += 2;
                            if (!self.cursor.chompIdentGeneral()) {
                                tag = .MalformedUnicodeIdent;
                            }
                            try self.pushTokenInternedHere(gpa, tag, start, start);
                        } else {
                            self.cursor.pos += 1;
                            try self.pushTokenNormalHere(gpa, .Underscore, start);
                        }
                    } else {
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .Underscore, start);
                    }
                },

                '@' => {
                    var tok: Token.Tag = .OpaqueName;
                    const next = self.cursor.peekAt(1);
                    if (next) |n| {
                        if ((n >= 'a' and n <= 'z') or (n >= 'A' and n <= 'Z') or (n >= '0' and n <= '9') or n == '_' or n >= 0x80) {
                            self.cursor.pos += 1;
                            if (!self.cursor.chompIdentGeneral()) {
                                tok = .MalformedOpaqueNameUnicode;
                            }
                        } else {
                            tok = .MalformedOpaqueNameWithoutName;
                            self.cursor.pos += 1;
                        }
                    } else {
                        tok = .MalformedOpaqueNameWithoutName;
                        self.cursor.pos += 1;
                    }
                    if (tok.isInterned()) {
                        try self.pushTokenInternedHere(gpa, tok, start, start);
                    } else {
                        try self.pushTokenNormalHere(gpa, tok, start);
                    }
                },

                '$' => {
                    const next = self.cursor.peekAt(1);
                    if (next) |n| {
                        if (n >= 'a' and n <= 'z') {
                            // Dollar sign followed by lowercase letter - reusable identifier
                            var tag: Token.Tag = .LowerIdent;
                            self.cursor.pos += 1;
                            if (!self.cursor.chompIdentGeneral()) {
                                tag = .MalformedUnicodeIdent;
                            }
                            try self.pushTokenInternedHere(gpa, tag, start, start);
                        } else if (n >= 'A' and n <= 'Z') {
                            // Dollar sign followed by uppercase letter - reusable identifier
                            var tag: Token.Tag = .UpperIdent;
                            self.cursor.pos += 1;
                            if (!self.cursor.chompIdentGeneral()) {
                                tag = .MalformedUnicodeIdent;
                            }
                            try self.pushTokenInternedHere(gpa, tag, start, start);
                        } else {
                            // Dollar sign not followed by a letter - invalid
                            self.cursor.pos += 1;
                            try self.pushTokenNormalHere(gpa, .MalformedUnknownToken, start);
                        }
                    } else {
                        // Dollar sign at end of file
                        self.cursor.pos += 1;
                        try self.pushTokenNormalHere(gpa, .MalformedUnknownToken, start);
                    }
                },

                // Numbers starting with 0-9
                '0'...'9' => {
                    const tag = self.cursor.chompNumber();
                    try self.pushNumberTokenHere(gpa, tag, start);
                },

                // Lowercase identifiers
                'a'...'z' => {
                    const tag = self.cursor.chompIdentLower();
                    if (tag == .LowerIdent or tag == .MalformedUnicodeIdent) {
                        try self.pushTokenInternedHere(gpa, tag, start, start);
                    } else {
                        try self.pushTokenNormalHere(gpa, tag, start);
                    }
                },

                // Uppercase identifiers
                'A'...'Z' => {
                    var tag: Token.Tag = .UpperIdent;
                    if (!self.cursor.chompIdentGeneral()) {
                        tag = .MalformedUnicodeIdent;
                    }
                    try self.pushTokenInternedHere(gpa, tag, start, start);
                },

                '\'' => {
                    const tag = self.cursor.chompSingleQuoteLiteral();
                    try self.pushTokenNormalHere(gpa, tag, start);
                },

                '"' => {
                    // Note this may return StringStart/StringPart instead of String,
                    // in the case of a string interpolation.
                    try self.tokenizeStringLikeLiteral(gpa);
                },

                // first byte of a UTF-8 sequence
                0x80...0xff => {
                    const valid = self.cursor.chompIdentGeneral();
                    if (valid) base.invariant("tokenizer invariant violated: an identifier starting with a non-ASCII byte chomped as valid", .{});
                    try self.pushTokenInternedHere(gpa, .MalformedUnicodeIdent, start, start);
                },

                // TODO: emit a MalformedOpToken for invalid combinations of operator-like characters

                // Fallback for any unknown token.
                else => {
                    self.cursor.pos += 1;
                    try self.pushTokenNormalHere(gpa, .MalformedUnknownToken, start);
                },
            }
        }

        try self.pushTokenNormalHere(gpa, .EndOfFile, self.cursor.pos);
    }

    /// Determines if a character can follow a unary minus (i.e., can start an expression)
    fn canFollowUnaryMinus(c: u8) bool {
        return switch (c) {
            // Identifiers, including `$` names of `var`s
            'a'...'z', 'A'...'Z', '_', '$' => true,
            // Parentheses for grouped expressions
            '(' => true,
            // Unicode characters that might start identifiers
            0x80...0xFF => true,
            // Everything else suggests binary minus
            else => false,
        };
    }

    /// The length of the `$` or `_$` prefix of a `var`-spelled name starting
    /// `lookahead` bytes ahead, or 0 if no such name starts there.
    fn varSpelledPrefixLenAt(self: *Tokenizer, lookahead: u32) u32 {
        const prefix_len: u32 = switch (self.cursor.peekAt(lookahead) orelse return 0) {
            '$' => 1,
            '_' => if (self.cursor.peekAt(lookahead + 1) == '$') 2 else return 0,
            else => return 0,
        };
        return if (std.ascii.isLower(self.cursor.peekAt(lookahead + prefix_len) orelse 0)) prefix_len else 0;
    }

    pub fn tokenizeStringLikeLiteral(self: *Tokenizer, gpa: std.mem.Allocator) std.mem.Allocator.Error!void {
        const start = self.cursor.pos;
        std.debug.assert(self.cursor.peek() == '"');
        self.cursor.pos += 1;
        var kind: StringKind = .single_line;
        if (self.cursor.peek() == '"' and self.cursor.peekAt(1) == '"') {
            self.cursor.pos += 2;
            kind = .multi_line;
            try self.pushTokenNormalHere(gpa, .MultilineStringStart, start);
        } else {
            try self.pushTokenNormalHere(gpa, .StringStart, start);
        }
        try self.tokenizeStringLikeLiteralBody(gpa, kind, start);
    }

    pub fn tokenizeMultilineStringLiteral(self: *Tokenizer, gpa: std.mem.Allocator) std.mem.Allocator.Error!void {
        const start = self.cursor.pos;
        std.debug.assert(self.cursor.peek() == '\\' and self.cursor.peekAt(1) == '\\');
        self.cursor.pos += 2;
        try self.pushTokenNormalHere(gpa, .MultilineStringStart, start);
        try self.tokenizeStringLikeLiteralBody(gpa, .multi_line, start);
    }

    // Moving curly chars to constants because some editors hate them inline.
    const open_curly = '{';
    const close_curly = '}';

    pub fn tokenizeStringLikeLiteralBody(self: *Tokenizer, gpa: std.mem.Allocator, kind: StringKind, opening_quote_pos: u32) std.mem.Allocator.Error!void {
        const start = self.cursor.pos;
        var string_part_tag: Token.Tag = .StringPart;
        while (self.cursor.pos < self.cursor.buf.len) {
            const c = self.cursor.buf[self.cursor.pos];
            if (c == '$' and self.cursor.peekAt(1) == open_curly) {
                try self.pushTokenNormalHere(gpa, string_part_tag, start);
                const dollar_start = self.cursor.pos;
                self.cursor.pos += 2;
                try self.pushTokenNormalHere(gpa, .OpenStringInterpolation, dollar_start);
                try self.string_interpolation_stack.append(.{ .kind = kind, .curly_depth = 0, .opening_quote_pos = opening_quote_pos });
                return;
            } else if (c == '\n') {
                try self.pushTokenNormalHere(gpa, string_part_tag, start);
                if (kind == .single_line) {
                    // Include the opening quote in the error region
                    self.cursor.pushMessage(.UnclosedString, opening_quote_pos, self.cursor.pos);
                    try self.pushTokenNormalHere(gpa, .StringEnd, self.cursor.pos);
                }
                return;
            } else if (kind == .single_line and c == '"') {
                try self.pushTokenNormalHere(gpa, string_part_tag, start);
                const string_part_end = self.cursor.pos;
                self.cursor.pos += 1;
                try self.pushTokenNormalHere(gpa, .StringEnd, string_part_end);
                return;
            } else {
                // Handle UTF-8 sequences with printable character validation
                if (self.cursor.chompUTF8CodepointWithValidation()) |_| {} else {}

                const escape = c == '\\';
                if (escape) {
                    self.cursor.chompEscapeSequenceWithQuote('"') catch {
                        string_part_tag = .MalformedStringPart;
                    };
                }
            }
        }
        if (kind == .single_line) {
            // Include the opening quote in the error region
            self.cursor.pushMessage(.UnclosedString, opening_quote_pos, self.cursor.pos);
        }
        try self.pushTokenNormalHere(gpa, string_part_tag, start);
    }
};

fn testTokenization(gpa: std.mem.Allocator, input: []const u8, expected: []const Token.Tag) (std.mem.Allocator.Error || error{TestExpectedEqual})!void {
    var messages: [10]Diagnostic = undefined;

    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);

    var tokenizer = try Tokenizer.init(&env, gpa, input, &messages);
    defer tokenizer.deinit(gpa);

    try tokenizer.tokenize(gpa);
    const tokenizedBuffer = tokenizer.output;
    const tokens = tokenizedBuffer.tokens.items(.tag);

    try std.testing.expectEqual(tokens[tokens.len - 1], Token.Tag.EndOfFile);
    try std.testing.expectEqualSlices(Token.Tag, expected[0..expected.len], tokens[0 .. tokens.len - 1]);

    try checkTokenizerInvariants(gpa, input, false);
}

/// Assert the invariants of the tokenizer are held.
pub fn checkTokenizerInvariants(gpa: std.mem.Allocator, input: []const u8, debug: bool) std.mem.Allocator.Error!void {
    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);

    // Initial tokenization.
    var messages: [32]Diagnostic = undefined;
    var tokenizer = try Tokenizer.init(&env, gpa, input, &messages);
    try tokenizer.tokenize(gpa);
    var output = tokenizer.finishAndDeinit();
    defer output.tokens.deinit(gpa);

    // Debug output (excluded from coverage via --exclude-line=std.debug.print)
    if (debug) {
        std.debug.print("Original:\n==========\n{s}\n==========\n\n", .{input});
    }

    if (debug) {
        std.debug.print("Before:\n", .{});
        for (0..output.tokens.tokens.len) |token_index| {
            const token = output.tokens.tokens.get(token_index);
            std.debug.print("\t{any}\n", .{token});
        }
        std.debug.print("\n\n", .{});
    }

    // TODO: apply errors from messages to buffer below.
    // For now, just skip on tokenizer finding a failure.
    if (output.messages.len != 0) {
        return;
    }

    var buf2 = rebuildBufferForTesting(input, &output.tokens, gpa) catch |err| switch (err) {
        error.Unsupported => return,
        error.OutOfMemory => std.debug.panic("OOM", .{}),
    };
    defer buf2.deinit();

    if (debug) {
        std.debug.print("Intermediate:\n==========\n{s}\n==========\n\n", .{buf2.items});
    }

    // Second tokenization.
    tokenizer = try Tokenizer.init(&env, gpa, buf2.items, &messages);
    try tokenizer.tokenize(gpa);
    var output2 = tokenizer.finishAndDeinit();
    defer output2.tokens.deinit(gpa);

    if (debug) {
        std.debug.print("After:\n", .{});
        for (0..output2.tokens.tokens.len) |token_index| {
            const token = output2.tokens.tokens.get(token_index);
            std.debug.print("\t{any}\n", .{token});
        }
        std.debug.print("\n\n", .{});
    }
    // Assert same.
    var same = output.tokens.tokens.len == output2.tokens.tokens.len;
    for (0..output.tokens.tokens.len) |token_index| {
        if (token_index >= output2.tokens.tokens.len) {
            same = false;
            break;
        }
        const token = output.tokens.tokens.get(token_index);
        const token2 = output2.tokens.tokens.get(token_index);
        const region1 = output.tokens.resolve(token_index);
        const region2 = output2.tokens.resolve(token_index);
        const length1 = region1.end.offset - region1.start.offset;
        const length2 = region2.end.offset - region2.start.offset;
        same = same and (token.tag == token2.tag);
        same = same and (length1 == length2);
    }

    // Diagnostic output when tokens don't match (excluded from coverage via --exclude-line)
    if (!same) {
        var prefix_len: usize = 0;
        var suffix_len: usize = 0;
        while (prefix_len < output.tokens.tokens.len and prefix_len < output2.tokens.tokens.len) : (prefix_len += 1) {
            const token = output.tokens.tokens.get(prefix_len);
            const token2 = output2.tokens.tokens.get(prefix_len);
            const region1 = output.tokens.resolve(prefix_len);
            const region2 = output2.tokens.resolve(prefix_len);

            if (token.tag != token2.tag or region1.start.offset != region2.start.offset) {
                break;
            }
        }

        while (suffix_len < output.tokens.tokens.len - prefix_len and suffix_len < output2.tokens.tokens.len - prefix_len) : (suffix_len += 1) {
            const token = output.tokens.tokens.get(output.tokens.tokens.len - suffix_len - 1);
            const token2 = output2.tokens.tokens.get(output2.tokens.tokens.len - suffix_len - 1);
            const region1 = output.tokens.resolve(output.tokens.tokens.len - suffix_len - 1);
            const region2 = output2.tokens.resolve(output2.tokens.tokens.len - suffix_len - 1);

            if (token.tag != token2.tag or region1.start.offset != region2.start.offset) {
                break;
            }
        }

        std.debug.print("...\n", .{});
        for (prefix_len..output.tokens.tokens.len - suffix_len) |token_index| {
            const region = output.tokens.resolve(token_index);
            const token = output.tokens.tokens.get(token_index);
            std.debug.print("\x1b[31m\t- {any}\x1b[0m: {s}\n", .{ token, input[region.start.offset..region.end.offset] });
        }
        for (prefix_len..output2.tokens.tokens.len - suffix_len) |token_index| {
            const region = output2.tokens.resolve(token_index);
            const token = output2.tokens.tokens.get(token_index);
            std.debug.print("\x1b[32m\t+ {any}\x1b[0m: {s}\n", .{ token, buf2.items[region.start.offset..region.end.offset] });
        }
        std.debug.print("...\n", .{});

        std.debug.assert(same);
    }
}

fn rebuildBufferForTesting(buf: []const u8, tokens: *TokenizedBuffer, alloc: std.mem.Allocator) (Allocator.Error || error{Unsupported})!std.array_list.Managed(u8) {
    // Create an arraylist to store the new buffer.
    var buf2 = try std.array_list.Managed(u8).initCapacity(alloc, buf.len);
    errdefer buf2.deinit();

    // Dump back to buffer.
    // Here we are just printing in the simplest way possible.
    var last_end: usize = 0;
    var prev_token_tag: Token.Tag = .EndOfFile; // placeholder
    for (0..tokens.tokens.len) |token_index| {
        const token = tokens.tokens.get(token_index);
        // EndOfFile is special, handle it early.
        // Unlike other tokens it does not store a correct offset and length
        // EndOfFile consumes the entire file.

        // Copy over limited whitespace.
        // TODO: Long term, we should switch to dummy whitespace, but currently, Roc still has WSS.
        const region = tokens.resolve(token_index);
        for (last_end..region.start.offset) |i| {
            // Leave tabs and newlines alone, they are special to roc.
            // Replace everything else with spaces.
            if (buf[i] != '\t' and buf[i] != '\r' and buf[i] != '\n' and buf[i] != '#') {
                try buf2.append(' ');
            } else {
                try buf2.append(buf[i]);
            }
        }
        if (token.tag == .EndOfFile) {
            break;
        }
        std.debug.assert(region.end.offset >= region.start.offset);
        std.debug.assert(region.end.offset <= buf.len);
        std.debug.assert(region.start.offset >= last_end);
        last_end = region.end.offset;
        const length = region.end.offset - region.start.offset;
        switch (token.tag) {
            .EndOfFile => unreachable, // the loop breaks on EndOfFile above

            .Float => {
                if (buf[region.start.offset] == '-') {
                    try buf2.append('-');
                    try buf2.append('0');
                    try buf2.append('.');
                    for (3..length) |_| {
                        try buf2.append('1');
                    }
                } else {
                    try buf2.append('0');
                    try buf2.append('.');
                    for (2..length) |_| {
                        try buf2.append('1');
                    }
                }
            },
            .SingleQuote => {
                if (length == 3) {
                    try buf2.append('\'');
                    try buf2.append('A');
                    try buf2.append('\'');
                } else if (length == 4) {
                    if (buf[region.start.offset + 1] == '\\') {
                        try buf2.append('\'');
                        try buf2.append('\\');
                        try buf2.append('\\');
                        try buf2.append('\'');
                    } else {
                        try buf2.append('\'');
                        // Å
                        try buf2.append(0xC3);
                        try buf2.append(0x85);
                        try buf2.append('\'');
                    }
                } else if (length == 5) {
                    try buf2.append('\'');
                    // Ἀ
                    try buf2.append(0xE1);
                    try buf2.append(0xBC);
                    try buf2.append(0x88);
                    try buf2.append('\'');
                } else if (length == 6) {
                    try buf2.append('\'');
                    // 𐙝
                    try buf2.append(0xF0);
                    try buf2.append(0x90);
                    try buf2.append(0x99);
                    try buf2.append(0x9D);
                    try buf2.append('\'');
                } else {
                    try buf2.append('\'');
                    try buf2.append('\\');
                    try buf2.append('u');
                    try buf2.append('(');
                    for (6..length) |_| {
                        try buf2.append('0');
                    }
                    try buf2.append(')');
                    try buf2.append('\'');
                }
            },
            .StringStart, .StringEnd => {
                try buf2.append('"');
            },
            .MultilineStringStart => {
                if (length == 3 and buf[region.start.offset] == '"') {
                    try buf2.append('"');
                    try buf2.append('"');
                    try buf2.append('"');
                } else {
                    try buf2.append('\\');
                    try buf2.append('\\');
                }
            },
            .StringPart => {
                for (0..length) |_| {
                    try buf2.append('~');
                }
            },
            .OpenStringInterpolation => {
                std.debug.assert(length == 2);
                try buf2.append('$');
                try buf2.append('{');
            },
            .CloseStringInterpolation => {
                std.debug.assert(length == 1);
                try buf2.append('}');
            },

            .UpperIdent => {
                if (length > 0 and buf[region.start.offset] == '$') {
                    try buf2.append('$');
                    for (1..length) |_| {
                        try buf2.append('Z');
                    }
                } else {
                    try buf2.append('Z');
                    for (1..length) |_| {
                        try buf2.append('z');
                    }
                }
            },
            .LowerIdent => {
                if (length > 0 and buf[region.start.offset] == '$') {
                    try buf2.append('$');
                    for (1..length) |_| {
                        try buf2.append('z');
                    }
                } else if (length > 2 and buf[region.start.offset] == '_') {
                    try buf2.append('_');
                    try buf2.append('$');
                    for (2..length) |_| {
                        try buf2.append('z');
                    }
                } else {
                    for (0..length) |_| {
                        try buf2.append('z');
                    }
                }
            },
            .Underscore => {
                std.debug.assert(length == 1);
                try buf2.append('_');
            },
            .DotInt => {
                try buf2.append('.');
                for (1..length) |_| {
                    try buf2.append('1');
                }
            },
            .DotLowerIdent => {
                try buf2.append('.');
                for (1..length) |_| {
                    try buf2.append('z');
                }
            },
            .DotQuestionLowerIdent => {
                std.debug.assert(length >= 3);
                try buf2.append('.');
                try buf2.append('?');
                for (2..length) |_| {
                    try buf2.append('z');
                }
            },
            .DotUpperIdent => {
                try buf2.append('.');
                try buf2.append('Z');
                for (2..length) |_| {
                    try buf2.append('z');
                }
            },
            .NoSpaceDotInt => {
                try buf2.append('.');
                for (1..length) |_| {
                    try buf2.append('1');
                }
            },
            .NoSpaceDotLowerIdent => {
                try buf2.append('.');
                for (1..length) |_| {
                    try buf2.append('z');
                }
            },
            .NoSpaceDotQuestionLowerIdent => {
                std.debug.assert(length >= 3);
                try buf2.append('.');
                try buf2.append('?');
                for (2..length) |_| {
                    try buf2.append('z');
                }
            },
            .NoSpaceDotUpperIdent => {
                try buf2.append('.');
                try buf2.append('Z');
                for (2..length) |_| {
                    try buf2.append('z');
                }
            },
            .NoSpaceOpenRound => {
                try buf2.append('(');
            },

            .NamedUnderscore => {
                try buf2.append('_');
                for (1..length) |_| {
                    try buf2.append('z');
                }
            },
            .OpaqueName => {
                try buf2.append('@');
                for (1..length) |_| {
                    try buf2.append('z');
                }
            },
            .Int => {
                if (buf[region.start.offset] == '-') {
                    try buf2.append('-');
                    if (length >= 4) {
                        try buf2.append('0');
                        try buf2.append('x');
                        for (3..length) |_| {
                            try buf2.append('1');
                        }
                    } else {
                        for (1..length) |_| {
                            try buf2.append('1');
                        }
                    }
                } else if (length >= 3) {
                    // To ensure this value when reprinted tokenizes as an int, add a base if the number is 3 or more characters.
                    try buf2.append('0');
                    try buf2.append('x');
                    for (2..length) |_| {
                        try buf2.append('1');
                    }
                } else {
                    for (0..length) |_| {
                        try buf2.append('1');
                    }
                }
            },

            .OpenRound => {
                std.debug.assert(length == 1);
                try buf2.append('(');
            },
            .CloseRound => {
                std.debug.assert(length == 1);
                try buf2.append(')');
            },
            .OpenSquare => {
                std.debug.assert(length == 1);
                try buf2.append('[');
            },
            .CloseSquare => {
                std.debug.assert(length == 1);
                try buf2.append(']');
            },
            .OpenCurly => {
                std.debug.assert(length == 1);
                try buf2.append('{');
            },
            .CloseCurly => {
                std.debug.assert(length == 1);
                try buf2.append('}');
            },

            .OpPlus => {
                std.debug.assert(length == 1);
                try buf2.append('+');
            },
            .OpStar => {
                std.debug.assert(length == 1);
                try buf2.append('*');
            },
            .OpPizza => {
                std.debug.assert(length == 2);
                try buf2.append('|');
                try buf2.append('>');
            },
            .OpAssign => {
                std.debug.assert(length == 1);
                try buf2.append('=');
            },
            .OpBinaryMinus, .OpUnaryMinus => {
                std.debug.assert(length == 1);
                try buf2.append('-');
            },
            .OpNotEquals => {
                std.debug.assert(length == 2);
                try buf2.append('!');
                try buf2.append('=');
            },
            .OpBang => {
                std.debug.assert(length == 1);
                try buf2.append('!');
            },
            .OpAmpersand => {
                std.debug.assert(length == 1);
                try buf2.append('&');
            },
            .OpQuestion, .NoSpaceOpQuestion => {
                std.debug.assert(length == 1);
                try buf2.append('?');
            },
            .OpDoubleQuestion => {
                std.debug.assert(length == 2);
                try buf2.append('?');
                try buf2.append('?');
            },
            .OpBar => {
                std.debug.assert(length == 1);
                try buf2.append('|');
            },
            .OpDoubleSlash => {
                std.debug.assert(length == 2);
                try buf2.append('/');
                try buf2.append('/');
            },
            .OpSlash => {
                std.debug.assert(length == 1);
                try buf2.append('/');
            },
            .OpPercent => {
                std.debug.assert(length == 1);
                try buf2.append('%');
            },
            .OpCaret => {
                std.debug.assert(length == 1);
                try buf2.append('^');
            },
            .OpGreaterThanOrEq => {
                std.debug.assert(length == 2);
                try buf2.append('>');
                try buf2.append('=');
            },
            .OpGreaterThan => {
                std.debug.assert(length == 1);
                try buf2.append('>');
            },
            .OpLessThanOrEq => {
                std.debug.assert(length == 2);
                try buf2.append('<');
                try buf2.append('=');
            },
            .OpBackArrow => {
                std.debug.assert(length == 2);
                try buf2.append('<');
                try buf2.append('-');
            },
            .OpLessThan => {
                std.debug.assert(length == 1);
                try buf2.append('<');
            },
            .OpDoubleDotLessThan => {
                std.debug.assert(length == 3);
                try buf2.append('.');
                try buf2.append('.');
                try buf2.append('<');
            },
            .OpDoubleDotEquals => {
                std.debug.assert(length == 3);
                try buf2.append('.');
                try buf2.append('.');
                try buf2.append('=');
            },
            .OpEquals => {
                std.debug.assert(length == 2);
                try buf2.append('=');
                try buf2.append('=');
            },
            .OpColonEqual => {
                std.debug.assert(length == 2);
                try buf2.append(':');
                try buf2.append('=');
            },
            .OpDoubleColon => {
                std.debug.assert(length == 2);
                try buf2.append(':');
                try buf2.append(':');
            },

            .Comma => {
                std.debug.assert(length == 1);
                try buf2.append(',');
            },
            .Dot => {
                std.debug.assert(length == 1);
                try buf2.append('.');
            },
            .DoubleDot => {
                std.debug.assert(length == 2);
                try buf2.append('.');
                try buf2.append('.');
            },
            .TripleDot => {
                std.debug.assert(length == 3);
                try buf2.append('.');
                try buf2.append('.');
                try buf2.append('.');
            },
            .DotStar => {
                std.debug.assert(length == 2);
                try buf2.append('.');
                try buf2.append('*');
            },
            .OpColon => {
                std.debug.assert(length == 1);
                try buf2.append(':');
            },
            .OpArrow => {
                std.debug.assert(length == 2);
                try buf2.append('-');
                try buf2.append('>');
            },
            .OpFatArrow => {
                std.debug.assert(length == 2);
                try buf2.append('=');
                try buf2.append('>');
            },
            .OpBackslash => {
                std.debug.assert(length == 1);
                try buf2.append('\\');
            },

            .OpAnd,
            .OpOr,
            .KwApp,
            .KwAs,
            .KwCrash,
            .KwDbg,
            .KwElse,
            .KwExpect,
            .KwExpectBang,
            .KwExposes,
            .KwExposing,
            .KwFor,
            .KwForBang,
            .KwHosted,
            .KwIf,
            .KwImport,
            .KwIn,
            .KwModule,
            .KwPackage,
            .KwPackages,
            .KwPlatform,
            .KwProvides,
            .KwRequires,
            .KwReturn,
            .KwTargets,
            .KwVar,
            .KwMatch,
            .KwWhere,
            .KwWhile,
            .KwBreak,
            .KwContinue,
            => try buf2.appendSlice(Token.keywordText(token.tag).?),

            // If the input has malformed tokens, we don't want to assert anything about it (yet)
            .MalformedNumberBadSuffix,
            .MalformedNumberUnicodeSuffix,
            .MalformedNumberNoDigits,
            .MalformedNumberNoExponentDigits,
            .MalformedNumberMisplacedSeparator,
            .MalformedInvalidUnicodeEscapeSequence,
            .MalformedInvalidEscapeSequence,
            .MalformedUnicodeIdent,
            .MalformedDotUnicodeIdent,
            .MalformedDotQuestionUnicodeIdent,
            .MalformedNoSpaceDotUnicodeIdent,
            .MalformedNoSpaceDotQuestionUnicodeIdent,
            .MalformedUnknownToken,
            .MalformedNamedUnderscoreUnicode,
            .MalformedOpaqueNameUnicode,
            .MalformedOpaqueNameWithoutName,
            .MalformedSingleQuote,
            .MalformedStringPart,
            => {
                return error.Unsupported;
            },
        }
        prev_token_tag = token.tag;
    }
    return buf2;
}

test "keyword text is the inverse of keyword recognition" {
    for (Token.keywords.keys(), Token.keywords.values()) |text, tag| {
        try std.testing.expectEqualStrings(text, Token.keywordText(tag).?);
    }
    for (Token.header_keywords.keys(), Token.header_keywords.values()) |text, tag| {
        try std.testing.expectEqualStrings(text, Token.keywordText(tag).?);
        try std.testing.expectEqual(@as(?Token.Tag, null), Token.keywords.get(text));
    }
    try std.testing.expectEqual(@as(?[]const u8, null), Token.keywordText(.LowerIdent));
    try std.testing.expectEqual(@as(?[]const u8, null), Token.keywordText(.OpPlus));
}

test "number tokens the tokenizer accepts are numbers to the value parser" {
    const gpa = std.testing.allocator;
    const corpus = [_][]const u8{
        // Decimal integers, separators, leading zeros.
        "0",      "7",      "42",          "1_000",  "0_1",      "007",   "10_0",
        // Every base prefix in both spellings, with separators.
        "0x1F",   "0X1f",   "0xdead_BEEF", "0x1_2",  "0o17",     "0O7_7", "0b1010",
        "0B1",    "0b1_0",
        // Fractions and exponents.
         "3.14",        "0.0",    "1_0.5_0",  "1e10",  "1E10",
        "2.5e-3", "1e+7",   "0e0",         "1.e5",   "1.5E+1_0",
        // Deprecated suffixes, including hex digits that spell one.
        "12u8",  "0xFFu8",
        "0x1f32", "0b1i64", "1.5f64",      "10dec",  "1e3f32",
        // Malformed: no digits after a prefix, digits outside the radix, empty
        // exponents, unknown suffixes, misplaced separators.
          "0x",    "0o",
        "0b",     "0x_",    "0xG",         "0o8",    "0b2",      "0b12",  "1e",
        "1e+",    "1.5e-",  "12abc",       "0x1Fzz", "1.5q",     "1_",    "0_",
        "0x_1",   "0x1_",   "1__0",        "1e_5",
    };

    var accepted: usize = 0;
    var malformed: usize = 0;
    for (corpus) |text| {
        errdefer std.debug.print("number text: '{s}'\n", .{text});
        var messages: [4]Diagnostic = undefined;
        var cursor = Cursor.init(text, &messages);
        const tag = cursor.chompNumber();
        const kind: NumericLiteral.Kind = if (tag == .Int) .int else if (tag == .Float) .frac else {
            malformed += 1;
            continue;
        };
        accepted += 1;
        try std.testing.expectEqual(text.len, cursor.pos);

        const parsed = try NumericLiteral.parse(gpa, text, kind);
        defer parsed.deinit(gpa);
        try std.testing.expect(parsed.compact != .invalid);
    }
    try std.testing.expect(accepted > 30);
    try std.testing.expect(malformed > 10);
}

/// Append a random run of `radix` digits, with random digit separators among
/// them, to `text`. Zeros are drawn often so leading and trailing zeros and
/// all-zero runs are common.
fn appendRandomDigits(gpa: std.mem.Allocator, text: *std.ArrayList(u8), random: std.Random, radix: u8, max_len: usize) std.mem.Allocator.Error!void {
    const digit_chars = "0123456789abcdefABCDEF";
    const len = random.uintAtMost(usize, max_len);
    for (0..len) |_| {
        if (random.uintLessThan(u8, 8) == 0) try text.append(gpa, NumericLiteral.digit_separator);
        const char = if (random.boolean()) '0' else switch (radix) {
            16 => digit_chars[random.uintLessThan(usize, digit_chars.len)],
            else => '0' + random.uintLessThan(u8, radix),
        };
        try text.append(gpa, char);
    }
}

/// Compose a random number token spelling from small pieces: a sign, a
/// leading digit, separators, a base prefix, a fraction, an exponent and a
/// suffix, each present or absent at random.
fn appendRandomNumberText(gpa: std.mem.Allocator, text: *std.ArrayList(u8), random: std.Random) std.mem.Allocator.Error!void {
    if (random.boolean()) try text.append(gpa, '-');
    if (random.uintLessThan(u8, 4) == 0) {
        try text.append(gpa, '0');
        if (random.uintLessThan(u8, 4) == 0) try text.append(gpa, NumericLiteral.digit_separator);
        const prefix = NumericLiteral.base_prefixes[random.uintLessThan(usize, NumericLiteral.base_prefixes.len)];
        try text.append(gpa, if (random.boolean()) prefix.lower else prefix.upper);
        try appendRandomDigits(gpa, text, random, prefix.radix, if (random.boolean()) 20 else 40);
    } else {
        try text.append(gpa, '0' + random.uintLessThan(u8, 10));
        try appendRandomDigits(gpa, text, random, 10, if (random.boolean()) 12 else 30);
        if (random.boolean()) {
            try text.append(gpa, '.');
            try appendRandomDigits(gpa, text, random, 10, if (random.boolean()) 12 else 30);
        }
        if (random.uintLessThan(u8, 3) == 0) {
            try text.append(gpa, if (random.boolean()) 'e' else 'E');
            switch (random.uintLessThan(u8, 3)) {
                0 => try text.append(gpa, '-'),
                1 => try text.append(gpa, '+'),
                else => {},
            }
            try appendRandomDigits(gpa, text, random, 10, if (random.uintLessThan(u8, 8) == 0) 12 else 3);
        }
    }
    if (random.uintLessThan(u8, 4) == 0) {
        const suffixes = [_][]const u8{ "u8", "i16", "u64", "i128", "f32", "f64", "dec", "x" };
        try text.appendSlice(gpa, suffixes[random.uintLessThan(usize, suffixes.len)]);
    }
}

/// How a number token's facts were derived in `expectScannedMatchesText`.
const ScannedOutcome = enum { not_a_number, exact, inexact };

/// Tokenize `text` as one number token and, when the tokenizer's record is
/// exact, require it to give the facts, digits and deprecated suffix that
/// `parseInto` derives from the token's text.
fn expectScannedMatchesText(gpa: std.mem.Allocator, text: []const u8) (std.mem.Allocator.Error || error{TestExpectedEqual})!ScannedOutcome {
    errdefer std.debug.print("number text: '{s}'\n", .{text});
    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);
    var messages: [8]Diagnostic = undefined;
    var tokenizer = try Tokenizer.init(&env, gpa, text, &messages);
    defer tokenizer.deinit(gpa);
    try tokenizer.tokenize(gpa);

    const tokens = &tokenizer.output;
    const tag = tokens.tokens.items(.tag)[0];
    const kind: NumericLiteral.Kind = if (tag == .Int) .int else if (tag == .Float) .frac else return .not_a_number;
    const region = tokens.resolve(0);
    const scanned = tokens.scannedNumber(0);
    if (!scanned.flags.exact) return .inexact;

    const split = NumericLiteral.splitSource(text[region.start.offset..region.end.offset], kind);
    try std.testing.expectEqual(split.deprecated_suffix, scanned.suffix);
    var old_digits: std.ArrayList(u8) = .empty;
    defer old_digits.deinit(gpa);
    const old = try NumericLiteral.parseInto(gpa, &old_digits, gpa, split.number_text, kind);
    var new_digits: NumericLiteral.ScannedDigits = .{};
    const new = NumericLiteral.parseScanned(scanned, kind, &new_digits);
    try std.testing.expectEqualDeep(old, new);
    try std.testing.expectEqualSlices(u8, old_digits.items, new_digits.all());
    return .exact;
}

test "tokenizer number records give the facts the text parser derives" {
    const gpa = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x5eed_0f_d161_7500);
    const random = prng.random();

    var text: std.ArrayList(u8) = .empty;
    defer text.deinit(gpa);
    var exact_count: usize = 0;
    var inexact_count: usize = 0;
    for (0..20_000) |_| {
        text.clearRetainingCapacity();
        try appendRandomNumberText(gpa, &text, random);
        switch (try expectScannedMatchesText(gpa, text.items)) {
            .not_a_number => {},
            .exact => exact_count += 1,
            .inexact => inexact_count += 1,
        }
    }
    try std.testing.expect(exact_count > 8_000);
    try std.testing.expect(inexact_count > 500);
}

test "tokenizer number records at the edges of the exact form" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { text: []const u8, outcome: ScannedOutcome }{
        // Signs, zeros and separators.
        .{ .text = "0", .outcome = .exact },
        .{ .text = "-0", .outcome = .exact },
        .{ .text = "-0.0", .outcome = .exact },
        .{ .text = "000.000", .outcome = .exact },
        .{ .text = "1_000_000", .outcome = .exact },
        .{ .text = "0_1", .outcome = .exact },
        .{ .text = "1_0.5_0", .outcome = .exact },
        .{ .text = "1_.5_0", .outcome = .not_a_number },
        // A separator before a base letter leaves no base prefix.
        .{ .text = "0_x10", .outcome = .not_a_number },
        .{ .text = "0_b1", .outcome = .not_a_number },
        // Base prefixes up to and past 64 bits.
        .{ .text = "0xFFFF_FFFF_FFFF_FFFF", .outcome = .exact },
        .{ .text = "0x1_0000_0000_0000_0000", .outcome = .inexact },
        .{ .text = "-0b1010", .outcome = .exact },
        .{ .text = "0o777", .outcome = .exact },
        .{ .text = "0XFFu8", .outcome = .exact },
        // Nineteen significant digits fit; twenty do not.
        .{ .text = "9999999999999999999", .outcome = .exact },
        .{ .text = "10000000000000000000", .outcome = .inexact },
        .{ .text = "0.0000001234567890123456789", .outcome = .exact },
        .{ .text = "0.12345678901234567890", .outcome = .inexact },
        .{ .text = "18446744073709551615", .outcome = .inexact },
        // i8..i64 and u8..u64 extremes.
        .{ .text = "127", .outcome = .exact },
        .{ .text = "-128", .outcome = .exact },
        .{ .text = "255", .outcome = .exact },
        .{ .text = "-9223372036854775808", .outcome = .exact },
        .{ .text = "9223372036854775807", .outcome = .exact },
        // Small decimals and Dec's 18 fractional digits.
        .{ .text = "3.2767", .outcome = .exact },
        .{ .text = "-3.2768", .outcome = .exact },
        .{ .text = "3.2768", .outcome = .exact },
        .{ .text = "0.000000000000000001", .outcome = .exact },
        .{ .text = "0.0000000000000000001", .outcome = .exact },
        .{ .text = "0.0000000000000000010", .outcome = .exact },
        .{ .text = "1.500", .outcome = .exact },
        .{ .text = "170141183460469231731.6", .outcome = .inexact },
        .{ .text = "17014118346046923.17", .outcome = .exact },
        .{ .text = "1.701411834604692317e20", .outcome = .exact },
        .{ .text = "1.701411834604692318e20", .outcome = .exact },
        .{ .text = "-1.701411834604692318e20", .outcome = .exact },
        // Exponents: integer-valued, fractional, big and small.
        .{ .text = "1e19", .outcome = .exact },
        .{ .text = "1e20", .outcome = .inexact },
        .{ .text = "1.5e19", .outcome = .exact },
        .{ .text = "9999999999999999999e19", .outcome = .exact },
        .{ .text = "1.5E+1_0", .outcome = .exact },
        .{ .text = "2.5e-3", .outcome = .exact },
        .{ .text = "1.e5", .outcome = .exact },
        .{ .text = "0.0e0", .outcome = .exact },
        .{ .text = "0.0e999999", .outcome = .inexact },
        .{ .text = "1e-0", .outcome = .exact },
        .{ .text = "4e-100000", .outcome = .exact },
        .{ .text = "4e-999999999", .outcome = .exact },
        .{ .text = "4e-1000000000", .outcome = .inexact },
        .{ .text = "4e-9223372036854775808", .outcome = .inexact },
        .{ .text = "3e6000000000", .outcome = .inexact },
        .{ .text = "1e00000000000000000005", .outcome = .exact },
        // Deprecated suffixes.
        .{ .text = "12u8", .outcome = .exact },
        .{ .text = "1.5f64", .outcome = .exact },
        .{ .text = "1e3f32", .outcome = .exact },
        .{ .text = "10dec", .outcome = .exact },
        .{ .text = "0x1f32", .outcome = .exact },
        // Malformed numbers are not number literals.
        .{ .text = "1e", .outcome = .not_a_number },
        .{ .text = "0e0", .outcome = .not_a_number },
        .{ .text = "0x", .outcome = .not_a_number },
        .{ .text = "12abc", .outcome = .not_a_number },
    };
    for (cases) |case| {
        errdefer std.debug.print("number text: '{s}'\n", .{case.text});
        try std.testing.expectEqual(case.outcome, try expectScannedMatchesText(gpa, case.text));
    }
}

test "tokenizer" {
    const gpa = std.testing.allocator;
    try testTokenization(gpa, "42", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "3.14", &[_]Token.Tag{.Float});
    try testTokenization(gpa, ".", &[_]Token.Tag{.Dot});
    try testTokenization(gpa, "..", &[_]Token.Tag{.DoubleDot});
    try testTokenization(gpa, "1..2", &[_]Token.Tag{ .Int, .DoubleDot, .Int });
    try testTokenization(gpa, "...", &[_]Token.Tag{.TripleDot});
    try testTokenization(gpa, "-", &[_]Token.Tag{.OpUnaryMinus});
    try testTokenization(gpa, "-42", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "1e10", &[_]Token.Tag{.Float});
    try testTokenization(gpa, "_ident", &[_]Token.Tag{.NamedUnderscore});
    try testTokenization(gpa, "3...4", &[_]Token.Tag{ .Int, .TripleDot, .Int });
    try testTokenization(gpa, "-...", &[_]Token.Tag{ .OpUnaryMinus, .TripleDot });
    try testTokenization(gpa, "-$n", &[_]Token.Tag{ .OpUnaryMinus, .LowerIdent });
    try testTokenization(gpa, "a = -$n", &[_]Token.Tag{ .LowerIdent, .OpAssign, .OpUnaryMinus, .LowerIdent });
    try testTokenization(gpa, "a-$n", &[_]Token.Tag{ .LowerIdent, .OpBinaryMinus, .LowerIdent });
    try testTokenization(gpa, "$n-a", &[_]Token.Tag{ .LowerIdent, .OpBinaryMinus, .LowerIdent });
    try testTokenization(gpa, "a-b", &[_]Token.Tag{ .LowerIdent, .OpBinaryMinus, .LowerIdent });
    try testTokenization(gpa, "a - -$n", &[_]Token.Tag{ .LowerIdent, .OpBinaryMinus, .OpUnaryMinus, .LowerIdent });
    try testTokenization(gpa, "a -...", &[_]Token.Tag{ .LowerIdent, .OpUnaryMinus, .TripleDot });
    try testTokenization(gpa, "a-...", &[_]Token.Tag{ .LowerIdent, .OpBinaryMinus, .TripleDot });
    try testTokenization(gpa, "...-...", &[_]Token.Tag{ .TripleDot, .OpBinaryMinus, .TripleDot });
    try testTokenization(gpa, "...-1", &[_]Token.Tag{ .TripleDot, .OpBinaryMinus, .Int });
    try testTokenization(gpa, "-..", &[_]Token.Tag{ .OpBinaryMinus, .DoubleDot });
    try testTokenization(gpa, "..<", &[_]Token.Tag{.OpDoubleDotLessThan});
    try testTokenization(gpa, "..=", &[_]Token.Tag{.OpDoubleDotEquals});
    try testTokenization(gpa, "1..<5", &[_]Token.Tag{ .Int, .OpDoubleDotLessThan, .Int });
    try testTokenization(gpa, "1..=5", &[_]Token.Tag{ .Int, .OpDoubleDotEquals, .Int });
    try testTokenization(gpa, "1 ..< 5", &[_]Token.Tag{ .Int, .OpDoubleDotLessThan, .Int });
    try testTokenization(gpa, "a..=b", &[_]Token.Tag{ .LowerIdent, .OpDoubleDotEquals, .LowerIdent });
    // existing behavior must not change:
    try testTokenization(gpa, "1. .2", &[_]Token.Tag{ .Int, .Dot, .DotInt });
    try testTokenization(gpa, "1.2.3", &[_]Token.Tag{ .Float, .NoSpaceDotInt });
    try testTokenization(gpa, "match", &[_]Token.Tag{.KwMatch});
    try testTokenization(gpa, "var", &[_]Token.Tag{.KwVar});
    try testTokenization(gpa, "{a, b}", &[_]Token.Tag{ .OpenCurly, .LowerIdent, .Comma, .LowerIdent, .CloseCurly });
    try testTokenization(gpa, "\"abc\"", &[_]Token.Tag{ .StringStart, .StringPart, .StringEnd });
    try testTokenization(gpa, "\"a${b}c\"", &[_]Token.Tag{
        .StringStart,
        .StringPart,
        .OpenStringInterpolation,
        .LowerIdent,
        .CloseStringInterpolation,
        .StringPart,
        .StringEnd,
    });
    try testTokenization(gpa, "\"${Str.inspect({ two: 2 })}\"", &[_]Token.Tag{
        .StringStart,
        .StringPart,
        .OpenStringInterpolation,
        .UpperIdent,
        .NoSpaceDotLowerIdent,
        .NoSpaceOpenRound,
        .OpenCurly,
        .LowerIdent,
        .OpColon,
        .Int,
        .CloseCurly,
        .CloseRound,
        .CloseStringInterpolation,
        .StringPart,
        .StringEnd,
    });
    try testTokenization(
        gpa,
        \\"""abc
    ,
        &[_]Token.Tag{ .MultilineStringStart, .StringPart },
    );
    try testTokenization(
        gpa,
        \\"""abc
        \\"""def
    ,
        &[_]Token.Tag{ .MultilineStringStart, .StringPart, .MultilineStringStart, .StringPart },
    );
    try testTokenization(
        gpa,
        \\"""abc"""
    ,
        &[_]Token.Tag{ .MultilineStringStart, .StringPart },
    );
    try testTokenization(
        gpa,
        \\"""a${b}c
        \\"""def
    ,
        &[_]Token.Tag{
            .MultilineStringStart,
            .StringPart,
            .OpenStringInterpolation,
            .LowerIdent,
            .CloseStringInterpolation,
            .StringPart,
            .MultilineStringStart,
            .StringPart,
        },
    );

    // Test new \\ multiline string syntax
    try testTokenization(
        gpa,
        "\\\\hello",
        &[_]Token.Tag{ .MultilineStringStart, .StringPart },
    );
    try testTokenization(
        gpa,
        "\\\\hello\n\\\\world",
        &[_]Token.Tag{ .MultilineStringStart, .StringPart, .MultilineStringStart, .StringPart },
    );
    try testTokenization(
        gpa,
        "\\\\a${b}c",
        &[_]Token.Tag{
            .MultilineStringStart,
            .StringPart,
            .OpenStringInterpolation,
            .LowerIdent,
            .CloseStringInterpolation,
            .StringPart,
        },
    );

    // Test dollar sign prefix for reusable identifiers
    try testTokenization(gpa, "$foo", &[_]Token.Tag{.LowerIdent});
    try testTokenization(gpa, "$Foo", &[_]Token.Tag{.UpperIdent});
    try testTokenization(gpa, "$foo123", &[_]Token.Tag{.LowerIdent});
    try testTokenization(gpa, "$", &[_]Token.Tag{.MalformedUnknownToken});
    try testTokenization(gpa, "$123", &[_]Token.Tag{ .MalformedUnknownToken, .Int });
    try testTokenization(gpa, "$ ", &[_]Token.Tag{.MalformedUnknownToken});
    try testTokenization(gpa, "$foo $bar", &[_]Token.Tag{ .LowerIdent, .LowerIdent });
    try testTokenization(gpa, "_$foo", &[_]Token.Tag{.LowerIdent});
    try testTokenization(gpa, "_$foo = $bar", &[_]Token.Tag{ .LowerIdent, .OpAssign, .LowerIdent });
    try testTokenization(gpa, "_$Foo", &[_]Token.Tag{ .Underscore, .UpperIdent });
    try testTokenization(gpa, "_$", &[_]Token.Tag{ .Underscore, .MalformedUnknownToken });
    try testTokenization(gpa, "a.$foo", &[_]Token.Tag{ .LowerIdent, .NoSpaceDotLowerIdent });
    try testTokenization(gpa, "a._$foo", &[_]Token.Tag{ .LowerIdent, .NoSpaceDotLowerIdent });
    try testTokenization(gpa, "a.?$foo", &[_]Token.Tag{ .LowerIdent, .NoSpaceDotQuestionLowerIdent });

    // Carriage return handling
    try testTokenization(gpa, "a\r\nb", &[_]Token.Tag{ .LowerIdent, .LowerIdent }); // Windows line ending
    try testTokenization(gpa, "a\rb", &[_]Token.Tag{ .LowerIdent, .LowerIdent }); // Standalone CR (will emit diagnostic)

    // Octal, binary, and hex numbers
    try testTokenization(gpa, "0o755", &[_]Token.Tag{.Int}); // Octal
    try testTokenization(gpa, "0O755", &[_]Token.Tag{.Int}); // Uppercase octal (will emit warning)
    try testTokenization(gpa, "0b1010", &[_]Token.Tag{.Int}); // Binary
    try testTokenization(gpa, "0B1010", &[_]Token.Tag{.Int}); // Uppercase binary (will emit warning)
    try testTokenization(gpa, "0x1A", &[_]Token.Tag{.Int}); // Hex
    try testTokenization(gpa, "0X1A", &[_]Token.Tag{.Int}); // Uppercase hex (will emit warning)
}

test "optional record field access tokenization" {
    const gpa = std.testing.allocator;

    // The accessor is a single interned token. Trivia before the dot is tracked
    // separately so multiline access chains retain the same distinction as
    // ordinary `.field` access.
    try testTokenization(gpa, ".?field", &.{.DotQuestionLowerIdent});
    try testTokenization(gpa, "record.?field", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent });
    try testTokenization(gpa, "record .?field", &.{ .LowerIdent, .DotQuestionLowerIdent });
    try testTokenization(gpa, "record\n.?field", &.{ .LowerIdent, .DotQuestionLowerIdent });
    try testTokenization(gpa, "record # comment\n.?field", &.{ .LowerIdent, .DotQuestionLowerIdent });
    try testTokenization(gpa, "record.?if", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent });
    try testTokenization(gpa, "record.?effectful!", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent });

    // Existing question-mark operators remain separate after the accessor.
    try testTokenization(gpa, "record.?field?", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent, .NoSpaceOpQuestion });
    try testTokenization(gpa, "record.?field??0", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent, .OpDoubleQuestion, .Int });

    // An optional accessor can participate in an ordinary postfix chain. It
    // also ends an expression for the tokenizer's binary-minus decision.
    try testTokenization(gpa, "record.?field.next", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent, .NoSpaceDotLowerIdent });
    try testTokenization(gpa, "record.?field(", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent, .NoSpaceOpenRound });
    try testTokenization(gpa, "record.?field-1", &.{ .LowerIdent, .NoSpaceDotQuestionLowerIdent, .OpBinaryMinus, .Int });

    // Only the adjacent `.?lowercase` spelling (or `.?$name` and `.?_$name`,
    // which the parser rejects as field names) forms the composite token.
    // Keeping malformed boundaries split gives the parser precise tokens for
    // its optional-access diagnostic and recovery.
    try testTokenization(gpa, "record.?", &.{ .LowerIdent, .Dot, .NoSpaceOpQuestion });
    try testTokenization(gpa, "record.?Field", &.{ .LowerIdent, .Dot, .NoSpaceOpQuestion, .UpperIdent });
    try testTokenization(gpa, "record.?0", &.{ .LowerIdent, .Dot, .NoSpaceOpQuestion, .Int });
    try testTokenization(gpa, "record.?_field", &.{ .LowerIdent, .Dot, .NoSpaceOpQuestion, .NamedUnderscore });
    try testTokenization(gpa, "record.? field", &.{ .LowerIdent, .Dot, .NoSpaceOpQuestion, .LowerIdent });
    try testTokenization(gpa, "record. ?field", &.{ .LowerIdent, .Dot, .OpQuestion, .LowerIdent });
    try testTokenization(gpa, "record.??field", &.{ .LowerIdent, .Dot, .OpDoubleQuestion, .LowerIdent });
}

test "optional record field access token metadata" {
    const valid_tags = [_]Token.Tag{
        .DotQuestionLowerIdent,
        .NoSpaceDotQuestionLowerIdent,
    };
    for (valid_tags) |tag| {
        try std.testing.expect(!tag.isMalformed());
        try std.testing.expect(tag.isInterned());
        try std.testing.expect(tag.canEndExpression());
        try std.testing.expectEqual(Token.Tag.HighlightCategory.field, tag.highlightCategory());
    }

    const malformed_tags = [_]Token.Tag{
        .MalformedDotQuestionUnicodeIdent,
        .MalformedNoSpaceDotQuestionUnicodeIdent,
    };
    for (malformed_tags) |tag| {
        try std.testing.expect(tag.isMalformed());
        try std.testing.expect(tag.isInterned());
        try std.testing.expect(tag.canEndExpression());
        try std.testing.expectEqual(Token.Tag.HighlightCategory.variable, tag.highlightCategory());
    }
}

test "optional record field access interns only the field name" {
    const gpa = std.testing.allocator;
    const source = "record.?field";
    var messages: [4]Diagnostic = undefined;

    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);

    var tokenizer = try Tokenizer.init(&env, gpa, source, &messages);
    defer tokenizer.deinit(gpa);
    try tokenizer.tokenize(gpa);

    const field_token: Token.Idx = 1;
    try std.testing.expectEqual(Token.Tag.NoSpaceDotQuestionLowerIdent, tokenizer.output.tokenTag(field_token));
    const field_ident = tokenizer.output.resolveIdentifier(field_token) orelse return error.TestExpectedIdentifier;
    try std.testing.expectEqualStrings("field", env.getIdent(field_ident));

    const field_region = tokenizer.output.resolve(field_token);
    try std.testing.expectEqual(@as(u32, 6), field_region.start.offset);
    try std.testing.expectEqual(@as(u32, 13), field_region.end.offset);
}

test "optional record field access malformed unicode tokenization" {
    const gpa = std.testing.allocator;

    try testTokenization(gpa, ".?日", &.{.MalformedDotQuestionUnicodeIdent});
    try testTokenization(gpa, "record.?日本", &.{ .LowerIdent, .MalformedNoSpaceDotQuestionUnicodeIdent });
    try testTokenization(gpa, "record .?field日", &.{ .LowerIdent, .MalformedDotQuestionUnicodeIdent });
    try testTokenization(gpa, "record.?field日", &.{ .LowerIdent, .MalformedNoSpaceDotQuestionUnicodeIdent });
}

test "tokenizer with invalid UTF-8" {
    const gpa = std.testing.allocator;

    // Invalid UTF-8 start byte
    {
        const invalid_utf8 = [_]u8{ '"', 'H', 'e', 'l', 'l', 'o', ' ', 0xFF, ' ', 'w', 'o', 'r', 'l', 'd', '"' };
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &invalid_utf8, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported InvalidUtf8InSource
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUtf8InSource, messages[0].tag);
    }

    // Incomplete UTF-8 sequence at end
    {
        const incomplete_utf8 = [_]u8{ '"', 'H', 'e', 'l', 'l', 'o', ' ', 0xC3, '"' }; // 0xC3 expects another byte
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &incomplete_utf8, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported InvalidUtf8InSource
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUtf8InSource, messages[0].tag);
    }
}

test "issue 13366: every tokenizer diagnostic covers the source it reports" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { source: []const u8, tag: Diagnostic.Tag, start: u32, end: u32 }{
        .{ .source = "n = 0000", .tag = .LeadingZero, .start = 4, .end = 8 },
        .{ .source = "n = 007.5e2", .tag = .LeadingZero, .start = 4, .end = 11 },
        .{ .source = "n = 0_12u8", .tag = .LeadingZero, .start = 4, .end = 10 },
        .{ .source = "n = 0X1F", .tag = .UppercaseBase, .start = 5, .end = 6 },
        .{ .source = "n = 0B_11", .tag = .UppercaseBase, .start = 5, .end = 6 },
        .{ .source = "a\rb", .tag = .MisplacedCarriageReturn, .start = 1, .end = 2 },
        .{ .source = "a \x01 b", .tag = .AsciiControl, .start = 2, .end = 3 },
        .{ .source = "s = \"a\x01b\"", .tag = .NonPrintableUnicodeInStrLiteral, .start = 6, .end = 7 },
        .{ .source = "s = \"a\u{85}b\"", .tag = .NonPrintableUnicodeInStrLiteral, .start = 6, .end = 8 },
        .{ .source = "s = \"a\xffb\"", .tag = .InvalidUtf8InSource, .start = 6, .end = 7 },
        .{ .source = "s = \"a\xc3", .tag = .InvalidUtf8InSource, .start = 6, .end = 7 },
        .{ .source = "s = \"a${x}\nt = 1", .tag = .UnclosedString, .start = 4, .end = 10 },
        .{ .source = "s = \"a${x}", .tag = .UnclosedString, .start = 4, .end = 10 },
        .{ .source = "s = \"${\"${x} b\n", .tag = .UnclosedString, .start = 7, .end = 14 },
    };
    for (cases) |case| {
        var diagnostics: [4]Diagnostic = undefined;
        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, case.source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(case.tag, messages[0].tag);
        try std.testing.expectEqual(case.start, messages[0].region.start.offset);
        try std.testing.expectEqual(case.end, messages[0].region.end.offset);
    }
}

test "the first diagnostic past the buffer's capacity records where it points" {
    const gpa = std.testing.allocator;
    var diagnostics: [1]Diagnostic = undefined;
    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);

    var tokenizer = try Tokenizer.init(&env, gpa, "a = 01\nb = 0X2\nc = 03\n", &diagnostics);
    try tokenizer.tokenize(gpa);
    var output = tokenizer.finishAndDeinit();
    defer output.tokens.deinit(gpa);

    try std.testing.expectEqual(@as(usize, 1), output.messages.len);
    try std.testing.expectEqual(@as(usize, 2), output.extra_messages_dropped);
    try std.testing.expectEqual(@as(u32, 12), output.first_dropped_region.start.offset);
    try std.testing.expectEqual(@as(u32, 13), output.first_dropped_region.end.offset);
}

test "single quote around invalid UTF-8 is malformed" {
    const gpa = std.testing.allocator;
    try testTokenization(gpa, &.{ '\'', 0xFF, '\'' }, &[_]Token.Tag{.MalformedSingleQuote});
    try testTokenization(gpa, &.{ '\'', 0xC3, '\'' }, &[_]Token.Tag{.MalformedSingleQuote});
}

test "non-printable characters in string literal" {
    const gpa = std.testing.allocator;

    // Non-printable ASCII
    {
        const non_printable = [_]u8{ '"', 'H', 'e', 'l', 'l', 'o', '\x01', 'w', 'o', 'r', 'l', 'd', '"' }; // 0x01 is SOH (non-printable)
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &non_printable, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported NonPrintableUnicodeInStrLiteral
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.NonPrintableUnicodeInStrLiteral, messages[0].tag);
    }

    // Non-printable (but valid) non-ASCII Unicode characters
    {
        const control_char = [_]u8{ '"', 'H', 'e', 'l', 'l', 'o', ' ', 0xC2, 0x80, ' ', 'w', 'o', 'r', 'l', 'd', '"' }; // U+0080 (C1 control)
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &control_char, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.NonPrintableUnicodeInStrLiteral, messages[0].tag);
    }

    // No errors should be reported for these
    {
        const valid_chars = [_]u8{ '"', 'H', 'e', 'l', 'l', 'o', '\t', ' ', 'w', 'o', 'r', 'l', 'd', '"' };
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &valid_chars, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len == 0);
    }
}

test "dollar sign in middle of identifier" {
    const gpa = std.testing.allocator;

    // Dollar sign in the middle of an identifier - foo$bar
    {
        const source = "foo$bar";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported DollarInMiddleOfIdentifier
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.DollarInMiddleOfIdentifier, messages[0].tag);

        // Should tokenize as a valid LowerIdent (but with a warning)
        const token_tags = tokenizer.output.tokens.items(.tag);
        try std.testing.expect(token_tags.len >= 2); // At least the identifier and EOF
        try std.testing.expectEqual(Token.Tag.LowerIdent, token_tags[0]);
    }

    // Dollar sign at the end of an identifier - foo$
    {
        const source = "foo$";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported DollarInMiddleOfIdentifier
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.DollarInMiddleOfIdentifier, messages[0].tag);
    }

    // Multiple dollar signs in identifier - foo$bar$baz
    {
        const source = "foo$bar$baz";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have reported multiple DollarInMiddleOfIdentifier warnings
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len >= 2);
        try std.testing.expectEqual(Diagnostic.Tag.DollarInMiddleOfIdentifier, messages[0].tag);
        try std.testing.expectEqual(Diagnostic.Tag.DollarInMiddleOfIdentifier, messages[1].tag);
    }

    // Dollar at the start is OK - no warning
    {
        const source = "$foo";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should NOT have any warnings
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len == 0);

        // Should tokenize as a valid LowerIdent
        const token_tags = tokenizer.output.tokens.items(.tag);
        try std.testing.expect(token_tags.len >= 2);
        try std.testing.expectEqual(Token.Tag.LowerIdent, token_tags[0]);
    }
}

test "tokenizer invariants with various token types" {
    const gpa = std.testing.allocator;

    // Test various token types that should pass invariant checks
    // These are carefully chosen to NOT produce any diagnostic messages

    // Float tokens
    try checkTokenizerInvariants(gpa, "3.14", false);
    try checkTokenizerInvariants(gpa, "-3.14", false);

    // Single quote tokens (various lengths to cover different UTF-8 sizes)
    try checkTokenizerInvariants(gpa, "'A'", false); // length 3: ASCII
    try checkTokenizerInvariants(gpa, "'\\\\'", false); // length 4: escaped backslash
    try checkTokenizerInvariants(gpa, "'Å'", false); // length 4: 2-byte UTF-8 (Latin Extended)
    try checkTokenizerInvariants(gpa, "'Ἀ'", false); // length 5: 3-byte UTF-8 (Greek Extended)
    try checkTokenizerInvariants(gpa, "'𐙝'", false); // length 6: 4-byte UTF-8 (Emoji-like)
    try checkTokenizerInvariants(gpa, "'\\u(0041)'", false); // length >6: Unicode escape

    // String tokens
    try checkTokenizerInvariants(gpa, "\"hello\"", false);
    try checkTokenizerInvariants(gpa, "\"a${b}c\"", false);

    // Multiline strings
    try checkTokenizerInvariants(gpa, "\"\"\"hello\"\"\"", false);
    try checkTokenizerInvariants(gpa, "\\\\hello", false);

    // Identifiers
    try checkTokenizerInvariants(gpa, "$foo", false);
    try checkTokenizerInvariants(gpa, "$Foo", false);
    try checkTokenizerInvariants(gpa, "foo", false);
    try checkTokenizerInvariants(gpa, "Foo", false);

    // Keywords
    try checkTokenizerInvariants(gpa, "if", false);
    try checkTokenizerInvariants(gpa, "else", false);
    try checkTokenizerInvariants(gpa, "match", false);

    // Various operators
    try checkTokenizerInvariants(gpa, "+", false);
    try checkTokenizerInvariants(gpa, "-", false);
    try checkTokenizerInvariants(gpa, "*", false);
    try checkTokenizerInvariants(gpa, "=", false);
    try checkTokenizerInvariants(gpa, "==", false);

    // Underscore and named underscore
    try checkTokenizerInvariants(gpa, "_", false);
    try checkTokenizerInvariants(gpa, "_foo", false);

    // Dot identifiers and dot int
    try checkTokenizerInvariants(gpa, ".foo", false);
    try checkTokenizerInvariants(gpa, ".Foo", false);
    try checkTokenizerInvariants(gpa, ".1", false);

    // No space dot tokens (after identifier)
    try checkTokenizerInvariants(gpa, "x.foo", false);
    try checkTokenizerInvariants(gpa, "x.Foo", false);
    try checkTokenizerInvariants(gpa, "x.1", false);

    // Opaque names
    try checkTokenizerInvariants(gpa, "@Foo", false);

    // Negative hex int
    try checkTokenizerInvariants(gpa, "-0x1", false);
    try checkTokenizerInvariants(gpa, "-0xABC", false);

    // Positive hex int (various lengths)
    try checkTokenizerInvariants(gpa, "0x1", false);
    try checkTokenizerInvariants(gpa, "0xABCD", false);

    // Exclamation mark and not equals
    try checkTokenizerInvariants(gpa, "!", false);
    try checkTokenizerInvariants(gpa, "!=", false);

    // Binary minus vs unary minus context
    try checkTokenizerInvariants(gpa, "a - b", false);
    try checkTokenizerInvariants(gpa, "a-b", false);
}

test "additional operators" {
    const gpa = std.testing.allocator;

    // Pizza operator |>
    try testTokenization(gpa, "|>", &[_]Token.Tag{.OpPizza});

    // Pipe operator |
    try testTokenization(gpa, "|", &[_]Token.Tag{.OpBar});

    // Percent operator %
    try testTokenization(gpa, "%", &[_]Token.Tag{.OpPercent});

    // Caret operator ^
    try testTokenization(gpa, "^", &[_]Token.Tag{.OpCaret});

    // Single backslash operator
    try testTokenization(gpa, "\\", &[_]Token.Tag{.OpBackslash});

    // Double slash //
    try testTokenization(gpa, "//", &[_]Token.Tag{.OpDoubleSlash});

    // Slash /
    try testTokenization(gpa, "/", &[_]Token.Tag{.OpSlash});
}

test "number suffixes" {
    const gpa = std.testing.allocator;

    // Every accepted suffix corresponds to a supported numeric type.
    try testTokenization(gpa, "123u8", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "123i128", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "123dec", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "1.5f64", &[_]Token.Tag{.Float});

    // `nat` is not a supported type, so it must be rejected like any other
    // unknown suffix rather than silently accepted and ignored.
    try testTokenization(gpa, "123nat", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "123xyz", &[_]Token.Tag{.MalformedNumberBadSuffix});

    // Tuple indexes cannot have numeric-literal suffixes. Consume the whole
    // malformed token so the digit prefix cannot become a tuple access.
    try testTokenization(gpa, "x.70000c", &[_]Token.Tag{ .LowerIdent, .MalformedNumberBadSuffix });
    try testTokenization(gpa, "x.0u8", &[_]Token.Tag{ .LowerIdent, .MalformedNumberBadSuffix });
}

test "a base prefix is contiguous" {
    const gpa = std.testing.allocator;

    // A separator between the `0` and the base letter leaves the letter and
    // the digits after it as a suffix the number does not accept.
    try testTokenization(gpa, "0_x10", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0_X10", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0_b1", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0_o7", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0__x10", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "-0_x10", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0_x", &[_]Token.Tag{.MalformedNumberBadSuffix});

    // An uppercase letter after a separator is not a base prefix either, so
    // the tokenizer reports nothing about its case.
    {
        var messages: [4]Diagnostic = undefined;
        var cursor = Cursor.init("0_B11", &messages);
        try std.testing.expectEqual(Token.Tag.MalformedNumberBadSuffix, cursor.chompNumber());
        try std.testing.expectEqual(@as(u32, 0), cursor.message_count);
    }

    // Separators between two digits keep the number.
    try testTokenization(gpa, "0x1_0", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "1_0", &[_]Token.Tag{.Int});
    try testTokenization(gpa, "0_1", &[_]Token.Tag{.Int});

    // A minus before an underscore is not part of a number.
    try testTokenization(gpa, "-_1", &[_]Token.Tag{ .OpUnaryMinus, .NamedUnderscore });

    // The tokenizer's value for each accepted spelling is the one the text
    // parser derives.
    const values = [_]struct { text: []const u8, value: u64 }{
        .{ .text = "0x1_0", .value = 16 },
        .{ .text = "0b1_0", .value = 2 },
        .{ .text = "0o1_7", .value = 15 },
        .{ .text = "1_0", .value = 10 },
        .{ .text = "0_1", .value = 1 },
    };
    for (values) |case| {
        errdefer std.debug.print("number text: '{s}'\n", .{case.text});
        var messages: [4]Diagnostic = undefined;
        var cursor = Cursor.init(case.text, &messages);
        try std.testing.expectEqual(Token.Tag.Int, cursor.chompNumber());
        try std.testing.expectEqual(case.text.len, cursor.pos);
        try std.testing.expect(cursor.number.scanned.flags.exact);
        try std.testing.expectEqual(case.value, cursor.number.scanned.significand);
        try std.testing.expectEqual(@as(i32, 0), cursor.number.scanned.exponent10);
        try std.testing.expectEqual(ScannedOutcome.exact, try expectScannedMatchesText(gpa, case.text));
    }
}

test "issue 13508: every digit separator needs a digit on both sides" {
    // repro for https://github.com/roc-lang/roc/issues/13508
    // docs/langref/numbers.md requires a digit on both sides of every
    // underscore in a numeric literal, so each of these is a single
    // malformed number token rather than an `Int`.
    const gpa = std.testing.allocator;
    const cases = [_][]const u8{ "0x_10", "0_", "1_", "1__0" };
    for (cases) |text| {
        errdefer std.debug.print("number text: '{s}'\n", .{text});
        var messages: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, text, &messages);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const tags = tokenizer.output.tokens.items(.tag);
        try std.testing.expectEqual(@as(usize, 2), tags.len);
        try std.testing.expect(tags[0].isMalformed());
        try std.testing.expectEqual(Token.Tag.EndOfFile, tags[1]);
    }
}

test "a digit separator needs a digit of its radix on both sides" {
    const gpa = std.testing.allocator;

    const accepted = [_]struct { text: []const u8, tag: Token.Tag }{
        .{ .text = "1_000_000", .tag = .Int },
        .{ .text = "0x1_F", .tag = .Int },
        .{ .text = "0xa_b", .tag = .Int },
        .{ .text = "0o1_7", .tag = .Int },
        .{ .text = "0b1_0", .tag = .Int },
        .{ .text = "1_0.2_5", .tag = .Float },
        .{ .text = "0.1_5", .tag = .Float },
        .{ .text = "1e1_0", .tag = .Float },
        .{ .text = "1.5e-1_0", .tag = .Float },
    };
    for (accepted) |case| {
        errdefer std.debug.print("number text: '{s}'\n", .{case.text});
        try testTokenization(gpa, case.text, &[_]Token.Tag{case.tag});
    }

    const rejected = [_][]const u8{
        // After a base prefix, or before the end of the digits.
        "0x_10",  "0o_7",  "0b_1",  "0x10_",  "0b1_",
        // Trailing, or two in a row.
        "1_",     "0_",    "1__0",  "0__1",   "0x1__0",
        // Beside a decimal point.
        "1_.5",   "0_.5",  "1.5_",  "1.5__0",
        // Beside an exponent marker or its sign, or trailing the exponent.
        "1_e5",
        "1e_5",   "1e+_5", "1e-_5", "1e5_",   "1.5_e5",
        "1e5__0",
        // Before a deprecated type suffix.
        "1_u8",
        // After a minus sign the rule is the same.
         "-1_",   "-0x_10", "-1__0",
    };
    for (rejected) |text| {
        errdefer std.debug.print("number text: '{s}'\n", .{text});
        var messages: [4]Diagnostic = undefined;
        var cursor = Cursor.init(text, &messages);
        if (text[0] == '-') cursor.pos = 1;
        try std.testing.expectEqual(Token.Tag.MalformedNumberMisplacedSeparator, cursor.chompNumber());
        try std.testing.expectEqual(text.len, cursor.pos);
    }

    // A separator after a leading zero and before a base letter is reported
    // as the bad suffix it leaves, and a prefix with no digits as having none.
    try testTokenization(gpa, "0_x10", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0x_", &[_]Token.Tag{.MalformedNumberNoDigits});

    // A separator before a digit outside the number's radix leaves that
    // digit as a bad suffix.
    try testTokenization(gpa, "0b1_2", &[_]Token.Tag{.MalformedNumberBadSuffix});
    try testTokenization(gpa, "0o1_8", &[_]Token.Tag{.MalformedNumberBadSuffix});
}

test "malformed unicode identifiers" {
    const gpa = std.testing.allocator;

    // Dot followed by unicode character - malformed dot unicode ident
    // Japanese character "日" = 0xE6 0x97 0xA5 in UTF-8
    {
        const source = ".日";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const token_tags = tokenizer.output.tokens.items(.tag);
        try std.testing.expect(token_tags.len >= 2);
        try std.testing.expectEqual(Token.Tag.MalformedDotUnicodeIdent, token_tags[0]);
    }

    // No-space dot followed by unicode character
    {
        const source = "foo.日本";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const token_tags = tokenizer.output.tokens.items(.tag);
        // Should be LowerIdent followed by MalformedNoSpaceDotUnicodeIdent or similar
        try std.testing.expect(token_tags.len >= 2);
        try std.testing.expectEqual(Token.Tag.LowerIdent, token_tags[0]);
    }

    // Unicode character in lower identifier that starts with ASCII
    {
        const source = "foo日bar";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        const token_tags = tokenizer.output.tokens.items(.tag);
        try std.testing.expect(token_tags.len >= 1);
        // Should tokenize as MalformedUnicodeIdent
        try std.testing.expectEqual(Token.Tag.MalformedUnicodeIdent, token_tags[0]);
    }
}

test "incomplete UTF-8 at end of input" {
    const gpa = std.testing.allocator;

    // Incomplete UTF-8 sequence at end of string literal
    // 0xC3 is a 2-byte UTF-8 start byte, but we only have 1 byte
    // The consumeNextCharToEof function will be called during string processing
    {
        const source = [_]u8{ '"', 'a', 0xC3 };
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, &source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have InvalidUtf8InSource diagnostic
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUtf8InSource, messages[0].tag);
    }
}

test "invalid unicode escape sequence in string" {
    const gpa = std.testing.allocator;

    // Invalid unicode escape - non-hex characters in \u(...)
    {
        const source = "\"\\u(GHIJ)\"";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have InvalidUnicodeEscapeSequence diagnostic
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUnicodeEscapeSequence, messages[0].tag);
    }

    // Incomplete unicode escape - no closing paren
    {
        const source = "\"\\u(1234\"";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have InvalidUnicodeEscapeSequence diagnostic
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUnicodeEscapeSequence, messages[0].tag);
    }

    // Empty unicode escape \u()
    {
        const source = "\"\\u()\"";
        var diagnostics: [10]Diagnostic = undefined;

        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);

        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        // Should have InvalidUnicodeEscapeSequence diagnostic
        const messages = tokenizer.cursor.messages[0..tokenizer.cursor.message_count];
        try std.testing.expect(messages.len > 0);
        try std.testing.expectEqual(Diagnostic.Tag.InvalidUnicodeEscapeSequence, messages[0].tag);
    }
}

test "escape alphabet: tokenizer accepts exactly the shared table domain" {
    // The tokenizer's allowlist and both canonicalizer interpreters derive from
    // `escape.lookup`, so the set of bytes the tokenizer accepts after a
    // backslash must equal the table's domain. Iterate every byte and assert
    // tokenizer-accepts iff the table interprets it. A member byte accepted by
    // the tokenizer is, by construction, also interpreted by both canonicalizer
    // interpreters, since each looks the byte up in this same table.
    var byte: u16 = 0;
    while (byte < 256) : (byte += 1) {
        const b: u8 = @intCast(byte);
        const in_domain = escape_table.lookup(b) != null;

        // Build the bytes following the backslash. The `\u` marker needs a
        // valid `(hex)` body to be accepted; simple escapes stand alone.
        var buf: [8]u8 = undefined;
        const src: []const u8 = if (b == 'u') blk: {
            const s = "u(0041)";
            @memcpy(buf[0..s.len], s);
            break :blk buf[0..s.len];
        } else blk: {
            buf[0] = b;
            break :blk buf[0..1];
        };

        var messages: [4]Diagnostic = undefined;
        var cursor = Cursor.init(src, &messages);
        // Position the cursor as if the backslash were already consumed.
        const accepted = if (cursor.chompEscapeSequenceWithQuote(null)) |_| true else |_| false;

        try std.testing.expectEqual(in_domain, accepted);
    }
}

test "bidi controls are rejected in every lexical context" {
    const gpa = std.testing.allocator;
    const Context = struct { before: []const u8, after: []const u8 };
    const contexts = [_]Context{
        .{ .before = "# ", .after = "\nvalue = 1" },
        .{ .before = "## ", .after = "" },
        .{ .before = "\"", .after = "\"" },
        .{ .before = "\"\"\"\n", .after = "\n\"\"\"" },
        .{ .before = "'", .after = "'" },
        .{ .before = "name", .after = " = 1" },
        .{ .before = "\"${", .after = "1}\"" },
        .{ .before = "app [main!] { pf: platform \"", .after = "\" }" },
        .{ .before = "\xff\x00 # ", .after = "\r\n" },
        .{ .before = "", .after = "" },
    };
    for (base.bidi.controls) |control| {
        for (contexts) |context| {
            const source = try std.mem.concat(gpa, u8, &.{ context.before, control.utf8, context.after });
            defer gpa.free(source);
            var env = try CommonEnv.init(gpa, source);
            defer env.deinit(gpa);
            var diagnostics: [16]Diagnostic = undefined;
            var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
            try tokenizer.tokenize(gpa);
            var output = tokenizer.finishAndDeinit();
            defer output.tokens.deinit(gpa);
            try std.testing.expect(output.has_errors);
            try std.testing.expect(output.source_rejected);
            try std.testing.expectEqual(Diagnostic.Tag.BidiControlInSource, output.messages[0].tag);
            try std.testing.expectEqual(context.before.len, output.messages[0].region.start.offset);
            try std.testing.expectEqual(context.before.len + control.utf8.len, output.messages[0].region.end.offset);
        }
    }
}

test "bidi errors survive zero capacity and balanced sequences are rejected" {
    const gpa = std.testing.allocator;
    const source = "# \u{202e}\u{2066}\u{2069}\u{202c}";
    for (0..3) |capacity| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        var diagnostics: [2]Diagnostic = undefined;
        var tokenizer = try Tokenizer.init(&env, gpa, source, diagnostics[0..capacity]);
        try tokenizer.tokenize(gpa);
        var output = tokenizer.finishAndDeinit();
        defer output.tokens.deinit(gpa);
        try std.testing.expect(output.has_errors);
        try std.testing.expect(output.source_rejected);
        try std.testing.expectEqual(@as(usize, 4) - capacity, output.extra_messages_dropped);
        for (output.messages) |message| try std.testing.expectEqual(Diagnostic.Tag.BidiControlInSource, message.tag);
    }
}

test "bidi escapes and ordinary right to left text remain legal" {
    const gpa = std.testing.allocator;
    for (base.bidi.controls) |control| {
        const source = try std.fmt.allocPrint(gpa, "\"שלום مرحبا 😀 \\u({X})\"", .{control.codepoint});
        defer gpa.free(source);
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        var diagnostics: [16]Diagnostic = undefined;
        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        try tokenizer.tokenize(gpa);
        var output = tokenizer.finishAndDeinit();
        defer output.tokens.deinit(gpa);
        try std.testing.expect(!output.has_errors);
    }
}

test "carriage return classification survives zero diagnostic capacity" {
    const gpa = std.testing.allocator;
    for ([_][]const u8{ "\r42", "\r0X42", "\r42 # \u{202e}" }, 0..) |source, i| {
        var env = try CommonEnv.init(gpa, source);
        defer env.deinit(gpa);
        var diagnostics: [0]Diagnostic = .{};
        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        try tokenizer.tokenize(gpa);
        var output = tokenizer.finishAndDeinit();
        defer output.tokens.deinit(gpa);
        try std.testing.expect(output.has_errors);
        try std.testing.expectEqual(i != 0, output.has_non_carriage_return_errors);
        try std.testing.expectEqual(i == 2, output.source_rejected);
        try std.testing.expectEqual(@as(usize, 0), output.messages.len);
    }
}

test "leading UTF-8 BOM has a specific diagnostic" {
    const gpa = std.testing.allocator;
    for ([_][]const u8{ "\xEF\xBB\xBF", "\xEF\xBB\xBF\nmain! = |_args| {\n    echo!(\"ok\")\n    Ok({})\n}\n" }) |source| {
        var diagnostics: [10]Diagnostic = undefined;
        var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
        defer env.deinit(gpa);
        var tokenizer = try Tokenizer.init(&env, gpa, source, &diagnostics);
        defer tokenizer.deinit(gpa);
        try tokenizer.tokenize(gpa);

        try std.testing.expectEqual(@as(usize, 1), tokenizer.cursor.message_count);
        try std.testing.expectEqual(Diagnostic.Tag.Utf8ByteOrderMark, diagnostics[0].tag);
        try std.testing.expectEqual(base.Region.from_raw_offsets(0, 3), diagnostics[0].region);
        for (tokenizer.output.tokens.items(.tag)) |tag| {
            try std.testing.expect(tag != .MalformedUnicodeIdent);
        }
    }
}

test "UTF-8 BOM codepoint in a string is literal content" {
    try testTokenization(std.testing.allocator, "\"\xEF\xBB\xBF\"", &.{ .StringStart, .StringPart, .StringEnd });
}
