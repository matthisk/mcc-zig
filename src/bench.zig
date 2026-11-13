//! Throughput benchmark for the C lexer.
//!
//! Usage:
//!   zig build bench                              # synthetic 64 MiB corpus
//!   zig build bench -- --size 256 --iterations 10
//!   zig build bench -- path/to/file.i other.c    # lex real files instead
//!
//! The synthetic corpus is generated from a fixed seed, so runs are
//! comparable with each other. Real C code is best fed in preprocessed
//! (`cc -E file.c > file.i`), because that is what the lexer sees in a
//! compiler.

const std = @import("std");
const Io = std.Io;
const mcc = @import("mcc_zig");
const Lexer = mcc.Lexer;
const Token = mcc.Token;

const Options = struct {
    size_mib: usize = 64,
    iterations: usize = 20,
    seed: u64 = 0xC0FFEE,
    files: []const []const u8 = &.{},
};

pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const io = init.io;

    var stdout_buffer: [4096]u8 = undefined;
    var stdout_file_writer: Io.File.Writer = .init(.stdout(), io, &stdout_buffer);
    const out = &stdout_file_writer.interface;

    const args = try init.minimal.args.toSlice(arena);
    const options = parseArgs(arena, args[1..]) catch |err| {
        std.debug.print(
            \\error: {t}
            \\usage: bench [--size MiB] [--iterations N] [--seed N] [file...]
            \\
        , .{err});
        std.process.exit(2);
    };

    // Load or generate the input.
    const source: []const u8 = if (options.files.len == 0) blk: {
        try out.print("generating {d} MiB synthetic C corpus (seed 0x{x})...\n", .{ options.size_mib, options.seed });
        try out.flush();
        break :blk try generateCorpus(arena, options.seed, options.size_mib * 1024 * 1024);
    } else blk: {
        // Concatenate the files with a newline between them so tokens at the
        // end of one file never merge with the start of the next.
        var list: std.ArrayList(u8) = .empty;
        for (options.files) |path| {
            const bytes = Io.Dir.cwd().readFileAlloc(io, path, arena, .unlimited) catch |err| {
                std.debug.print("error: cannot read '{s}': {t}\n", .{ path, err });
                std.process.exit(1);
            };
            try list.appendSlice(arena, bytes);
            try list.append(arena, '\n');
        }
        break :blk list.items;
    };

    // One untimed pass to collect the token mix and to warm the caches.
    const profile = profileTokens(source);
    try printProfile(out, source, profile);

    // Baseline: the cheapest pass that still touches every byte. This is
    // roughly the ceiling on how fast any byte-at-a-time scanner can go.
    const baseline_ns = try timeRuns(io, options.iterations, source, baselineScan);
    // The lexer itself.
    const lexer_ns = try timeRuns(io, options.iterations, source, lexAll);

    try out.print("\n{d} timed iterations each\n\n", .{options.iterations});
    try out.print("{s:<22} {s:>10} {s:>10} {s:>10} {s:>12} {s:>12} {s:>9}\n", .{
        "", "min", "median", "max", "MiB/s", "Mtok/s", "ns/tok",
    });
    try printRow(out, "lexer", lexer_ns, source.len, profile.total);
    try printRow(out, "baseline (byte scan)", baseline_ns, source.len, null);

    const lexer_med = median(lexer_ns);
    const base_med = median(baseline_ns);
    try out.print("\nlexer is {d:.1}x slower than a plain byte scan\n", .{
        @as(f64, @floatFromInt(lexer_med)) / @as(f64, @floatFromInt(@max(base_med, 1))),
    });

    try out.flush();
}

fn parseArgs(arena: std.mem.Allocator, args: []const [:0]const u8) !Options {
    var options: Options = .{};
    var files: std.ArrayList([]const u8) = .empty;

    var i: usize = 0;
    while (i < args.len) : (i += 1) {
        const arg = args[i];
        if (std.mem.eql(u8, arg, "--size") or std.mem.eql(u8, arg, "--iterations") or std.mem.eql(u8, arg, "--seed")) {
            i += 1;
            if (i >= args.len) return error.MissingValue;
            const value = try std.fmt.parseInt(u64, args[i], 0);
            if (std.mem.eql(u8, arg, "--size")) {
                if (value == 0) return error.InvalidSize;
                options.size_mib = @intCast(value);
            } else if (std.mem.eql(u8, arg, "--iterations")) {
                if (value == 0) return error.InvalidIterations;
                options.iterations = @intCast(value);
            } else {
                options.seed = value;
            }
        } else if (std.mem.startsWith(u8, arg, "--")) {
            return error.UnknownOption;
        } else {
            try files.append(arena, arg);
        }
    }
    options.files = files.items;
    return options;
}

// Timing

const RunFn = fn ([]const u8) u64;

/// Run `run` once untimed, then `iterations` times timed. Returns the
/// per-iteration durations in nanoseconds, sorted ascending.
fn timeRuns(io: Io, iterations: usize, source: []const u8, comptime run: RunFn) ![]u64 {
    const samples = try std.heap.page_allocator.alloc(u64, iterations);
    std.mem.doNotOptimizeAway(run(source));
    for (samples) |*sample| {
        const start = Io.Timestamp.now(io, .awake);
        const result = run(source);
        const elapsed = start.untilNow(io, .awake);
        std.mem.doNotOptimizeAway(result);
        sample.* = @intCast(elapsed.toNanoseconds());
    }
    std.mem.sort(u64, samples, {}, std.sort.asc(u64));
    return samples;
}

/// Lex the whole input. The result mixes in every token so the optimizer
/// cannot drop any of the work.
fn lexAll(source: []const u8) u64 {
    var lexer = Lexer.init(source);
    var checksum: u64 = 0;
    while (true) {
        const token = lexer.next();
        checksum +%= @backingInt(token.tag) +% token.loc.end;
        if (token.tag == .eof) return checksum;
    }
}

/// Count newlines one byte at a time, with a data-dependent branch so the
/// loop cannot collapse into a vectorized popcount.
fn baselineScan(source: []const u8) u64 {
    var lines: u64 = 0;
    var last: u64 = 0;
    for (source, 0..) |c, i| {
        if (c == '\n') {
            lines += 1;
            last = i;
        }
    }
    return lines +% last;
}

fn median(sorted: []const u64) u64 {
    return sorted[sorted.len / 2];
}

// Reporting

const Profile = struct {
    total: u64 = 0,
    lines: u64 = 0,
    counts: [std.enums.values(Token.Tag).len]u64 = @splat(0),
};

fn profileTokens(source: []const u8) Profile {
    var profile: Profile = .{};
    var lexer = Lexer.init(source);
    while (true) {
        const token = lexer.next();
        if (token.tag == .eof) {
            profile.lines = token.loc.line;
            return profile;
        }
        profile.total += 1;
        profile.counts[@backingInt(token.tag)] += 1;
    }
}

fn printProfile(out: *Io.Writer, source: []const u8, profile: Profile) !void {
    var keywords: u64 = 0;
    var punctuators: u64 = 0;
    for (std.enums.values(Token.Tag), profile.counts) |tag, count| {
        if (std.mem.startsWith(u8, @tagName(tag), "keyword_")) {
            keywords += count;
        } else if (tag.lexeme() != null) {
            punctuators += count;
        }
    }

    const c = profile.counts;
    try out.print("\ninput: {d:.1} MiB, {d} lines, {d} tokens ({d:.1} bytes/token)\n", .{
        mib(source.len),
        profile.lines,
        profile.total,
        @as(f64, @floatFromInt(source.len)) / @as(f64, @floatFromInt(@max(profile.total, 1))),
    });
    try out.writeAll("token mix:\n");
    const rows = [_]struct { []const u8, u64 }{
        .{ "identifiers", c[@backingInt(Token.Tag.identifier)] },
        .{ "keywords", keywords },
        .{ "punctuators", punctuators },
        .{ "integer literals", c[@backingInt(Token.Tag.integer_literal)] },
        .{ "float literals", c[@backingInt(Token.Tag.float_literal)] },
        .{ "char literals", c[@backingInt(Token.Tag.char_literal)] },
        .{ "string literals", c[@backingInt(Token.Tag.string_literal)] },
        .{ "invalid", c[@backingInt(Token.Tag.invalid)] },
    };
    for (rows) |row| {
        try out.print("  {s:<18} {d:>12}  {d:>5.1}%\n", .{
            row[0],
            row[1],
            100.0 * @as(f64, @floatFromInt(row[1])) / @as(f64, @floatFromInt(@max(profile.total, 1))),
        });
    }
}

fn printRow(out: *Io.Writer, name: []const u8, sorted_ns: []const u64, bytes: usize, tokens: ?u64) !void {
    const med = median(sorted_ns);
    const seconds = @as(f64, @floatFromInt(med)) / std.time.ns_per_s;
    try out.print("{s:<22} {d:>8.2}ms {d:>8.2}ms {d:>8.2}ms {d:>12.1}", .{
        name,
        ms(sorted_ns[0]),
        ms(med),
        ms(sorted_ns[sorted_ns.len - 1]),
        mib(bytes) / seconds,
    });
    if (tokens) |n| {
        const n_f: f64 = @floatFromInt(@max(n, 1));
        try out.print(" {d:>12.1} {d:>9.2}\n", .{ n_f / seconds / 1e6, @as(f64, @floatFromInt(med)) / n_f });
    } else {
        try out.print(" {s:>12} {s:>9}\n", .{ "-", "-" });
    }
}

fn ms(ns: u64) f64 {
    return @as(f64, @floatFromInt(ns)) / std.time.ns_per_ms;
}

fn mib(bytes: usize) f64 {
    return @as(f64, @floatFromInt(bytes)) / (1024 * 1024);
}

// Synthetic corpus

const names = [_][]const u8{
    "i",         "j",       "n",        "len",        "count",     "buf",        "ptr",
    "node",      "next",    "head",     "tail",       "value",     "result",     "ctx",
    "state",     "flags",   "offset",   "index",      "size",      "capacity",   "data",
    "parser",    "token",   "lexer",    "symbol_tab", "hash_map",  "entry",      "key",
    "allocator", "err",     "status",   "x",          "y",         "width",      "height",
    "file_desc", "options", "callback", "user_data",  "max_depth", "line_count", "scratch",
};

const types = [_][]const u8{
    "int",           "unsigned int", "long",  "size_t",        "char *",
    "const char *",  "double",       "float", "uint32_t",      "int64_t",
    "struct node *", "void *",       "bool",  "unsigned char", "struct parser *",
};

/// Generate roughly `target` bytes of C-like source: structs, globals and
/// functions with a mix of statements, comments and literals similar to
/// ordinary C code.
fn generateCorpus(gpa: std.mem.Allocator, seed: u64, target: usize) ![]const u8 {
    var prng: std.Random.DefaultPrng = .init(seed);
    const r = prng.random();

    var list: std.ArrayList(u8) = try .initCapacity(gpa, target + 4096);
    try list.appendSlice(gpa,
        \\/*
        \\ * Synthetic benchmark input for the mcc C lexer.
        \\ * Generated code; it lexes but does not compile.
        \\ */
        \\
        \\
    );

    var fn_id: usize = 0;
    while (list.items.len < target) {
        switch (r.uintLessThan(u32, 10)) {
            0 => {
                try list.print(gpa, "struct {s}_{d} {{\n", .{ pick(r, &names), fn_id });
                for (0..r.intRangeLessThan(usize, 2, 8)) |_| {
                    try list.print(gpa, "    {s} {s};\n", .{ pick(r, &types), pick(r, &names) });
                }
                try list.appendSlice(gpa, "};\n\n");
            },
            1 => try list.print(gpa, "static {s} g_{s}_{d} = {d};\n", .{
                pick(r, &types), pick(r, &names), fn_id, r.uintLessThan(u32, 100000),
            }),
            else => {
                try list.print(gpa, "/* {s}_{d}: computes the {s} of {s}. */\n", .{
                    pick(r, &names), fn_id, pick(r, &names), pick(r, &names),
                });
                try list.print(gpa, "static {s} {s}_{d}({s} {s}, {s} {s}) {{\n", .{
                    pick(r, &types), pick(r, &names), fn_id,
                    pick(r, &types), pick(r, &names), pick(r, &types),
                    pick(r, &names),
                });
                for (0..r.intRangeLessThan(usize, 4, 24)) |_| try writeStatement(gpa, &list, r);
                try list.print(gpa, "    return {s};\n}}\n\n", .{pick(r, &names)});
            },
        }
        fn_id += 1;
    }
    return list.items;
}

fn writeStatement(gpa: std.mem.Allocator, list: *std.ArrayList(u8), r: std.Random) !void {
    const a = pick(r, &names);
    const b = pick(r, &names);
    const c = pick(r, &names);
    const n = r.uintLessThan(u32, 4096);
    switch (r.uintLessThan(u32, 16)) {
        0 => try list.print(gpa, "    {s} {s} = {d};\n", .{ pick(r, &types), a, n }),
        1 => try list.print(gpa, "    {s} += {s} * 0x{X} - {d}u;\n", .{ a, b, n, r.uintLessThan(u32, 100) }),
        2 => try list.print(gpa, "    if ({s} <= {s} && {s} != NULL) {{\n        return {s}->{s}[{d}];\n    }}\n", .{ a, b, c, c, a, n % 16 }),
        3 => try list.print(gpa, "    printf(\"%s: %d (%zu)\\n\", \"{s}\", {s}, sizeof({s}));\n", .{ a, b, c }),
        4 => try list.print(gpa, "    double {s}_f = {d}.{d}e-{d} * {s};\n", .{ a, n, r.uintLessThan(u32, 1000), n % 12, b }),
        5 => try list.print(gpa, "    for (size_t i = 0; i < {d}; ++i) {{\n        {s}[i] = '\\0';\n    }}\n", .{ n, a }),
        6 => try list.print(gpa, "    // TODO: handle {s} when {s} overflows {s}\n", .{ a, b, c }),
        7 => try list.print(gpa, "    /*\n     * Update {s} before touching {s}; the order\n     * matters because {s} aliases it.\n     */\n", .{ a, b, c }),
        8 => try list.print(gpa, "    {s} = ({s} << {d}) | ({s} >> {d}) ^ ~{s};\n", .{ a, b, n % 32, c, n % 7, a }),
        9 => try list.print(gpa, "    switch ({s}) {{\n    case {d}: {s}++; break;\n    case '{c}': {s}--; break;\n    default: break;\n    }}\n", .{ a, n, b, @as(u8, 'a') + @as(u8, @intCast(n % 26)), c }),
        10 => try list.print(gpa, "    unsigned long long {s}_mask = {d}ULL;\n", .{ a, @as(u64, n) * 1_000_003 }),
        11 => try list.print(gpa, "    while ({s} != {s} && !{s}) {s} = {s}->next;\n", .{ a, b, c, a, a }),
        12 => try list.print(gpa, "    {s} = ({s} == {s}) ? {s} : {s} % {d};\n", .{ a, b, c, b, c, n + 1 }),
        13 => try list.print(gpa, "    memcpy(&{s}, {s} + {s}, {d} * sizeof(*{s}));\n", .{ a, b, c, n, b }),
        14 => try list.print(gpa, "    const float {s}_scale = {d}.5f / (float){s};\n", .{ a, n, b }),
        else => try list.print(gpa, "    {s} = {s}({s}, &{s}, {d});\n", .{ a, b, c, a, n }),
    }
}

fn pick(r: std.Random, items: []const []const u8) []const u8 {
    return items[r.uintLessThan(usize, items.len)];
}
