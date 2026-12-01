#!/usr/bin/env perl
# Wires the compiled-in benchmark handler module (src/http/wbench.goose) into naati.
use strict;
use warnings;

sub patch_file {
    my ($path, $fn) = @_;
    open my $in, '<', $path or die "open $path: $!";
    local $/;
    my $s = <$in>;
    close $in;
    $fn->(\$s);
    open my $out, '>', $path or die "write $path: $!";
    print {$out} $s;
    close $out;
}

patch_file('src/conf/schema_table.goose', sub {
    my ($s) = @_;
    $$s =~ s{(Directive \{ name: "empty_gif",[^\n]+\n)}{$1    Directive { name: "wbench", flags: 0x08000001, mtype: 4, module: "http_core_module", handler: "http_wbench" },\n}
        or die "schema_table.goose hook failed";
});

patch_file('src/conf/http_mods.goose', sub {
    my ($s) = @_;
    $$s =~ s{("stub_status",)}{$1 "wbench",}
        or die "http_mods.goose hook failed";
});

patch_file('src/conf/http_conf.goose', sub {
    my ($s) = @_;
    $$s =~ s{(let HH_SCGI = 10;\n)}{$1let HH_WBENCH = 11;\n}
        or die "http_conf.goose hook failed";
});

patch_file('src/conf/http_extra.goose', sub {
    my ($s) = @_;
    $$s =~ s{(if name == "stub_status" \{ L\.handler = HH_STUB_STATUS; return true; \}\n)}{$1    if name == "wbench" { L.handler = HH_WBENCH; return true; }\n}
        or die "http_extra.goose hook failed";
});

patch_file('src/http/hmods.goose', sub {
    my ($s) = @_;
    $$s =~ s{(import http\.hmp4;\n)}{$1import http.wbench;\n}
        or die "hmods.goose import failed";
    $$s =~ s{(if handler == HH_STUB_STATUS \{ return st_handler\(r\); \}\n)}{$1    if handler == HH_WBENCH { return wb_handler(r); }\n}
        or die "hmods.goose dispatch failed";
});

print "Wired wbench module into naati cleanly.\n";
