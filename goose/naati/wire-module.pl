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

patch_file('native/mods.h', sub {
    my ($s) = @_;
    $$s =~ s{kind == 0 \? EVP_md5\(\) : EVP_sha1\(\)}{kind == 0 ? EVP_md5() : kind == 1 ? EVP_sha1() : EVP_sha256()}
        or die "native/mods.h sha256 hook failed";
});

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

patch_file('src/conf/http_compile.goose', sub {
    my ($s) = @_;
    $$s =~ s{let dyn_handler = false;}{let dyn_handler = L.handler == HH_WBENCH;}
        or die "http_compile.goose fast_dyn hook failed";
});

patch_file('src/http/hmods.goose', sub {
    my ($s) = @_;
    $$s =~ s{(import http\.hmp4;\n)}{$1import http.wbench;\n}
        or die "hmods.goose import failed";
    $$s =~ s{(if handler == HH_STUB_STATUS \{ return st_handler\(r\); \}\n)}{$1    if handler == HH_WBENCH { return wb_handler(r); }\n}
        or die "hmods.goose dispatch failed";
    $$s =~ s{(if handler == 0 \{ return false; \}\n    return false;)}{if handler == HH_WBENCH { return wb_fast_dyn(method, uri, args, req_body, out_status, out_ct, out_body); }\n    return false;}
        or die "hmods.goose fast_dyn dispatch failed";
});

patch_file('src/upstream/uengine.goose', sub {
    my ($s) = @_;
    $$s =~ s{(import http\.hdav;\n)}{$1import http.wbench;\n}
        or die "uengine.goose import failed";
    $$s =~ s{(let UM_SCGI = 7;[^\n]*\n)}{$1let UM_WBENCH = 8;\n}
        or die "uengine.goose UM_WBENCH failed";
    $$s =~ s{(UM_DAV => hc_locs\[u\.loc\]\.px\.u,)}{$1 UM_WBENCH => hc_locs[u.loc].px.u,}
        or die "uengine.goose cfg arm failed";
    $$s =~ s{(UM_DAV => false,)}{$1 UM_WBENCH => false,}
        or die "uengine.goose unbuffered arm failed";
    $$s =~ s{(if k == UM_DAV \{ dav_put_finish\(idx, ui\); return true; \}\n)}{$1    if k == UM_WBENCH { wb_post_finish(idx, ui); return true; }\n}
        or die "uengine.goose finish arm failed";
});

print "Wired wbench module into naati cleanly.\n";
