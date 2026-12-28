module main

import crypto.sha256
import net.urllib
import viltrum
import viltrum.jsondoc

struct User {
	id string
}

struct Seed {
	seed string
}

struct Sum {
	count    int
	checksum i64
}

struct Upload {
	first_byte ?u8 @[json_null]
	last_byte  ?u8 @[json_null]
	checksum   string
}

fn main() {
	mut app := viltrum.new()
	app.get('/', empty)
	app.post('/user', empty)
	app.get('/user/:id', user)
	app.get('/serialization', serialization)
	app.post('/deserialization', deserialization)
	app.post('/upload', upload)
	app.listen('0.0.0.0:3000') or { panic(err) }
}

fn empty(mut c viltrum.Ctx) {
	c.no_content(200)
}

fn user(mut c viltrum.Ctx) {
	raw := c.param('id') or { '' }
	id := if raw.contains_u8(`%`) { urllib.path_unescape(raw) or { '' } } else { raw }
	if !all_in(id, `0`, `9`) {
		c.text(400, 'id: expected eight digits')
		return
	}
	c.json(200, User{id})
}

fn serialization(mut c viltrum.Ctx) {
	seed := c.query_param('seed') or { '' }
	if !all_in(seed, `a`, `z`) || c.query().contains_u8(`&`) {
		c.text(400, 'expected one parameter, seed, of eight lowercase letters')
		return
	}
	c.json(200, []Seed{len: 100, init: Seed{seed}})
}

fn deserialization(mut c viltrum.Ctx) {
	if !is_json(media_type(c)) {
		c.text(415, 'expected JSON')
		return
	}
	if c.query() != '' {
		c.text(400, 'expected no query parameters')
		return
	}
	body := c.body_json() or {
		c.text(400, 'the body is not JSON')
		return
	}
	checksum := sum_ids(body) or {
		c.text(400, 'expected 100 items with an integer id from 0 to 1000000')
		return
	}
	c.json(200, Sum{100, checksum})
}

fn upload(mut c viltrum.Ctx) {
	if media_type(c) != 'multipart/form-data' {
		c.text(415, 'expected multipart/form-data')
		return
	}
	file := c.form_file('file') or {
		c.text(400, 'expected a file named file')
		return
	}
	if file.filename == '' {
		c.text(400, 'no file was selected')
		return
	}
	checksum := sha256.sum(file.data).hex()
	if file.data.len == 0 {
		c.json(200, Upload{ checksum: checksum })
		return
	}
	c.json(200, Upload{
		first_byte: file.data[0]
		last_byte:  file.data[file.data.len - 1]
		checksum:   checksum
	})
}

// sum_ids adds up the ids of body's 100 items; none when they are not as the scenario asks.
fn sum_ids(body jsondoc.Value) ?i64 {
	items := body.get('items')?
	if items.kind() != .array || items.len() != 100 {
		return none
	}
	mut sum := i64(0)
	for i in 0 .. 100 {
		id := items.at(i).get('id')?
		if id.kind() !in [.int, .float] {
			return none
		}
		n := id.as_f64()
		if n < 0 || n > 1_000_000 || n != f64(i64(n)) {
			return none
		}
		sum += i64(n)
	}
	return sum
}

fn media_type(c &viltrum.Ctx) string {
	return (c.header('content-type') or { '' }).all_before(';').trim_space().to_lower()
}

fn is_json(media string) bool {
	return media in ['application/json', 'text/x-json', 'application/jsonrequest']
		|| media.ends_with('+json')
}

fn all_in(s string, first u8, last u8) bool {
	if s.len != 8 {
		return false
	}
	for b in s {
		if b < first || b > last {
			return false
		}
	}
	return true
}
