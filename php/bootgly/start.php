<?php

require __DIR__ . '/vendor/autoload.php';

use Bootgly\API\Endpoints\Server\Modes;
use Bootgly\WPI\Nodes\HTTP_Server_CLI;
use Bootgly\WPI\Nodes\HTTP_Server_CLI\Configs;
use Bootgly\WPI\Nodes\HTTP_Server_CLI\Events;
use Bootgly\WPI\Nodes\HTTP_Server_CLI\Request;
use Bootgly\WPI\Nodes\HTTP_Server_CLI\Response;
use Bootgly\WPI\Nodes\HTTP_Server_CLI\Router;

// # Media types accepted by POST /deserialization
const JSON_TYPES = ['application/json', 'text/x-json', 'application/jsonrequest'];

/**
 * The lowercased media type of a Content-Type value, without its parameters.
 */
$media = static function (null|string $type): string {
   return strtolower(trim(explode(';', (string) $type, 2)[0]));
};

/**
 * The single selected file part named "file" of a multipart body, null when the
 * body is malformed, a text field supplies "file", or more than one file part is
 * selected. Parts with filename="" are unselected inputs and are ignored.
 */
$singleFilePart = static function (string $body, string $boundary): ?array {
   $delimiter = "\r\n--" . $boundary;
   // The first delimiter opens the body, so it has no leading CRLF
   $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
   $file = null;

   while ($position !== false) {
      $position += strlen($delimiter);
      if (substr($body, $position, 2) === '--') {
         return $file;
      }
      if (substr($body, $position, 2) !== "\r\n") {
         return null;
      }
      $headersEnd = strpos($body, "\r\n\r\n", $position);
      $next = strpos($body, $delimiter, $position);
      if ($headersEnd === false || $next === false || $next < $headersEnd) {
         return null;
      }
      $headers = substr($body, $position + 2, $headersEnd - $position - 2);
      if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
         return null;
      }
      // Other form fields are irrelevant, only parts named "file" are examined
      if (preg_match('/\bname="file"/i', $headers)) {
         if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
            return null; // a text field cannot supply the file
         }
         if ($match[1] !== '') {
            if ($file !== null) {
               return null; // a repeated selected file part
            }
            $file = [
               'filename' => $match[1],
               'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
            ];
         }
      }
      $position = $next;
   }

   return null; // missing or malformed closing delimiter
};

$Router = static function (Request $Request, Response $Response, Router $Router) use ($media): Generator {
   // # Static route
   yield $Router->route('/', function (Request $Request, Response $Response) {
      return $Response(code: 200);
   }, GET);

   // # Method dispatch
   yield $Router->route('/user', function (Request $Request, Response $Response) {
      return $Response(code: 200);
   }, POST);

   // # Dynamic route: eight ASCII digits, percent-decoded, kept as a string
   yield $Router->route('/user/:id', function (Request $Request, Response $Response) {
      $id = rawurldecode((string) $this->Params->id);

      if (preg_match('/^[0-9]{8}\z/', $id) !== 1) {
         return $Response(code: 400);
      }

      return $Response->JSON->send(json_encode(['id' => $id]));
   }, GET);

   // # JSON serialization: exactly one `seed` of eight lowercase letters
   yield $Router->route('/serialization', function (Request $Request, Response $Response) {
      // ? Read the raw query: repeated or encoded names must not collapse into one value
      $pairs = explode('&', $Request->query);
      $pair = explode('=', $pairs[0], 2);
      if (
         count($pairs) !== 1
         || count($pair) !== 2
         || rawurldecode($pair[0]) !== 'seed'
         || preg_match('/^[a-z]{8}\z/', $seed = rawurldecode($pair[1])) !== 1
      ) {
         return $Response(code: 400);
      }

      return $Response->JSON->send(json_encode(array_fill(0, 100, ['seed' => $seed])));
   }, GET);

   // # JSON deserialization: count and sum 100 integral IDs
   yield $Router->route('/deserialization', function (Request $Request, Response $Response) use ($media) {
      $type = $media($Request->Header->get('Content-Type'));
      // ? Media type first, before the body is parsed
      if (in_array($type, JSON_TYPES, true) === false && str_ends_with($type, '+json') === false) {
         return $Response(code: 415);
      }
      if ($Request->query !== '' || str_contains($Request->URI, '?')) {
         return $Response(code: 400);
      }

      try {
         $Body = json_decode($Request->input, false, 512, JSON_THROW_ON_ERROR);
      }
      catch (JsonException) {
         return $Response(code: 400);
      }
      if (! $Body instanceof stdClass || ! is_array($Body->items ?? null) || count($Body->items) !== 100) {
         return $Response(code: 400);
      }

      $checksum = 0;
      foreach ($Body->items as $Item) {
         $id = $Item instanceof stdClass ? ($Item->id ?? null) : null;
         if (is_float($id) && $id === floor($id)) {
            $id = (int) $id;
         }
         if (! is_int($id) || $id < 0 || $id > 1_000_000) {
            return $Response(code: 400);
         }
         $checksum += $id;
      }

      return $Response->JSON->send(json_encode(['count' => 100, 'checksum' => $checksum]));
   }, POST);

   // # Multipart upload: exactly one uploaded `file` part
   yield $Router->route('/upload', function (Request $Request, Response $Response) use ($media, $singleFilePart) {
      $contentType = (string) $Request->Header->get('Content-Type');
      // ? Media type first, before the body is parsed
      if ($media($contentType) !== 'multipart/form-data') {
         return $Response(code: 415);
      }
      if ($Request->query !== '') {
         return $Response(code: 400);
      }

      $boundary = null;
      foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
         $pair = explode('=', $parameter, 2);
         if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
            $boundary = trim($pair[1]);
            if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
               $boundary = substr($boundary, 1, -1);
            }
            break;
         }
      }
      // ? RFC 2046 section 5.1.1: 1-70 bchars, no trailing space
      if ($boundary === null || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
         return $Response(code: 400);
      }

      // ? The server does not parse multipart bodies, so the raw body is checked directly
      $File = $singleFilePart((string) $Request->input, $boundary);
      // ? Exactly one `file` part, and it must be an uploaded file (a text field cannot stand in)
      if ($File === null) {
         return $Response(code: 400);
      }

      $contents = $File['contents'];
      $size = strlen($contents);

      return $Response->JSON->send(json_encode([
         'first_byte' => $size > 0 ? ord($contents[0]) : null,
         'last_byte' => $size > 0 ? ord($contents[$size - 1]) : null,
         'checksum' => hash('sha256', $contents),
      ]));
   }, POST);

   yield $Router->route('/*', function (Request $Request, Response $Response) {
      return $Response(code: 404);
   });
};

$Server = new HTTP_Server_CLI(Modes::Foreground);
$Server
   ->configure(new Configs(
      host: '0.0.0.0',
      port: 3000,
      workers: max(1, (int) shell_exec('nproc')),
      user: 'www-data',
      group: 'www-data',
   ))
   ->on(Events::RequestReceived, $Router)
   ->start();
