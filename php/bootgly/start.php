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
   yield $Router->route('/upload', function (Request $Request, Response $Response) use ($media) {
      // ? Media type first, before the body is parsed
      if ($media($Request->Header->get('Content-Type')) !== 'multipart/form-data') {
         return $Response(code: 415);
      }
      if ($Request->query !== '') {
         return $Response(code: 400);
      }

      $File = $Request->files['file'] ?? null;
      // ? Exactly one `file` part, and it must be an uploaded file (a text field cannot stand in)
      if (
         isset($Request->fields['file'])
         || ! is_array($File)
         || ! is_string($File['tmp_name'] ?? null)
         || ($File['error'] ?? 1) !== 0
      ) {
         return $Response(code: 400);
      }

      $contents = (string) file_get_contents($File['tmp_name']);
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
