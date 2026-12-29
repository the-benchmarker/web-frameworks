<?php

use App\Application;
use Cubex\Cubex;
use Cubex\Workerman\CubexWorker;
use Symfony\Component\HttpFoundation\Response;

$loader = require_once(dirname(__DIR__) . '/vendor/autoload.php');

// Workerman does not add a Date header itself, but the benchmark contract requires
// one current Date header on every response.
class BenchmarkWorker extends CubexWorker
{
  public function onMessage(\Workerman\Connection\ConnectionInterface $connection, \Workerman\Protocols\Http\Request $request)
  {
    $GLOBALS['benchmark_query_string'] = parse_url($request->uri(), PHP_URL_QUERY) ?? '';
    parent::onMessage($connection, $request);
  }

  protected function _generateResponse(Response $response)
  {
    $response->headers->set('Date', gmdate('D, d M Y H:i:s') . ' GMT');
    return parent::_generateResponse($response);
  }
}

$worker = BenchmarkWorker::create(
  __DIR__,
  $loader,
  function (Cubex $cubex) { return new Application($cubex); },
  'http://0.0.0.0:3000',
);

$worker->setCount(shell_exec('nproc') ? shell_exec('nproc') : 32);

\Workerman\Worker::$pidFile = 'cubex.pid';
\Workerman\Worker::$logFile = '/dev/null';

\Workerman\Worker::runAll();