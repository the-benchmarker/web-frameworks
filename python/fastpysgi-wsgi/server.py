import fastpysgi
from contract import from_environ_upload, HTTPStatus

def app(env, start_response):
    path, method = env.get('PATH_INFO', ''), env.get('REQUEST_METHOD', '')
    route, id = 'missing', None
    if method == 'GET':
        if path == '/': route = 'empty'
        elif path == '/serialization': route = 'serialize'
        elif path.startswith('/user/') and '/' not in path[6:]:
            route, id = 'user', path[6:]
    elif method == 'POST':
        route = {'/user': 'empty', '/deserialization': 'deserialize', '/upload': 'upload'}.get(path, 'missing')
    status, headers, body = from_environ_upload(route, id, env)
    start_response(f'{status} {HTTPStatus(status).phrase}', list(headers.items()))
    return [body]

if __name__ == '__main__':
    import argparse
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument('--host', default='0.0.0.0')
    parser.add_argument('--port', type=int, default=3000)
    parser.add_argument('--workers', type=int, default=1)
    args = parser.parse_args()
    fastpysgi.run(app, args.host, args.port, workers=args.workers)
