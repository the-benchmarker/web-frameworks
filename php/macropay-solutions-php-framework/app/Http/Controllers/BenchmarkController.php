<?php

namespace App\Http\Controllers;

use MacropaySolutions\Kernel\Http\JsonResponse;
use MacropaySolutions\Kernel\Http\Request;
use MacropaySolutions\Kernel\Http\Response;
use Symfony\Component\HttpFoundation\File\UploadedFile;

/**
 * the-benchmarker/web-frameworks v2 scenario
 * Date header is added by Symfony Response
 */
class BenchmarkController extends Controller
{
    public static function index(): Response
    {
        return new Response();
    }

    public static function createUser(): Response
    {
        return new Response();
    }

    public static function user(string $id): Response|JsonResponse
    {
        // the router decodes the path parameter before it reaches the controller
        if (1 !== \preg_match('/\A[0-9]{8}\z/', $id)) {
            return new Response('', 400);
        }

        return new JsonResponse(['id' => $id]);
    }

    public static function serialization(Request $request): Response|JsonResponse
    {
        $query = $request->query->all();
        $seed = $query['seed'] ?? null;

        // a repeated seed is left to the query bag; only a single seed parameter is accepted
        if (1 !== \count($query) || !\is_string($seed) || 1 !== \preg_match('/\A[a-z]{8}\z/', $seed)) {
            return new Response('', 400);
        }

        return new JsonResponse(\array_fill(0, 100, ['seed' => $seed]));
    }

    public static function deserialization(Request $request): Response|JsonResponse
    {
        if (!self::isJsonMediaType((string)$request->headers->get('Content-Type'))) {
            return new Response('', 415);
        }

        if ('' !== (string)$request->server->get('QUERY_STRING', '')) {
            return new Response('', 400);
        }

        try {
            // objects stay objects, so {} and [] can be told apart
            $data = \json_decode($request->getContent(), false, 512, \JSON_THROW_ON_ERROR);
        } catch (\JsonException) {
            return new Response('', 400);
        }

        $items = $data instanceof \stdClass ? ($data->items ?? null) : null;

        if (!\is_array($items) || 100 !== \count($items)) {
            return new Response('', 400);
        }

        $checksum = 0;

        foreach ($items as $item) {
            $id = $item instanceof \stdClass ? ($item->id ?? null) : null;

            if (!self::isValidId($id)) {
                return new Response('', 400);
            }

            $checksum += (int)$id;
        }

        return new JsonResponse(['count' => 100, 'checksum' => $checksum]);
    }

    public static function upload(Request $request): Response|JsonResponse
    {
        $boundary = self::multipartBoundary((string)$request->headers->get('Content-Type'));

        if (null === $boundary) {
            return new Response('', 415);
        }

        // PHP does not validate the boundary characters, so an RFC-invalid boundary is rejected here
        if ('' === $boundary) {
            return new Response('', 400);
        }

        $file = $request->file('file');

        if (!$file instanceof UploadedFile || !$file->isValid()) {
            return new Response('', 400);
        }

        $contents = $file->getContent();
        $size = \strlen($contents);

        return new JsonResponse([
            'first_byte' => 0 === $size ? null : \ord($contents[0]),
            'last_byte' => 0 === $size ? null : \ord($contents[$size - 1]),
            'checksum' => \hash('sha256', $contents),
        ]);
    }

    protected static function isJsonMediaType(string $contentType): bool
    {
        $mediaType = \strtolower(\trim(\explode(';', $contentType, 2)[0]));

        return 'application/json' === $mediaType
            || 'text/x-json' === $mediaType
            || 'application/jsonrequest' === $mediaType
            || 1 === \preg_match('~\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z~', $mediaType);
    }

    protected static function isValidId(mixed $id): bool
    {
        if (\is_int($id)) {
            return 0 <= $id && $id <= 1000000;
        }

        // 2.0 and 2e0 are integral numbers too
        return \is_float($id) && 0.0 <= $id && $id <= 1000000.0 && \floor($id) === $id;
    }

    /**
     * Null for another media type, '' for a missing or invalid boundary.
     */
    protected static function multipartBoundary(string $contentType): ?string
    {
        $parameters = \explode(';', $contentType);

        if ('multipart/form-data' !== \strtolower(\trim($parameters[0]))) {
            return null;
        }

        foreach (\array_slice($parameters, 1) as $parameter) {
            $pair = \explode('=', $parameter, 2);

            if (2 === \count($pair) && 'boundary' === \strtolower(\trim($pair[0]))) {
                $boundary = \trim($pair[1]);
                if (\strlen($boundary) >= 2 && $boundary[0] === '"' && \str_ends_with($boundary, '"')) {
                    $boundary = \substr($boundary, 1, -1);
                }

                // RFC 2046 section 5.1.1: 1-70 bchars, no leading/trailing space.
                return 1 === \preg_match(
                    "/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/",
                    $boundary
                ) ? $boundary : '';
            }
        }

        return '';
    }
}
