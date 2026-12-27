<?php

namespace App\Http\Controllers;

use Laravel\Lumen\Routing\Controller;

class UserController extends Controller
{
    public function show(string $id)
    {
        // Lumen matches routes against the raw, still-encoded path,
        // so the route parameter must be decoded before validation.
        $id = rawurldecode($id);

        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return response('', 400);
        }

        return response()->json(['id' => $id]);
    }

    public function create()
    {
        return '';
    }
}
