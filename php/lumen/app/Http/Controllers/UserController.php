<?php

namespace App\Http\Controllers;

use Laravel\Lumen\Routing\Controller;

class UserController extends Controller
{
    private function withDate($response)
    {
        return $response->header('Date', gmdate('D, d M Y H:i:s') . ' GMT');
    }

    public function show(string $id)
    {
        // Lumen matches routes against the raw, still-encoded path,
        // so the route parameter must be decoded before validation.
        $id = rawurldecode($id);

        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->withDate(response('', 400));
        }

        return $this->withDate(response()->json(['id' => $id]));
    }

    public function create()
    {
        return $this->withDate(response(''));
    }
}
