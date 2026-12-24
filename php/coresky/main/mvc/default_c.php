<?php

require_once dirname(__DIR__, 2) . '/Contract.php';

class default_c extends Controller
{
    use HOOK_D;

    function head_y($action) {}
    function tail_y() {}

    function empty_a() { \Contract::emit('empty'); }
    function a_user() { \Contract::emit('empty'); }
    function a_id($id) { \Contract::emit('user', rawurldecode($id)); }
    function a_serialization() { \Contract::emit('serialize'); }
    function a_deserialization() { \Contract::emit('deserialize'); }
    function a_upload() { \Contract::emit('upload'); }
}
