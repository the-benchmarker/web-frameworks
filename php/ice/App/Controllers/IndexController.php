<?php

namespace App\Controllers;

require_once dirname(__DIR__, 2) . '/Contract.php';

class IndexController extends \Ice\Mvc\Controller
{
    public function indexAction() { \Contract::emit('empty'); }
    public function getUserAction($id) { \Contract::emit('user', rawurldecode($id)); }
    public function postUserAction() { \Contract::emit('empty'); }
    public function getSerializationAction() { \Contract::emit('serialize'); }
    public function postDeserializationAction() { \Contract::emit('deserialize'); }
    public function postUploadAction() { \Contract::emit('upload'); }
}
