--TEST--
Reading a container limit releases the temporary value returned by a property hook
--SKIPIF--
<?php
if (PHP_VERSION_ID < 80400 || !extension_loaded('thrift_protocol')) {
    die('skip requires PHP 8.4 property hooks and thrift_protocol');
}
?>
--FILE--
<?php
class HookProtocol
{
    public $maxStringSize = 0;
    public WeakReference $reference;
    public mixed $maxContainerSize {
        get {
            $value = new stdClass();
            $this->reference = WeakReference::create($value);
            return $value;
        }
    }

    public function getTransport() { return $this; }
    public function read($size) { return chr(0); }
}

class EmptyPayload
{
    public static $tspec = [];
    public static $isValidate = false;
    public function __construct() {}
}

$protocol = new HookProtocol();
thrift_protocol_read_binary_after_message_begin($protocol, EmptyPayload::class, true);
var_dump($protocol->reference->get());
?>
--EXPECT--
NULL
