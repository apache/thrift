--TEST--
A list, set or map with more elements than the protocol's maximum container size is refused
--SKIPIF--
<?php
if (!extension_loaded('thrift_protocol')) {
    echo "skip thrift_protocol extension not loaded";
}
if (!is_file(__DIR__ . '/../../../../lib/Type/TType.php')) {
    echo "skip Thrift PHP library not found";
}
?>
--FILE--
<?php
use Thrift\Protocol\TBinaryProtocolAccelerated;
use Thrift\Transport\TMemoryBuffer;
use Thrift\Type\TType;

// \Thrift\<Subns>\<Class> lives in lib/php/lib/<Subns>/<Class>.php
spl_autoload_register(function ($class) {
    $prefix = 'Thrift\\';
    if (strpos($class, $prefix) === 0) {
        $file = __DIR__ . '/../../../../lib/'
              . str_replace('\\', '/', substr($class, strlen($prefix))) . '.php';
        if (is_file($file)) {
            require $file;
        }
    }
});

class Payload
{
    public static $tspec = [
        1 => ['var' => 'l', 'type' => TType::LST, 'etype' => TType::BYTE, 'elem' => ['type' => TType::BYTE]],
        2 => ['var' => 's', 'type' => TType::SET, 'etype' => TType::BYTE, 'elem' => ['type' => TType::BYTE]],
        3 => ['var' => 'm', 'type' => TType::MAP, 'ktype' => TType::BYTE, 'vtype' => TType::BYTE,
              'key' => ['type' => TType::BYTE], 'val' => ['type' => TType::BYTE]],
    ];
    public static $isValidate = false;
    public $l = null;
    public $s = null;
    public $m = null;

    public function __construct()
    {
    }
}

// A struct of one container field: type, id, element types, size, elements, stop.
function struct_bytes($type, $field_id, $size)
{
    $bytes = pack('Cn', $type, $field_id)
           . ($type === TType::MAP ? pack('CC', TType::BYTE, TType::BYTE) : pack('C', TType::BYTE))
           . pack('N', $size);
    for ($i = 0; $i < $size; $i++) {
        $bytes .= $type === TType::MAP ? pack('CC', $i, $i) : pack('C', $i);
    }

    return $bytes . pack('C', TType::STOP);
}

// The extension is reachable with any object that hands out a transport; one
// without a maximum reads whatever the wire declares.
class PlainProtocol
{
    private $trans;

    public function __construct($trans)
    {
        $this->trans = $trans;
    }

    public function getTransport()
    {
        return $this->trans;
    }
}

#[\AllowDynamicProperties]
class DynamicProtocol extends PlainProtocol
{
}

class LegacyProtocol extends PlainProtocol
{
    public $maxStringSize = 0;

    public function __get($name)
    {
        throw new LogicException("Unknown property: $name");
    }
}

function report($label, $protocol, $trans)
{
    try {
        $result = thrift_protocol_read_binary_after_message_begin($protocol, 'Payload', true);
        printf("%s: %d elements\n", $label, count($result->l ?? $result->s ?? $result->m ?? []));
    } catch (Throwable $e) {
        printf("%s: %s code %d, %d bytes left\n",
            $label, get_class($e), $e->getCode(), $trans->available());
    }
}

foreach (['list' => [TType::LST, 1], 'set' => [TType::SET, 2], 'map' => [TType::MAP, 3]] as $name => [$type, $id]) {
    foreach (['at the maximum' => [10, 10, $id], 'over the maximum' => [10, 11, $id],
              'skipped, over the maximum' => [10, 11, 99], 'no maximum' => [0, 11, $id]] as $label => [$max, $size, $field]) {
        $trans = new TMemoryBuffer(struct_bytes($type, $field, $size));
        report("$name, $label", new TBinaryProtocolAccelerated($trans, false, true, 0, $max), $trans);
    }
    $trans = new TMemoryBuffer(struct_bytes($type, $id, 11));
    report("$name, protocol without a maximum", new PlainProtocol($trans), $trans);
}
$trans = new TMemoryBuffer(struct_bytes(TType::LST, 1, 11));
report("legacy protocol", new LegacyProtocol($trans), $trans);

$trans = new TMemoryBuffer(struct_bytes(TType::LST, 1, 11));
$protocol = new DynamicProtocol($trans);
$protocol->maxContainerSize = 10;
report("dynamic limit", $protocol, $trans);
?>
--EXPECT--
list, at the maximum: 10 elements
list, over the maximum: Thrift\Exception\TProtocolException code 3, 12 bytes left
list, skipped, over the maximum: Thrift\Exception\TProtocolException code 3, 12 bytes left
list, no maximum: 11 elements
list, protocol without a maximum: 11 elements
set, at the maximum: 10 elements
set, over the maximum: Thrift\Exception\TProtocolException code 3, 12 bytes left
set, skipped, over the maximum: Thrift\Exception\TProtocolException code 3, 12 bytes left
set, no maximum: 11 elements
set, protocol without a maximum: 11 elements
map, at the maximum: 10 elements
map, over the maximum: Thrift\Exception\TProtocolException code 3, 23 bytes left
map, skipped, over the maximum: Thrift\Exception\TProtocolException code 3, 23 bytes left
map, no maximum: 11 elements
map, protocol without a maximum: 11 elements
legacy protocol: 11 elements
dynamic limit: Thrift\Exception\TProtocolException code 3, 12 bytes left
