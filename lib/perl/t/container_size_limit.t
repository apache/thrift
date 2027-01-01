#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.
#
# Thrift::BinaryProtocol reads the element count of a list, set or map off the
# wire. These tests hold it to a maximum container size, and check that a
# container over it is refused before any element is read.
#

use strict;
use warnings;

use Test::More;
use Test::Exception;

use Thrift::BinaryProtocol;
use Thrift::MemoryBuffer;
use Thrift::Type;

my $LIMIT = 10;

# The header of each container, and the bytes of one element.
my %containers = (
    list => {
        header  => sub { pack('cN', Thrift::TType::BYTE, shift) },
        element => "\x01",
        type    => Thrift::TType::LIST,
        read    => sub { my ($t, $n); $_[0]->readListBegin(\$t, \$n); return $n },
    },
    set => {
        header  => sub { pack('cN', Thrift::TType::BYTE, shift) },
        element => "\x01",
        type    => Thrift::TType::SET,
        read    => sub { my ($t, $n); $_[0]->readSetBegin(\$t, \$n); return $n },
    },
    map => {
        header  => sub { pack('ccN', Thrift::TType::BYTE, Thrift::TType::BYTE, shift) },
        element => "\x01\x02",
        type    => Thrift::TType::MAP,
        read    => sub { my ($k, $v, $n); $_[0]->readMapBegin(\$k, \$v, \$n); return $n },
    },
);

# A protocol over one complete container of $size elements.
sub protocol_over {
    my ($container, $size, @args) = @_;
    my $trans = Thrift::MemoryBuffer->new();
    $trans->resetBuffer($container->{header}->($size) . $container->{element} x $size);
    return ($trans, Thrift::BinaryProtocol->new($trans, @args));
}

foreach my $name (sort keys %containers) {
    my $container = $containers{$name};

    my ($trans, $proto) = protocol_over($container, $LIMIT, undef, $LIMIT);
    is(eval { $container->{read}->($proto) }, $LIMIT, "a $name at the maximum is read");

    ($trans, $proto) = protocol_over($container, $LIMIT + 1, undef, $LIMIT);
    throws_ok { $container->{read}->($proto) } qr/larger than the maximum/,
        "a $name over the maximum is refused";
    is(ref $@ ? $@->{code} : undef, Thrift::TProtocolException::SIZE_LIMIT, 'with the SIZE_LIMIT code');
    is($trans->available(), length($container->{element}) * ($LIMIT + 1),
       'and none of its elements is read');

    ($trans, $proto) = protocol_over($container, $LIMIT + 1, undef, $LIMIT);
    throws_ok { $proto->skip($container->{type}) } qr/larger than the maximum/,
        "a $name over the maximum is refused when it is skipped";

    foreach my $off ([], [undef, undef], [undef, 0], [undef, -1]) {
        ($trans, $proto) = protocol_over($container, $LIMIT + 1, @{$off});
        my $label = @{$off} ? 'a maximum of ' . ($off->[1] // 'undef') : 'no maximum';
        is(eval { $container->{read}->($proto) }, $LIMIT + 1, "$label reads a $name of any size");
    }

    ($trans, $proto) = protocol_over($container, $LIMIT + 1);
    $proto = Thrift::BinaryProtocolFactory->new(undef, $LIMIT)->getProtocol($trans);
    throws_ok { $container->{read}->($proto) } qr/larger than the maximum/,
        "the factory passes its maximum to the protocol ($name)";

    ($trans, $proto) = protocol_over($container, 0, undef, $LIMIT);
    $trans->resetBuffer($container->{header}->(0xffffffff));
    throws_ok { $container->{read}->($proto) } qr/Negative size/, "a negative $name size is still refused as one";
}

{
    my $factory = Thrift::BinaryProtocolFactory->new(100);
    my $proto   = $factory->getProtocol(Thrift::MemoryBuffer->new());
    is($proto->{maxStringSize}, 100, 'the maximum string size keeps its place in the factory');
    ok(!$proto->{maxContainerSize}, 'and sets no maximum container size');
}

done_testing();
