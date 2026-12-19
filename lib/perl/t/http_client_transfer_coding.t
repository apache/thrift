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

#
# Thrift::HttpClient::flush() asks for no transfer coding and reads a response
# whose Transfer-Encoding is other than chunked not at all, so that
# maxResponseSize bounds every response it reads.
#

use strict;
use warnings;

use Config;
use IO::Socket::INET;
use POSIX ();
use Test::More;
use Time::HiRes ();

BEGIN {
    eval { require LWP::UserAgent; require IO::String; 1 }
        or plan skip_all => 'LWP::UserAgent and IO::String are required';
    plan skip_all => 'fork() is required' unless $Config{d_fork};
}

use Thrift::HttpClient;
use Thrift::Transport;

plan tests => 16;

# An HTTP/1.1 peer that answers each request according to its path.
my $listener = IO::Socket::INET->new(LocalAddr => '127.0.0.1', LocalPort => 0, Listen => 5, ReuseAddr => 1)
    or die "listen: $!";
my $pid = fork();
die "fork: $!" unless defined $pid;
if ($pid == 0) {
    local $SIG{PIPE} = 'IGNORE';
    while (my $peer = $listener->accept()) {
        my ($path, $length, $te) = ('', 0, 'none');
        while (defined(my $line = <$peer>)) {
            $path = $1 if $line =~ m{^POST (\S+) };
            $length = $1 if $line =~ /^Content-Length: (\d+)/i;
            $te = $1 if $line =~ /^TE: *(.*?)\r?\n$/i;
            last if $line =~ /^\r?\n$/;
        }
        read($peer, my $body, $length) if $length;
        serve($peer, $path, $te);
        close($peer);
    }
    POSIX::_exit(0);
}
my $base = 'http://127.0.0.1:' . $listener->sockport;

sub send_all {
    my ($peer, $data) = @_;
    while (length $data) {
        my $n = syswrite($peer, $data);
        return 0 unless $n;
        substr($data, 0, $n, '');
    }
    return 1;
}

sub chunk { return sprintf("%x\r\n", length $_[0]) . $_[0] . "\r\n" }

sub serve {
    my ($peer, $path, $te) = @_;
    my $head = "HTTP/1.1 200 OK\r\nContent-Type: application/x-thrift\r\nConnection: close\r\n";
    if ($path eq '/te') {
        send_all($peer, $head . 'Content-Length: ' . length($te) . "\r\n\r\n" . $te);
    }
    elsif ($path =~ m{^/chunked/(\d+)$}) {
        my $size = $1;
        my $out = $head . "Transfer-Encoding: chunked\r\n\r\n";
        while ($size > 0) {
            my $n = $size < 1000 ? $size : 1000;
            $out .= chunk('x' x $n);
            $size -= $n;
        }
        send_all($peer, $out . "0\r\n\r\n");
    }
    elsif ($path eq '/chunked-padded') {
        # The value has white space around it, which Net::HTTP trims.
        send_all($peer, $head . "Transfer-Encoding: \tchunked \r\n\r\n" . chunk('reply') . "0\r\n\r\n");
    }
    elsif ($path eq '/gzip') {
        require IO::Compress::Gzip;
        IO::Compress::Gzip::gzip(\'reply', \my $gz) or die 'gzip failed';
        send_all($peer, $head . "Transfer-Encoding: gzip, chunked\r\n\r\n" . chunk($gz) . "0\r\n\r\n");
    }
    elsif ($path eq '/gzip/endless') {
        # The raw chunks of a gzip transfer coding, which arrive without end.
        send_all($peer, $head . "Transfer-Encoding: gzip, chunked\r\n\r\n") or return;
        while (send_all($peer, chunk('x' x 1024))) {
            select(undef, undef, undef, 0.001);
        }
    }
    elsif ($path eq '/deflate/endless') {
        # A zlib header, then empty stored blocks without end: each chunk
        # inflates to no bytes.
        send_all($peer, $head . "Transfer-Encoding: deflate, chunked\r\n\r\n" . chunk("\x78\x9c")) or return;
        while (send_all($peer, chunk("\x00\x00\x00\xff\xff" x 200))) {
            select(undef, undef, undef, 0.001);
        }
    }
}

# Stop the peer however the test ends, so that a failure that dies does not
# leave it holding the output of prove open.
END {
    local $?;
    if ($pid) {
        kill 'KILL', $pid;
        waitpid($pid, 0);
    }
}

sub flush_error {
    my ($client) = @_;
    $client->setTimeout(15000);
    $client->setMaxResponseSize(1024);
    $client->write('request');
    my $error;
    my $start = Time::HiRes::time();
    eval {
        local $SIG{ALRM} = sub { die "no answer after 5 seconds\n" };
        alarm 5;
        $client->flush();
        alarm 0;
        1;
    } or do {
        alarm 0;
        $error = $@;
    };
    # LWP catches a die inside its read, the alarm's too, and returns the
    # response, so the time taken tells whether the read ended by itself.
    return wantarray ? ($error, Time::HiRes::time() - $start) : $error;
}

sub message { my ($e) = @_; return ref($e) ? $e->{message} : ($e // 'flush returned') }

# The request asks for no transfer coding.
{
    my $client = Thrift::HttpClient->new("$base/te");
    my $error = flush_error($client);
    ok(!defined($error), 'a response without a transfer coding is accepted') or diag(message($error));
    is(eval { $client->read(100) }, 'none', 'the request carries no TE header');
}

# Chunked responses are read and limited as before.
{
    my $client = Thrift::HttpClient->new("$base/chunked/1000");
    my $error = flush_error($client);
    ok(!defined($error), 'a chunked response within the maximum is accepted') or diag(message($error));
    is(eval { $client->read(2000) }, 'x' x 1000, 'the whole chunked body is returned');

    $client = Thrift::HttpClient->new("$base/chunked/65536");
    $error = flush_error($client);
    is(ref($error) && $error->{code}, Thrift::TTransportException::SIZE_LIMIT,
        'a chunked response over the maximum is refused with SIZE_LIMIT') or diag(message($error));

    $client = Thrift::HttpClient->new("$base/chunked-padded");
    $error = flush_error($client);
    ok(!defined($error), 'a chunked response with white space around the value is accepted') or diag(message($error));
    is(eval { $client->read(100) }, 'reply', 'its body is returned');
}

# A response in a transfer coding other than chunked is refused before its body
# is read: a gzip one, which Net::HTTP would hold whole until its last chunk,
# and a deflate one, whose chunks may inflate to nothing.
for my $case (['gzip/endless', 'an endless gzip transfer coding'],
              ['deflate/endless', 'an endless deflate transfer coding'],
              ['gzip', 'a short gzip transfer coding']) {
    my ($path, $name) = @$case;
    my $client = Thrift::HttpClient->new("$base/$path");
    my ($error, $took) = flush_error($client);
    ok($took < 3, "a response in $name ends at once") or diag(sprintf('flush took %.1f s', $took))
        if $path =~ /endless/;
    ok(ref($error) && $error->isa('Thrift::TTransportException'), "a response in $name is refused")
        or diag(message($error));
    like(message($error), qr/Transfer-Encoding/, "the message for $name names the Transfer-Encoding");
    next if $path ne 'gzip';
    my $kept = eval { $client->read(100) };
    ok(!defined($kept) || length($kept) == 0, 'none of the refused response is handed on');
}
