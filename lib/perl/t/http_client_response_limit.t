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
# Thrift::HttpClient::flush() keeps at most maxResponseSize bytes of an HTTP
# response, and fails with SIZE_LIMIT when the response is larger.
#

use strict;
use warnings;

use Config;
use IO::Socket::INET;
use POSIX ();
use Test::More;

BEGIN {
    eval { require LWP::UserAgent; require IO::String; 1 }
        or plan skip_all => 'LWP::UserAgent and IO::String are required';
    plan skip_all => 'fork() is required' unless $Config{d_fork};
}

use Thrift::HttpClient;
use Thrift::Transport;

plan tests => 12;

# An HTTP peer that answers each request with the status and a body of as many
# bytes as the request path names: /<size> or /<status>/<size>.
my $listener = IO::Socket::INET->new(LocalAddr => '127.0.0.1', LocalPort => 0, Listen => 5, ReuseAddr => 1)
    or die "listen: $!";
my $pid = fork();
die "fork: $!" unless defined $pid;
if ($pid == 0) {
    local $SIG{PIPE} = 'IGNORE';
    while (my $peer = $listener->accept()) {
        my ($status, $size, $length) = (200, 0, 0);
        while (defined(my $line = <$peer>)) {
            ($status, $size) = ($1 // 200, $2) if $line =~ m{^POST /(?:(\d+)/)?(\d+) };
            $length = $1 if $line =~ /^Content-Length: (\d+)/i;
            last if $line =~ /^\r?\n$/;
        }
        read($peer, my $body, $length) if $length;
        print $peer "HTTP/1.0 $status Status\r\nContent-Type: application/x-thrift\r\nContent-Length: $size\r\n\r\n";
        print $peer 'x' x $size;
        close($peer);
    }
    POSIX::_exit(0);
}
my $base = 'http://127.0.0.1:' . $listener->sockport;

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
    $client->write('request');
    my $error;
    eval {
        local $SIG{ALRM} = sub { die "no answer after 20 seconds\n" };
        alarm 20;
        $client->flush();
        alarm 0;
        1;
    } or do {
        alarm 0;
        $error = $@;
    };
    return $error;
}

is(Thrift::HttpClient::DEFAULT_MAX_RESPONSE_SIZE, 16384000, 'the default maximum is 16384000 bytes');

# A response over the configured maximum is refused.
{
    my $limit = 1024;
    my $client = Thrift::HttpClient->new("$base/" . (64 * $limit));
    $client->setMaxResponseSize($limit);

    my $error = flush_error($client);
    ok(ref($error) && $error->isa('Thrift::TTransportException'), 'a response over the maximum is refused')
        or diag($error // 'flush returned');
    is(ref($error) && $error->{code}, Thrift::TTransportException::SIZE_LIMIT,
        'the exception carries the SIZE_LIMIT code');
    my $kept = eval { $client->read(64 * $limit) };
    ok(!defined($kept) || length($kept) == 0, 'none of the refused response is handed on');
}

# The maximum covers a response that reports a failure, too.
{
    my $limit = 1024;
    my $client = Thrift::HttpClient->new("$base/500/" . (64 * $limit));
    $client->setMaxResponseSize($limit);

    my $error = flush_error($client);
    is(ref($error) && $error->{code}, Thrift::TTransportException::SIZE_LIMIT,
        'a failure response over the maximum is refused');
}

# A response exactly at the maximum is read in full.
{
    my $limit = 1024;
    my $client = Thrift::HttpClient->new("$base/$limit");
    $client->setMaxResponseSize($limit);

    my $error = flush_error($client);
    ok(!defined($error), 'a response exactly at the maximum is accepted')
        or diag(ref($error) ? $error->{message} : $error);
    my $body = eval { $client->read($limit) };
    is($body, 'x' x $limit, 'the whole body is returned');
}

# The default maximum is in force when none is set.
{
    my $size = Thrift::HttpClient::DEFAULT_MAX_RESPONSE_SIZE + 1;
    my $client = Thrift::HttpClient->new("$base/$size");

    my $error = flush_error($client);
    is(ref($error) && $error->{code}, Thrift::TTransportException::SIZE_LIMIT,
        'a response over the default maximum is refused');
}

# 0 and undef remove the limit. 0 is stored as undef, which LWP reads as no
# limit; LWP would read 0 itself as a limit of zero bytes.
for my $none (undef, 0) {
    my $name = defined($none) ? '0' : 'undef';
    my $size = Thrift::HttpClient::DEFAULT_MAX_RESPONSE_SIZE + 1;
    my $client = Thrift::HttpClient->new("$base/$size");
    $client->setMaxResponseSize($none);

    my $error = flush_error($client);
    ok(!defined($error), "a response over the default maximum is accepted with $name")
        or diag(ref($error) ? $error->{message} : $error);
    my $body = eval { $client->read($size) };
    is(defined($body) ? length($body) : undef, $size, "the whole body is returned with $name");
}
