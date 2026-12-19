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

use 5.10.0;
use strict;
use warnings;

use HTTP::Request;
use IO::String;
use LWP::UserAgent;
use Thrift;
use Thrift::Exception;
use Thrift::Transport;

package Thrift::HttpClient;
use base('Thrift::Transport');
use version 0.77; our $VERSION = version->declare("$Thrift::VERSION");

# The largest HTTP response body flush() keeps unless setMaxResponseSize() says
# otherwise, the same as Thrift::FramedTransport::DEFAULT_MAX_FRAME_SIZE.
use constant DEFAULT_MAX_RESPONSE_SIZE => 16384000;

sub new
{
    my $classname = shift;
    my $url       = shift || 'http://localhost:9090';

    my $out = IO::String->new;
    binmode($out);

    my $self = {
        url          => $url,
        out          => $out,
        timeout      => 100,
        handle       => undef,
        headers      => {},
        maxResponseSize => DEFAULT_MAX_RESPONSE_SIZE,
    };

    return bless($self,$classname);
}

sub setTimeout
{
    my $self    = shift;
    my $timeout = shift;

    $self->{timeout} = $timeout;
}

#
# Sets the largest HTTP response body, in bytes, that flush() accepts.
# 0 or undef removes the limit, as 0 does for Thrift::BinaryProtocol. 0 is
# stored as undef because LWP::UserAgent::max_size() reads 0 as a limit of
# zero bytes and undef as no limit.
#
sub setMaxResponseSize
{
    my $self = shift;
    my $size = shift;

    $self->{maxResponseSize} = $size ? $size : undef;
}

sub setRecvTimeout
{
    warn 'setRecvTimeout is deprecated - use setTimeout instead';
    # note: recvTimeout was never used so we do not need to do anything here
}

sub setSendTimeout
{
    my $self    = shift;
    my $timeout = shift;

    warn 'setSendTimeout is deprecated - use setTimeout instead';

    $self->setTimeout($timeout);
}

sub setHeader
{
    my $self = shift;
    my ($name, $value) = @_;

    $self->{headers}->{$name} = $value;
}

#
# Tests whether this is open
#
# @return bool true if the socket is open
#
sub isOpen
{
    return 1;
}

sub open {}

#
# Cleans up the buffer.
#
sub close
{
    my $self = shift;
    if (defined($self->{io})) {
        close($self->{io});
        $self->{io} = undef;
    }
}

#
# Guarantees that the full amount of data is read.
#
# @return string The data, of exact length
# @throws TTransportException if cannot read data
#
sub readAll
{
    my $self = shift;
    my $len  = shift;

    my $buf = $self->read($len);

    if (!defined($buf)) {
        die Thrift::TTransportException->new("TSocket: Could not read $len bytes from input buffer",
                                          Thrift::TTransportException::END_OF_FILE);
    }
    return $buf;
}

#
# Read and return string
#
sub read
{
    my $self = shift;
    my $len  = shift;

    my $buf;

    my $in = $self->{in};

    if (!defined($in)) {
        die Thrift::TTransportException->new('Response buffer is empty, no request.',
                                          Thrift::TTransportException::END_OF_FILE);
    }
    eval {
        my $ret = sysread($in, $buf, $len);
        if (! defined($ret)) {
            die Thrift::TTransportException->new('No more data available.',
                                            Thrift::TTransportException::TIMED_OUT);
        }
    };
    if($@){
        die Thrift::TTransportException->new("$@", Thrift::TTransportException::UNKNOWN);
    }

    return $buf;
}

#
# Write string
#
sub write
{
    my $self = shift;
    my $buf  = shift;
    $self->{out}->print($buf);
}

#
# Flush output (do the actual HTTP/HTTPS request)
#
sub flush
{
    my $self = shift;

    my $ua = LWP::UserAgent->new(
        'timeout' => ($self->{timeout} / 1000),
        'agent'   => 'Perl/THttpClient'
     );
    $ua->default_header('Accept' => 'application/x-thrift');
    $ua->default_header('Content-Type' => 'application/x-thrift');
    $ua->cookie_jar({}); # hash to remember cookies between redirects

    my $out = $self->{out};
    $out->setpos(0); # rewind
    my $buf = join('', <$out>);

    my $request = HTTP::Request->new(POST => $self->{url}, undef, $buf);
    map { $request->header($_ => $self->{headers}->{$_}) } keys %{$self->{headers}};

    # reset write buffer
    $out = IO::String->new;
    binmode($out);
    $self->{out} = $out;
    $self->{in} = undef;

    # LWP stops reading once it holds more than the maximum, whatever the
    # status of the response, and says so in the Client-Aborted header.
    my $max = $self->{maxResponseSize};
    $ua->max_size($max);

    # Net::HTTP decodes a gzip or deflate transfer coding before LWP counts
    # the maximum: it holds the raw chunks of a gzip body until the last one,
    # and LWP::Protocol::http reads the next chunk again when one decodes to
    # nothing, without returning to the loop that counts max_size. So no
    # transfer coding is asked for, and a response in one other than chunked
    # is not read. LWP moves Transfer-Encoding to Client-Transfer-Encoding
    # before the response_header handlers run, and reads the body after them.
    $ua->send_te(0);
    my $refused;
    $ua->add_handler(response_header => sub {
        my ($response) = @_;
        my @values = $response->header('Client-Transfer-Encoding');
        # trimmed as Net::HTTP trims each value
        my @codings = map { my $v = lc; $v =~ s/^\s+|\s+$//g; split(/\s*,\s*/, $v) } @values;
        if (grep { $_ ne 'chunked' } @codings) {
            ($refused = join(', ', @values)) =~ s/[^\x20-\x7e]/?/g;
            $refused = substr($refused, 0, 100);
            die "Transfer-Encoding '$refused' is not read\n";
        }
        return;
    });

    my $response = $ua->request($request);
    if (defined $refused) {
        die Thrift::TTransportException->new(
            "HTTP response with Transfer-Encoding '$refused' refused; only chunked is read",
            Thrift::TTransportException::UNKNOWN);
    }
    if (grep { $_ eq 'max_size' } $response->header('Client-Aborted')) {
        die Thrift::TTransportException->new(
            "HTTP response larger than the maximum ($max)",
            Thrift::TTransportException::SIZE_LIMIT);
    }
    my $content = $response->content;

    my $in = IO::String->new(\$content);
    binmode($in);
    $self->{in} = $in;
    $in->setpos(0); # rewind
}

1;
