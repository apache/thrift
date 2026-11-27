// Licensed to the Apache Software Foundation(ASF) under one
// or more contributor license agreements.See the NOTICE file
// distributed with this work for additional information
// regarding copyright ownership.The ASF licenses this file
// to you under the Apache License, Version 2.0 (the
// "License"); you may not use this file except in compliance
// with the License. You may obtain a copy of the License at
// 
//     http://www.apache.org/licenses/LICENSE-2.0
// 
// Unless required by applicable law or agreed to in writing,
// software distributed under the License is distributed on an
// "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
// KIND, either express or implied. See the License for the
// specific language governing permissions and limitations
// under the License.

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Net.Http;
using System.Net.Http.Headers;
using System.Security.Cryptography.X509Certificates;
using System.Threading;
using System.Threading.Tasks;

#pragma warning disable IDE0079  // unneeded suppression -> all except net8
#pragma warning disable IDE0301  // simplify collection init -> net8 only
#pragma warning disable IDE0305  // simplify collection init -> net8 only

namespace Thrift.Transport.Client
{
    // ReSharper disable once InconsistentNaming
    public class THttpTransport : TEndpointTransport, IAsyncCallIsolatedTransport, IPerCallTimeoutTransport
    {
        private readonly X509Certificate[] _certificates;
        private readonly Uri _uri;

        private int _connectTimeout = 30000; // Timeouts in milliseconds
        private HttpClient _httpClient;
        private Stream _inputStream;
        private MemoryStream _outputStream = new MemoryStream();
        private bool _isDisposed;

        public THttpTransport(Uri uri, TConfiguration config, IDictionary<string, string> customRequestHeaders = null, string userAgent = null)
            : this(uri, config, Enumerable.Empty<X509Certificate>(), customRequestHeaders, userAgent)
        {
        }

        public THttpTransport(Uri uri, TConfiguration config, IEnumerable<X509Certificate> certificates,
            IDictionary<string, string> customRequestHeaders, string userAgent = null)
            : base(config)
        {
            _uri = uri;
            _certificates = (certificates ?? Enumerable.Empty<X509Certificate>()).ToArray();

            if (!string.IsNullOrEmpty(userAgent))
                UserAgent = userAgent;

            // due to current bug with performance of Dispose in netcore https://github.com/dotnet/corefx/issues/8809
            // this can be switched to default way (create client->use->dispose per flush) later
            _httpClient = CreateClient(customRequestHeaders);
            ConfigureClient(_httpClient);
        }

        /// <summary>
        /// Constructor that takes a <c>HttpClient</c> instance to support using <c>IHttpClientFactory</c>.
        /// </summary>
        /// <remarks>As the <c>HttpMessageHandler</c> of the client must be configured at the time of creation, it
        /// is assumed that the consumer has already added any certificates and configured decompression methods. The
        /// consumer can use the <c>CreateHttpClientHandler</c> method to get a handler with these set. The transport
        /// does not add an <c>Accept-Encoding</c> header to this client.</remarks>
        /// <param name="httpClient">Client configured with the desired message handler, user agent, and URI if not
        /// specified in the <c>uri</c> parameter. A default user agent will be used if not set.</param>
        /// <param name="config">Thrift configuration object</param>
        /// <param name="uri">Optional URI to use for requests, if not specified the base address of <c>httpClient</c>
        /// is used.</param>
        public THttpTransport(HttpClient httpClient, TConfiguration config, Uri uri = null)
            : base(config)
        {
            _httpClient = httpClient;

            _uri = uri ?? httpClient.BaseAddress;
            httpClient.BaseAddress = _uri;

            var userAgent = _httpClient.DefaultRequestHeaders.UserAgent.ToString();
            if (!string.IsNullOrEmpty(userAgent))
                UserAgent = userAgent;

            ConfigureClient(_httpClient);
        }

        // According to RFC 2616 section 3.8, the "User-Agent" header may not carry a version number
        public readonly string UserAgent = "Thrift netstd THttpClient";

        public int ConnectTimeout
        {
            set
            {
                _connectTimeout = value;
                if(_httpClient != null)
                    _httpClient.Timeout = TimeSpan.FromMilliseconds(_connectTimeout);
            }
            get
            {
                if (_httpClient == null)
                    return _connectTimeout;
                return (int)_httpClient.Timeout.TotalMilliseconds;
            }
        }

        public override bool IsOpen => true;

        /// <summary>
        /// Maximum duration of one call made through a call view, from creation of its context until it is disposed.
        /// <see cref="Timeout.InfiniteTimeSpan"/> (the default) means unbounded; the per-request
        /// <see cref="ConnectTimeout"/> of the underlying client still applies.
        /// </summary>
        public TimeSpan PerCallTimeout { get; set; } = Timeout.InfiniteTimeSpan;

        /// <summary>Creates a call view; HTTP call views need no asynchronous setup.</summary>
        public Task<TTransport> CreateCallTransportAsync(CancellationToken cancellationToken)
        {
            cancellationToken.ThrowIfCancellationRequested();
            return Task.FromResult(CreateCallTransport());
        }

        /// <summary>
        /// Creates a transport view for one call. The view owns its request buffer and its response, so calls
        /// made through the same <c>THttpTransport</c> can overlap. The caller must dispose the view; the shared
        /// transport (and its <c>HttpClient</c>) must outlive it.
        /// </summary>
        public TTransport CreateCallTransport()
        {
            if (_isDisposed || _httpClient == null)
            {
                throw new ObjectDisposedException(nameof(THttpTransport));
            }

            return new CallTransport(this, _httpClient);
        }

        private sealed class CallTransport : TEndpointTransport
        {
            private readonly THttpTransport _owner;
            private readonly HttpClient _httpClient;
            private MemoryStream _outputStream = new MemoryStream();
            private HttpResponseMessage _response;
            private Stream _inputStream;
            private volatile bool _isDisposed;

            public CallTransport(THttpTransport owner, HttpClient httpClient)
                : base(owner.Configuration)
            {
                _owner = owner;
                _httpClient = httpClient;
            }

            public override bool IsOpen => !_isDisposed;

            public override Task OpenAsync(CancellationToken cancellationToken)
            {
                CheckNotDisposed();
                cancellationToken.ThrowIfCancellationRequested();
                return Task.CompletedTask;
            }

            public override void Close()
            {
                ReleaseResponse();
            }

            public override async ValueTask<int> ReadAsync(byte[] buffer, int offset, int length, CancellationToken cancellationToken)
            {
                CheckNotDisposed();
                cancellationToken.ThrowIfCancellationRequested();

                if (_inputStream == null)
                    throw new TTransportException(TTransportException.ExceptionType.NotOpen, "No request has been sent");

                // A buffered layer asks for a whole buffer, more than a short reply holds. Read at most what the message
                // size limit still allows, so that a reply that fits is not rejected because of the size of the request;
                // once nothing is left, or when the request is invalid, the limit is enforced as usual.
                if (length > RemainingMessageSize && RemainingMessageSize > 0)
                {
                    length = (int)RemainingMessageSize;
                }
                CheckReadBytesAvailable(length);

                try
                {
#if NET5_0_OR_GREATER
                    var ret = await _inputStream.ReadAsync(new Memory<byte>(buffer, offset, length), cancellationToken).ConfigureAwait(false);
#else
                    var ret = await _inputStream.ReadAsync(buffer, offset, length, cancellationToken).ConfigureAwait(false);
#endif
                    CountConsumedMessageBytes(ret);
                    return ret;
                }
                catch (IOException iox)
                {
                    throw new TTransportException(TTransportException.ExceptionType.Unknown, iox.ToString(), iox);
                }
                catch (OperationCanceledException ocx)
                {
                    throw new TTransportException(TTransportException.ExceptionType.Interrupted, ocx.Message, ocx);
                }
            }

            // the base class would pass no token to the overload below, and a cancelled call would keep writing
            public override Task WriteAsync(byte[] buffer, CancellationToken cancellationToken)
            {
                return WriteAsync(buffer, 0, buffer.Length, cancellationToken);
            }

            public override async Task WriteAsync(byte[] buffer, int offset, int length, CancellationToken cancellationToken)
            {
                CheckNotDisposed();
                cancellationToken.ThrowIfCancellationRequested();

#if NET5_0_OR_GREATER
                await _outputStream.WriteAsync(buffer.AsMemory(offset, length), cancellationToken).ConfigureAwait(false);
#else
                await _outputStream.WriteAsync(buffer, offset, length, cancellationToken).ConfigureAwait(false);
#endif
            }

            public override async Task FlushAsync(CancellationToken cancellationToken)
            {
                CheckNotDisposed();

                var request = _outputStream;
                _outputStream = new MemoryStream();
                try
                {
                    request.Seek(0, SeekOrigin.Begin);
                    ReleaseResponse();

                    using (var contentStream = new StreamContent(request))
                    {
                        contentStream.Headers.ContentType = _owner.ContentType ?? new MediaTypeHeaderValue(@"application/x-thrift");

                        // the response is owned by this view and released with it
                        var elapsed = Stopwatch.StartNew();
                        var response = await PostAsync(_httpClient, _owner._uri, contentStream, cancellationToken).ConfigureAwait(false);

                        // the view was disposed while the request was pending: nobody will read this response
                        if (_isDisposed)
                        {
                            response.Dispose();
                            throw new TTransportException(TTransportException.ExceptionType.NotOpen, "The call transport has been disposed");
                        }

                        _response = response;
                        response.EnsureSuccessStatusCode();
                        _inputStream = await ReadResponseAsync(_httpClient, response, MaxMessageSize, elapsed, cancellationToken).ConfigureAwait(false);
                    }
                }
                catch (TTransportException)
                {
                    ReleaseResponse();
                    throw;
                }
                catch (IOException iox)
                {
                    ReleaseResponse();
                    throw new TTransportException(TTransportException.ExceptionType.Unknown, iox.ToString(), iox);
                }
                catch (HttpRequestException wx)
                {
                    ReleaseResponse();
                    throw new TTransportException(TTransportException.ExceptionType.Unknown, "Couldn't connect to server: " + wx, wx);
                }
                catch (OperationCanceledException ocx)
                {
                    ReleaseResponse();

                    // A cancelled request whose own token was not cancelled was ended by the timeout of the HttpClient
                    // (ConnectTimeout), which bounds every request whatever the per-call timeout is. Report it as a
                    // timeout so that it can be told apart from a cancellation by the caller. The token of a call that
                    // ran into its own timeout is cancelled, so the call context still reports that one.
                    var type = cancellationToken.IsCancellationRequested
                        ? TTransportException.ExceptionType.Interrupted
                        : TTransportException.ExceptionType.TimedOut;
                    throw new TTransportException(type, ocx.Message, ocx);
                }
                catch (Exception ex)
                {
                    ReleaseResponse();
                    throw new TTransportException(TTransportException.ExceptionType.Unknown, ex.Message, ex);
                }
                finally
                {
                    request.Dispose();
                    ResetMessageSizeAndConsumedBytes();
                }
            }

            private void ReleaseResponse()
            {
                _inputStream?.Dispose();
                _inputStream = null;
                _response?.Dispose();
                _response = null;
            }

            private void CheckNotDisposed()
            {
                if (_isDisposed)
                {
                    throw new TTransportException(TTransportException.ExceptionType.NotOpen, "The call transport has been disposed");
                }
            }

            // Only this view's own resources are released; the shared HttpClient belongs to the owner.
            protected override void Dispose(bool disposing)
            {
                if (!_isDisposed)
                {
                    _isDisposed = true;
                    if (disposing)
                    {
                        ReleaseResponse();
                        _outputStream?.Dispose();
                    }
                }
            }
        }


        public HttpRequestHeaders RequestHeaders => _httpClient.DefaultRequestHeaders;

        public MediaTypeHeaderValue ContentType { get; set; }

        public override Task OpenAsync(CancellationToken cancellationToken)
        {
            cancellationToken.ThrowIfCancellationRequested();
            return Task.CompletedTask;
        }

        public override void Close()
        {
            if (_inputStream != null)
            {
                _inputStream.Dispose();
                _inputStream = null;
            }

            if (_outputStream != null)
            {
                _outputStream.Dispose();
                _outputStream = null;
            }

            if (_httpClient != null)
            {
                _httpClient.Dispose();
                _httpClient = null;
            }
        }

        public override async ValueTask<int> ReadAsync(byte[] buffer, int offset, int length, CancellationToken cancellationToken)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (_inputStream == null)
                throw new TTransportException(TTransportException.ExceptionType.NotOpen, "No request has been sent");

            CheckReadBytesAvailable(length);

            try
            {
#if NET5_0_OR_GREATER
                var ret = await _inputStream.ReadAsync(new Memory<byte>(buffer, offset, length), cancellationToken).ConfigureAwait(false);
#else
                var ret = await _inputStream.ReadAsync(buffer, offset, length, cancellationToken).ConfigureAwait(false);
#endif
                if (ret == -1)
                {
                    throw new TTransportException(TTransportException.ExceptionType.EndOfFile, "No more data available");
                }

                CountConsumedMessageBytes(ret);
                return ret;
            }
            catch (IOException iox)
            {
                throw new TTransportException(TTransportException.ExceptionType.Unknown, iox.ToString(), iox);
            }
        }

        public override async Task WriteAsync(byte[] buffer, int offset, int length, CancellationToken cancellationToken)
        {
            cancellationToken.ThrowIfCancellationRequested();

#if NET5_0_OR_GREATER
            await _outputStream.WriteAsync(buffer.AsMemory(offset, length), cancellationToken).ConfigureAwait(false);
#else
            await _outputStream.WriteAsync(buffer, offset, length, cancellationToken).ConfigureAwait(false);
#endif
        }

        /// <summary>
        /// Get a client handler configured with recommended properties to use with the <c>HttpClient</c> constructor
        /// and an <c>IHttpClientFactory</c>.
        /// </summary>
        /// <param name="certificates">An optional array of client certificates to associate with the handler.</param>
        /// <returns>
        /// A client handler with deflate and gZip compression-decompression algorithms and any client
        /// certificates passed in via <c>certificates</c>.
        /// </returns>
        public virtual HttpClientHandler CreateHttpClientHandler(X509Certificate[] certificates = null)
        {
            var handler = new HttpClientHandler();
            if (certificates != null)
                handler.ClientCertificates.AddRange(certificates);
            handler.AutomaticDecompression = System.Net.DecompressionMethods.Deflate | System.Net.DecompressionMethods.GZip;
            return handler;
        }

        private HttpClient CreateClient(IDictionary<string, string> customRequestHeaders)
        {
            var handler = CreateHttpClientHandler(_certificates);
            var httpClient = new HttpClient(handler);


            if (customRequestHeaders != null)
            {
                foreach (var item in customRequestHeaders)
                {
                    httpClient.DefaultRequestHeaders.Add(item.Key, item.Value);
                }
            }

            // The handler from CreateHttpClientHandler() decompresses deflate and gzip. A client passed in by the
            // caller brings its own handler, so the encodings are advertised here and not in ConfigureClient().
            httpClient.DefaultRequestHeaders.AcceptEncoding.Add(new StringWithQualityHeaderValue("deflate"));
            httpClient.DefaultRequestHeaders.AcceptEncoding.Add(new StringWithQualityHeaderValue("gzip"));

            return httpClient;
        }

        private void ConfigureClient(HttpClient httpClient)
        {
            if (_connectTimeout > 0)
            {
                httpClient.Timeout = TimeSpan.FromMilliseconds(_connectTimeout);
            }

            httpClient.DefaultRequestHeaders.Accept.Add(new MediaTypeWithQualityHeaderValue("application/x-thrift"));

            // Clear any user agent values to avoid drift with the field value
            httpClient.DefaultRequestHeaders.UserAgent.Clear();
            httpClient.DefaultRequestHeaders.UserAgent.TryParseAdd(UserAgent);
        }

        // Sends the request and returns once the response headers are there. HttpClient.PostAsync() would read the
        // whole body into memory first, whatever its size.
        private static Task<HttpResponseMessage> PostAsync(HttpClient httpClient, Uri uri, HttpContent content, CancellationToken cancellationToken)
        {
            var request = new HttpRequestMessage(HttpMethod.Post, uri) { Content = content };
#if NET5_0_OR_GREATER
            // SendAsync() leaves these to the request, where PostAsync() takes them from the client
            request.Version = httpClient.DefaultRequestVersion;
            request.VersionPolicy = httpClient.DefaultVersionPolicy;
#endif
            return httpClient.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, cancellationToken);
        }

        // Reads the response body into memory, as HttpClient.PostAsync() did, but no more of it than a message may have.
        // "elapsed" runs since the request was sent: the timeout of the HttpClient covers the request and its response.
        private static async Task<Stream> ReadResponseAsync(HttpClient httpClient, HttpResponseMessage response, long maxMessageSize, Stopwatch elapsed, CancellationToken callerToken)
        {
            // PostAsync() also refused a response larger than the buffer size of the HttpClient
            var maxSize = Math.Min(maxMessageSize, httpClient.MaxResponseContentBufferSize);
            if (response.Content.Headers.ContentLength > maxSize)
            {
                throw new TTransportException(TTransportException.ExceptionType.MessageSizeLimit, "MaxMessageSize reached");
            }

            var buffered = new MemoryStream();

            // The timeout of the HttpClient ends with the response headers, so what is left of it is applied to the body here.
            using (var timeoutSource = CancellationTokenSource.CreateLinkedTokenSource(callerToken))
            {
                var timeout = httpClient.Timeout;
                if (timeout != Timeout.InfiniteTimeSpan)
                {
                    var left = timeout - elapsed.Elapsed;
                    timeoutSource.CancelAfter(left > TimeSpan.Zero ? left : TimeSpan.Zero);
                }
                var cancellationToken = timeoutSource.Token;

                // Not every response stream ends a pending read when its token is cancelled; disposing the response does.
                using (cancellationToken.Register(response.Dispose))
                {
                    try
                    {
#if NET5_0_OR_GREATER
                        using (var body = await response.Content.ReadAsStreamAsync(cancellationToken).ConfigureAwait(false))
#else
                        using (var body = await response.Content.ReadAsStreamAsync().ConfigureAwait(false))
#endif
                        {
                            var chunk = new byte[8192];
                            while (true)
                            {
#if NET5_0_OR_GREATER
                                var count = await body.ReadAsync(chunk.AsMemory(), cancellationToken).ConfigureAwait(false);
#else
                                var count = await body.ReadAsync(chunk, 0, chunk.Length, cancellationToken).ConfigureAwait(false);
#endif
                                if (count <= 0)
                                {
                                    break;
                                }
                                if (buffered.Length + count > maxSize)
                                {
                                    throw new TTransportException(TTransportException.ExceptionType.MessageSizeLimit, "MaxMessageSize reached");
                                }
                                buffered.Write(chunk, 0, count);
                            }
                        }
                    }
                    catch (Exception ex) when (!(ex is OperationCanceledException) && !(ex is TTransportException) && cancellationToken.IsCancellationRequested)
                    {
                        // the read was ended by disposing the response
                        throw new OperationCanceledException(ex.Message, ex, cancellationToken);
                    }
                }
            }

            buffered.Seek(0, SeekOrigin.Begin);
            return buffered;
        }

        public override async Task FlushAsync(CancellationToken cancellationToken)
        {
            try
            {
                _outputStream.Seek(0, SeekOrigin.Begin);

                using (var contentStream = new StreamContent(_outputStream))
                {
                    contentStream.Headers.ContentType = ContentType ?? new MediaTypeHeaderValue(@"application/x-thrift");

                    _inputStream?.Dispose();
                    _inputStream = null;

                    var elapsed = Stopwatch.StartNew();
                    using (var response = await PostAsync(_httpClient, _uri, contentStream, cancellationToken).ConfigureAwait(false))
                    {
                        response.EnsureSuccessStatusCode();
                        _inputStream = await ReadResponseAsync(_httpClient, response, MaxMessageSize, elapsed, cancellationToken).ConfigureAwait(false);
                    }
                }
            }
            catch (TTransportException)
            {
                throw;
            }
            catch (IOException iox)
            {
                throw new TTransportException(TTransportException.ExceptionType.Unknown, iox.ToString(), iox);
            }
            catch (HttpRequestException wx)
            {
                throw new TTransportException(TTransportException.ExceptionType.Unknown,
                    "Couldn't connect to server: " + wx, wx);
            }
            catch (OperationCanceledException ocx)
            {
                throw new TTransportException(TTransportException.ExceptionType.Interrupted, ocx.Message, ocx);
            }
            catch (Exception ex)
            {
                throw new TTransportException(TTransportException.ExceptionType.Unknown, ex.Message, ex);
            }
            finally
            {
                _outputStream = new MemoryStream();
                ResetMessageSizeAndConsumedBytes();
            }
        }


        // IDisposable
        protected override void Dispose(bool disposing)
        {
            if (!_isDisposed)
            {
                if (disposing)
                {
                    _inputStream?.Dispose();
                    _outputStream?.Dispose();
                    _httpClient?.Dispose();
                }
            }
            _isDisposed = true;
        }
    }
}
