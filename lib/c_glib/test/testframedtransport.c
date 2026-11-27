/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

#include <netdb.h>
#include <sys/wait.h>
#include <time.h>

#include <thrift/c_glib/transport/thrift_transport.h>
#include <thrift/c_glib/transport/thrift_socket.h>
#include <thrift/c_glib/transport/thrift_server_transport.h>
#include <thrift/c_glib/transport/thrift_server_socket.h>
#include <thrift/c_glib/transport/thrift_memory_buffer.h>

#define TEST_DATA { 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j' }

#include "../src/thrift/c_glib/transport/thrift_framed_transport.c"
#include "testserversocket.h"

static void thrift_server (ThriftServerSocket *tsocket);
static void thrift_socket_server_open (ThriftServerSocket *tsocket, int times);

/* test object creation and destruction */
static void
test_create_and_destroy(void)
{
  ThriftTransport *transport = NULL;
  guint r_buf_size = 0;
  guint w_buf_size = 0;

  GObject *object = NULL;
  object = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT, NULL);
  g_assert (object != NULL);
  g_object_get (G_OBJECT (object), "transport", &transport,
		"r_buf_size", &r_buf_size,
		"w_buf_size", &w_buf_size, NULL);
  g_object_unref (object);
}

static void
test_open_and_close(void)
{
  ThriftSocket *tsocket = NULL;
  ThriftTransport *transport = NULL;
  GError *err = NULL;
  pid_t pid;
  ThriftServerSocket *server = NULL;
  guint port = 0;
  int status;

  server = server_socket_new_on_free_port (NULL, &port);

  pid = fork ();
  g_assert ( pid >= 0 );

  if ( pid == 0 )
    {
      /* child accepts */
      thrift_socket_server_open (server,1);
      exit (0);
    } else {
	/* parent connects; the child owns the listening socket now */
	g_object_unref (server);
	/* create a ThriftSocket */
	tsocket = g_object_new (THRIFT_TYPE_SOCKET, "hostname", "localhost",
				"port", port, NULL);

	/* create a BufferedTransport wrapper of the Socket */
	transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
				  "transport", THRIFT_TRANSPORT (tsocket), NULL);

	/* this shouldn't work */
	g_assert (thrift_framed_transport_open (transport, NULL) == TRUE);
	g_assert (thrift_framed_transport_is_open (transport) == TRUE);
	g_assert (thrift_framed_transport_close (transport, NULL) == TRUE);
	g_object_unref (transport);
	g_object_unref (tsocket);

	/* try and underlying socket failure */
	tsocket = g_object_new (THRIFT_TYPE_SOCKET, "hostname", "localhost.broken",
				NULL);

	/* create a BufferedTransport wrapper of the Socket */
	transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
				  "transport", THRIFT_TRANSPORT (tsocket), NULL);

	g_assert (thrift_framed_transport_open (transport, &err) == FALSE);
	g_object_unref (transport);
	g_object_unref (tsocket);
	g_error_free (err);
	err = NULL;

	g_assert ( wait (&status) == pid );
	g_assert ( status == 0 );
    }
}

static void
test_read_and_write(void)
{
  int status;
  pid_t pid;
  ThriftSocket *tsocket = NULL;
  ThriftTransport *transport = NULL;
  ThriftServerSocket *server = NULL;
  guint port = 0;
  guchar buf[10] = TEST_DATA; /* a buffer */

  server = server_socket_new_on_free_port (NULL, &port);

  pid = fork ();
  g_assert ( pid >= 0 );

  if ( pid == 0 )
    {
      /* child accepts */
      thrift_server (server);
      exit (0);
    } else {
	/* parent connects; the child owns the listening socket now */
	g_object_unref (server);

	tsocket = g_object_new (THRIFT_TYPE_SOCKET, "hostname", "localhost",
				"port", port, NULL);
	transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
				  "transport", THRIFT_TRANSPORT (tsocket),
				  "w_buf_size", 4, NULL);

	g_assert (thrift_framed_transport_open (transport, NULL) == TRUE);
	g_assert (thrift_framed_transport_is_open (transport));

	/* write 10 bytes */
	thrift_framed_transport_write (transport, buf, 10, NULL);
	thrift_framed_transport_flush (transport, NULL);

	thrift_framed_transport_write (transport, buf, 1, NULL);
	thrift_framed_transport_flush (transport, NULL);

	thrift_framed_transport_write (transport, buf, 10, NULL);
	thrift_framed_transport_flush (transport, NULL);

	thrift_framed_transport_write (transport, buf, 10, NULL);
	thrift_framed_transport_flush (transport, NULL);

	thrift_framed_transport_write_end (transport, NULL);
	thrift_framed_transport_flush (transport, NULL);
	thrift_framed_transport_close (transport, NULL);

	g_object_unref (transport);
	g_object_unref (tsocket);

	g_assert ( wait (&status) == pid );
	g_assert ( status == 0 );
    }
}

/* test reading from the transport after the peer has unexpectedly
   closed the connection */
static void
test_read_after_peer_close(void)
{
  int status;
  pid_t pid;
  ThriftServerSocket *server = NULL;
  guint port = 0;
  GError *err = NULL;

  server = server_socket_new_on_free_port (NULL, &port);

  pid = fork ();
  g_assert (pid >= 0);

  if (pid == 0)
    {
      ThriftServerTransport *server_transport = THRIFT_SERVER_TRANSPORT (server);
      ThriftTransport *client_transport = NULL;

      /* child accepts */
      /* wrap the client transport in a ThriftFramedTransport */
      client_transport = g_object_new
	  (THRIFT_TYPE_FRAMED_TRANSPORT,
	   "transport",  thrift_server_transport_accept (server_transport, &err),
	   "r_buf_size", 0,
	   NULL);
      g_assert (err == NULL);
      g_assert (client_transport != NULL);

      /* close the connection immediately after the client connects */
      thrift_transport_close (client_transport, NULL);

      g_object_unref (client_transport);
      g_object_unref (server_transport);

      exit (0);
    } else {
	ThriftSocket *tsocket = NULL;
	ThriftTransport *transport = NULL;
	guchar buf[10]; /* a buffer */

	/* parent connects; the child owns the listening socket now */
	g_object_unref (server);

	tsocket = g_object_new (THRIFT_TYPE_SOCKET,
				"hostname", "localhost",
				"port",     port,
				NULL);
	transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
				  "transport",  THRIFT_TRANSPORT (tsocket),
				  "w_buf_size", 0,
				  NULL);

	g_assert (thrift_transport_open (transport, NULL) == TRUE);
	g_assert (thrift_transport_is_open (transport));

	/* attempting to read from the transport after the peer has closed
       the connection fails gracefully without generating a critical
       warning or segmentation fault */
	thrift_transport_read (transport, buf, 10, &err);
	g_assert (err != NULL);

	g_error_free (err);
	err = NULL;

	thrift_transport_read_end (transport, &err);
	g_assert (err == NULL);

	thrift_transport_close (transport, &err);
	g_assert (err == NULL);

	g_object_unref (transport);
	g_object_unref (tsocket);

	g_assert (wait (&status) == pid);
	g_assert (status == 0);
    }
}

static void
thrift_socket_server_open (ThriftServerSocket *tsocket, int times)
{
  ThriftServerTransport *transport = NULL;
  ThriftTransport *client = NULL;
  int i;

  transport = THRIFT_SERVER_TRANSPORT (tsocket);
  for(i=0;i<times;i++){
      client = thrift_server_transport_accept (transport, NULL);
      g_assert (client != NULL);
      thrift_socket_close (client, NULL);
      g_object_unref (client);
  }
  g_object_unref (tsocket);
}

static void
thrift_server (ThriftServerSocket *tsocket)
{
  int bytes = 0;
  ThriftServerTransport *transport = NULL;
  ThriftTransport *client = NULL;
  guchar buf[12]; /* a buffer */
  guchar match[10] = TEST_DATA;

  transport = THRIFT_SERVER_TRANSPORT (tsocket);

  /* wrap the client in a BufferedTransport */
  client = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT, "transport",
			 thrift_server_transport_accept (transport, NULL),
			 "r_buf_size", 5, NULL);
  g_assert (client != NULL);

  /* read 10 bytes */
  bytes = thrift_framed_transport_read (client, buf, 10, NULL);
  g_assert (bytes == 10); /* make sure we've read 10 bytes */
  g_assert ( memcmp (buf, match, 10) == 0 ); /* make sure what we got matches */

  bytes = thrift_framed_transport_read (client, buf, 6, NULL);
  bytes = thrift_framed_transport_read (client, buf, 5, NULL);
  bytes = thrift_framed_transport_read (client, buf, 1, NULL);

  bytes = thrift_framed_transport_read (client, buf, 12, NULL);

  thrift_framed_transport_read_end (client, NULL);
  thrift_framed_transport_close (client, NULL);
  g_object_unref (client);
  g_object_unref (tsocket);
}

/* append a framed message (4-byte big-endian size header + body) */
static void
append_frame (GByteArray *wire, const guchar *data, guint32 len)
{
  guint32 netlen = htonl (len);
  g_byte_array_append (wire, (const guchar *) &netlen, 4);
  g_byte_array_append (wire, data, len);
}

/* A read whose length crosses a frame boundary takes the read_slow() path
   while bytes are still buffered from the previous frame. That leftover used
   to be copied from the GByteArray structure itself rather than its data
   member, corrupting the result and over-reading the heap once more than a
   handful of bytes remained. Drive it through a memory buffer so the path is
   exercised without a socket peer. */
static void
test_read_across_frames (void)
{
  guchar f1[100];
  guchar f2[100];
  guchar buf[100];
  gint32 got;
  guint i;

  for (i = 0; i < sizeof (f1); i++)
    {
      f1[i] = (guchar) (0x10 + i);
      f2[i] = (guchar) (0xc0 + i);
    }

  GByteArray *wire = g_byte_array_new ();
  append_frame (wire, f1, sizeof (f1));
  append_frame (wire, f2, sizeof (f2));

  ThriftMemoryBuffer *membuf = g_object_new (THRIFT_TYPE_MEMORY_BUFFER,
                                             "buf", wire,
                                             "buf_size", (guint32) 0,
                                             NULL);
  ThriftTransport *transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                                             "transport",
                                             THRIFT_TRANSPORT (membuf),
                                             NULL);

  /* consume part of the first frame so 96 bytes stay buffered */
  got = thrift_transport_read (transport, buf, 4, NULL);
  g_assert (got == 4);
  g_assert (memcmp (buf, f1, 4) == 0);

  /* this read spans into the second frame and must return the real buffered
     bytes, not the bytes of the GByteArray structure */
  got = thrift_transport_read (transport, buf, 100, NULL);
  g_assert (got == 100);
  g_assert (memcmp (buf, f1 + 4, 96) == 0);
  g_assert (memcmp (buf + 96, f2, 4) == 0);

  thrift_transport_read_end (transport, NULL);
  g_object_unref (transport);
  g_object_unref (membuf);
}

/* Reading frames a few bytes at a time hands out every byte once and in
   order, however the reads fall on the frame boundaries. */
static void
test_read_frames_in_pieces (void)
{
  static const guint32 sizes[] = { 1, 7, 300, 4096, 2, 1000 };
  static const guint32 pieces[] = { 1, 2, 3, 5, 8, 13, 21 };
  GByteArray *wire = g_byte_array_new ();
  GByteArray *expected = g_byte_array_new ();
  ThriftMemoryBuffer *membuf;
  ThriftTransport *transport;
  guchar buf[21];
  guint32 total = 0;
  guint32 done = 0;
  guint i, j, n = 0;

  for (i = 0; i < G_N_ELEMENTS (sizes); i++)
    {
      guchar *frame = g_malloc (sizes[i]);

      for (j = 0; j < sizes[i]; j++)
        frame[j] = (guchar) (i * 37 + j * 11);
      append_frame (wire, frame, sizes[i]);
      g_byte_array_append (expected, frame, sizes[i]);
      total += sizes[i];
      g_free (frame);
    }

  membuf = g_object_new (THRIFT_TYPE_MEMORY_BUFFER,
                         "buf", wire,
                         "buf_size", (guint32) 0,
                         NULL);
  transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                            "transport", THRIFT_TRANSPORT (membuf),
                            NULL);

  while (done < total)
    {
      guint32 want = MIN (pieces[n++ % G_N_ELEMENTS (pieces)], total - done);

      g_assert_cmpint (thrift_transport_read_all (transport, buf, want, NULL),
                       ==, (gint32) want);
      g_assert (memcmp (buf, expected->data + done, want) == 0);
      done += want;
    }

  g_byte_array_unref (expected);
  g_object_unref (transport);
  g_object_unref (membuf);
}

/* the CPU time this process has used, in seconds */
static gdouble
cpu_seconds (void)
{
  struct timespec now;

  g_assert (clock_gettime (CLOCK_PROCESS_CPUTIME_ID, &now) == 0);
  return (gdouble) now.tv_sec + (gdouble) now.tv_nsec / 1e9;
}

/* reads one frame of size bytes back one byte at a time and returns the CPU
   time that took */
static gdouble
time_bytewise_read_of_one_frame (guint32 size)
{
  GByteArray *wire = g_byte_array_new ();
  guchar *frame = g_malloc0 (size);
  ThriftMemoryBuffer *membuf;
  ThriftTransport *transport;
  gdouble start, elapsed;
  guchar byte;
  guint32 i;

  append_frame (wire, frame, size);
  g_free (frame);
  membuf = g_object_new (THRIFT_TYPE_MEMORY_BUFFER,
                         "buf", wire,
                         "buf_size", (guint32) 0,
                         NULL);
  transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                            "transport", THRIFT_TRANSPORT (membuf),
                            NULL);

  start = cpu_seconds ();
  for (i = 0; i < size; i++)
    {
      if (thrift_transport_read (transport, &byte, 1, NULL) != 1)
        g_error ("reading byte %u of a %u byte frame failed", i, size);
    }
  elapsed = cpu_seconds () - start;

  g_object_unref (transport);
  g_object_unref (membuf);
  return elapsed;
}

/* A protocol reads a frame in many small pieces.  Reading eight times the
   bytes that way should take about eight times as long.  The smaller run is
   made long enough to be timed, the larger one gets a few tries so that a
   busy machine does not decide the outcome, and three times the linear
   ratio is allowed. */
static void
test_bytewise_reads_take_time_in_proportion_to_the_frame (void)
{
  guint32 size = 64 * 1024;
  gdouble base;
  gdouble larger = 0.0;
  guint attempt;

  base = time_bytewise_read_of_one_frame (size);
  while (base < 0.002 && size < 1024 * 1024)
    {
      size *= 2;
      base = time_bytewise_read_of_one_frame (size);
    }
  g_assert_cmpfloat (base, >, 0.0);

  for (attempt = 0; attempt < 3; attempt++)
    {
      larger = time_bytewise_read_of_one_frame (8 * size);
      g_test_message ("%u bytes: %.4f s, %u bytes: %.4f s (x%.1f)",
                      size, base, 8 * size, larger, larger / base);
      if (larger <= 24 * base)
        break;
    }
  g_assert_cmpfloat (larger, <=, 24 * base);
}

/* A transport whose write() or flush() fails when told to, and which counts
 * the flushes it is asked for.  Given input, its read() hands that out at
 * most read_limit bytes at a time; without input, read() fails. */
#define TEST_TYPE_FAILING_TRANSPORT (test_failing_transport_get_type ())

struct _TestFailingTransport
{
  ThriftTransport parent;
  gboolean fail_write;
  gboolean fail_flush;
  guint flushes;
  const guchar *input;
  guint32 input_len;
  guint32 input_pos;
  guint32 read_limit;
};
typedef struct _TestFailingTransport TestFailingTransport;

struct _TestFailingTransportClass
{
  ThriftTransportClass parent;
};
typedef struct _TestFailingTransportClass TestFailingTransportClass;

GType test_failing_transport_get_type (void);

G_DEFINE_TYPE (TestFailingTransport, test_failing_transport,
               THRIFT_TYPE_TRANSPORT)

static gboolean
test_failing_transport_is_open (ThriftTransport *transport)
{
  THRIFT_UNUSED_VAR (transport);
  return TRUE;
}

static gboolean
test_failing_transport_open (ThriftTransport *transport, GError **error)
{
  THRIFT_UNUSED_VAR (transport);
  THRIFT_UNUSED_VAR (error);
  return TRUE;
}

static gboolean
test_failing_transport_close (ThriftTransport *transport, GError **error)
{
  THRIFT_UNUSED_VAR (transport);
  THRIFT_UNUSED_VAR (error);
  return TRUE;
}

static gint32
test_failing_transport_read (ThriftTransport *transport, gpointer buf,
                             guint32 len, GError **error)
{
  TestFailingTransport *t = (TestFailingTransport *) transport;
  guint32 give;

  THRIFT_UNUSED_VAR (error);

  if (t->input == NULL)
    {
      return -1;
    }

  give = t->input_len - t->input_pos;
  give = give < len ? give : len;
  give = give < t->read_limit ? give : t->read_limit;
  memcpy (buf, t->input + t->input_pos, give);
  t->input_pos += give;
  return give;
}

static gboolean
test_failing_transport_read_end (ThriftTransport *transport, GError **error)
{
  THRIFT_UNUSED_VAR (transport);
  THRIFT_UNUSED_VAR (error);
  return TRUE;
}

static gboolean
test_failing_transport_write (ThriftTransport *transport, const gpointer buf,
                              const guint32 len, GError **error)
{
  THRIFT_UNUSED_VAR (buf);
  THRIFT_UNUSED_VAR (len);

  if (((TestFailingTransport *) transport)->fail_write)
    {
      g_set_error (error, THRIFT_TRANSPORT_ERROR, THRIFT_TRANSPORT_ERROR_SEND,
                   "write failed");
      return FALSE;
    }
  return TRUE;
}

static gboolean
test_failing_transport_write_end (ThriftTransport *transport, GError **error)
{
  THRIFT_UNUSED_VAR (transport);
  THRIFT_UNUSED_VAR (error);
  return TRUE;
}

static gboolean
test_failing_transport_flush (ThriftTransport *transport, GError **error)
{
  TestFailingTransport *t = (TestFailingTransport *) transport;

  t->flushes++;
  if (t->fail_flush)
    {
      g_set_error (error, THRIFT_TRANSPORT_ERROR, THRIFT_TRANSPORT_ERROR_SEND,
                   "flush failed");
      return FALSE;
    }
  return TRUE;
}

static void
test_failing_transport_init (TestFailingTransport *transport)
{
  transport->fail_write = FALSE;
  transport->fail_flush = FALSE;
  transport->flushes = 0;
  transport->input = NULL;
  transport->input_len = 0;
  transport->input_pos = 0;
  transport->read_limit = 0;
}

static void
test_failing_transport_class_init (TestFailingTransportClass *klass)
{
  ThriftTransportClass *ttc = THRIFT_TRANSPORT_CLASS (klass);

  ttc->is_open = test_failing_transport_is_open;
  ttc->open = test_failing_transport_open;
  ttc->close = test_failing_transport_close;
  ttc->read = test_failing_transport_read;
  ttc->read_end = test_failing_transport_read_end;
  ttc->write = test_failing_transport_write;
  ttc->write_end = test_failing_transport_write_end;
  ttc->flush = test_failing_transport_flush;
}

/* A frame the underlying transport fails to take must make flush() fail too,
 * rather than be reported as sent. */
static void
test_flush_reports_a_failed_write (void)
{
  guchar data[] = TEST_DATA;
  TestFailingTransport *inner;
  ThriftTransport *transport;
  GError *error = NULL;

  inner = g_object_new (TEST_TYPE_FAILING_TRANSPORT, NULL);
  inner->fail_write = TRUE;
  transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                            "transport", THRIFT_TRANSPORT (inner), NULL);

  g_assert (thrift_transport_write (transport, data, sizeof (data),
                                    NULL) == TRUE);
  g_assert (thrift_transport_flush (transport, &error) == FALSE);
  g_assert (error != NULL);
  g_clear_error (&error);

  /* Nothing was written, so there is nothing to flush. */
  g_assert_cmpuint (inner->flushes, ==, 0);

  g_object_unref (transport);
  g_object_unref (inner);
}

/* The same when the underlying transport takes the frame but fails to flush
 * it. */
static void
test_flush_reports_a_failed_flush (void)
{
  guchar data[] = TEST_DATA;
  TestFailingTransport *inner;
  ThriftTransport *transport;
  GError *error = NULL;

  inner = g_object_new (TEST_TYPE_FAILING_TRANSPORT, NULL);
  inner->fail_flush = TRUE;
  transport = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                            "transport", THRIFT_TRANSPORT (inner), NULL);

  g_assert (thrift_transport_write (transport, data, sizeof (data),
                                    NULL) == TRUE);
  g_assert (thrift_transport_flush (transport, &error) == FALSE);
  g_assert (error != NULL);
  g_clear_error (&error);

  g_object_unref (transport);
  g_object_unref (inner);
}

/* A transport may deliver fewer bytes than read() asks for.  The frame is as
 * long as its header says however many reads that takes, and what follows it
 * is the next frame's header. */
static void
test_read_frames_from_short_reads (void)
{
  static const guchar input[] = {
    0, 0, 0, 10, 'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j',
    0, 0, 0, 3, 'x', 'y', 'z'
  };
  guint32 read_limit;

  for (read_limit = 1; read_limit <= sizeof (input); read_limit++)
    {
      TestFailingTransport *inner
        = g_object_new (TEST_TYPE_FAILING_TRANSPORT, NULL);
      ThriftTransport *transport
        = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                        "transport", THRIFT_TRANSPORT (inner), NULL);
      guchar buf[10];
      GError *err = NULL;

      inner->input = input;
      inner->input_len = sizeof (input);
      inner->read_limit = read_limit;

      g_assert_cmpint (thrift_transport_read (transport, buf, 10, &err), ==, 10);
      g_assert_no_error (err);
      g_assert_cmpint (memcmp (buf, "abcdefghij", 10), ==, 0);

      g_assert_cmpint (thrift_transport_read (transport, buf, 3, &err), ==, 3);
      g_assert_no_error (err);
      g_assert_cmpint (memcmp (buf, "xyz", 3), ==, 0);

      g_object_unref (transport);
      g_object_unref (inner);
    }
}

/* A frame the transport cannot deliver in full is an error, not a frame of
 * what did arrive. */
static void
test_read_reports_a_truncated_frame (void)
{
  static const guchar input[] = { 0, 0, 0, 10, 'a', 'b', 'c', 'd' };
  TestFailingTransport *inner
    = g_object_new (TEST_TYPE_FAILING_TRANSPORT, NULL);
  ThriftTransport *transport
    = g_object_new (THRIFT_TYPE_FRAMED_TRANSPORT,
                    "transport", THRIFT_TRANSPORT (inner), NULL);
  guchar buf[10];
  GError *err = NULL;

  inner->input = input;
  inner->input_len = sizeof (input);
  inner->read_limit = sizeof (input);

  g_assert_cmpint (thrift_transport_read (transport, buf, 4, &err), <, 0);
  g_assert_nonnull (err);
  g_clear_error (&err);

  g_object_unref (transport);
  g_object_unref (inner);
}

int
main(int argc, char *argv[])
{
#if (!GLIB_CHECK_VERSION (2, 36, 0))
  g_type_init();
#endif

  g_test_init (&argc, &argv, NULL);

  g_test_add_func ("/testframedtransport/CreateAndDestroy", test_create_and_destroy);
  g_test_add_func ("/testframedtransport/OpenAndClose", test_open_and_close);
  g_test_add_func ("/testframedtransport/ReadAndWrite", test_read_and_write);
  g_test_add_func ("/testframedtransport/ReadAfterPeerClose", test_read_after_peer_close);
  g_test_add_func ("/testframedtransport/ReadAcrossFrames", test_read_across_frames);
  g_test_add_func ("/testframedtransport/ReadFramesInPieces", test_read_frames_in_pieces);
  g_test_add_func ("/testframedtransport/BytewiseReadsTakeTimeInProportionToTheFrame",
                   test_bytewise_reads_take_time_in_proportion_to_the_frame);
  g_test_add_func ("/testframedtransport/FlushReportsAFailedWrite",
                   test_flush_reports_a_failed_write);
  g_test_add_func ("/testframedtransport/FlushReportsAFailedFlush",
                   test_flush_reports_a_failed_flush);
  g_test_add_func ("/testframedtransport/ReadFramesFromShortReads",
                   test_read_frames_from_short_reads);
  g_test_add_func ("/testframedtransport/ReadReportsATruncatedFrame",
                   test_read_reports_a_truncated_frame);

  return g_test_run ();
}
