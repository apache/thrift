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
AUTOMAKE_OPTIONS = subdir-objects serial-tests nostdinc

SUBDIRS = .
SUBDIRS += fuzz

BUILT_SOURCES = gen-cpp/AnnotationTest_types.h \
                gen-cpp/DebugProtoTest_types.h \
                gen-cpp/EnumTest_types.h \
                gen-cpp/OptionalRequiredTest_types.h \
                gen-cpp/Recursive_types.h \
                gen-cpp/ThriftTest_types.h \
                gen-cpp/Thrift5272_types.h \
                gen-cpp/TypedefTest_types.h \
                gen-cpp/ChildService.h \
                gen-cpp/EmptyService.h \
                gen-cpp/ParentService.h \
                gen-cpp/OneWayTest_types.h \
                gen-cpp/OneWayService.h \
                gen-cpp/proc_types.h

noinst_LTLIBRARIES = libboosttestframework.la libtestgencpp.la libprocessortest.la

# Boost.Test, built from its headers so that only those are needed
libboosttestframework_la_SOURCES = BoostTestFramework.cpp
nodist_libtestgencpp_la_SOURCES = \
	gen-cpp/AnnotationTest_types.cpp \
	gen-cpp/AnnotationTest_types.h \
	gen-cpp/DebugProtoTest_types.cpp \
	gen-cpp/DebugProtoTest_types.h \
	gen-cpp/DoubleConstantsTest_constants.cpp \
	gen-cpp/DoubleConstantsTest_constants.h \
	gen-cpp/EnumTest_types.cpp \
	gen-cpp/EnumTest_types.h \
	gen-cpp/OptionalRequiredTest_types.cpp \
	gen-cpp/OptionalRequiredTest_types.h \
	gen-cpp/Recursive_types.cpp \
	gen-cpp/Recursive_types.h \
	gen-cpp/ThriftTest_types.cpp \
	gen-cpp/ThriftTest_types.h \
	gen-cpp/ThriftTest_constants.cpp \
	gen-cpp/ThriftTest_constants.h \
	gen-cpp/Thrift5272_types.cpp \
	gen-cpp/Thrift5272_types.h \
	gen-cpp/TypedefTest_types.cpp \
	gen-cpp/TypedefTest_types.h \
	gen-cpp/OneWayService.cpp \
	gen-cpp/OneWayTest_types.h \
	gen-cpp/OneWayService.h \
	ThriftTest_extras.cpp \
	DebugProtoTest_extras.cpp

nodist_libprocessortest_la_SOURCES = \
	gen-cpp/ChildService.cpp \
	gen-cpp/ChildService.h \
	gen-cpp/EmptyService.cpp \
	gen-cpp/EmptyService.h \
	gen-cpp/ParentService.cpp \
	gen-cpp/ParentService.h \
	gen-cpp/proc_types.cpp \
	gen-cpp/proc_types.h

ThriftTest_extras.o: gen-cpp/ThriftTest_types.h
DebugProtoTest_extras.o: gen-cpp/DebugProtoTest_types.h

libtestgencpp_la_LIBADD = $(top_builddir)/lib/cpp/libthrift.la

noinst_PROGRAMS = Benchmark \
	concurrency_test

Benchmark_SOURCES = \
	Benchmark.cpp

Benchmark_LDADD = libtestgencpp.la

check_PROGRAMS = \
	UnitTests \
	UnitTestsUuid \
	UnitTestsUuidNoDirective \
	TFDTransportTest \
	TPipedTransportTest \
	TTransportFactoryConfigTest \
	DebugProtoTest \
	JSONProtoTest \
	OptionalRequiredTest \
	RecursiveTest \
	SpecializationTest \
	AllProtocolsTest \
	TransportTest \
	TInterruptTest \
	TServerIntegrationTest \
	TServerExceptionTest \
	TMultiplexedProcessorTest \
	TUnixSocketOptionsTest \
	TSocketConnectInterruptTest \
	SecurityTest \
	SecurityFromBufferTest \
	ZlibTest \
	TFileTransportTest \
	link_test \
	OpenSSLManualInitTest \
	TSSLSocketMatchNameTest \
	EnumTest \
	RenderedDoubleConstantsTest \
	AnnotationTest

if AMX_HAVE_LIBEVENT
noinst_PROGRAMS += \
	processor_test
check_PROGRAMS += \
	TNonblockingServerTest \
	TNonblockingSSLServerTest \
	TEvhttpServerRequestContextTest \
	TEvhttpClientChannelTest
endif

TESTS_ENVIRONMENT= \
	BOOST_TEST_LOG_SINK=tests.xml \
	BOOST_TEST_LOG_LEVEL=test_suite \
	BOOST_TEST_LOG_FORMAT=XML

TESTS = \
	$(check_PROGRAMS)

UnitTests_SOURCES = \
	UnitTestMain.cpp \
	OneWayHTTPTest.cpp \
	TMemoryBufferTest.cpp \
	TBufferBaseTest.cpp \
	Base64Test.cpp \
	StatsProcessorTest.cpp \
	ToStringTest.cpp \
	TypedefTest.cpp \
	TOutputTest.cpp \
	TServerSocketTest.cpp \
	TSocketPeerHostTest.cpp \
	TServerTransportTest.cpp \
	TestThread.h \
	TTransportCheckThrow.h \
	ThrifttReadCheckTests.cpp \
	FrameBoundReadBudgetTest.cpp \
	TWebSocketServerTest.cpp \
	THttpBufferBoundTest.cpp \
	THttpHeaderParseTest.cpp \
	Thrift5272.cpp \
	TUuidTest.cpp \
	PeekProcessorTest.cpp

UnitTests_LDADD = \
  $(DL_LIBS) \
  libtestgencpp.la \
  $(top_builddir)/lib/cpp/libthriftz.la \
  libboosttestframework.la \
  -lz

UnitTestsUuid_SOURCES = \
	UnitTestMain.cpp \
	TUuidTestBoost.cpp

UnitTestsUuid_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

UnitTestsUuid_CPPFLAGS = \
   $(AM_CPPFLAGS) \
  -DTHRIFT_TUUID_SUPPORT_BOOST_UUID

UnitTestsUuidNoDirective_SOURCES = \
	UnitTestMain.cpp \
	TUuidTestBoostNoDirective.cpp

UnitTestsUuidNoDirective_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

TInterruptTest_SOURCES = \
	TSocketInterruptTest.cpp \
	TSSLSocketInterruptTest.cpp \
	TestThread.h

TInterruptTest_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

TServerIntegrationTest_SOURCES = \
	TServerIntegrationTest.cpp \
	TestThread.h

TServerIntegrationTest_LDADD = \
  libtestgencpp.la \
  libprocessortest.la \
  libboosttestframework.la

TSocketConnectInterruptTest_SOURCES = \
	TSocketConnectInterruptTest.cpp

TSocketConnectInterruptTest_LDADD = \
  $(top_builddir)/lib/cpp/libthrift.la \
  libboosttestframework.la

TServerExceptionTest_SOURCES = \
	TServerExceptionTest.cpp

TServerExceptionTest_LDADD = \
  libtestgencpp.la \
  libprocessortest.la \
  libboosttestframework.la

TMultiplexedProcessorTest_SOURCES = \
	TMultiplexedProcessorTest.cpp

TMultiplexedProcessorTest_LDADD = \
  libboosttestframework.la \
  $(top_builddir)/lib/cpp/libthrift.la

# Interposes setsockopt, so it must not share a binary with other tests.
TUnixSocketOptionsTest_SOURCES = \
	TUnixSocketOptionsTest.cpp

TUnixSocketOptionsTest_LDADD = \
  $(top_builddir)/lib/cpp/libthrift.la \
  libboosttestframework.la \
  $(DL_LIBS)

TUnixSocketOptionsTest_CPPFLAGS = \
   $(AM_CPPFLAGS) \
  -DTHRIFT_TEST_NONBLOCKING_SERVER_SOCKET

SecurityTest_SOURCES = \
	SecurityTest.cpp

SecurityTest_LDADD = \
  libtestgencpp.la \
  libprocessortest.la \
  libboosttestframework.la

SecurityFromBufferTest_SOURCES = \
	SecurityFromBufferTest.cpp

SecurityFromBufferTest_LDADD = \
  libtestgencpp.la \
  libprocessortest.la \
  libboosttestframework.la

TransportTest_SOURCES = \
	TransportTest.cpp

TransportTest_LDADD = \
  libtestgencpp.la \
  $(top_builddir)/lib/cpp/libthriftz.la \
  libboosttestframework.la \
  -lz

ZlibTest_SOURCES = \
	ZlibTest.cpp

ZlibTest_LDADD = \
  libtestgencpp.la \
  $(top_builddir)/lib/cpp/libthriftz.la \
  libboosttestframework.la \
  -lz

EnumTest_SOURCES = \
	EnumTest.cpp

EnumTest_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

RenderedDoubleConstantsTest_SOURCES = RenderedDoubleConstantsTest.cpp

RenderedDoubleConstantsTest_LDADD = libtestgencpp.la libboosttestframework.la

AnnotationTest_SOURCES = \
	AnnotationTest.cpp

AnnotationTest_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

TFileTransportTest_SOURCES = \
	TFileTransportTest.cpp

TFileTransportTest_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

#
# TFDTransportTest
#
TFDTransportTest_SOURCES = \
	TFDTransportTest.cpp

TFDTransportTest_LDADD =  \
	$(top_builddir)/lib/cpp/libthrift.la \
	libboosttestframework.la


#
# TPipedTransportTest
#
TPipedTransportTest_SOURCES = \
	TPipedTransportTest.cpp \
	TPipeInterruptTest.cpp

TPipedTransportTest_LDADD = \
	libtestgencpp.la \
	$(top_builddir)/lib/cpp/libthrift.la \
	libboosttestframework.la

#
# TTransportFactoryConfigTest
#
TTransportFactoryConfigTest_SOURCES = \
	TTransportFactoryConfigTest.cpp

TTransportFactoryConfigTest_LDADD =  \
	$(top_builddir)/lib/cpp/libthrift.la \
	$(top_builddir)/lib/cpp/libthriftz.la \
	libboosttestframework.la

#
# AllProtocolsTest
#
AllProtocolsTest_SOURCES = \
	AllProtocolTests.cpp \
	AllProtocolTests.tcc \
	GenericHelpers.h

AllProtocolsTest_LDADD = \
  libtestgencpp.la \
  libboosttestframework.la

#
# DebugProtoTest
#
DebugProtoTest_SOURCES = \
	DebugProtoTest.cpp

DebugProtoTest_LDADD = \
	libtestgencpp.la \
	libboosttestframework.la


#
# JSONProtoTest
#
JSONProtoTest_SOURCES = \
	JSONProtoTest.cpp

JSONProtoTest_LDADD = \
	libtestgencpp.la \
	libboosttestframework.la

#
# TNonblockingServerTest
#
TNonblockingServerTest_SOURCES = TNonblockingServerTest.cpp

TNonblockingServerTest_LDADD = libprocessortest.la \
                               $(top_builddir)/lib/cpp/libthrift.la \
                               $(top_builddir)/lib/cpp/libthriftnb.la \
                               libboosttestframework.la \
                               $(BOOST_LDFLAGS) \
                               $(LIBEVENT_LIBS)
#
# TNonblockingSSLServerTest
#
TNonblockingSSLServerTest_SOURCES = TNonblockingSSLServerTest.cpp

TNonblockingSSLServerTest_LDADD = libprocessortest.la \
                               $(top_builddir)/lib/cpp/libthrift.la \
                               $(top_builddir)/lib/cpp/libthriftnb.la \
                               libboosttestframework.la \
                               $(BOOST_LDFLAGS) \
                               $(LIBEVENT_LIBS)

#
# TEvhttpServerRequestContextTest
#
TEvhttpServerRequestContextTest_SOURCES = TEvhttpServerRequestContextTest.cpp

TEvhttpServerRequestContextTest_LDADD = $(top_builddir)/lib/cpp/libthrift.la \
                               $(top_builddir)/lib/cpp/libthriftnb.la \
                               libboosttestframework.la \
                               $(BOOST_LDFLAGS) \
                               $(LIBEVENT_LIBS)

#
# TEvhttpClientChannelTest
#
TEvhttpClientChannelTest_SOURCES = TEvhttpClientChannelTest.cpp

TEvhttpClientChannelTest_LDADD = $(top_builddir)/lib/cpp/libthrift.la \
                               $(top_builddir)/lib/cpp/libthriftnb.la \
                               libboosttestframework.la \
                               $(BOOST_LDFLAGS) \
                               $(LIBEVENT_LIBS)

#
# OptionalRequiredTest
#
OptionalRequiredTest_SOURCES = \
	OptionalRequiredTest.cpp

OptionalRequiredTest_LDADD = \
	libtestgencpp.la \
	libboosttestframework.la

#
# OptionalRequiredTest
#
RecursiveTest_SOURCES = \
	RecursiveTest.cpp

RecursiveTest_LDADD = \
	libtestgencpp.la \
	libboosttestframework.la

#
# SpecializationTest
#
SpecializationTest_SOURCES = \
	SpecializationTest.cpp

SpecializationTest_LDADD = \
	libtestgencpp.la \
	libboosttestframework.la

concurrency_test_SOURCES = \
	concurrency/Tests.cpp \
	concurrency/ThreadFactoryTests.h \
	concurrency/ThreadManagerTests.h \
	concurrency/TimerManagerTests.h

concurrency_test_LDADD = \
  $(top_builddir)/lib/cpp/libthrift.la

link_test_SOURCES = \
  link/LinkTest.cpp \
  link/TemplatedService1.cpp \
  link/TemplatedService2.cpp

processor_test_SOURCES = \
	processor/ProcessorTest.cpp \
	processor/EventLog.cpp \
	processor/ServerThread.cpp \
	processor/EventLog.h \
	processor/Handlers.h \
	processor/ServerThread.h

processor_test_LDADD = libprocessortest.la \
                       $(top_builddir)/lib/cpp/libthrift.la \
                       $(top_builddir)/lib/cpp/libthriftnb.la \
                       libboosttestframework.la \
                       $(BOOST_LDFLAGS) \
                       $(LIBEVENT_LIBS)

OpenSSLManualInitTest_SOURCES = \
	OpenSSLManualInitTest.cpp

OpenSSLManualInitTest_LDADD = \
	$(top_builddir)/lib/cpp/libthrift.la \
	libboosttestframework.la \
	$(OPENSSL_LDFLAGS) \
	$(OPENSSL_LIBS)

TSSLSocketMatchNameTest_SOURCES = \
	TSSLSocketMatchNameTest.cpp

TSSLSocketMatchNameTest_LDADD = \
	$(top_builddir)/lib/cpp/libthrift.la \
	libboosttestframework.la \
	$(OPENSSL_LDFLAGS) \
	$(OPENSSL_LIBS)

#
# Common thrift code generation rules
#
# files from /test
#

gen-cpp/AnnotationTest_constants.cpp gen-cpp/AnnotationTest_constants.h gen-cpp/AnnotationTest_types.cpp gen-cpp/AnnotationTest_types.h: $(top_srcdir)/test/AnnotationTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/DebugProtoTest_types.cpp gen-cpp/DebugProtoTest_types.h gen-cpp/EmptyService.cpp gen-cpp/EmptyService.h: $(top_srcdir)/test/DebugProtoTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/DoubleConstantsTest_constants.cpp gen-cpp/DoubleConstantsTest_constants.h: $(top_srcdir)/test/DoubleConstantsTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/EnumTest_types.cpp gen-cpp/EnumTest_types.h: $(top_srcdir)/test/EnumTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/TypedefTest_types.cpp gen-cpp/TypedefTest_types.h: $(top_srcdir)/test/TypedefTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/OptionalRequiredTest_types.cpp gen-cpp/OptionalRequiredTest_types.h: $(top_srcdir)/test/OptionalRequiredTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/Recursive_types.cpp gen-cpp/Recursive_types.h: $(top_srcdir)/test/Recursive.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/Service.cpp gen-cpp/StressTest_types.cpp: $(top_srcdir)/test/StressTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/SecondService.cpp gen-cpp/ThriftTest_constants.cpp gen-cpp/ThriftTest.cpp gen-cpp/ThriftTest_types.cpp gen-cpp/ThriftTest_types.h: $(top_srcdir)/test/ThriftTest.thrift
	$(THRIFT) --gen cpp $<

# files from /lib/cpp/test

gen-cpp/OneWayService.cpp gen-cpp/OneWayTest_types.h gen-cpp/OneWayService.h: OneWayTest.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/Thrift5272_types.cpp gen-cpp/Thrift5272_types.h: Thrift5272.thrift
	$(THRIFT) --gen cpp $<

gen-cpp/ChildService.cpp gen-cpp/ChildService.h gen-cpp/ParentService.cpp gen-cpp/ParentService.h gen-cpp/proc_types.cpp gen-cpp/proc_types.h: processor/proc.thrift
	$(THRIFT) --gen cpp:templates,cob_style $<

AM_CPPFLAGS = $(BOOST_CPPFLAGS) $(OPENSSL_INCLUDES) $(LIBEVENT_CPPFLAGS) -I$(top_srcdir)/lib/cpp/src -I$(top_srcdir)/lib/cpp/src/thrift -D__STDC_FORMAT_MACROS -D__STDC_LIMIT_MACROS -I.
# The tests here always link libthriftz
AM_CPPFLAGS += -DTHRIFT_TEST_WITH_ZLIB
AM_LDFLAGS = $(BOOST_LDFLAGS) $(LIBEVENT_LDFLAGS)
AM_CXXFLAGS = -Wall -Wextra -pedantic

clean-local:
	$(RM) gen-cpp/*

distdir:
	$(MAKE) $(AM_MAKEFLAGS) distdir-am

EXTRA_DIST = \
	concurrency \
	processor \
	qt \
	CMakeLists.txt \
	DebugProtoTest_extras.cpp \
	ThriftTest_extras.cpp \
	OneWayTest.thrift \
	Thrift5272.thrift

