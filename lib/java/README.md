Thrift Java Software Library

License
=======

Licensed to the Apache Software Foundation (ASF) under one
or more contributor license agreements. See the NOTICE file
distributed with this work for additional information
regarding copyright ownership. The ASF licenses this file
to you under the Apache License, Version 2.0 (the
"License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at

  http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing,
software distributed under the License is distributed on an
"AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
KIND, either express or implied. See the License for the
specific language governing permissions and limitations
under the License.

Building and installing from source
===================================

When using a CMake build from the source distribution on Linux the
easiest way to build and install is this simple command line:

    make all && sudo make install/fast

It is important to use the install/fast option to eliminate
the automatic rebuild by dependency that causes issues because
the build tooling is designed to work with cached files in the
user home directory during the build process. Instead this builds
the code in the expected local build tree and then uses CMake
install code to copy to the target destination.

Building Thrift with Gradle without CMake/Autoconf
==================================================

The Thrift Java source is not build using the GNU tools, but rather uses
the Gradle build system, which tends to be predominant amongst Java
developers.

Currently we use gradle 8 to build the Thrift Java source. The usual way to setup gradle
project is to include the gradle-wrapper.jar in the project and then run the gradle wrapper to
bootstrap setting up gradle binaries. However to avoid putting binary files into the source tree we
have ignored the gradle wrapper files. You are expected to install it manually, as described in
the [gradle documentation](https://docs.gradle.org/current/userguide/installation.html), or
following this step (which is also done in the travis CI docker images):

```bash
export GRADLE_VERSION="8.4"
# install dependencies
apt-get install -y --no-install-recommends openjdk-17-jdk-headless wget unzip
# download gradle distribution
wget https://services.gradle.org/distributions/gradle-$GRADLE_VERSION-bin.zip -q -O /tmp/gradle-$GRADLE_VERSION-bin.zip
# check binary integrity
echo "3e1af3ae886920c3ac87f7a91f816c0c7c436f276a6eefdb3da152100fef72ae  /tmp/gradle-$GRADLE_VERSION-bin.zip" | sha256sum -c -
# unzip and install
unzip -d /tmp /tmp/gradle-$GRADLE_VERSION-bin.zip
mv /tmp/gradle-$GRADLE_VERSION /usr/local/gradle
ln -s /usr/local/gradle/bin/gradle /usr/local/bin
```

Run Gradle itself on that JDK 17, for example with `JAVA_HOME=/usr/lib/jvm/java-17-openjdk-amd64`
(the directory name depends on the platform). The build compiles with a JDK 17 toolchain and
configures no toolchain download, so Gradle has to find an installed JDK 17, and CI runs Gradle on
JDK 17 as well. With Gradle 8.14 on a JDK 21 launcher, `gradle spotlessCheck` reports a formatting
violation in `TMultiplexedProcessor.java` that it does not report on JDK 17.

After the above step, `gradle` binary will be available in `/usr/local/bin/`. You can further choose
to locally create the gradle wrapper (even if they are ignored) using:

```bash
gradle wrapper --gradle-version $GRADLE_VERSION
```

To compile the Java Thrift libraries, simply do the following:

```bash
gradle
```

Yep, that's easy. Look for `libthrift-<version>.jar` in the build/libs directory.

The default build will run the unit tests which expect a usable
Thrift compiler to exist on the system. You have two choices for
that.

- Build the Thrift executable from source at the default
  location in the source tree. The project is configured
  to look for it there.
- Install the published binary distribution to have Thrift
  executable in a known location and add the path to the
  ~/.gradle/gradle.properties file using the property name
  "thrift.compiler". For example this would set the path in
  a Windows box if Thrift was installed under C:\Thrift

    thrift.compiler=C:/Thrift/thrift.exe

To just build the library without running unit tests you simply do this.

```bash
gradle assemble
```

To install the library in the local Maven repository location
where other Maven or Gradle builds can reference it simply do this.

```bash
gradle publishToMavenLocal
```

The library will be placed in your home directory under .m2/repository

To include Thrift in your applications simply add libthrift.jar to your
classpath, or install if in your default system classpath of choice.


Build Thrift behind a proxy:


```bash
gradle -Dhttp.proxyHost=myproxyhost -Dhttp.proxyPort=8080 -Dhttp.proxyUser=thriftuser -Dhttp.proxyPassword=topsecret
```

or via

```bash
./configure --with-java GRADLE_OPTS='-Dhttp.proxyHost=myproxyhost -Dhttp.proxyPort=8080 -Dhttp.proxyUser=thriftuser -Dhttp.proxyPassword=topsecret'
```

Unit Test HTML Reports
======================

The build will automatically generate an HTML Unit Test report. This can be found
under build/reports/tests/test/index.html. It can be viewed with a browser
directly from that location.


Clover Code Coverage for Thrift
===============================

The build will optionally generate Clover Code coverage if the Gradle property
`cloverEnabled=true` is set in ~/.gradle/gradle.properties or on the command line
via `-PcloverEnabled=true`. The generated report can be found under the location
build/reports/clover/html/index.html. It can be viewed with a browser
directly from that location. Additionally, a PDF report is generated and is found
under the location build/reports/clover/clover.pdf.

The following command will build, unit test, and generate Clover reports:

```bash
gradle -PcloverEnabled=true
```

Publishing Maven Artifacts to Maven Central
===========================================

The Automake build generates a Makefile that provides the correct parameters
when you run the build provided the configure.ac has been set with the correct
version number. The Gradle build will receive the correct value for the build.
The same applies to the CMake build, the value from the configure.ac file will
be used if you execute these commands:

```bash
make maven-publish   -- This is for an Automake Linux build
make MavenPublish    -- This is for a CMake generated build
```

The `publish` task in Gradle is preconfigured with all necessary details
to sign and publish the artifacts from the build to the Apache Maven staging
repository. The task requires the following externally provided properties to
authenticate to the repository and sign the artifacts. The preferred approach
is to create or edit the ~/.gradle/gradle.properties file and add the following
properties to it.

```properties
# Signing key information for artifacts PGP signature (values are examples)
signing.keyId=24875D73
signing.password=secret
signing.secretKeyRingFile=/Users/me/.gnupg/secring.gpg

# Apache Maven staging repository user credentials
mavenUser=meMyselfAndI
mavenPassword=MySuperAwesomeSecretPassword
```

NOTE: If you do not have a secring.gpg file, see the
[gradle signing docs](https://docs.gradle.org/current/userguide/signing_plugin.html)
for instructions on how to generate it.

It is also possible to manually publish using the Gradle build directly.
With the key information and credentials in place the following will generate
if needed the build artifacts and proceed to publish the results.

```bash
gradle -Prelease=true publish
```

It is also possible to override the target repository for the Maven Publication
by using a Gradle property, for example you can publish signed JAR files to your
company internal server if you add this to the command line or in the
~/.gradle/gradle.properties file. The URL below assumes a Nexus Repository.

```properties
maven-repository-url=https://my.company.com/service/local/staging/deploy/maven2
```

Or the same on the command line:

```bash
gradle -Pmaven-repository-url=https://my.company.com/service/local/staging/deploy/maven2 -Prelease=true -Pthrift.version=0.11.0 publish
```


Using Thrift in Maven Projects
=============================

To compile Thrift IDL (`.thrift`) files in a Maven application, use `exec-maven-plugin` to execute the `thrift` compiler during the `generate-sources` phase, together with `build-helper-maven-plugin` to register the generated source directory with the Java compiler:

```xml
<project>
  <!-- ... -->
  <dependencies>
    <dependency>
      <groupId>org.apache.thrift</groupId>
      <artifactId>libthrift</artifactId>
      <version>${thrift.version}</version>
    </dependency>
  </dependencies>

  <build>
    <plugins>
      <!-- 1. Generate Java sources from Thrift IDL files -->
      <plugin>
        <groupId>org.codehaus.mojo</groupId>
        <artifactId>exec-maven-plugin</artifactId>
        <version>3.5.0</version>
        <executions>
          <execution>
            <id>generate-thrift-sources</id>
            <phase>generate-sources</phase>
            <goals>
              <goal>exec</goal>
            </goals>
            <configuration>
              <executable>thrift</executable>
              <arguments>
                <argument>-r</argument>
                <argument>--gen</argument>
                <argument>java</argument>
                <argument>-out</argument>
                <argument>${project.build.directory}/generated-sources/thrift</argument>
                <argument>${project.basedir}/src/main/thrift/service.thrift</argument>
              </arguments>
            </configuration>
          </execution>
        </executions>
      </plugin>

      <!-- 2. Add the generated directory to the compile classpath -->
      <plugin>
        <groupId>org.codehaus.mojo</groupId>
        <artifactId>build-helper-maven-plugin</artifactId>
        <version>3.6.0</version>
        <executions>
          <execution>
            <id>add-thrift-sources</id>
            <phase>generate-sources</phase>
            <goals>
              <goal>add-source</goal>
            </goals>
            <configuration>
              <sources>
                <source>${project.build.directory}/generated-sources/thrift</source>
              </sources>
            </configuration>
          </execution>
        </executions>
      </plugin>
    </plugins>
  </build>
</project>
```

> **Note:** The `thrift` executable must be installed and available in your system `PATH`, or configured with its absolute path in `<executable>`.


Dependencies
============

Gradle
http://gradle.org/

# Breaking Changes

## 0.26.0

- The generated `equals()` compares `double` fields with `Double.compare()`, as
`java.lang.Double.equals()`, the generated `hashCode()` and `compareTo()` already do:
a NaN field now equals a NaN field, and `0.0` and `-0.0` no longer compare equal.
Regenerate your code to get the new `equals()`.
- `THttpClient` refuses an HTTP response larger than the maximum message size of its
`TConfiguration` at `flush()`, with a `TTransportException` of type `MESSAGE_SIZE_LIMIT`, and
drops the connection of the refused response. The no-argument constructor of
`THttpClientResponseHandler` now applies `TConfiguration.DEFAULT_MAX_MESSAGE_SIZE` (100 MiB).
- With an `HttpClient` whose default request configuration enables content compression, as the
clients built by `HttpClients` do, `THttpClient` disables it for its requests, asks for `gzip`,
`x-gzip` and `deflate` content and decodes it itself, so that the maximum message size also limits
the encoded content. A client built with `disableContentCompression()` now asks for compressed
content too; set `setContentCompressionEnabled(false)` in its default `RequestConfig` instead. With
an `Accept-Encoding` custom header, the client decodes the content with its own decoders, as before.
- Generated `validate()` rejects a field declared `required` whose type is a
union (typedef'd unions included) when the union has no member set
([THRIFT-735](https://issues.apache.org/jira/browse/THRIFT-735)). With the
standard scheme (`TBinaryProtocol`, `TCompactProtocol`, `TJSONProtocol`),
generated `read()` ends with `validate()`, and a union stays unset when the
reader cannot decode the member that arrives: a member id the reader's IDL does
not know, as sent by a newer writer; a known member holding an enum value the
reader's enum lacks; or a known member id arriving with a different wire type.
`read()` now throws `TProtocolException` for such a struct where it was
accepted before. This includes service arguments: when a union argument
declared `required` cannot be decoded, the handler is not called, and a
two-way call is answered with a `TApplicationException` of type
`PROTOCOL_ERROR`. A union argument or result with default requiredness is not
checked itself, but a struct argument or result is checked like any other
struct, including its required union fields. The check is
in generated code, so it takes effect when the reader's code is regenerated,
not when only the runtime library is upgraded.
- If old standard-scheme readers must accept such messages, make the field
optional in the reader's IDL, then regenerate and redeploy the reader; changing
only the writer's IDL is not enough. The struct then still holds the unset
union, and writing it again throws `TProtocolException` unless the application
unsets the field or sets a member the reader knows. `TTupleProtocol` readers
do not call `validate()` and already rejected an unknown union member, required
or optional, so they are unaffected; there, changing a field's requiredness
also changes the wire format.
- `TFramedTransport` and `TFastFramedTransport` now hold the frames they write to the maximum
frame size that `readFrame()` already enforces on reads. `flush()` of a larger frame writes
nothing, drops the buffered message and throws a `TTransportException` of type
`MESSAGE_SIZE_LIMIT`; it previously wrote a frame that a peer with the same limit refuses.
This holds for the replies of a server too, including the nonblocking servers. A client or
server that sends frames above the default of 16384000 bytes to a peer with a higher limit needs
the same limit itself: pass it to the constructor or factory, or call
`TConfiguration.setMaxFrameSize()` on the underlying transport's configuration.

## 0.24.0

- `TProtocolUtil.setMaxSkipDepth(int depth)` has been deprecated and 
made a no-op. Use TConfiguration.setRecursionLimit() instead.


## 0.13.0

- The signature of the 'process' method in TAsyncProcessor and TProcessor 
has changed to remove the boolean return type and instead rely on Exceptions.

- Per THRIFT-4805, TSaslTransportException has been removed. The same condition 
is now covered by TTansportException, where `TTransportException.getType() == END_OF_FILE`.

## 0.12.0

The access modifier of the AutoExpandingBuffer class has been changed from
public to default (package) and will no longer be accessible by third-party
libraries.

The access modifier of the ShortStack class has been changed from
public to default (package) and will no longer be accessible by third-party
libraries.

