/*
 * Copyright 2018 OpenAPI-Generator Contributors (https://openapi-generator.tech)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.openapitools.client;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.http.HttpRequest;
import java.nio.ByteBuffer;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.Flow;

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.jupiter.api.Assertions.*;

class MultipartBodyTest {
    @Test
    void replayUsesFreshStreamsAndTheSameBoundary(@TempDir Path directory) throws Exception {
        Path file = Files.write(directory.resolve("part.bin"), new byte[]{0, 1, 2});
        MultipartBody body = new MultipartBody();
        body.addText("a\"b\r\n", "kůň");
        body.addFile("file", file);
        HttpRequest.BodyPublisher publisher = body.build();
        String boundary = "--" + body.contentType().split("boundary=")[1];
        String expected = boundary + "\r\nContent-Disposition: form-data; name=\"a%22b%0D%0A\"\r\n"
                + "Content-Type: text/plain; charset=UTF-8\r\n\r\nkůň\r\n"
                + boundary + "\r\nContent-Disposition: form-data; name=\"file\"; filename=\"part.bin\"\r\n"
                + "Content-Type: application/octet-stream\r\n\r\n\0\1\2\r\n" + boundary + "--\r\n";
        assertEquals(expected.getBytes(UTF_8).length, publisher.contentLength());
        for (int i = 0; i < 2; i++) {
            Receiver receiver = new Receiver();
            publisher.subscribe(receiver);
            receiver.subscription.request(Long.MAX_VALUE);
            assertNull(receiver.failure);
            assertTrue(receiver.complete);
            assertArrayEquals(expected.getBytes(UTF_8), receiver.bytes.toByteArray());
        }
    }

    @Test
    void cancellationClosesOnlyTheActivePart() {
        TestStream file = new TestStream();
        Receiver receiver = subscribe(file);
        assertFalse(file.opened);
        receiver.subscription.request(1);
        assertTrue(file.read);
        assertFalse(file.closed);
        receiver.subscription.cancel();
        assertTrue(file.closed);
        receiver.subscription.request(1);
        assertFalse(receiver.complete);
        assertNull(receiver.failure);
    }

    @Test
    void readFailureClosesTheStreamAndReachesTheSubscriber() {
        TestStream file = new TestStream();
        Receiver receiver = subscribe(file);
        receiver.subscription.request(Long.MAX_VALUE);
        assertTrue(file.closed);
        assertSame(file.failure, receiver.failure);
        assertFalse(receiver.complete);
    }

    private static Receiver subscribe(TestStream file) {
        Receiver receiver = new Receiver();
        MultipartBody.publisher(List.of(file::open, () -> fail("Opened a later file"))).subscribe(receiver);
        return receiver;
    }

    private static class TestStream extends InputStream {
        final IOException failure = new IOException("Failed during upload");
        boolean opened;
        boolean read;
        boolean closed;

        InputStream open() {
            opened = true;
            return this;
        }

        @Override
        public int read(byte[] bytes, int offset, int length) throws IOException {
            bytes[offset] = (byte) read();
            return 1;
        }

        @Override
        public int read() throws IOException {
            if (read) {
                throw failure;
            }
            read = true;
            return 42;
        }

        @Override
        public void close() {
            closed = true;
        }
    }

    private static class Receiver implements Flow.Subscriber<ByteBuffer> {
        final ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        Flow.Subscription subscription;
        Throwable failure;
        boolean complete;

        @Override
        public void onSubscribe(Flow.Subscription subscription) {
            this.subscription = subscription;
        }

        @Override
        public void onNext(ByteBuffer item) {
            byte[] data = new byte[item.remaining()];
            item.get(data);
            bytes.writeBytes(data);
        }

        @Override
        public void onError(Throwable error) {
            failure = error;
        }

        @Override
        public void onComplete() {
            complete = true;
        }
    }
}
