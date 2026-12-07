Login and send message:
1. server ---- [data] ---> client
2. client computes [generate_raw_hash] with [data] and [keys_of] with [data]
3. client ---- hashed password ---> server
4. server verifies hashed password with [verify_hash]
5. server ---- ok ----> client
6. client signs message with [sign]
7. client ---- message ----> server
8. server verifies signature with [verify].

Sign in:
1. server ---- [data] ---> client
2. client chooses a password and computes [generate_raw_hash] with [data] and
   [keys_of] with [data]
3. client ---- hashed password, public key ---> server
4. server hashes the password with [generate_hash]
5. server ---- ok ---> client

Properties:
1. server cannot impersonate the client because it never has access to its
   password and to its private key
2. server can verify the identity of the client

There is no privacy nor anonymity here! The server knows the vote of everyone,
but it cannot impersonate them. The protocol was designed to enforce security,
not to increase the privacy of its users.
