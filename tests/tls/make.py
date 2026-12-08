"""Writes the certificates and keys `tests/cli/tls.rs` serves with `openssl s_server`.

Run from this directory with Python's `cryptography` package: `python3 make.py`. Every key is a
test key, never used anywhere else.
"""

import datetime
import ipaddress

from cryptography import x509
from cryptography.hazmat.primitives import hashes, serialization
from cryptography.hazmat.primitives.asymmetric import ec, rsa
from cryptography.x509.oid import ExtendedKeyUsageOID, NameOID

UTC = datetime.timezone.utc
START = datetime.datetime(2025, 1, 1, tzinfo=UTC)
END = datetime.datetime(2125, 1, 1, tzinfo=UTC)
serial = iter(range(100, 1000))


def name(text):
    return x509.Name([x509.NameAttribute(NameOID.COMMON_NAME, text)])


def certificate(subject, key, issuer=None, issuer_key=None, ca=False, hosts=(), end=END):
    builder = (
        x509.CertificateBuilder()
        .subject_name(name(subject))
        .issuer_name(issuer.subject if issuer else name(subject))
        .public_key(key.public_key())
        .serial_number(next(serial))
        .not_valid_before(START)
        .not_valid_after(end)
        .add_extension(x509.BasicConstraints(ca=ca, path_length=None), critical=True)
    )
    if ca:
        usage = x509.KeyUsage(False, False, False, False, False, True, True, False, False)
        builder = builder.add_extension(usage, critical=True)
    else:
        builder = builder.add_extension(
            x509.ExtendedKeyUsage([ExtendedKeyUsageOID.SERVER_AUTH]), critical=False
        )
    if hosts:
        names = []
        for host in hosts:
            try:
                names.append(x509.IPAddress(ipaddress.ip_address(host)))
            except ValueError:
                names.append(x509.DNSName(host))
        builder = builder.add_extension(x509.SubjectAlternativeName(names), critical=False)
    return builder.sign(issuer_key or key, hashes.SHA256())


def write(path, *items):
    with open(path, "wb") as out:
        for item in items:
            if isinstance(item, x509.Certificate):
                out.write(item.public_bytes(serialization.Encoding.PEM))
            else:
                out.write(
                    item.private_bytes(
                        serialization.Encoding.PEM,
                        serialization.PrivateFormat.PKCS8,
                        serialization.NoEncryption(),
                    )
                )


hosts = ("localhost", "127.0.0.1")
ca_key = ec.generate_private_key(ec.SECP256R1())
ca = certificate("stone test CA", ca_key, ca=True)
write("ca.pem", ca)
other_key = ec.generate_private_key(ec.SECP256R1())
write("other_ca.pem", certificate("stone other CA", other_key, ca=True))

key = ec.generate_private_key(ec.SECP256R1())
write("ec.pem", certificate("localhost", key, ca, ca_key, hosts=hosts))
write("ec.key", key)
key = ec.generate_private_key(ec.SECP384R1())
write("p384.pem", certificate("localhost", key, ca, ca_key, hosts=hosts))
write("p384.key", key)
middle_key = rsa.generate_private_key(65537, 2048)
middle = certificate("stone test intermediate", middle_key, ca, ca_key, ca=True)
key = rsa.generate_private_key(65537, 2048)
write("rsa.pem", certificate("localhost", key, middle, middle_key, hosts=hosts))
write("rsa.key", key)
write("rsa_chain.pem", middle)
key = ec.generate_private_key(ec.SECP256R1())
write("other_host.pem", certificate("elsewhere.test", key, ca, ca_key, hosts=("elsewhere.test",)))
write("other_host.key", key)
key = ec.generate_private_key(ec.SECP256R1())
expired = certificate("localhost", key, ca, ca_key, hosts=hosts, end=datetime.datetime(2025, 6, 1, tzinfo=UTC))
write("expired.pem", expired)
write("expired.key", key)
