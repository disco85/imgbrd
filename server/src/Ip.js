/*import { Left, Right } from "../Data.Either/index.js";
import ipaddr from "ipaddr.js";
export const _parse = input => {
try {
return Right(ipaddr.parse(input));
} catch (e) {
return Left(e.message);
}
};*/
import ipaddr from "ipaddr.js";

export const parseImpl = (left, right, input) => {
  try {
    return right(ipaddr.parse(input));
  } catch (e) {
    return left(e.message);
  }
};


export const toStringImpl = ip => ip.toString();


// Compares 2 IPAddress a, b for equality
export const eqIPAddressImpl = a => b => {
  if (a.kind() !== b.kind()) return false;

  if (a.kind() === "ipv4") {
    const x = a.octets;
    const y = b.octets;

    for (let i = 0; i < 4; i++) {
      if (x[i] !== y[i]) return false;
    }

    return true;
  }

  const x = a.parts;
  const y = b.parts;

  if (a.zoneId !== b.zoneId) return false;

  for (let i = 0; i < 8; i++) {
    if (x[i] !== y[i]) return false;
  }

  return true;
};


// Compares IPs for ordering. Returns -1, 0, 1
export const compareIPAddressImpl = a => b => {
  const ak = a.kind();
  const bk = b.kind();

  // IPv4 < IPv6
  if (ak !== bk) {
    return ak === "ipv4" ? -1 : 1;
  }

  const compareArrays = (x, y) => {
    for (let i = 0; i < x.length; i++) {
      if (x[i] < y[i]) return -1;
      if (x[i] > y[i]) return 1;
    }
    return 0;
  };

  if (ak === "ipv4") {
    return compareArrays(a.octets, b.octets);
  }

  // IPv6: compare zone IDs first, then address parts
  if (a.zoneId !== b.zoneId) {
    if (a.zoneId == null) return -1;
    if (b.zoneId == null) return 1;
    return a.zoneId < b.zoneId ? -1 : 1;
  }

  return compareArrays(a.parts, b.parts);
};


export const fromByte4Impl = a => b => c => d =>
  ipaddr.fromByteArray([a, b, c, d]);


export const fromByte16Impl =
  a => b => c => d =>
  e => f => g => h =>
  i => j => k => l =>
  m => n => o => p =>
    ipaddr.fromByteArray([
      a, b, c, d,
      e, f, g, h,
      i, j, k, l,
      m, n, o, p
    ]);


export const toByteArrayImpl = (byte4, byte16, ip) => {
  const bytes = ip.toByteArray();

  if (bytes.length === 4) {
    return byte4(
      bytes[0],
      bytes[1],
      bytes[2],
      bytes[3]
    );
  }

  return byte16(
    bytes[0], bytes[1], bytes[2], bytes[3],
    bytes[4], bytes[5], bytes[6], bytes[7],
    bytes[8], bytes[9], bytes[10], bytes[11],
    bytes[12], bytes[13], bytes[14], bytes[15]
  );
};
