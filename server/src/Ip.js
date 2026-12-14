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


export const toString = ip => ip.toString();


// Compares 2 IPAddress a, b for equality
export const eqIPAddress = a => b => {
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
export const compareIPAddress = a => b => {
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
