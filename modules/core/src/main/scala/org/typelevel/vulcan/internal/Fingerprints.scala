/*
 * Copyright 2019 OVO Energy Limited
 *
 * SPDX-License-Identifier: Apache-2.0
 */

package org.typelevel.vulcan.internal

private[vulcan] object Fingerprints {
  def fingerprint64(bytes: Array[Byte]): Long =
    bytes.foldLeft(Empty) { (fingerprint, byte) =>
      (fingerprint >>> 8) ^ Table((fingerprint ^ byte).toInt & 0xff)
    }

  private val Empty: Long =
    0xc15d213aa4d7a795L

  private val Table: Array[Long] =
    Array.tabulate(256) { index =>
      (0 until 8).foldLeft(index.toLong) { (fingerprint, _) =>
        (fingerprint >>> 1) ^ (Empty & -(fingerprint & 1L))
      }
    }
}
