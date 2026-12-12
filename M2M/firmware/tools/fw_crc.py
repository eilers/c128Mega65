#!/usr/bin/env python3
"""End a linked firmware binary on a word and append the CRC-32 of it all and of the
four bytes "M2RV": the firmware's trap screen checks its image in HyperRAM against that
word (fw/trapinfo.c). Without the four bytes, every image that ends with its own CRC-32
would have the same CRC-32 in the file's header.

usage: fw_crc.py image.bin
"""
import struct
import sys
import zlib

path = sys.argv[1]
data = open(path, "rb").read()
data += b"\0" * (-len(data) % 4)
with open(path, "wb") as f:
    f.write(data + struct.pack("<I", zlib.crc32(b"M2RV", zlib.crc32(data))))
