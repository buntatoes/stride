namespace Stride

[<Measure>] type byte
[<Measure>] type bit

module Units =
    let inline bytesToBits (b: int<byte>) : int<bit> = b * 8<bit/byte>
    let inline bitsToBytes (b: int<bit>) : int<byte> = b / 8<bit/byte>

    let inline isAligned (offset: int<byte>) (align: int<byte>) : bool =
        int align <= 1 || (int offset % int align = 0)
