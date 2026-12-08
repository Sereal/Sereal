"use strict";

namespace Sereal {

    /**
     * A wrapper for DataView that also handles its own position index
     */
    export class DataReader {

        constructor(data: any) {
            this.view = DataReader.toDataView(data);
            this.pos = 0;
        }

        private static emptyBytes = new Uint8Array(0);
        private dataView: DataView;
        private byteView: Uint8Array;
        pos: number;

        get view(): DataView { return this.dataView; }
        set view(view: DataView) {
            this.dataView = view;
            var buffer = view == null ? null : view.buffer as ArrayBufferLike & { resizable?: boolean; growable?: boolean };
            // A length-tracking DataView can change size while a cached byte view stays fixed.
            this.byteView = buffer == null || buffer.byteLength === 0 || buffer.resizable || buffer.growable
                ? DataReader.emptyBytes
                : new Uint8Array(buffer, view.byteOffset, view.byteLength);
        }

        get bytes(): Uint8Array { return this.byteView; }

        readString(length: number): string {
            // Short strings are built in place rather than from a new view.
            var pos = this.pos, bytes = this.byteView;
            if (length < 12 && length >= 0 && Number.isInteger(length)
                && pos >= 0 && Number.isInteger(pos) && pos + length <= bytes.length) {
                var s = "";
                for (var i = 0; i < length; i++)
                    s += String.fromCharCode(bytes[pos + i]);
                this.pos = pos + length;
                return s;
            }
            var arr = this.readBytes(length);
            var s = Utils.bytesToString(arr);
            return s;
        }

        readFloat(): number {
            var val = this.view.getFloat32(this.pos, true); //little endian
            this.pos += 4;
            return val;
        }

        readDouble(): number {
            var val = this.view.getFloat64(this.pos, true); //little endian
            this.pos += 8;
            return val;
        }

        readInt32(): number { return this.readInt(); }

        asUint8Array(): Uint8Array { return new Uint8Array(this.view.buffer, this.view.byteOffset, this.view.byteLength); }
        
        /**
         *  returns a new datareader from the current position until the rest of the data
         */
        toDataReader(): DataReader {
            var view = new DataView(this.view.buffer, this.view.byteOffset + this.pos, this.view.byteLength - this.pos);
            return new DataReader(view);
        }

        readInt(): number {
            var value = this.view.getInt32(this.pos);
            this.pos += 4;
            return value;
        }

        readBytesTo(buf: ArrayBuffer): ArrayBuffer {
            var arr = new Uint8Array(buf);
            for (var i = 0; i < arr.length; i++)
                arr[i] = this.readByte();
            return buf;
        }

        readByte(): number {
            var pos = this.pos;
            var byte = this.byteView[pos];
            var value = byte === undefined ? this.view.getUint8(pos) : byte;
            this.pos = pos + 1;
            return value;
        }

        readVarInt(): number {
            var value = this.readInteger();
            if (typeof value !== "number")
                throw new SerealException("varint length or offset exceeds the safe integer range");
            return value;
        }

        readInteger(): any {
            var pos = this.pos;
            var byte = this.byteView[pos];
            if (byte < 128) {
                this.pos = pos + 1;
                return byte;
            }
            return this.readLongInteger();
        }

        private readLongInteger(): any {
            var start = this.pos;
            var value = 0, scale = 1;
            for (var shift = 0; shift <= 63; shift += 7, scale *= 128) {
                var byte = this.readByte();
                if (shift === 63 && byte > 1)
                    throw new SerealException("varint exceeds 64 bits");
                value += (byte & 127) * scale;
                if (byte < 128) {
                    if (value <= Consts.MAX_SAFE_INTEGER)
                        return value;
                    if (typeof BigInt !== "function")
                        throw new SerealException("integer exceeds the safe Number range and BigInt is unavailable");
                    var exact = BigInt(0);
                    for (var i = this.pos - 1; i >= start; i--)
                        exact = (exact << BigInt(7)) | BigInt(this.view.getUint8(i) & 127);
                    return exact;
                }
            }
            throw new SerealException("varint exceeds 64 bits");
        }

        readBytes(length?: number): Uint8Array {
            if (length == null)
                length = this.view.byteLength - this.pos;
            if (length < 0 || length > this.remaining())
                throw new SerealException("byte length exceeds remaining input");
            var arr = new Uint8Array(this.view.buffer, this.view.byteOffset + this.pos, length);
            this.pos += length;
            return arr;
        }


        get absPos(): number {
            return this.view.byteOffset + this.pos;
        }

        toHex(): string {
            var list = [];
            for (var i = 0; i < this.view.byteLength; i++) {
                list.push(this.view.getUint8(i).toHex().padLeft(2, "0"));
            }
            return list.join(" ");
        }

        hasRemaining(): boolean { return this.remaining() > 0; }

        remaining(): number { return this.view.byteLength - this.pos; }

        static toDataView(data: any): DataView {
            if (data instanceof DataView)
                return data;
            if (typeof (data) == "string")
                data = Utils.stringToBytes(data);
            if (ArrayBuffer.isView(data))
                return new DataView(data.buffer, data.byteOffset, data.byteLength);
            if (data instanceof ArrayBuffer) {
                var buf: ArrayBuffer = data;
                return new DataView(buf);//, 0, buf.byteLength
            }
            console.warn("unknown data", data);
            return null;
        }
    }

}
