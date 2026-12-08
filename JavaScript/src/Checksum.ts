"use strict";

namespace Sereal.Checksum {
    export enum Policy {
        Die, VerifyIfAvailable, Ignore, IgnoreWarn, RequireV1, RequireV2, RequireV3
    }

    export function parsePolicy(name: string): Policy {
        if (name == null)
            return Policy.Die;
        if (typeof name === "string") {
            switch (name.replace(/-/g, "_")) {
                case "die":
                case "allow_unsigned": return Policy.Die;
                case "verify_if_available": return Policy.VerifyIfAvailable;
                case "ignore": return Policy.Ignore;
                case "ignore_warn": return Policy.IgnoreWarn;
                case "require":
                case "require_key":
                case "require_v1": return Policy.RequireV1;
                case "require_v2": return Policy.RequireV2;
                case "require_v3": return Policy.RequireV3;
            }
        }
        throw new SerealException("invalid checksumPolicy");
    }

    export function requiredMode(policy: Policy): number {
        return policy >= Policy.RequireV1 ? policy - Policy.RequireV1 + 1 : 0;
    }

    export function tagLength(type: number): number {
        return type === 0 ? 8 : type === 1 || type === 2 ? 16 : 0;
    }

    export function checkKey(key: Uint8Array) {
        if (Object.prototype.toString.call(key) !== "[object Uint8Array]" || key.length !== 16)
            throw new SerealException("checksumKey must be exactly 16 bytes");
    }

    export function digest(key: Uint8Array, type: number, ...parts: Uint8Array[]): Uint8Array {
        checkKey(key);
        if (!tagLength(type))
            throw new SerealException("unsupported checksum type " + type);
        var hash = new SipHash(key, type);
        for (var i = 0; i < parts.length; i++)
            hash.update(parts[i]);
        return hash.finish();
    }

    export function prepareKey(secret: Uint8Array = new Uint8Array(0), salt: Uint8Array = new Uint8Array(0)): Uint8Array {
        var key = digest(Utils.stringToBytes("Call me Ishmael."), 1,
                         Utils.stringToBytes("Out damned spot!"), salt);
        return digest(key, 1, Utils.stringToBytes("Luke, I am your father."), secret);
    }

    class SipHash {
        // The low and high halves are separate words so verification works without BigInt.
        private state: Uint32Array;
        private tail = new Uint8Array(8);
        private tailView = new DataView(this.tail.buffer);
        private tailLength = 0;
        private lengthByte = 0;
        private compressionRounds: number;
        private finalRounds: number;

        constructor(key: Uint8Array, private type: number) {
            this.state = new Uint32Array([
                0x70736575, 0x736f6d65, 0x6e646f6d, 0x646f7261,
                0x6e657261, 0x6c796765, 0x79746573, 0x74656462
            ]);
            var words = new DataView(key.buffer, key.byteOffset, key.byteLength);
            for (var i = 0; i < 8; i++)
                this.state[i] ^= words.getUint32((i % 4) * 4, true);
            if (type !== 0)
                this.state[2] ^= 0xee;
            this.compressionRounds = type === 2 ? 3 : 2;
            this.finalRounds = type === 2 ? 6 : 4;
        }

        update(bytes: Uint8Array) {
            this.lengthByte = (this.lengthByte + bytes.length) & 255;
            var pos = 0;
            if (this.tailLength) {
                while (pos < bytes.length && this.tailLength < 8)
                    this.tail[this.tailLength++] = bytes[pos++];
                if (this.tailLength < 8)
                    return;
                this.compress(this.tailView.getUint32(0, true), this.tailView.getUint32(4, true));
                this.tailLength = 0;
            }
            var words = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
            for (; pos + 8 <= bytes.length; pos += 8)
                this.compress(words.getUint32(pos, true), words.getUint32(pos + 4, true));
            while (pos < bytes.length)
                this.tail[this.tailLength++] = bytes[pos++];
        }

        finish(): Uint8Array {
            for (var i = this.tailLength; i < 7; i++)
                this.tail[i] = 0;
            this.tail[7] = this.lengthByte;
            this.compress(this.tailView.getUint32(0, true), this.tailView.getUint32(4, true));
            this.state[4] ^= this.type === 0 ? 0xff : 0xee;
            this.rounds(this.finalRounds);
            var output = new Uint8Array(tagLength(this.type));
            var view = new DataView(output.buffer);
            this.writeTag(view, 0);
            if (this.type !== 0) {
                this.state[2] ^= 0xdd;
                this.rounds(this.finalRounds);
                this.writeTag(view, 8);
            }
            return output;
        }

        private writeTag(view: DataView, offset: number) {
            var s = this.state;
            view.setUint32(offset, s[0] ^ s[2] ^ s[4] ^ s[6], true);
            view.setUint32(offset + 4, s[1] ^ s[3] ^ s[5] ^ s[7], true);
        }

        private compress(low: number, high: number) {
            this.state[6] ^= low;
            this.state[7] ^= high;
            this.rounds(this.compressionRounds);
            this.state[0] ^= low;
            this.state[1] ^= high;
        }

        private rounds(count: number) {
            for (var i = 0; i < count; i++) {
                this.mix(0, 2, 13);
                this.swap(0);
                this.mix(4, 6, 16);
                this.mix(0, 6, 21);
                this.mix(4, 2, 17);
                this.swap(4);
            }
        }

        private mix(left: number, right: number, shift: number) {
            var s = this.state;
            var sum = s[left] + s[right];
            s[left] = sum;
            s[left + 1] += s[right + 1] + (sum >= 0x100000000 ? 1 : 0);
            var low = s[right];
            var high = s[right + 1];
            s[right] = ((low << shift) | (high >>> (32 - shift))) ^ s[left];
            s[right + 1] = ((high << shift) | (low >>> (32 - shift))) ^ s[left + 1];
        }

        private swap(index: number) {
            var low = this.state[index];
            this.state[index] = this.state[index + 1];
            this.state[index + 1] = low;
        }
    }
}
