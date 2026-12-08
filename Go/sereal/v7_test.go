package sereal

import (
	"bytes"
	"errors"
	"reflect"
	"testing"
)

func TestV7PortableFloats(t *testing.T) {
	quad := Float128{Bytes: [16]byte{14: 0xff, 15: 0x3f}}
	wire := mustHex(t, "3df3726c0700282b03220000c03f230000000000000440380000000000000000000000000000ff3f")
	values := []interface{}{float32(1.5), 2.5, quad}
	enc := NewEncoderV7()
	packet, err := enc.Marshal(values)
	if err != nil || !bytes.Equal(packet, wire) {
		t.Fatalf("Marshal = %x, %v; want %x", packet, err, wire)
	}
	want := []interface{}{float32(1.5), 2.5, &quad}
	var got interface{}
	if err := Unmarshal(wire, &got); err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("Unmarshal = %#v, %v; want %#v", got, err, want)
	}

	key := PrepareChecksumKey([]byte("v7 test"), nil)
	enc.ChecksumV2Key = &key
	enc.Compression = ZlibCompressor{}
	enc.CompressionThreshold = 0
	packet, err = enc.MarshalWithHeader(float32(1.25), values)
	if err != nil {
		t.Fatal(err)
	}
	dec := Decoder{ChecksumV2Key: &key, ChecksumPolicy: ChecksumRequireKey}
	var header float32
	got = nil
	if err := dec.UnmarshalHeaderBody(packet, &header, &got); err != nil || header != 1.25 || !reflect.DeepEqual(got, want) {
		t.Fatalf("verified compressed packet = %v, %#v, %v", header, got, err)
	}
}

func TestV7DeclarationOffsets(t *testing.T) {
	packet := mustHex(t, "3df3726c07003e01030102104261782f08")
	var got [][]byte
	want := [][]byte{[]byte("x"), []byte("x")}
	dec := NewDecoder()
	if err := dec.Unmarshal(packet, &got); err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("Unmarshal = %q, %v; want %q", got, err, want)
	}
	withoutDeclaration := mustHex(t, "3df3726c07004261782f02")
	if err := dec.Unmarshal(withoutDeclaration, &got); err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("Unmarshal after declaration = %q, %v; want %q", got, err, want)
	}

	m := NewMergerV7()
	if _, err := m.Append(packet); err != nil {
		t.Fatal(err)
	}
	merged, err := m.Finish()
	if err != nil || merged[4] != 7 {
		t.Fatalf("Finish = %x, %v", merged, err)
	}
	var mergedValues [][][]byte
	if err := Unmarshal(merged, &mergedValues); err != nil || !reflect.DeepEqual(mergedValues, [][][]byte{want}) {
		t.Fatalf("Unmarshal merged = %q, %v", mergedValues, err)
	}
}

func TestV7RejectsInvalidDeclarations(t *testing.T) {
	for _, tt := range []struct {
		name string
		hex  string
		want error
	}{
		{"unknown kind", "3df3726c07003e010302021001", ErrCorrupt{errBadDeclaration}},
		{"descriptor length", "3df3726c07003e0102010201", ErrCorrupt{errBadDeclaration}},
		{"duplicate", "3df3726c07003e01030102103e010301021001", ErrCorrupt{errBadDeclaration}},
		{"nested", "3df3726c0700413e0103010210", ErrCorrupt{errMisplacedDeclaration}},
		{"tracked", "3df3726c0700be010301021001", ErrCorrupt{errMisplacedDeclaration}},
		{"prefix copy target", "3df3726c07003e01030102102f01", ErrCorrupt{errBadOffset}},
		{"native long double", "3df3726c07003e01030102102400000000000000000000000000000000", ErrUnsupportedLongDouble},
		{"opaque format", "3df3726c07003e0103017f1001", ErrUnsupportedLongDouble},
	} {
		t.Run(tt.name, func(t *testing.T) {
			var got interface{}
			if err := Unmarshal(mustHex(t, tt.hex), &got); !errors.Is(err, tt.want) {
				t.Fatalf("Unmarshal = %#v, %v; want %v", got, err, tt.want)
			}
		})
	}
	var header interface{}
	packet := mustHex(t, "3df3726c0708013e01030102100101")
	if err := NewDecoder().UnmarshalHeader(packet, &header); err != (ErrCorrupt{errMisplacedDeclaration}) {
		t.Fatalf("UnmarshalHeader = %#v, %v", header, err)
	}
}
