package sereal

import (
	"bytes"
	"fmt"
	"reflect"
	"testing"
)

func TestEncodeAggregateReferences(t *testing.T) {
	type record struct{ Value int }
	array := []int{1}
	arrayBody := []byte{typeREFN, typeARRAY, 1, 1}
	nestedMapBody := append([]byte{typeREFN, typeHASH, 1, typeSTR_UTF8, 1, 'k'}, arrayBody...)
	structBody := []byte{typeOBJECT, typeSHORT_BINARY_0 + 6, 'r', 'e', 'c', 'o', 'r', 'd',
		typeREFN, typeHASH, 1, typeSTR_UTF8, 5, 'V', 'a', 'l', 'u', 'e', 1}
	tests := []struct {
		name  string
		value interface{}
		body  []byte
	}{
		{"scalar", 1, []byte{1}},
		{"interface slice", []interface{}{1}, arrayBody},
		{"typed slice", array, arrayBody},
		{"typed array", [1]int{1}, arrayBody},
		{"pointer to slice", &array, arrayBody},
		{"interface map", map[string]interface{}{"k": []interface{}{1}}, nestedMapBody},
		{"typed map", map[string][]int{"k": array}, nestedMapBody},
		{"struct referent", record{Value: 1}, structBody},
	}
	encoders := []*Encoder{NewEncoder(), NewEncoderV2(), NewEncoderV3(), NewEncoderV4(),
		NewEncoderV5(), NewEncoderV6(), NewEncoderV7(), {}}
	for _, encoder := range encoders {
		for _, tc := range tests {
			version := encoder.version
			if version == 0 {
				version = ProtocolVersion
			}
			t.Run(fmt.Sprintf("v%d/%s", version, tc.name), func(t *testing.T) {
				got, err := encodedBody(t, encoder, tc.value)
				if err != nil || !bytes.Equal(got, tc.body) {
					t.Fatalf("body = %x, %v; want %x", got, err, tc.body)
				}
			})
		}
	}
}

func TestEncodeAggregateHeaderReference(t *testing.T) {
	packet, err := NewEncoderV2().MarshalWithHeader([]int{1}, 2)
	if err != nil {
		t.Fatal(err)
	}
	want := []byte{5, 1, typeREFN, typeARRAY, 1, 1, 2}
	if got := packet[headerSize:]; !bytes.Equal(got, want) {
		t.Fatalf("suffix and body = %x; want %x", got, want)
	}
}

func TestDecodeLegacyBareAggregates(t *testing.T) {
	for _, tc := range []struct {
		body []byte
		want interface{}
	}{
		{[]byte{typeARRAY, 1, 2}, []interface{}{2}},
		{[]byte{typeHASH, 1, typeSTR_UTF8, 1, 'k', 2}, map[string]interface{}{"k": 2}},
	} {
		packet := append([]byte{'=', 0xf3, 'r', 'l', 3, 0}, tc.body...)
		for _, perlCompat := range []bool{false, true} {
			decoder := &Decoder{PerlCompat: perlCompat}
			var got interface{}
			if err := decoder.Unmarshal(packet, &got); err != nil || !reflect.DeepEqual(got, tc.want) {
				t.Errorf("PerlCompat = %t: got %#v, %v; want %#v", perlCompat, got, err, tc.want)
			}
		}
	}
}
