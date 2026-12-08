package sereal

import (
	"encoding/hex"
	"reflect"
	"testing"
)

func TestV2(t *testing.T) {

	h := map[string]interface{}{
		"type":  "web",
		"count": []interface{}{12, 14, 12},
	}

	b := map[string]interface{}{
		"hello": "world",
		"foo": []interface{}{
			map[string]interface{}{"bar": 1},
			map[string]interface{}{"bar": 2},
		},
	}

	e := NewEncoderV2()

	enc, err := e.MarshalWithHeader(h, b)
	if err != nil {
		t.Fatal(err)
	}

	d := NewDecoder()

	var dh map[string]interface{}
	var db map[string]interface{}

	err = d.UnmarshalHeaderBody(enc, &dh, &db)
	if err != nil {
		t.Fatal(err)
	}

	if !reflect.DeepEqual(h, dh) {
		t.Errorf("failed to decode header:\ngot   : %#v\nexpect: %#v\n", dh, h)
	}

	if !reflect.DeepEqual(b, db) {
		t.Errorf("failed to decode body:\ngot   : %#v\nexpect: %#v\n", db, b)
	}

}

func TestV2Compat(t *testing.T) {

	// ugly because the hash values aren't typed as strings but as SHORT_BINARY
	h := map[string]interface{}{"type": []uint8{0x77, 0x65, 0x62}, "counts": []interface{}{12, 14, 12}}
	b := map[string]interface{}{"hello": []uint8{0x77, 0x6f, 0x72, 0x6c, 0x64}, "foo": []interface{}{map[string]interface{}{"bar": 1}, map[string]interface{}{"bar": 2}}}

	enc, _ := hex.DecodeString("3d73726c0216015264747970656377656266636f756e7473430c0e0c526568656c6c6f65776f726c6463666f6f42516362617201512f1402")

	var dh map[string]interface{}
	var db map[string]interface{}

	d := NewDecoder()

	err := d.UnmarshalHeaderBody(enc, &dh, &db)
	if err != nil {
		t.Fatal(err)
	}

	if !reflect.DeepEqual(h, dh) {
		t.Errorf("failed to decode header:\ngot   : %#v\nexpect: %#v\n", dh, h)
	}

	if !reflect.DeepEqual(b, db) {
		t.Errorf("failed to decode body:\ngot   : %#v\nexpect: %#v\n", db, b)
	}
}

func TestVersionedScalarTags(t *testing.T) {
	for _, tc := range []struct {
		value          interface{}
		older          *Encoder
		newer          *Encoder
		oldTag, newTag byte
	}{
		{PerlCanonicalUndef(), NewEncoderV2(), NewEncoderV3(), typeUNDEF, typeCANONICAL_UNDEF},
		{PerlNo{}, NewEncoderV4(), NewEncoderV5(), typeFALSE, typeNO},
		{PerlYes{}, NewEncoderV4(), NewEncoderV5(), typeTRUE, typeYES},
	} {
		older, err := tc.older.Marshal(tc.value)
		if err != nil || len(older) != 7 || older[6] != tc.oldTag {
			t.Fatalf("v%d Marshal(%T) = %x, %v", tc.older.version, tc.value, older, err)
		}
		newer, err := tc.newer.Marshal(tc.value)
		if err != nil || len(newer) != 7 || newer[6] != tc.newTag {
			t.Fatalf("v%d Marshal(%T) = %x, %v", tc.newer.version, tc.value, newer, err)
		}
		older[6] = tc.newTag
		var v interface{}
		if err := Unmarshal(older, &v); err == nil {
			t.Errorf("v%d accepted tag %#x", tc.older.version, tc.newTag)
		}
		var b bool
		if err := Unmarshal(older, &b); err == nil {
			t.Errorf("v%d accepted tag %#x into bool", tc.older.version, tc.newTag)
		}
		m := NewMergerV2()
		if _, err := m.Append(newer); err != nil {
			t.Fatal(err)
		}
		merged, err := m.Finish()
		if err != nil || merged[len(merged)-1] != tc.oldTag {
			t.Fatalf("v2 merge of %#x = %x, %v", tc.newTag, merged, err)
		}
	}

	if _, err := NewEncoderV4().Marshal(Float128{}); err != ErrFloat128Version {
		t.Errorf("v4 Marshal(Float128) = %v", err)
	}
	quad, err := NewEncoderV5().Marshal(Float128{})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := NewMergerV3().Append(quad); err != ErrFloat128Version {
		t.Errorf("v3 merge of FLOAT_128 = %v", err)
	}
	quad[4] = 4
	var v interface{}
	var f *Float128
	for _, dst := range []interface{}{&v, &f} {
		if err := Unmarshal(quad, dst); err != ErrFloat128Version {
			t.Errorf("v4 Unmarshal FLOAT_128 into %T = %v", dst, err)
		}
	}
}
