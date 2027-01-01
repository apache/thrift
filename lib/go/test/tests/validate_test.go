/*
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements. See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership. The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License. You may obtain a copy of the License at
 *
 *   http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied. See the License for the
 * specific language governing permissions and limitations
 * under the License.
 */

package tests

import (
	"encoding/json"
	"errors"
	"strconv"
	"testing"

	"github.com/apache/thrift/lib/go/test/gopath/src/validatetest"
	thrift "github.com/apache/thrift/lib/go/thrift"
)

func TestBasicValidator(t *testing.T) {
	bt := validatetest.NewBasicTest()
	if err := bt.Validate(); err != nil {
		t.Error(err)
	}
	var ve *thrift.ValidationError
	bt = validatetest.NewBasicTest()
	bt.Bool1 = new(false)
	if err := bt.Validate(); err == nil {
		t.Error("Expected vt.const error for Bool1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Bool1" {
			t.Errorf("Expected error for Bool1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.Byte1 = new(int8(3))
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Byte1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Byte1" {
			t.Errorf("Expected error for Byte1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.Double1 = new(3.0)
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Double1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Double1" {
			t.Errorf("Expected error for Double1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.String1 = new("other string")
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.const error for String1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "String1" {
			t.Errorf("Expected error for String1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.Binary1 = []byte("other binary")
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.const error for Binary1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Binary1" {
			t.Errorf("Expected error for Binary1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.Map1 = make(map[string]string)
	for i := range 11 {
		bt.Map1[strconv.Itoa(i)] = strconv.Itoa(i)
	}
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Map1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Map1" {
			t.Errorf("Expected error for Map1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt.Map1 = map[string]string{"012345678910": "0"}
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Map1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Map1" {
			t.Errorf("Expected error for Map1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt.Map1 = map[string]string{"0": "012345678910"}
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Map1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Map1" {
			t.Errorf("Expected error for Map1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	for range 11 {
		bt.Set1 = append(bt.Set1, "0")
	}
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Set1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Set1" {
			t.Errorf("Expected error for Set1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt.Set1 = []string{"0"}
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.min_size error for Set1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.min_size" {
			t.Errorf("Expected vt.min_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Set1" {
			t.Errorf("Expected error for Set1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	bt = validatetest.NewBasicTest()
	bt.Enum1 = (*validatetest.EnumFoo)(new(int64(validatetest.EnumFoo_e2)))
	if err := bt.Validate(); err == nil {
		t.Errorf("Expected vt.in error for Enum1")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.in" {
			t.Errorf("Expected vt.in check error, but got %v", ve.Check())
		}
		if ve.Field() != "Enum1" {
			t.Errorf("Expected error for Enum1, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}

	t.Run("pattern-valid", func(t *testing.T) {
		bt = validatetest.NewBasicTest()
		bt.StringPattern = new("abcd")
		if err := bt.Validate(); err != nil {
			t.Errorf("Expected no error for StringPattern, but got %v", err)
		}
	})

	t.Run("pattern-invalid", func(t *testing.T) {
		bt = validatetest.NewBasicTest()
		bt.StringPattern = new("1234")
		err := bt.Validate()
		if err == nil {
			t.Error("Expected error for StringPattern, but got none")
			return
		}
		if errors.As(err, &ve) && ve.Field() != "StringPattern" {
			t.Errorf("Expected field StringPattern, but got %v", ve.Field())
		}
	})
}

func TestFieldReference(t *testing.T) {
	frt := validatetest.NewFieldReferenceTest()
	if err := frt.Validate(); err != nil {
		t.Error(err)
	}
	var ve *thrift.ValidationError
	frt = validatetest.NewFieldReferenceTest()
	frt.Bool2 = true
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.const error for Bool0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Bool0" {
			t.Errorf("Expected error for Bool0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.Byte4 = 9
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Byte0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Byte0" {
			t.Errorf("Expected error for Byte0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.Double4 = 9
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Double0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Double0" {
			t.Errorf("Expected error for Double0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.String2 = "other string"
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.const error for String0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "String0" {
			t.Errorf("Expected error for String0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.Binary2 = []byte("other string")
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.const error for Binary0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Binary0" {
			t.Errorf("Expected error for Binary0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.MaxSize = 8
	frt.Map0 = make(map[string]string)
	for i := range 9 {
		frt.Map0[strconv.Itoa(i)] = strconv.Itoa(i)
	}
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Map0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Map0" {
			t.Errorf("Expected error for Map0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.MaxSize = 8
	for range 9 {
		frt.List0 = append(frt.List0, "0")
	}
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for List0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "List0" {
			t.Errorf("Expected error for List0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	frt = validatetest.NewFieldReferenceTest()
	frt.MaxSize = 8
	for range 9 {
		frt.Set0 = append(frt.Set0, "0")
	}
	if err := frt.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Set0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Set0" {
			t.Errorf("Expected error for Set0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}

	t.Run("pattern-valid", func(t *testing.T) {
		frt = validatetest.NewFieldReferenceTest()
		frt.StringPattern = new("abcd")
		if err := frt.Validate(); err != nil {
			t.Errorf("Expected no error for StringPattern, but got %v", err)
		}
	})

	t.Run("pattern-invalid", func(t *testing.T) {
		frt = validatetest.NewFieldReferenceTest()
		frt.StringPattern = new("1234")
		err := frt.Validate()
		if err == nil {
			t.Error("Expected error for StringPattern, but got none")
			return
		}
		if errors.As(err, &ve) && ve.Field() != "StringPattern" {
			t.Errorf("Expected field StringPattern, but got %v", ve.Field())
		}
	})
}

func TestValidationFunction(t *testing.T) {
	vft := validatetest.NewValidationFunctionTest()
	if err := vft.Validate(); err != nil {
		t.Error(err)
	}
	vft = validatetest.NewValidationFunctionTest()
	vft.StringFoo = "some string"
	if err := vft.Validate(); err == nil {
		t.Errorf("Expected vt.in error for StringLength")
	} else if ve, ok := errors.AsType[*thrift.ValidationError](err); ok {
		if ve.Check() != "vt.in" {
			t.Errorf("Expected vt.in check error, but got %v", ve.Check())
		}
		if ve.Field() != "StringLength" {
			t.Errorf("Expected error for StringLength, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
}

func TestAnnotationCompatibleTest(t *testing.T) {
	act := validatetest.NewAnnotationCompatibleTest()
	if err := act.Validate(); err != nil {
		t.Error(err)
	}
	var ve *thrift.ValidationError
	act = validatetest.NewAnnotationCompatibleTest()
	act.Bool0 = false
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.const error for Bool0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Bool0" {
			t.Errorf("Expected error for Bool0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Byte0 = 3
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Byte0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Byte0" {
			t.Errorf("Expected error for Byte0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Double0 = 3
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.lt error for Double0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.lt" {
			t.Errorf("Expected vt.lt check error, but got %v", ve.Check())
		}
		if ve.Field() != "Double0" {
			t.Errorf("Expected error for Double0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.String0 = "other string"
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.const error for String0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "String0" {
			t.Errorf("Expected error for String0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Binary0 = []byte("other string")
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.const error for Binary0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.const" {
			t.Errorf("Expected vt.const check error, but got %v", ve.Check())
		}
		if ve.Field() != "Binary0" {
			t.Errorf("Expected error for Binary0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Map0 = map[string]string{"0": "0", "1": "1", "2": "2"}
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Map0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Map0" {
			t.Errorf("Expected error for Map0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Set0 = []string{"0", "1", "2"}
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for Set0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "Set0" {
			t.Errorf("Expected error for Set0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.List0 = []string{"0", "1", "2"}
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.max_size error for List0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.max_size" {
			t.Errorf("Expected vt.max_size check error, but got %v", ve.Check())
		}
		if ve.Field() != "List0" {
			t.Errorf("Expected error for List0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	act = validatetest.NewAnnotationCompatibleTest()
	act.Enum0 = validatetest.EnumFoo_e1
	if err := act.Validate(); err == nil {
		t.Errorf("Expected vt.in error for Enum0")
	} else if errors.As(err, &ve) {
		if ve.Check() != "vt.in" {
			t.Errorf("Expected vt.in check error, but got %v", ve.Check())
		}
		if ve.Field() != "Enum0" {
			t.Errorf("Expected error for Enum0, but got %v", ve.Field())
		}
	} else {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	}
	fields := []string{"bool1", "byte1", "double1", "string1", "binary1", "enum1", "struct1", "list1", "set1", "map1"}
	b, err := json.Marshal(act)
	if err != nil {
		t.Error(err)
	}
	jsonMap := make(map[string]any)
	if err = json.Unmarshal(b, &jsonMap); err != nil {
		t.Error(err)
	}
	for _, field := range fields {
		if _, ok := jsonMap[field]; !ok {
			t.Errorf("Expected field %s in JSON, but not found", field)
		}
	}
}

// expectValidationError reports whether err is a validation error of the
// given check for the given type and field.
func expectValidationError(t *testing.T, err error, check, typeName, field string) {
	t.Helper()
	var ve *thrift.ValidationError
	if err == nil {
		t.Errorf("Expected %s error for %s.%s, got none", check, typeName, field)
	} else if !errors.As(err, &ve) {
		t.Errorf("Error cannot be unwrapped into *ValidationError: %v", err)
	} else if ve.Check() != check || ve.TypeName() != typeName || ve.Field() != field {
		t.Errorf("Expected %s error for %s.%s, got %s for %s", check, typeName, field, ve.Check(), ve.FieldSymbol())
	}
}

// Validate() on structs as they are created, with every optional field unset.
func TestValidateWithUnsetFields(t *testing.T) {
	for name, v := range map[string]interface{ Validate() error }{
		"BasicTest":                validatetest.NewBasicTest(),
		"FieldReferenceTest":       validatetest.NewFieldReferenceTest(),
		"ValidationFunctionTest":   validatetest.NewValidationFunctionTest(),
		"AnnotationCompatibleTest": validatetest.NewAnnotationCompatibleTest(),
		"Bounded":                  validatetest.NewBounded(),
		"UnsetReferenceTest":       validatetest.NewUnsetReferenceTest(),
		"UnsetContainerTest":       validatetest.NewUnsetContainerTest(),
	} {
		func() {
			defer func() {
				if r := recover(); r != nil {
					t.Errorf("%s.Validate() panicked: %v", name, r)
				}
			}()
			if err := v.Validate(); err != nil {
				t.Errorf("%s.Validate() = %v", name, err)
			}
		}()
	}
}

// A rule that refers to an unset field does not apply, as a rule on an unset
// field does not; once the referenced field is set, the rule is checked.
func TestUnsetFieldReference(t *testing.T) {
	ur := validatetest.NewUnsetReferenceTest()
	ur.Val = new(int32(100))
	ur.Plain = 100
	ur.Name = new("a long name")
	ur.Picked = 7
	if err := ur.Validate(); err != nil {
		t.Errorf("Rules that refer to the unset Max must not apply, got %v", err)
	}

	for _, tc := range []struct {
		check string
		field string
		set   func(*validatetest.UnsetReferenceTest)
	}{
		{"vt.le", "Val", func(p *validatetest.UnsetReferenceTest) { p.Val = new(int32(100)) }},
		{"vt.le", "Plain", func(p *validatetest.UnsetReferenceTest) { p.Plain = 100 }},
		{"vt.max_size", "Name", func(p *validatetest.UnsetReferenceTest) { p.Name = new("a long name") }},
		{"vt.in", "Picked", func(p *validatetest.UnsetReferenceTest) { p.Picked = 7 }},
	} {
		ur := validatetest.NewUnsetReferenceTest()
		ur.Max = new(int32(2))
		if err := ur.Validate(); err != nil {
			t.Errorf("Expected no error with Max set and the defaults, got %v", err)
		}
		tc.set(ur)
		expectValidationError(t, ur.Validate(), tc.check, "UnsetReferenceTest", tc.field)
	}
}

// vt.skip = "$Skip" skips the nested check only when Skip is set and true, and
// a struct field that is not set has nothing to check.
func TestSkipReferenceAndUnsetStruct(t *testing.T) {
	for _, skip := range []*bool{nil, new(false), new(true)} {
		ur := validatetest.NewUnsetReferenceTest()
		ur.Skip = skip
		ur.Checked = &validatetest.Bounded{X: -1}
		err := ur.Validate()
		if skip != nil && *skip {
			if err != nil {
				t.Errorf("Skip=true must skip the check of Checked, got %v", err)
			}
		} else {
			expectValidationError(t, err, "vt.ge", "Bounded", "X")
		}
	}

	ur := validatetest.NewUnsetReferenceTest()
	ur.Nested = &validatetest.Bounded{X: -1}
	expectValidationError(t, ur.Validate(), "vt.ge", "Bounded", "X")

	ur = validatetest.NewUnsetReferenceTest()
	ur.Unchecked = &validatetest.Bounded{X: -1}
	if err := ur.Validate(); err != nil {
		t.Errorf("Unchecked has no rule, got %v", err)
	}
}

// The rules of an optional container with a default value apply once the field
// is set.
func TestValidateDefaultedContainers(t *testing.T) {
	for _, tc := range []struct {
		name   string
		set    func(*validatetest.UnsetContainerTest)
		failed string
	}{
		{"valid", func(c *validatetest.UnsetContainerTest) {
			c.Numbers, c.Names, c.Counts = &[]int32{1}, &[]string{"a"}, &map[string]int32{"a": 1}
		}, ""},
		{"short list", func(c *validatetest.UnsetContainerTest) { c.Numbers = &[]int32{} }, "vt.min_size"},
		{"list element", func(c *validatetest.UnsetContainerTest) { c.Numbers = &[]int32{-1} }, "vt.ge"},
		{"long set", func(c *validatetest.UnsetContainerTest) { c.Names = &[]string{"a", "b", "c"} }, "vt.max_size"},
		{"set element", func(c *validatetest.UnsetContainerTest) { c.Names = &[]string{""} }, "vt.min_size"},
		{"short map", func(c *validatetest.UnsetContainerTest) { c.Counts = &map[string]int32{} }, "vt.min_size"},
		{"map key", func(c *validatetest.UnsetContainerTest) { c.Counts = &map[string]int32{"": 1} }, "vt.min_size"},
		{"map value", func(c *validatetest.UnsetContainerTest) { c.Counts = &map[string]int32{"a": -1} }, "vt.ge"},
		{"short typedef list", func(c *validatetest.UnsetContainerTest) { c.Aliased = &validatetest.Integers{} }, "vt.min_size"},
		{"typedef list element", func(c *validatetest.UnsetContainerTest) { c.Aliased = &validatetest.Integers{-1} }, "vt.ge"},
		{"typedef integer", func(c *validatetest.UnsetContainerTest) { c.AliasedLevel = new(validatetest.Level(-1)) }, "vt.ge"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			c := validatetest.NewUnsetContainerTest()
			tc.set(c)
			err := c.Validate()
			if tc.failed == "" {
				if err != nil {
					t.Errorf("Validate() = %v", err)
				}
				return
			}
			var ve *thrift.ValidationError
			if !errors.As(err, &ve) || ve.Check() != tc.failed {
				t.Errorf("Validate() = %v, want a %s failure", err, tc.failed)
			}
		})
	}
}
