// Copyright 2026 Google LLC
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// https://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

#include "meta/type.h"
#include "meta/type_set.h"

namespace htls::meta {

struct OdrA;
struct OdrB;
struct OdrC;
// Intentionally forward-declared without enumerator names so this TU and
// type_set_test.cc verify that TypeSet ordering does not depend on whether
// enumerators are visible.
enum class OdrEnum : int;
template <OdrEnum>
struct OdrEnumWrapper;

void CheckOdrEnumTypeSet(
    decltype(MakeTypeSet(type_c<OdrEnumWrapper<OdrEnum{0}>>, type_c<OdrA>,
                         type_c<OdrB>, type_c<OdrC>))) {}

}  // namespace htls::meta
