# Data operations

Import `data` for operations shared across Glue data types. Hosts expose `data` through `Glue.Lib.Data.dataModule` or `package:glue/lib/data.dart`.

| Function                                    | Behavior                                                                                                                                                                                                                  |
| ------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| at target key, @ target key, get key target | Access a sequence by zero-based index, object or native getter by field, or native map by exact key. Missing fields, keys and indices return Void. A dotted symbol traverses object fields and acts as a literal map key. |
| contains? key target                        | Check list/set membership, map key presence or a static object field (string or symbol). A field or key storing Void is present.                                                                                          |
| remove key target                           | Remove matching list elements, a map entry or a set element.                                                                                                                                                              |
| merge incoming target                       | Combine two objects or two maps. Incoming entries win. Both inputs retain their original contents. Void acts as an identity on either side.                                                                               |
| size target                                 | Count object fields, map entries or set elements.                                                                                                                                                                         |
| empty? value, exists? value                 | Empty strings, lists, objects, native sets, native maps and Void are empty. exists? is the inverse.                                                                                                                       |

Use `(get "name")` as a partially applied lookup. Use `(put key value map)` from collections for a native map. Objects have static fields. Construct a new object with `(merge (:name "Ada") user)`.
