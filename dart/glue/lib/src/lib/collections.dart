import 'package:glue/src/lib/collections/add.dart';
import 'package:glue/src/lib/collections/clear.dart';
import 'package:glue/src/lib/collections/difference.dart';
import 'package:glue/src/lib/collections/elements.dart';
import 'package:glue/src/lib/collections/empty_map.dart';
import 'package:glue/src/lib/collections/empty_set.dart';
import 'package:glue/src/lib/collections/entries.dart';
import 'package:glue/src/lib/collections/intersection.dart';
import 'package:glue/src/lib/collections/keys.dart';
import 'package:glue/src/lib/collections/map_from_list.dart';
import 'package:glue/src/lib/collections/put.dart';
import 'package:glue/src/lib/collections/set_from_list.dart';
import 'package:glue/src/lib/collections/subset.dart';
import 'package:glue/src/lib/collections/union.dart';
import 'package:glue/src/lib/collections/values.dart';
import 'package:glue/src/module.dart';

final ModuleInfo collectionsModule = nativeModule('ffi.collections', [
  ('empty-map', emptyMap),
  ('empty-set', emptySet),
  ('set-from-list', setFromList),
  ('map-from-list', mapFromList),
  ('clear', clear),
  ('put', put),
  ('keys', keys),
  ('values', values),
  ('entries', entries),
  ('add', add),
  ('elements', elements),
  ('union', union),
  ('intersection', intersection),
  ('difference', difference),
  ('subset?', subset),
]);
