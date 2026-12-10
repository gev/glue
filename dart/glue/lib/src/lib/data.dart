import 'package:glue/src/lib/data/at.dart' as at_op;
import 'package:glue/src/lib/data/contains.dart' as contains_op;
import 'package:glue/src/lib/data/empty.dart' as empty_op;
import 'package:glue/src/lib/data/exists.dart' as exists_op;
import 'package:glue/src/lib/data/get.dart' as get_op;
import 'package:glue/src/lib/data/merge.dart' as merge_op;
import 'package:glue/src/lib/data/remove.dart' as remove_op;
import 'package:glue/src/lib/data/size.dart' as size_op;
import 'package:glue/src/module.dart';

final ModuleInfo dataModule = nativeModule('ffi.data', [
  ('at', at_op.at),
  ('@', at_op.at),
  ('contains?', contains_op.contains),
  ('empty?', empty_op.empty),
  ('exists?', exists_op.exists),
  ('get', get_op.get),
  ('merge', merge_op.merge),
  ('remove', remove_op.remove),
  ('size', size_op.size),
]);
