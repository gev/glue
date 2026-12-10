import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/data/at.dart';

final Ir get = IrNativeFunc(
  (key) => Eval.pure(IrNativeFunc((target) => lookupAt(target, key))),
);
