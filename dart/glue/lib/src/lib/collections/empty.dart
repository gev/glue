import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir empty = IrNativeFunc(emptyImpl);

Eval<Ir> emptyImpl(Ir collection) => shared(
  collection,
  (m) => Eval.pure(IrBool(m.isEmpty)),
  (s) => Eval.pure(IrBool(s.isEmpty)),
);
