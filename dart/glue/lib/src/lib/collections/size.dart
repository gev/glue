import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir size = IrNativeFunc(sizeImpl);

Eval<Ir> sizeImpl(Ir collection) => shared(
  collection,
  (m) => Eval.pure(IrInteger(m.length)),
  (s) => Eval.pure(IrInteger(s.length)),
);
