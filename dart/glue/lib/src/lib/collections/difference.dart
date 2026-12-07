import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir difference = IrNativeFunc(differenceImpl);

Eval<Ir> differenceImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(differenceWith(collection)));

Eval<Ir> Function(Ir) differenceWith(Ir collection) =>
    (Ir key) => withSet(
      collection,
      (left) =>
          withSet(key, (right) => Eval.pure(wrapSet(left.difference(right)))),
    );
