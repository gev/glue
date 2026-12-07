import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir union = IrNativeFunc(unionImpl);

Eval<Ir> unionImpl(Ir elements) => Eval.pure(IrNativeFunc(unionWith(elements)));

Eval<Ir> Function(Ir) unionWith(Ir elements) =>
    (Ir collection) => withSet(
      elements,
      (incoming) => withSet(
        collection,
        (target) => Eval.pure(wrapSet(target.union(incoming))),
      ),
    );
