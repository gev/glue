import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir size = IrNativeFunc(sizeImpl);

Eval<Ir> sizeImpl(Ir collection) => collection is IrVoid
    ? Eval.pure(const IrInteger(0))
    : collection is IrObject
    ? Eval.pure(IrInteger(collection.properties.length))
    : shared(
        collection,
        (m) => Eval.pure(IrInteger(m.length)),
        (s) => Eval.pure(IrInteger(s.length)),
      );
