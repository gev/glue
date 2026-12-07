import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir emptySet = IrEvaluable(emptySetImpl);

Eval<Ir> emptySetImpl() => Eval.pure(wrapSet(CollectionSet()));
