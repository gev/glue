import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir list = IrNativeFunc(listImpl);

Eval<Ir> listImpl(Ir t) => schemaOf(t).map((schema) => wrap(ListOf(schema)));
