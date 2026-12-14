.class public ok
.super java/lang/Object

.field private static sc Ljava/util/Scanner;

.method public <init>()V
	aload_0
	invokenonvirtual java/lang/Object/<init>()V
	return
.end method

.method static <clinit>()V
	.limit stack 3
	new java/util/Scanner
	dup
	getstatic java/lang/System/in Ljava/io/InputStream;
	invokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V
	putstatic ok/sc Ljava/util/Scanner;
	return
.end method

.method public static media(ID)D
	.limit stack 100
	.limit locals 5

	iload 0
	i2d
	dload 1
	dadd
	iconst_2
	i2d
	ddiv
	dstore 3
	dload 3
	dreturn
	dconst_0
	dreturn
.end method

.method public static trunc(D)I
	.limit stack 100
	.limit locals 2

	dload 0
	d2i
	ireturn
	iconst_0
	ireturn
.end method

.method public static mostra(Ljava/lang/String;)V
	.limit stack 100
	.limit locals 1

	getstatic java/lang/System/out Ljava/io/PrintStream;
	aload 0
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
	return
	return
.end method

.method public static main([Ljava/lang/String;)V
	.limit stack 100
	.limit locals 7

	iconst_3
	istore 1
	iload 1
	i2d
	dstore 3
	iload 1
	iconst_2
	i2d
	invokestatic ok/media(ID)D
	dstore 3
	iconst_1
	ldc2_w 2.5
	invokestatic ok/media(ID)D
	d2i
	istore 1
	bipush 7
	i2d
	invokestatic ok/trunc(D)I
	istore 2
	ldc "oi"
	astore 5
	ldc "ola"
	astore 6
	aload 5
	aload 6
	invokevirtual java/lang/String/compareTo(Ljava/lang/String;)I
	ifeq l0
	goto l1
l0:
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iload 1
	invokevirtual java/io/PrintStream/println(I)V
	goto l2
l1:
	getstatic java/lang/System/out Ljava/io/PrintStream;
	dload 3
	invokevirtual java/io/PrintStream/println(D)V
l2:
l3:
	iload 1
	i2d
	dload 3
	dcmpg
	iflt l6
	goto l5
l6:
	iload 2
	i2d
	ldc2_w 2.5
	dcmpg
	ifge l5
	goto l4
l4:
	iload 1
	iconst_1
	iadd
	istore 1
	goto l3
l5:
	ldc "fim"
	invokestatic ok/mostra(Ljava/lang/String;)V
	aload 5
	invokestatic ok/mostra(Ljava/lang/String;)V
	return
.end method
