program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	N = 5;
var
	i, x: int8;
	ans: boolean;
	a: array [1 .. N] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to N do read(a[i]);
	readln;

	i := 1;
	while (i < N) and (a[i] = i) do inc(i);

	if i >= N then
		ans := false
	else begin
		x := a[i];
		a[i] := a[i+1];
		a[i+1] := x;

		i := 1;
		while (i <= N) and (a[i] = i) do inc(i);
		ans := i > N;
	end;

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
