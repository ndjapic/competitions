program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	notc, tci, n, m, i, j: int32;
	sa, sb: int64;
	a, b: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);

		for i := 1 to n do read(a[i]);
		readln;

		sa := 0;
		for i := 1 to n-1 do inc(sa, a[i] - a[i+1] + 1);
		inc(sa, a[n]);

		for j := 1 to m do read(b[j]);
		readln;

		sb := 0;
		for j := 1 to m-1 do inc(sb, b[j] - b[j+1] + 1);
		inc(sb, b[m]);

		if sa >= sb then
			writeln(1)
		else
			writeln(2);

	end;
end.
