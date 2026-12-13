program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, i, l, r: int32;
	a, b: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do read(a[i]); readln;
	for i := 1 to n do read(b[i]); readln;

	l := 1;
	r := n;
	while (l <= r) and (a[l] = b[l]) do inc(l);
	while (l <= r) and (a[r] = b[r]) do dec(r);

	if l > r then
		writeln('Yes')
	else if l = r then
		writeln('No')
	else begin

		i := l;
		while (i < r) and (a[i+1] = b[i]) do inc(i);

		if i < r then begin

			i := l;
			while (i < r) and (a[i] = b[i+1]) do inc(i);

			if i < r then
				writeln('No')
			else if a[r] = b[l] then
				writeln('Yes')
			else
				writeln('No');

		end else if a[l] = b[r] then
			writeln('Yes')
		else
			writeln('No');

	end;
end.
