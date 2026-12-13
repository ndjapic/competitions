program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, i: int32;
	ans: int64;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 1 to n do read(a[i]);
		readln;

		i := 1;
		while (i <= n) and (a[i] = 1) do inc(i);
		if i > n then
			ans := -1
		else begin

			i := 2;
			while (i < n) and (a[i] = 1) do inc(i);
			if i >= n then
				ans := a[1] + a[n] - 1
			else begin

				ans := -1;
				for i := 1 to n do inc(ans, a[i]);

			end;

		end;

		writeln(ans);

	end;
end.
