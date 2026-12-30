program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 30;
var
	notc, tci, n, i, l, r, ans: int32;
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

		ans := 0;
		for i := n downto 1 do begin
			l := 1;
			r := i-1;
			while (l <= r) and (a[l] + a[r] <> a[i]) do
				if a[l] + a[r] < a[i] then
					inc(l)
				else
					dec(r);
			if l <= r then inc(ans);
		end;

		writeln(ans);

	end;
end.
