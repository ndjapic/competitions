program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, j, t, ans: int32;
	s: string;
	c: array [1 .. NN] of int32;
	l, r: array [0 .. 1] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		t := 1;
		c[t] := 1;

		for i := 2 to n do
			if s[i-1] <> s[i] then begin
				inc(t);
				c[t] := 1;
			end else
				inc(c[t]);

		l[0] := 0;
		l[1] := 0;
		r[0] := 0;
		r[1] := 0;

		for j := 1 to t do begin
			inc(l[j mod 2], max(c[j] - 1, 0));
			inc(r[j mod 2], c[j]);
		end;

		if (abs(l[0] - l[1]) > 1) or (abs(r[0] - l[0] - r[1] + l[1]) > 1) then
			ans := -1
		else begin
		end;

		if l[0] < l[1] then begin

			if l[1] - 1 = l[0] then
				ans := 2 * l[1] - 1
			else
				ans := -1;

		end else if l[0] > l[1] then begin

			if l[0] - 1 = l[1] then
				ans := 2 * l[0] - 1
			else
				ans := -1;

		end else
			ans := 2 * l[0];

		writeln(ans);

	end;
end.
