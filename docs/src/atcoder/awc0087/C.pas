program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #two #pointer #sliding #window
uses
	math;
const
	NN = 200 * 1000;
var
	n, l, r, ans: int32;
	k, ec: int64;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	ans := n+1;
	l := 1;
	ec := 0;
	read(a[1]);

	for r := 2 to n do begin
		read(a[r]);
		inc(ec, abs(a[r] - a[r-1]));

		while ec >= k do begin
			ans := min(ans, r-l+1);
			dec(ec, abs(a[l+1] - a[l]));
			inc(l);
		end;
	end;
	readln;

	if ans > n then ans := -1;
	writeln(ans);
end.
