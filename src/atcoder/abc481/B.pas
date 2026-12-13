program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, i, k, ans: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	ans := 0;
	read(a[1]);
	if a[1] = k then inc(ans);

	for i := 2 to n do begin
		read(a[i]);
		if (a[i-1] < k) and (a[i] >= k) then
			inc(ans)
		else if (a[i-1] > k) and (a[i] <= k) then
			inc(ans);
	end;
	readln;

	writeln(ans);
end.
