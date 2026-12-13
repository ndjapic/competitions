program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, x, l, r: int32;
	s: string;
	rate, ans: record
		nu, de: int32;
	end;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	n := length(s);

	ans.nu := 0;
	ans.de := 1;

	l := 1;
	for r := 1 to n do
		if s[r] = 't' then begin
			x := 0;
			for l := r downto 1 do begin
				if s[l] = 't' then inc(x);

				if r-l+1 >= 3 then begin
					rate.nu := x-2;
					rate.de := r-l-1;
					if ans.nu * rate.de < rate.nu * ans.de then ans := rate;
				end;
			end;
		end;

	writeln(ans.nu / ans.de :0:9);
end.
